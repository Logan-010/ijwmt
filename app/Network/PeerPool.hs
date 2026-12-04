{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.PeerPool (PeerPool, PeerHandler, newPeerPool, registerTorrent, unregisterTorrent, connectToPeer, connectToPeerWith, acceptTCPTask, acceptUTPTask) where

import Capabilities (reserved)
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (Async, async)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (bracket, bracket_, finally, mask, onException, try)
import Control.Monad (forever, unless, void, when)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Data.Bifunctor as BF
import Data.BitTorrent.Wire (ReservedFlag, decodeHandshake, encodeHandshake, generatePeerId)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Network.BitTorrent (AnyPeerStream (..), PeerStream (readBytes, writeBytes))
import Network.BitTorrent.Transport.MSE (initiate, respond)
import Network.BitTorrent.Transport.TCP (TCP (..), acceptTCP, connectTCP)
import Network.BitTorrent.Transport.UTP (UTP, acceptUTP, closeUTP, connectUTP)
import Network.Socket (SockAddr, close)
import System.Timeout (timeout)

type PeerHandler = [ReservedFlag] -> AnyPeerStream -> IO ()

data PeerPool = PeerPool (TVar (Map.Map ByteString PeerHandler, Map.Map ByteString ByteString)) QSem ByteString

newPeerPool :: IO PeerPool
newPeerPool = PeerPool <$> newTVarIO (Map.empty, Map.empty) <*> newQSem 64 <*> generatePeerId

registerTorrent :: PeerPool -> ByteString -> PeerHandler -> IO ()
registerTorrent (PeerPool torrents _ _) infoHash handler = do
  unless (BS.length infoHash == 20) (fail "Info hash must be 20 bytes")
  atomically $
    modifyTVar' torrents $
      BF.bimap
        (Map.insert infoHash handler)
        (Map.insert (SHA1.hash ("req2" <> infoHash)) infoHash)

unregisterTorrent :: PeerPool -> ByteString -> IO ()
unregisterTorrent (PeerPool torrents _ _) infoHash =
  atomically $
    modifyTVar' torrents $
      BF.bimap
        (Map.delete infoHash)
        (Map.delete (SHA1.hash ("req2" <> infoHash)))

openStreams :: Maybe UTP -> Bool -> SockAddr -> IO (AnyPeerStream, IO ())
openStreams utp tcp addr = do
  stream <- case utp of
    Nothing -> pure Nothing
    Just u ->
      try (timeout 10000000 (connectUTP u addr)) >>= \case
        Left (_ :: IOError) -> pure Nothing
        Right v -> pure v
  case stream of
    Just u -> pure (AnyPeerStream u, closeUTP u)
    Nothing
      | tcp -> do
          t <- timeout 10000000 (connectTCP addr) >>= maybe (fail "TCP connection timed out") pure
          pure (AnyPeerStream t, close (inner t))
      | otherwise -> fail "Could not connect to peer"

connectToPeer :: PeerPool -> UTP -> ByteString -> SockAddr -> IO ()
connectToPeer pool utp = connectToPeerWith pool (Just utp) True

connectToPeerWith :: PeerPool -> Maybe UTP -> Bool -> ByteString -> SockAddr -> IO ()
connectToPeerWith pool@(PeerPool _ workers peerId) utp tcp infoHash addr =
  bracket_ (waitQSem workers) (signalQSem workers) $ do
    encrypted <- bracket (openStreams utp tcp addr) snd $ \(stream, _) ->
      try (timeout 15000000 (initiate infoHash stream)) >>= \case
        Left (_ :: IOError) -> pure False
        Right Nothing -> pure False
        Right (Just m) -> run (AnyPeerStream m) >> pure True
    unless encrypted (bracket (openStreams utp tcp addr) snd (run . fst))
  where
    run peer = do
      result <- timeout 15000000 $ do
        either fail (writeBytes peer) (encodeHandshake reserved infoHash peerId)
        (capabilities, remoteHash, _) <- readBytes peer 68 >>= either fail pure . decodeHandshake
        unless (remoteHash == infoHash) (fail "Peer info hash does not match handshake")
        pure capabilities
      capabilities <- maybe (fail "Peer handshake timed out") pure result
      offloadPeer pool infoHash capabilities peer

acceptTCPTask :: PeerPool -> TCP -> IO (Async ())
acceptTCPTask pool tcp =
  acceptTask pool (fst <$> acceptTCP tcp) (close . inner)

acceptUTPTask :: PeerPool -> UTP -> IO (Async ())
acceptUTPTask pool utp =
  acceptTask pool (acceptUTP utp) closeUTP

acceptTask :: (PeerStream a) => PeerPool -> IO a -> (a -> IO ()) -> IO (Async ())
acceptTask pool@(PeerPool torrents workers peerId) acceptPeer closePeer =
  async . forever $ mask $ \restore -> do
    waitQSem workers
    peer <- restore acceptPeer `onException` signalQSem workers
    let work = do
          result <- timeout 20000000 $ do
            response <- respond (\key -> Map.lookup key . snd <$> readTVarIO torrents) peer
            let (expected, stream) = case response of
                  Nothing -> (Nothing, AnyPeerStream peer)
                  Just (infoHash, mse) -> (Just infoHash, AnyPeerStream mse)
            (capabilities, infoHash, _) <- readBytes stream 68 >>= either fail pure . decodeHandshake
            when (maybe False (/= infoHash) expected) (fail "MSE info hash does not match handshake")
            known <- Map.member infoHash . fst <$> readTVarIO torrents
            unless known (fail "Unknown torrent info hash")
            either fail (writeBytes stream) (encodeHandshake reserved infoHash peerId)
            pure (infoHash, capabilities, stream)
          case result of
            Nothing -> pure ()
            Just (infoHash, capabilities, stream) -> offloadPeer pool infoHash capabilities stream
        run =
          void (try (restore work) :: IO (Either IOError ()))
            `finally` (closePeer peer `finally` signalQSem workers)
    void (forkIO run) `onException` (closePeer peer `finally` signalQSem workers)

offloadPeer :: PeerPool -> ByteString -> [ReservedFlag] -> AnyPeerStream -> IO ()
offloadPeer (PeerPool torrents _ _) infoHash capabilities stream = do
  handler <- Map.lookup infoHash . fst <$> readTVarIO torrents
  maybe (fail "Unknown torrent info hash") (\handle -> handle capabilities stream) handler
