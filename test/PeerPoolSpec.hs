{-# LANGUAGE OverloadedStrings #-}

module PeerPoolSpec (tests) where

import Control.Concurrent.Async (cancel, wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_, void, when)
import qualified Crypto.Hash.SHA1 as SHA1
import Data.BitTorrent.Wire (ReservedFlag (..), decodeHandshake, encodeHandshake, generateReserved)
import qualified Data.ByteString as BS
import Network.BitTorrent (AnyPeerStream (..), PeerStream (..))
import Network.BitTorrent.Transport.MSE (initiate, respond)
import Network.BitTorrent.Transport.TCP (TCP (..), acceptTCP, connectTCP, newTcpSocket)
import Network.BitTorrent.Transport.UTP (UTP, acceptUTP, closeUTP, closeUTPSocket, newUTP, newUTPSocket)
import Network.PeerPool
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Timeout (timeout)
import TestSupport

tests :: [Test]
tests =
  [ ("Peer pool: shared listener routes plaintext torrents", bounded (routing False)),
    ("Peer pool: shared listener routes encrypted torrents", bounded (routing True)),
    ("Peer pool: slow peers do not block accepting", bounded slowPeer),
    ("Peer pool: rejects unknown, removed and mismatched torrents", bounded rejectedPeers),
    ("Peer pool: outgoing encrypted handshake", bounded (handshake firstHash >>= \reply -> outgoing False reply True)),
    ("Peer pool: outgoing plaintext fallback handshake", bounded (handshake firstHash >>= \reply -> outgoing True reply True)),
    ("Peer pool: outgoing rejects mismatched handshake", bounded (handshake secondHash >>= \reply -> outgoing False reply False)),
    ("Peer pool: outgoing rejects malformed handshake", bounded (outgoing False (BS.replicate 68 0) False)),
    ("Peer pool: unresponsive uTP falls back to TCP", fallbackBounded (tcpFallback True)),
    ("Peer pool: unresponsive encryption falls back to plaintext", fallbackBounded (tcpFallback False))
  ]

bounded :: IO () -> IO ()
bounded action = timeout 5000000 action >>= maybe (fail "Peer pool test timed out") pure

fallbackBounded :: IO () -> IO ()
-- Two uTP attempts (10s each) and an unanswered MSE negotiation (15s),
-- with headroom for the successful TCP/plaintext handshake.
fallbackBounded action = timeout 45000000 action >>= maybe (fail "Peer fallback test timed out") pure

-- Keep UDP open without servicing it to model a peer that silently drops uTP.
-- Likewise, keep the first TCP connection open without answering MSE.
tcpFallback :: Bool -> IO ()
tcpFallback useUTP =
  bracket (NS.socket NS.AF_INET NS.Stream NS.defaultProtocol) NS.close $ \socket -> do
    NS.bind socket (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
    NS.listen socket 16
    address <- NS.getSocketName socket
    tcp <- newTcpSocket socket
    bracket (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \udp -> do
      NS.bind udp address
      withUTP $ \client _ -> do
        pool <- newPeerPool
        received <- newEmptyMVar
        registerTorrent pool firstHash $ \_ stream -> readBytes stream 7 >>= putMVar received
        let serve = bracket (fst <$> acceptTCP tcp) (NS.close . inner) $ \encrypted -> do
              void (readBytes encrypted 96)
              bracket (fst <$> acceptTCP tcp) (NS.close . inner) $ \plain -> do
                void (readBytes plain 68)
                reply <- handshake firstHash
                writeBytes plain (reply <> "payload")
        withAsync serve $ \worker -> do
          connectToPeerWith pool (if useUTP then Just client else Nothing) True firstHash address
          wait worker
          assertEqual "payload" =<< takeMVar received

firstHash :: BS.ByteString
firstHash = SHA1.hash "first torrent"

secondHash :: BS.ByteString
secondHash = SHA1.hash "second torrent"

handshake :: BS.ByteString -> IO BS.ByteString
handshake infoHash = either fail pure (encodeHandshake (generateReserved peerCapabilities) infoHash (BS.replicate 20 1))

peerCapabilities :: [ReservedFlag]
peerCapabilities = [DHT, ExtensionProtocol]

withPool :: (PeerPool -> NS.SockAddr -> IO a) -> IO a
withPool use =
  bracket (NS.socket NS.AF_INET NS.Stream NS.defaultProtocol) NS.close $ \socket -> do
    NS.bind socket (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
    NS.listen socket 16
    address <- NS.getSocketName socket
    tcp <- newTcpSocket socket
    pool <- newPeerPool
    bracket (acceptTCPTask pool tcp) cancel $ \_ -> use pool address

withPeer :: NS.SockAddr -> (TCP -> IO a) -> IO a
withPeer address = bracket (connectTCP address) (NS.close . inner)

assertClosed :: TCP -> IO ()
assertClosed peer = do
  result <- try (NSB.recv (inner peer) 1) :: IO (Either IOException BS.ByteString)
  case result of
    Left _ -> pure ()
    Right bytes -> assertEqual BS.empty bytes

routing :: Bool -> IO ()
routing encrypted = withPool $ \pool address -> do
  received <- newEmptyMVar
  forM_ [firstHash, secondHash] $ \infoHash ->
    registerTorrent pool infoHash $ \capabilities stream -> do
      bytes <- readBytes stream 7
      putMVar received (infoHash, capabilities, bytes)
  forM_ [secondHash, firstHash] $ \infoHash ->
    withPeer address $ \peer -> do
      let exchange stream = do
            raw <- handshake infoHash
            writeBytes stream (raw <> "payload")
            (_, hash, peerId) <- readBytes stream 68 >>= either fail pure . decodeHandshake
            assertEqual infoHash hash
            assertEqual 20 (BS.length peerId)
      if encrypted
        then initiate infoHash peer >>= exchange
        else exchange peer
      assertEqual (infoHash, peerCapabilities, "payload") =<< takeMVar received

slowPeer :: IO ()
slowPeer = withPool $ \pool address -> do
  received <- newEmptyMVar
  registerTorrent pool firstHash $ \_ stream -> readBytes stream 7 >>= putMVar received
  withPeer address $ \_ ->
    withPeer address $ \peer -> do
      raw <- handshake firstHash
      writeBytes peer (raw <> "payload")
      void (readBytes peer 68)
      assertEqual "payload" =<< takeMVar received

rejectedPeers :: IO ()
rejectedPeers = withPool $ \pool address -> do
  received <- newEmptyMVar
  let handler _ stream = writeBytes stream "ok" >> putMVar received ()
      rejected infoHash = withPeer address $ \peer -> do
        handshake infoHash >>= writeBytes peer
        assertClosed peer
  registerTorrent pool firstHash handler
  rejected secondHash
  unregisterTorrent pool firstHash
  rejected firstHash
  registerTorrent pool firstHash handler
  withPeer address $ \peer -> do
    stream <- initiate firstHash peer
    handshake secondHash >>= writeBytes stream
    assertClosed peer
  withPeer address $ \peer -> do
    handshake firstHash >>= writeBytes peer
    void (readBytes peer 68)
    assertEqual "ok" =<< readBytes peer 2
    takeMVar received

withUTP :: (UTP -> NS.SockAddr -> IO a) -> IO a
withUTP use =
  bracket (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \socket -> do
    NS.bind socket (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
    address <- NS.getSocketName socket
    bracket (newUTPSocket socket) closeUTPSocket $ \manager -> do
      utp <- newUTP manager
      use utp address

outgoing :: Bool -> BS.ByteString -> Bool -> IO ()
outgoing fallback reply valid = withUTP $ \server address -> withUTP $ \client _ -> do
  pool <- newPeerPool
  received <- newEmptyMVar
  registerTorrent pool firstHash $ \capabilities stream -> do
    bytes <- readBytes stream 7
    putMVar received (capabilities, bytes)
  let serve = do
        when fallback $
          bracket (acceptUTP server) closeUTP $
            \peer -> void (readBytes peer 96)
        bracket (acceptUTP server) closeUTP $ \peer -> do
          stream <-
            if fallback
              then pure $ AnyPeerStream peer
              else do
                result <- respond (\identifier -> pure $ if identifier == SHA1.hash ("req2" <> firstHash) then Just firstHash else Nothing) peer
                maybe (fail "Expected MSE connection") (pure . AnyPeerStream . snd) result
          (flags, hash, peerId) <- readBytes stream 68 >>= either fail pure . decodeHandshake
          assertEqual [FastExtension, ExtensionProtocol, BitTorrentV2] flags
          assertEqual firstHash hash
          assertEqual 20 (BS.length peerId)
          writeBytes stream (reply <> "payload")
  withAsync serve $ \worker -> do
    result <- try (connectToPeer pool client firstHash address) :: IO (Either IOException ())
    wait worker
    if valid
      then do
        either (fail . show) pure result
        assertEqual (peerCapabilities, "payload") =<< takeMVar received
      else do
        case result of
          Left _ -> pure ()
          Right () -> fail "Expected handshake rejection"
        assertEqual Nothing =<< tryTakeMVar received
