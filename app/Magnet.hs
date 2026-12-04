{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Magnet (callback, newState, decodeMetadata) where

import Control.Concurrent (MVar, readMVar)
import Control.Concurrent.Async (async)
import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Concurrent.STM (TVar)
import Control.Monad (forM, unless, void, when)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.BitTorrent.Bencode as BE
import qualified Data.BitTorrent.Extension as EX
import qualified Data.BitTorrent.Wire as WE
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import qualified FileManager as FM
import qualified Network.BitTorrent.Wire as WN
import Network.HTTP.Client (Manager)
import Network.PeerPool (PeerHandler)
import Network.URL (URL)
import System.Console.AsciiProgress (ProgressBar)
import qualified Torrent as T
import qualified WebSeed as WB
import qualified Data.BitTorrent as BT
import Data.BitTorrent (Torrent)

decodeMetadata :: ByteString -> ByteString -> Either String Torrent
decodeMetadata expectedHash raw = do
  actualHash <- case BS.length expectedHash of
    20 -> Right (SHA1.hash raw)
    32 -> Right (SHA256.hash raw)
    _ -> Left "Invalid metadata infohash length: expected 20 (v1) or 32 (v2) bytes"
  if actualHash /= expectedHash
    then Left "Metadata infohash mismatch"
    else do
      torrent <- BT.decodeInfo raw
      case (BS.length expectedHash, BT.version torrent) of
        (20, BT.V2 _) -> Left "V1 infohash requires v1 or hybrid metadata"
        (32, BT.V1 _) -> Left "V2 infohash requires v2 or hybrid metadata"
        _ -> Right torrent

data MagnetState = MagnetState
  { sig :: MVar (),
    client :: Manager,
    base :: FilePath,
    infoHashes :: [ByteString],
    bars :: TVar (Map String ProgressBar),
    ready :: MVar (Maybe FM.FileManager)
  }

newState :: MVar () -> Manager -> FilePath -> [ByteString] -> TVar (Map String ProgressBar) -> IO MagnetState
newState sig manager base infoHashes bars = MagnetState sig manager base infoHashes bars <$> newMVar Nothing

callback :: MagnetState -> [URL] -> PeerHandler
callback MagnetState {sig, client, base, infoHashes, bars, ready} webSeeds capabilities stream = do
  readMVar sig
  existing <- readMVar ready
  manager <- case existing of
    Just fm -> pure fm
    Nothing -> do
      WN.sendMessage stream $ WE.Extended (0, EX.encodeHandshake [EX.Metadata 0])
      (extension, size) <- handshake
      blocks <- forM [0 .. (size + 16383) `div` 16384 - 1] $ \piece -> do
        let (_, request) = EX.encode (EX.UtMetadata (EX.UtMetaRequest piece))
        WN.sendMessage stream $ WE.Extended (extension, request)
        receive size piece
      let raw = BS.concat blocks
      torrents <- mapM (either fail pure . (`decodeMetadata` raw)) infoHashes
      info <- case torrents of
        t : _ -> pure (t {BT.webSeeds = webSeeds})
        [] -> fail "Magnet has no infohash"
      modifyMVar ready $ \case
        Just fm -> pure (Just fm, fm)
        Nothing -> do
          fm <- FM.fromTorrent base info
          FM.recheck fm
          mapM_ (\u -> void $ async $ WB.task client u info fm) $ BT.webSeeds info
          pure (Just fm, fm)
  let info = FM.metadata manager
  T.callback sig bars info manager webSeeds capabilities stream
  where
    handshake =
      WN.recvMessage stream >>= \case
        WE.Extended (0, raw) -> case EX.decodeHandshake raw of
          Just extensions -> case [(n, s) | (EX.Metadata s, n) <- extensions, n > 0, n <= 255, s > 0, s <= 16 * 1024 * 1024] of
            (n, s) : _ -> pure (n, fromInteger s)
            [] -> fail "Peer does not offer valid metadata"
          Nothing -> fail "Invalid extension handshake"
        _ -> handshake
    receive size piece =
      WN.recvMessage stream >>= \case
        WE.Extended (1, raw) -> case BE.decodeOne raw of
          Right (BE.DecodeResult (BE.BDict header) consumed) -> do
            unless (Map.lookup "piece" header == Just (BE.BInt (toInteger piece))) (fail "Unexpected metadata piece")
            case Map.lookup "msg_type" header of
              Just (BE.BInt 1) -> do
                unless (Map.lookup "total_size" header == Just (BE.BInt (toInteger size))) (fail "Metadata size mismatch")
                let bytes = BS.drop consumed raw
                when (BS.length bytes /= min 16384 (size - piece * 16384)) (fail "Invalid metadata block size")
                pure bytes
              Just (BE.BInt 2) -> fail "Peer rejected metadata request"
              _ -> fail "Unexpected metadata message"
          _ -> fail "Invalid metadata message"
        _ -> receive size piece
