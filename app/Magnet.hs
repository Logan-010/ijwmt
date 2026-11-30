{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Magnet (callback, newState) where

import Control.Concurrent
  ( MVar,
    putMVar,
    readMVar,
    takeMVar,
    threadDelay,
  )
import Control.Concurrent.MVar (newMVar)
import Control.Monad (unless)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.BitTorrent as TR
import qualified Data.BitTorrent.Extension as EX
import qualified Data.BitTorrent.Wire as WE
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Maybe (catMaybes)
import qualified Network.BitTorrent.Wire as WN
import Network.PeerPool (PeerHandler)

decodeMetadata :: ByteString -> ByteString -> Either String TR.Torrent
decodeMetadata expectedHash raw = do
  actualHash <- case BS.length expectedHash of
    20 -> Right (SHA1.hash raw)
    32 -> Right (SHA256.hash raw)
    _ -> Left "Invalid metadata infohash length: expected 20 (v1) or 32 (v2) bytes"
  if actualHash /= expectedHash
    then Left "Metadata infohash mismatch"
    else do
      torrent <- TR.decodeInfo raw
      case (BS.length expectedHash, TR.version torrent) of
        (20, TR.V2 _) -> Left "V1 infohash requires v1 or hybrid metadata"
        (32, TR.V1 _) -> Left "V2 infohash requires v2 or hybrid metadata"
        _ -> Right torrent

data MagnetState = MagnetState
  { sig :: MVar Bool,
    infoHash :: ByteString,
    meta :: MVar (Either [Maybe ByteString] TR.Torrent)
  }

newState :: MVar Bool -> ByteString -> IO MagnetState
newState sig infoHash = MagnetState sig infoHash <$> newMVar (Left [])

callback :: MagnetState -> PeerHandler
callback MagnetState {sig, infoHash, meta} stream = do
  let wait = readMVar sig >>= \s -> threadDelay 10000 >> unless s wait
  wait

  WN.sendMessage stream $ WE.Extended (0, handshake)

  let mtd =
        readMVar meta >>= \case
          Left d
            | null d || length d /= length (catMaybes d) -> error "TODO"
            | otherwise -> case decodeMetadata infoHash $ BS.concat $ catMaybes d of
                Left _ -> do
                  _ <- takeMVar meta
                  putMVar meta $ Left []
                  mtd
                Right t -> pure t
          Right t -> pure t

  info <- mtd

  pure ()
  where
    handshake = EX.encodeHandshake [EX.Metadata 0]
