{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Torrent (callback) where

import Control.Concurrent (MVar, readMVar)
import Data.BitTorrent (Torrent)
import qualified Data.BitTorrent as TR
import Data.BitTorrent.Wire (Message (..), ReservedFlag (BitTorrentV2, FastExtension))
import Data.ByteString (ByteString)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as TX
import Data.Word (Word32)
import FileManager (FileManager)
import qualified FileManager as FM
import qualified Network.BitTorrent.Wire as WI
import Network.PeerPool (PeerHandler)
import Pb (Bars, getBar)
import System.IO.Error (tryIOError)

data PieceAvailability
  = Unknown
  | None
  | All
  | Bitfield ByteString
  deriving (Show, Eq)

data Request
  = Request
  { pieceIndex :: Word32,
    blockOffset :: Word32,
    blockLength :: Word32
  }
  deriving (Show, Eq, Ord)

newtype Timestamp = Timestamp Int deriving (Show, Eq)

data PeerState = PeerState
  { amChoking :: Bool,
    amInterested :: Bool,
    peerChoking :: Bool,
    peerInterested :: Bool,
    availability :: PieceAvailability,
    outgointRequests :: Map Request Timestamp,
    incomingRequests :: Map Request Timestamp,
    fast :: Bool,
    v2 :: Bool,
    localAllowedFast :: Set Word32,
    peerAllowedFast :: Set Word32,
    suggestedPieces :: Set Word32
  }
  deriving (Show, Eq)

newPeerState :: [ReservedFlag] -> PeerState
newPeerState [] = defaultState
  where
    defaultState = PeerState True False True False Unknown Map.empty Map.empty False False Set.empty Set.empty Set.empty
newPeerState (h : t)
  | h == BitTorrentV2 = (newPeerState t) {v2 = True}
  | h == FastExtension = (newPeerState t) {fast = True}
  | otherwise = newPeerState t

callback :: MVar () -> Bars -> Torrent -> FileManager -> PeerHandler
callback sig bars torrent _fm capabilities stream = do
  readMVar sig

  let size = case TR.version torrent of
        TR.V1 t -> sum $ map TR.length t.files
        TR.V2 t -> sum $ map TR.length t.files
        TR.Hybrid _ t -> sum $ map TR.length t.files

  _bar <- getBar bars (TX.unpack $ TR.name torrent) size

  let handlePeerMessage state =
        tryIOError (WI.recvMessage stream) >>= \case
          Left _ -> handlePeerMessage state
          Right msg ->
            ( case msg of
                KeepAlive -> tryIOError (WI.sendMessage stream KeepAlive) >> pure state
                Choke -> pure $ state {peerChoking = True}
                Unchoke -> pure $ state {peerChoking = False}
                Interested -> pure $ state {peerInterested = True}
                NotInterested -> pure $ state {peerInterested = False}
                -- TODO: handle network messages, and write chunks to the file (be sure to increment the progress bar)
                _ -> pure state
            )
              >>= handlePeerMessage

  handlePeerMessage $ newPeerState capabilities
