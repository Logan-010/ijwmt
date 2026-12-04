{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Torrent (callback) where

import Control.Concurrent (MVar, readMVar)
import Control.Concurrent.STM (TVar)
import Control.Exception (try)
import Data.BitTorrent (Torrent)
import qualified Data.BitTorrent as TR
import Data.BitTorrent.Wire (ReservedFlag (FastExtension, BitTorrentV2))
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
import Network.URL (URL)
import Pb (getBar)
import System.Console.AsciiProgress (ProgressBar)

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
    fastEnabled :: Bool,
    localAllowedFast :: Set Word32,
    peerAllowedFast :: Set Word32,
    suggestedPieces :: Set Word32
  }
  deriving (Show, Eq)

newPeerState :: [ReservedFlag] -> PeerState
newPeerState capabilities
  | FastExtension `elem` capabilities = defaultState True
  | otherwise = defaultState False
  where
    defaultState fast = PeerState True False True False Unknown Map.empty Map.empty fast Set.empty Set.empty Set.empty

callback :: MVar () -> TVar (Map String ProgressBar) -> Torrent -> FileManager -> [URL] -> PeerHandler
callback sig bars torrent _fm _webSeeds capabilities stream = do
  readMVar sig

  let size = case TR.version torrent of
        TR.V1 t -> sum $ map TR.length t.files
        TR.V2 t -> sum $ map TR.length t.files
        TR.Hybrid _ t -> sum $ map TR.length t.files

  _bar <- getBar bars (TX.unpack $ TR.name torrent) size

  -- TODO: handle network messages, and write chunks to the file (be sure to increment the progress bar)
  let _v2 = BitTorrentV2 `elem` capabilities
  
  let handlePeerMessage state =
        try (WI.recvMessage stream) >>= \case
          Left (_ :: IOError) -> handlePeerMessage state
          Right _msg -> pure ()

  handlePeerMessage $ newPeerState capabilities
