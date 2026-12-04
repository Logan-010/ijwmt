{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Torrent (callback) where

import Control.Concurrent (MVar, readMVar)
import Control.Concurrent.STM (TVar)
import qualified FileManager as FM
import Control.Exception (try)
import Data.BitTorrent (Torrent)
import qualified Data.BitTorrent as TR
import Data.BitTorrent.Wire (ReservedFlag (FastExtension))
import Data.ByteString (ByteString)
import Data.Map (Map)
import qualified Data.Text as TX
import FileManager (FileManager)
import qualified Network.BitTorrent.Wire as WI
import Network.PeerPool (PeerHandler)
import Network.URL (URL)
import Pb (getBar)
import System.Console.AsciiProgress (ProgressBar)
import qualified Data.Map as Map

data PieceAvailability
  = Unknown
  | None
  | All
  | Bitfield ByteString
  deriving (Show, Eq)

data Request = V1 Int Int Int deriving (Show, Eq)

data PeerState = PeerState
  { amChoking :: Bool,
    amInterested :: Bool,
    peerChoking :: Bool,
    peerInterested :: Bool,
    availability :: Maybe PieceAvailability,
    outgointRequests :: Map Request Int,
    incomingRequests :: Map Request Int,
    fastEnabled :: Bool,
    localAllowedFast :: [Int],
    peerAllowedFast :: [Int],
    suggestedPieces :: [ByteString]
  }
  deriving (Show, Eq)

newPeerState :: [ReservedFlag] -> PeerState
newPeerState capabilities
  | FastExtension `elem` capabilities = defaultState False
  | otherwise = defaultState False
  where
    defaultState fast = PeerState True False True False Nothing Map.empty Map.empty fast [] [] []

callback :: MVar () -> TVar (Map String ProgressBar) -> Torrent -> FileManager -> [URL] -> PeerHandler
callback sig bars torrent _fm _webSeeds capabilities stream = do
  readMVar sig

  let size = case TR.version torrent of
        TR.V1 t -> sum $ map TR.length t.files
        TR.V2 t -> sum $ map TR.length t.files
        TR.Hybrid _ t -> sum $ map TR.length t.files

  _bar <- getBar bars (TX.unpack $ TR.name torrent) size

  -- TODO: handle network messages, and write chunks to the file (be sure to increment the progress bar)
  let handlePeerMessage state =
        try (WI.recvMessage stream) >>= \case
          Left (_ :: IOError) -> handlePeerMessage state
          Right v -> pure ()

  handlePeerMessage $ newPeerState capabilities

