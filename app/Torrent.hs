{-# LANGUAGE OverloadedRecordDot #-}

module Torrent (callback) where

import Control.Concurrent (MVar, readMVar)
import Control.Concurrent.STM (TVar)
import qualified Data.BitTorrent as TR
import Data.Map (Map)
import qualified Data.Text as TX
import FileManager (FileManager)
-- import qualified FileManager as FM
import Network.PeerPool (PeerHandler)
import Pb (getBar)
import System.Console.AsciiProgress (ProgressBar)

callback :: MVar () -> TVar (Map String ProgressBar) -> TR.Torrent -> FileManager -> PeerHandler
callback sig bars torrent _fm _stream = do
  readMVar sig

  let size = case TR.version torrent of
        TR.V1 t -> sum $ map TR.length t.files
        TR.V2 t -> sum $ map TR.length t.files
        TR.Hybrid _ t -> sum $ map TR.length t.files

  _bar <- getBar bars (TX.unpack $ TR.name torrent) size

  -- TODO: handle network messages, and write chunks to the file (be sure to increment the progress bar)

  pure ()
