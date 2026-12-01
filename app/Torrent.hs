module Torrent (callback) where

import Control.Concurrent (MVar, readMVar)
import FileManager (FileManager)
import qualified FileManager as FM
import Network.PeerPool (PeerHandler)
import qualified Data.BitTorrent as TR

callback :: MVar () -> TR.Torrent -> FileManager -> PeerHandler
callback sig torrent fm stream = do
  readMVar sig

  putStrLn $ "Starting: " ++ show torrent
  
  pure ()

  
