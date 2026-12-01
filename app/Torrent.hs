module Torrent (callback) where

import Control.Concurrent (MVar, readMVar)
import FileManager (FileManager)
import qualified FileManager as FM
import Network.PeerPool (PeerHandler)

callback :: MVar () -> FileManager -> PeerHandler
callback sig _ _ = readMVar sig
