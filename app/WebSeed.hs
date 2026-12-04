module WebSeed (task) where

import FileManager (FileManager)
import Data.BitTorrent (Torrent)

task :: Torrent -> FileManager -> IO ()
task torrent fm = pure ()
