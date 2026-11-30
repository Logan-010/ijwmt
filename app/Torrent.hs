module Torrent (callback) where

import Control.Concurrent (MVar, readMVar, threadDelay)
import Control.Monad (unless)
import Network.PeerPool (PeerHandler)

callback :: MVar Bool -> PeerHandler
callback sig st = do
  let wait = readMVar sig >>= \s -> threadDelay 10000 >> unless s wait
  wait

  pure ()
