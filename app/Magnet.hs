module Magnet (callback) where

import Network.PeerPool (PeerHandler)
import Control.Concurrent (readMVar, threadDelay, MVar)
import Control.Monad (unless)

callback :: MVar Bool -> PeerHandler
callback sig st = do
  let wait = readMVar sig >>= \s -> threadDelay 10000 >> unless s wait
  wait

  pure ()
