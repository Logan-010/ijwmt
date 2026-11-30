{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Torrent (callback) where

import Control.Concurrent (MVar, readMVar, threadDelay)
import Control.Exception (try)
import Control.Monad (unless)
import Network.BitTorrent.Wire (recvMessage)
import Network.PeerPool (PeerHandler)


callback :: MVar Bool -> PeerHandler
callback sig stream = do
  let wait = readMVar sig >>= \s -> threadDelay 10000 >> unless s wait
  wait

  let getMeta =
        try (recvMessage stream) >>= \case
          Left (_ :: IOError) -> getMeta
          Right (msg) -> pure ()

  meta <- getMeta

  pure ()
