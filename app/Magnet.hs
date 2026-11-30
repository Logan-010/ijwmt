module Magnet (callback) where

import Network.PeerPool (PeerHandler)

callback :: PeerHandler
callback st = pure ()
