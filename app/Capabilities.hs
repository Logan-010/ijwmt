module Capabilities (reserved) where

import Data.BitTorrent.Wire (ReservedFlag (..), generateReserved)
import Data.ByteString (ByteString)

reserved :: ByteString
reserved = generateReserved [FastExtension, ExtensionProtocol, BitTorrentV2]
