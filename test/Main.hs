module Main (main) where

import qualified ArgsSpec
import qualified BencodeSpec
import qualified ExtensionSpec
import qualified FileManagerSpec
import qualified MSESpec
import qualified MagnetSpec
import qualified PbSpec
import qualified PeerPoolSpec
import TestSupport (runTests)
import qualified TorrentSpec
import qualified TrackerHTTPSpec
import qualified TrackerUDPSpec
import qualified UTPSpec
import qualified WebSeedSpec
import qualified WireSpec

main :: IO ()
main = runTests (ArgsSpec.tests ++ BencodeSpec.tests ++ ExtensionSpec.tests ++ FileManagerSpec.tests ++ MagnetSpec.tests ++ MSESpec.tests ++ PeerPoolSpec.tests ++ PbSpec.tests ++ TorrentSpec.tests ++ WireSpec.tests ++ UTPSpec.tests ++ TrackerHTTPSpec.tests ++ TrackerUDPSpec.tests ++ WebSeedSpec.tests)
