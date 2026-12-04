module System.Args (Args (..), parse, helpStr, versionStr) where

import Data.BitTorrent.Magnet (Magnet)
import qualified Data.BitTorrent.Magnet as MG
import Data.List (uncons)
import Text.Read (readMaybe)

data Args = Args
  { help :: Bool,
    version :: Bool,
    noTcp :: Bool,
    noUtp :: Bool,
    interface :: String,
    port :: Int,
    out :: Maybe String,
    files :: [String],
    magnets :: [Magnet]
  }
  deriving (Show, Eq)

defaultArgs :: Args
defaultArgs = Args False False False False "::" 8877 Nothing [] []

helpStr :: String
helpStr =
  unlines
    [ "Usage: ijwmt [OPTIONS] [MAGNET ...]",
      "",
      "I just want my torrent - purely functional torrenting",
      "",
      "Options:",
      "  -h, --help            Show this help message",
      "  -v, --version         Show version information",
      "  -t, --noTcp           Disable TCP connections",
      "  -u, --noUtp           Disable uTP connections",
      "  -i, --interface ADDR  Set TCP and uTP bind IP address (default: ::)",
      "  -p, --port PORT       Set TCP and uTP port (default: 8877; 0: automatic)",
      "  -o, --out DIR         Output directory for downloads (defaults to working directory)",
      "  -f, --file PATH       Load a torrent file (can be repeated)",
      "",
      "Arguments:",
      "  MAGNET                Magnet URI to download (can be repeated)",
      "",
      "Examples:",
      "  ijwmt magnet:?xt=urn:btih:...",
      "  ijwmt -f example.torrent",
      "  ijwmt -i 0.0.0.0 -p 6881 -f example.torrent",
      "  ijwmt -t -f example.torrent"
    ]

versionStr :: String
versionStr = "ijwmt 0.1.0.0"

parse :: [String] -> Either String Args
parse args =
  parse' args defaultArgs
  where
    parse' a p = case a of
      [] -> Right p
      h : t
        | h `elem` ["-h", "--help"] -> parse' t $ p {help = True}
        | h `elem` ["-v", "--version"] -> parse' t $ p {version = True}
        | h `elem` ["-t", "--noTcp"] -> parse' t $ p {noTcp = True}
        | h `elem` ["-u", "--noUtp"] -> parse' t $ p {noUtp = True}
        | h `elem` ["-i", "--interface"] -> case uncons t of
            Just (he, ta) -> parse' ta $ p {interface = he}
            Nothing -> Left "Missing listen interface"
        | h `elem` ["-p", "--port"] -> case uncons t of
            Just (he, ta) -> case readMaybe he of
              Just n | n >= 0 && n <= 65535 -> parse' ta $ p {port = n}
              _ -> Left "Invalid listen port (expected 0-65535)"
            Nothing -> Left "Missing listen port"
        | h `elem` ["-o", "--out"] -> case uncons t of
            Just (he, ta) -> parse' ta $ p {out = Just he}
            Nothing -> Left "Missing output directory"
        | h `elem` ["-f", "--file"] -> case uncons t of
            Just (he, ta) -> parse' ta $ p {files = he : files p}
            Nothing -> Left "Missing file path"
        | otherwise ->
            case MG.decode h of
              Left err -> Left err
              Right mg -> parse' t $ p {magnets = mg : magnets p}
