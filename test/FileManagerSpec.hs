{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module FileManagerSpec (tests) where

import Control.Concurrent.STM (readTVarIO)
import Control.Concurrent.Async (mapConcurrently_)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_, void)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.BitTorrent as BT
import qualified Data.ByteString as BS
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified FileManager as FM
import System.Directory (createDirectory, getTemporaryDirectory, removeFile, removePathForcibly)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import TestSupport

tests :: [Test]
tests =
  [ ( "file manager: V2 tree boundary " ++ show (size, len),
      withBase $ \base -> do
        let bytes = payload len
            torrent = v2Torrent size True [("data", bytes)]
        fm <- FM.fromTorrent base torrent
        FM.writeChunk fm "data" 0 bytes
        verified fm [0 .. (len - 1) `div` size]
        FM.recheck fm
        verified fm [0 .. (len - 1) `div` size]
    )
  | size <- [16384, 32768, 65536],
    len <- [1, 16383, 16384, 16385, 32768, 32769, 65536, 65537, 147457]
  ]
    ++ [ ( "file manager: hasChunk requires verified pieces and respects bounds",
           withBase $ \base -> do
             fm <- FM.fromTorrent base (v2Torrent 16384 True [("data", payload 32769)])
             assertEqual False =<< FM.hasChunk fm "data" 0 1
             FM.writeChunk fm "data" 0 (payload 32769)
             assertEqual True =<< FM.hasChunk fm "data" 0 1
             FM.recheck fm
             assertEqual True =<< FM.hasChunk fm "data" 16383 2
             assertEqual True =<< FM.hasChunk fm "data" 32768 1
             assertEqual True =<< FM.hasChunk fm "data" 32769 0
             forM_ [("missing", 0, 1), ("data", -1, 1), ("data", 0, -1), ("data", 32769, 1), ("data", 32770, 0)] $ \(name, start, size) ->
               assertEqual False =<< FM.hasChunk fm name start size
             FM.writeChunk fm "data" 16384 "X"
             assertEqual False =<< FM.hasChunk fm "data" 16383 2
             assertEqual True =<< FM.hasChunk fm "data" 0 16384
             assertEqual True =<< FM.hasChunk fm "data" 32768 1
         ),
         ( "file manager: hasChunk accounts for cross-file pieces",
           withBase $ \base -> do
             let fs = [file "a" "abc", file "b" "def"]
                 torrent = metadata 4 (BT.V1 (BT.TorrentV1 "v1" (map SHA1.hash ["abcd", "ef"]) fs False))
             fm <- FM.fromTorrent base torrent
             writeFiles fm [("a", "abc"), ("b", "def")]
             FM.recheck fm
             assertEqual True =<< FM.hasChunk fm "b" 0 3
             FM.writeChunk fm "a" 0 "X"
             assertEqual False =<< FM.hasChunk fm "b" 0 1
             assertEqual True =<< FM.hasChunk fm "b" 1 2
         ),
         ( "file manager: hasChunk handles V2 alignment and virtual padding",
           withBase $ \base -> do
             fm <- FM.fromTorrent base (v2Torrent 16384 True [("a", "abc"), ("b", "def")])
             FM.writeChunk fm "b" 0 "def"
             FM.recheck fm
             assertEqual False =<< FM.hasChunk fm "a" 0 3
             assertEqual True =<< FM.hasChunk fm "b" 0 3
             hybrid <- FM.fromTorrent base hybridTorrent
             assertEqual True =<< FM.hasChunk hybrid ".pad/16381" 0 16381
             assertEqual False =<< FM.hasChunk hybrid ".pad/16381" 16381 1
         ),
         ( "file manager: incremental V2 pieces complete out of order",
           withBase $ \base -> do
             let bytes = payload 65537
             fm <- FM.fromTorrent base (v2Torrent 32768 True [("data", bytes)])
             FM.writeChunk fm "data" 16384 (BS.take 16384 (BS.drop 16384 bytes))
             verified fm []
             FM.writeChunk fm "data" 32768 (BS.take 32768 (BS.drop 32768 bytes))
             verified fm [1]
             FM.writeChunk fm "data" 0 (BS.take 16384 bytes)
             verified fm [0, 1]
             FM.writeChunk fm "data" 65536 (BS.drop 65536 bytes)
             verified fm [0, 1, 2]
             FM.writeChunk fm "data" 32768 "X"
             verified fm [0, 2]
             FM.writeChunk fm "data" 32768 (BS.take 1 (BS.drop 32768 bytes))
             verified fm [0, 1, 2]
         ),
         ( "file manager: sparse holes do not complete zero-filled pieces",
           withBase $ \base -> do
             let bytes = BS.replicate 32768 0
             fm <- FM.fromTorrent base (v2Torrent 32768 True [("data", bytes)])
             FM.writeChunk fm "data" 32767 (BS.singleton 0)
             verified fm []
             FM.writeChunk fm "data" 0 (BS.take 16384 bytes)
             verified fm []
             FM.writeChunk fm "data" 16384 (BS.take 16383 bytes)
             verified fm [0]
         ),
         ( "file manager: incremental V1 cross-file pieces",
           withBase $ \base -> do
             let fs = [file "a" "abc", file "b" "def"]
                 torrent = metadata 4 (BT.V1 (BT.TorrentV1 "v1" (map SHA1.hash ["abcd", "ef"]) fs False))
             fm <- FM.fromTorrent base torrent
             FM.writeChunk fm "b" 1 "ef"
             verified fm [1]
             FM.writeChunk fm "a" 0 "abc"
             verified fm [1]
             FM.writeChunk fm "b" 0 "d"
             verified fm [0, 1]
             FM.writeChunk fm "a" 0 "X"
             verified fm [1]
             FM.writeChunk fm "a" 0 "a"
             verified fm [0, 1]
         ),
         ( "file manager: incremental root-only V2 authenticates the completed file",
           withBase $ \base -> do
             let bytes = payload 65537
             fm <- FM.fromTorrent base (v2Torrent 32768 False [("data", bytes)])
             FM.writeChunk fm "data" 32768 (BS.take 32768 (BS.drop 32768 bytes))
             verified fm []
             FM.writeChunk fm "data" 0 (BS.take 32768 bytes)
             verified fm []
             FM.writeChunk fm "data" 65536 (BS.drop 65536 bytes)
             verified fm [0, 1, 2]
             FM.writeChunk fm "data" 65536 "X"
             verified fm []
             FM.writeChunk fm "data" 65536 (BS.drop 65536 bytes)
             verified fm [0, 1, 2]
         ),
         ( "file manager: incremental root-only hybrid checks both hashes",
           withBase $ \base -> do
             let bytes = payload 65537
                 torrent = case (v2Torrent 32768 False [("data", bytes)]).version of
                   BT.V2 new -> metadata 32768 (BT.Hybrid (BT.TorrentV1 "hybrid" (map SHA1.hash (blocks 32768 bytes)) new.files True) new)
                   _ -> error "V2 fixture"
             fm <- FM.fromTorrent base torrent
             FM.writeChunk fm "data" 0 (BS.take 65536 bytes)
             verified fm []
             FM.writeChunk fm "data" 65536 (BS.drop 65536 bytes)
             verified fm [0, 1, 2]
             FM.writeChunk fm "data" 0 "X"
             verified fm []
             FM.writeChunk fm "data" 0 (BS.take 1 bytes)
             verified fm [0, 1, 2]
         ),
         ( "file manager: resumed partial pieces verify after their remaining bytes arrive",
           withBase $ \base -> do
             let bytes = payload 32768
             fm <- FM.fromTorrent base (v2Torrent 32768 True [("data", bytes)])
             BS.writeFile (fm.root </> "data") (BS.take 16384 bytes)
             FM.recheck fm
             verified fm []
             FM.writeChunk fm "data" 16384 (BS.drop 16384 bytes)
             verified fm [0]
         ),
         ( "file manager: concurrent writes safely complete pieces",
           withBase $ \base -> do
             let bytes = payload 65537
             fm <- FM.fromTorrent base (v2Torrent 32768 True [("data", bytes)])
             mapConcurrently_ (\offset -> FM.writeChunk fm "data" (toInteger offset) (BS.take 16384 (BS.drop offset bytes))) [32768, 0, 65536, 49152, 16384]
             verified fm [0, 1, 2]
         ),
         ( "file manager: resumed root-only V2 keeps completed-piece hashes",
           withBase $ \base -> do
             let bytes = payload 65537
             fm <- FM.fromTorrent base (v2Torrent 32768 False [("data", bytes)])
             BS.writeFile (fm.root </> "data") (BS.take 65536 bytes)
             FM.recheck fm
             verified fm []
             FM.writeChunk fm "data" 65536 (BS.drop 65536 bytes)
             verified fm [0, 1, 2]
         ),
         ( "file manager: writes do not rescan unrelated pieces",
           withBase $ \base -> do
             fm <- FM.fromTorrent base (v2Torrent 16384 True [("a", "abc"), ("b", "def")])
             FM.writeChunk fm "a" 0 "abc"
             verified fm [0]
             -- External changes are deliberately discovered by recheck, not
             -- by writing to an unrelated file.
             BS.writeFile (fm.root </> "a") "XXX"
             FM.writeChunk fm "b" 0 "def"
             verified fm [0, 1]
             FM.recheck fm
             verified fm [1]
         ),
         ( "file manager: V2 file alignment and empty files",
           withBase $ \base -> do
             let torrent = v2Torrent 32768 True [("a", "abc"), ("empty", ""), ("b", payload 32769), ("c", "last")]
             fm <- FM.fromTorrent base torrent
             assertEqual [0, 32768, 32768, 98304] (map FM.offset fm.files)
             writeFiles fm [("a", "abc"), ("b", payload 32769), ("c", "last")]
             FM.recheck fm
             verified fm [0, 1, 2, 3]
         ),
         ( "file manager: V2 missing and truncated pieces",
           withBase $ \base -> do
             fm <- FM.fromTorrent base (v2Torrent 32768 True [("a", payload 65537), ("b", "missing")])
             FM.writeChunk fm "a" 0 (payload 32768)
             FM.recheck fm
             verified fm [0]
             FM.writeChunk fm "a" 32768 (BS.drop 32768 (payload 65537))
             FM.recheck fm
             verified fm [0, 1, 2]
             BS.writeFile (fm.root </> "a") (payload 32769)
             FM.recheck fm
             verified fm [0]
         ),
         ( "file manager: V2 corrupt piece and selective invalidation",
           withBase $ \base -> do
             fm <- FM.fromTorrent base (v2Torrent 32768 True [("a", payload 65537), ("b", "other")])
             writeFiles fm [("a", payload 65537), ("b", "other")]
             FM.recheck fm
             verified fm [0, 1, 2, 3]
             FM.writeChunk fm "a" 32767 "XX"
             verified fm [2, 3]
             FM.recheck fm
             verified fm [2, 3]
             FM.writeChunk fm "b" 0 ""
             verified fm [2, 3]
         ),
         ( "file manager: V2 root-only magnet metadata",
           withBase $ \base -> do
             fm <- FM.fromTorrent base (v2Torrent 32768 False [("a", payload 65537), ("b", "other")])
             FM.writeChunk fm "a" 0 (payload 32768)
             FM.recheck fm
             verified fm []
             writeFiles fm [("a", payload 65537), ("b", "other")]
             FM.recheck fm
             verified fm [0, 1, 2, 3]
             FM.writeChunk fm "a" 65536 "X"
             FM.recheck fm
             verified fm [3]
         ),
         ( "file manager: empty V2 files have no pieces",
           withBase $ \base -> do
             fm <- FM.fromTorrent base (v2Torrent 16384 True [("empty", "")])
             FM.recheck fm
             verified fm []
         ),
         ( "file manager: hybrids verify both formats and virtual padding",
           withBase $ \base -> do
             let torrent = hybridTorrent
             fm <- FM.fromTorrent base torrent
             writeFiles fm [("a", "abc"), ("b", "def")]
             verified fm [0, 1]
             FM.recheck fm
             verified fm [0, 1]
             FM.writeChunk fm "b" 0 "X"
             verified fm [0]
             FM.recheck fm
             verified fm [0]
         ),
         ( "file manager: hybrid SHA-1 alone is insufficient",
           withBase $ \base -> do
             let torrent = case hybridTorrent.version of
                   BT.Hybrid old new -> hybridTorrent {BT.version = BT.Hybrid old (mapV2Files (map (\f -> f {BT.piecesRoot = Just (BS.replicate 32 7)})) new)}
                   _ -> error "hybrid fixture"
             fm <- FM.fromTorrent base torrent
             writeFiles fm [("a", "abc"), ("b", "def")]
             verified fm []
             FM.recheck fm
             verified fm []
         ),
         ( "file manager: hybrid SHA-256 alone is insufficient",
           withBase $ \base -> do
             let torrent = case hybridTorrent.version of
                   BT.Hybrid old new -> hybridTorrent {BT.version = BT.Hybrid (old {BT.pieceHashes = replicate 2 (BS.replicate 20 9)}) new}
                   _ -> error "hybrid fixture"
             fm <- FM.fromTorrent base torrent
             writeFiles fm [("a", "abc"), ("b", "def")]
             verified fm []
             FM.recheck fm
             verified fm []
         ),
         ( "file manager: reject hybrid layout mismatch",
           withBase $ \base -> do
             let torrent = case hybridTorrent.version of
                   BT.Hybrid (BT.TorrentV1 h hs fs single) new -> hybridTorrent {BT.version = BT.Hybrid (BT.TorrentV1 h hs (filter (not . BT.padding . BT.attributes) fs) single) new}
                   _ -> error "hybrid fixture"
             rejects (FM.fromTorrent base torrent)
         ),
         ( "file manager: V1 cross-file pieces still work",
           withBase $ \base -> do
             let fs = [file "a" "abc", file "b" "def"]
                 torrent = metadata 4 (BT.V1 (BT.TorrentV1 "v1" (map SHA1.hash ["abcd", "ef"]) fs False))
             fm <- FM.fromTorrent base torrent
             writeFiles fm [("a", "abc"), ("b", "def")]
             FM.recheck fm
             verified fm [0, 1]
             FM.writeChunk fm "b" 0 "X"
             verified fm [1]
             FM.recheck fm
             verified fm [1]
         )
       ]
    ++ [ ( "file manager: reject V2 " ++ label,
           withBase $ \base -> do
             let torrent = v2Torrent 32768 True [("data", payload 65537)]
             rejects (FM.fromTorrent base (change torrent))
         )
       | (label, change) <-
           [ ("invalid piece length", \t -> t {BT.pieceLength = 20000}),
             ("small piece length", \t -> t {BT.pieceLength = 8192}),
             ("missing root", alterV2 (mapV2Files (map (\f -> f {BT.piecesRoot = Nothing})))),
             ("short root", alterV2 (mapV2Files (map (\f -> f {BT.piecesRoot = Just "short"})))),
             ("forged layer", alterV2 (\v -> v {BT.pieceLayers = Map.map (map (const (BS.replicate 32 1))) v.pieceLayers})),
             ("short layer", alterV2 (\v -> v {BT.pieceLayers = Map.map (map (const "short")) v.pieceLayers})),
             ("wrong layer count", alterV2 (\v -> v {BT.pieceLayers = Map.map (drop 1) v.pieceLayers})),
             ("unexpected layer", alterV2 (\v -> v {BT.pieceLayers = Map.insert (BS.replicate 32 9) [BS.replicate 32 8] v.pieceLayers}))
           ]
       ]

-- This oracle builds the entire leaf layer explicitly, independently of the
-- production implementation's level-by-level sparse padding.
rootHash :: Int -> [BS.ByteString] -> BS.ByteString
rootHash width hashes = reduce (take width (hashes ++ repeat (BS.replicate 32 0)))
  where
    reduce [h] = h
    reduce hs = reduce (pairs hs)
    pairs (a : b : rest) = SHA256.hash (a <> b) : pairs rest
    pairs [] = []
    pairs _ = error "unbalanced fixture"

blocks :: Int -> BS.ByteString -> [BS.ByteString]
blocks n bytes
  | BS.null bytes = []
  | otherwise = BS.take n bytes : blocks n (BS.drop n bytes)

file :: Text.Text -> BS.ByteString -> BT.TorrentFile
file name bytes = BT.TorrentFile [name] (toInteger (BS.length bytes)) (BT.FileAttributes False False False False) Nothing Nothing root
  where
    leaves = map SHA256.hash (blocks 16384 bytes)
    root = if BS.null bytes then Nothing else Just (rootHash (until (>= length leaves) (* 2) 1) leaves)

v2Torrent :: Int -> Bool -> [(Text.Text, BS.ByteString)] -> BT.Torrent
v2Torrent size layers entries = metadata size (BT.V2 (BT.TorrentV2 "v2" fs hashes))
  where
    fs = [file name bytes | (name, bytes) <- entries]
    hashes =
      Map.fromList
        [ (r, [rootHash (size `div` 16384) (map SHA256.hash (blocks 16384 piece)) | piece <- blocks size bytes])
        | ((_, bytes), f) <- zip entries fs,
          layers,
          BS.length bytes > size,
          Just r <- [f.piecesRoot]
        ]

metadata :: Int -> BT.TorrentVersion -> BT.Torrent
metadata size = BT.Torrent "test" Nothing [] [] Nothing Nothing Nothing (toInteger size) False Nothing

hybridTorrent :: BT.Torrent
hybridTorrent = case (v2Torrent 16384 True [("a", "abc"), ("b", "def")]).version of
  BT.V2 new -> metadata 16384 (BT.Hybrid old new)
  _ -> error "V2 fixture"
  where
    pad = BT.TorrentFile [".pad", "16381"] 16381 (BT.FileAttributes True False False False) Nothing Nothing Nothing
    old = BT.TorrentV1 "hybrid" [SHA1.hash ("abc" <> BS.replicate 16381 0), SHA1.hash "def"] [file "a" "abc", pad, file "b" "def"] False

alterV2 :: (BT.TorrentV2 -> BT.TorrentV2) -> BT.Torrent -> BT.Torrent
alterV2 f t = case t.version of
  BT.V2 v -> t {BT.version = BT.V2 (f v)}
  _ -> error "V2 fixture"

mapV2Files :: ([BT.TorrentFile] -> [BT.TorrentFile]) -> BT.TorrentV2 -> BT.TorrentV2
mapV2Files f (BT.TorrentV2 h fs layers) = BT.TorrentV2 h (f fs) layers

payload :: Int -> BS.ByteString
payload len = BS.pack (take len (cycle [0 .. 250]))

verified :: FM.FileManager -> [Int] -> IO ()
verified fm expected = readTVarIO fm.verified >>= assertEqual (IntSet.fromList expected)

writeFiles :: FM.FileManager -> [(FilePath, BS.ByteString)] -> IO ()
writeFiles fm entries = forM_ entries $ \(name, bytes) -> FM.writeChunk fm name 0 bytes

rejects :: IO a -> IO ()
rejects action = do
  result <- try (void action) :: IO (Either IOException ())
  case result of
    Left _ -> pure ()
    Right () -> fail "Expected rejection"

withBase :: (FilePath -> IO a) -> IO a
withBase = bracket acquire removePathForcibly
  where
    acquire = do
      temp <- getTemporaryDirectory
      (path, handle) <- openTempFile temp "ijwmt-filemanager"
      hClose handle
      removeFile path
      createDirectory path
      pure path
