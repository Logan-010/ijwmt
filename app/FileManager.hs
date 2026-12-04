{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}

module FileManager (FileManager (..), FileMeta (..), fromTorrent, hasChunk, readChunk, writeChunk, recheck) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, writeTVar)
import Control.Monad (forM, unless, when)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.BitTorrent as BT
import qualified Data.ByteString as BS
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (find, inits)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, makeAbsolute, pathIsSymbolicLink)
import System.FilePath (joinPath, takeDirectory, (</>))
import System.IO (IOMode (ReadMode, ReadWriteMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withBinaryFile)
import System.IO.Error (catchIOError, isDoesNotExistError)

data FileManager = FileManager
  { root :: FilePath,
    metadata :: BT.Torrent,
    files :: [FileMeta],
    verified :: TVar IntSet,
    checking :: TVar CheckState,
    lock :: MVar ()
  }

-- Coverage tracks writes, not file length: sparse holes must not complete a
-- piece. Keep computed V2 roots so root-only metadata needs no second disk pass.
data CheckState = CheckState
  { received :: Map.Map FilePath [(Integer, Integer)],
    v1Valid :: IntSet,
    v2Valid :: IntSet,
    v2Hashes :: Map.Map Integer BS.ByteString
  }

emptyCheckState :: CheckState
emptyCheckState = CheckState Map.empty IntSet.empty IntSet.empty Map.empty

data FileMeta = FileMeta
  { path :: FilePath,
    offset :: Integer,
    fileSize :: Integer,
    padding :: Bool
  }
  deriving (Show, Eq)

fromTorrent :: FilePath -> BT.Torrent -> IO FileManager
fromTorrent base metadata = do
  validateMetadata metadata
  let (identity, entries) = case metadata.version of
        BT.V1 t -> (t.infoHash, t.files)
        BT.V2 t -> (t.infoHash, t.files)
        BT.Hybrid t _ -> (t.infoHash, t.files)
      hex b = case showHex b "" of
        [c] -> ['0', c]
        s -> s
      directory = Text.unpack metadata.name ++ "--" ++ concatMap hex (BS.unpack identity)
      layout :: Integer -> [BT.TorrentFile] -> [FileMeta]
      layout _ [] = []
      layout n (f : rest) =
        FileMeta (joinPath (map Text.unpack f.path)) n f.length f.attributes.padding
          : layout (next (n + f.length)) rest
      next n = case metadata.version of
        BT.V2 _ -> align metadata.pieceLength n
        _ -> n
  let paths = map BT.path entries
      unique = Set.fromList paths
  unless (safe metadata.name && not (null entries) && all (\p -> not (null p) && all safe p) paths) (fail "Invalid file path")
  when (Set.size unique /= length paths || any (any (`Set.member` unique) . init . inits) paths) (fail "Conflicting file paths")
  when (any (BT.symlink . BT.attributes) entries) (fail "Symlink files are not supported")
  root <- makeAbsolute (base </> directory)
  let files = layout 0 entries
  checkPath root
  createDirectoryIfMissing True root
  mapM_
    ( \f -> unless f.padding $ do
        checkPath (root </> f.path)
        createDirectoryIfMissing True (takeDirectory (root </> f.path))
    )
    files
  verified <- newTVarIO IntSet.empty
  checking <- newTVarIO emptyCheckState
  lock <- newMVar ()
  pure FileManager {root, metadata, files, verified, checking, lock}
  where
    safe t = not (Text.null t) && Text.unpack t `notElem` [".", ".."] && not (Text.any (`elem` ['/', '\\', '\0']) t)

checkPath :: FilePath -> IO ()
checkPath p = do
  link <-
    pathIsSymbolicLink p `catchIOError` \err ->
      if isDoesNotExistError err then pure False else ioError err
  when link (fail "Download path contains a symbolic link")
  let parent = takeDirectory p
  unless (parent == p) (checkPath parent)

-- A range is available only when every piece it overlaps has been verified.
hasChunk :: FileManager -> FilePath -> Integer -> Integer -> IO Bool
hasChunk FileManager {metadata, files, verified} relative start size =
  case find ((== relative) . path) files of
    Nothing -> pure False
    Just file
      | start < 0 || size < 0 || start > file.fileSize || size > file.fileSize - start -> pure False
      | size == 0 || file.padding -> pure True
      | otherwise -> do
          pieces <- readTVarIO verified
          let first = (file.offset + start) `div` metadata.pieceLength
              lastPiece = (file.offset + start + size - 1) `div` metadata.pieceLength
          pure (all (\i -> i <= toInteger (maxBound :: Int) && IntSet.member (fromInteger i) pieces) [first..lastPiece])

readChunk :: FileManager -> FilePath -> Integer -> Int -> IO (Maybe BS.ByteString)
readChunk FileManager {root, files, lock} relative start size = withMVar lock $ \_ ->
  case find ((== relative) . path) files of
    Nothing -> pure Nothing
    Just file
      | start < 0 || size < 0 || start > file.fileSize || toInteger size > file.fileSize - start -> pure Nothing
      | file.padding -> pure (Just (BS.replicate size 0))
      | otherwise -> do
          let p = root </> file.path
          checkPath p
          withBinaryFile
            p
            ReadMode
            ( \handle -> do
                hSeek handle AbsoluteSeek start
                bytes <- BS.hGet handle size
                pure $ if BS.length bytes == size then Just bytes else Nothing
            )
            `catchIOError` \err ->
              if isDoesNotExistError err then pure Nothing else ioError err

-- Successful writes automatically authenticate any newly completed pieces.
-- Hash mismatches leave pieces unverified; recheck is only needed to rescan
-- existing data (for example on startup or after external file changes).
writeChunk :: FileManager -> FilePath -> Integer -> BS.ByteString -> IO ()
writeChunk fm@FileManager {root, metadata, files, checking, lock} relative start bytes = withMVar lock $ \_ -> do
  file <- maybe (fail "File is not in torrent metadata") pure (find ((== relative) . path) files)
  when file.padding (fail "Cannot write to a padding file")
  let size = toInteger (BS.length bytes)
  when (start < 0 || start > file.fileSize || size > file.fileSize - start) (fail "Chunk is outside file bounds")
  let p = root </> file.path
  checkPath p
  createDirectoryIfMissing True (takeDirectory p)
  let first = (file.offset + start) `div` metadata.pieceLength
      lastPiece = (file.offset + start + size - 1) `div` metadata.pieceLength
      touched = if BS.null bytes then [] else [first .. lastPiece]
  invalidatePieces fm touched
  withBinaryFile p ReadWriteMode $ \handle -> do
    hSeek handle AbsoluteSeek start
    BS.hPut handle bytes
  unless (BS.null bytes) $ do
    state <- readTVarIO checking
    let ranges = Map.findWithDefault [] relative state.received
    atomically $ writeTVar checking (state {received = Map.insert relative (insertRange start (start + size) ranges) state.received})
    checkPieces fm touched

insertRange :: Integer -> Integer -> [(Integer, Integer)] -> [(Integer, Integer)]
insertRange lo hi [] = [(lo, hi)]
insertRange lo hi ((a, b) : rest)
  | b < lo = (a, b) : insertRange lo hi rest
  | hi < a = (lo, hi) : (a, b) : rest
  | otherwise = insertRange (min lo a) (max hi b) rest

covered :: CheckState -> FileMeta -> Integer -> Integer -> Bool
covered state file start size =
  size == 0 || file.padding
    || any (\(lo, hi) -> lo <= start && hi >= start + size) (Map.findWithDefault [] file.path state.received)

publish :: FileManager -> CheckState -> IO ()
publish FileManager {metadata, checking, verified} state = atomically $ do
  writeTVar checking state
  writeTVar verified $ case metadata.version of
    BT.V1 _ -> state.v1Valid
    BT.V2 _ -> state.v2Valid
    BT.Hybrid _ _ -> IntSet.intersection state.v1Valid state.v2Valid

-- Called under the storage lock, before changing any bytes. Root-only V2
-- proofs cover the whole file, so revoke them until its root matches again.
invalidatePieces :: FileManager -> [Integer] -> IO ()
invalidatePieces fm@FileManager {metadata, checking} touched = do
  state <- readTVarIO checking
  let targets = Set.fromList touched
      rootOnly :: BT.TorrentV2 -> [Integer]
      rootOnly torrent =
        [ i
        | (f, position) <- v2Layout metadata.pieceLength torrent.files,
          f.length > metadata.pieceLength,
          Just r <- [f.piecesRoot],
          Map.notMember r torrent.pieceLayers,
          let first = position `div` metadata.pieceLength,
          let end = first + (f.length + metadata.pieceLength - 1) `div` metadata.pieceLength,
          any (\i -> i >= first && i < end) touched,
          i <- [first .. end - 1]
        ]
      extra = case metadata.version of
        BT.V1 _ -> []
        BT.V2 t -> rootOnly t
        BT.Hybrid _ t -> rootOnly t
      v2Targets = Set.union targets (Set.fromList extra)
  publish fm (state
    { v1Valid = IntSet.filter (\i -> Set.notMember (toInteger i) targets) state.v1Valid,
      v2Valid = IntSet.filter (\i -> Set.notMember (toInteger i) v2Targets) state.v2Valid,
      v2Hashes = Map.withoutKeys state.v2Hashes targets
    })

-- Only touched, fully received pieces are read and hashed. Other pieces and
-- previously computed hashes remain untouched.
checkPieces :: FileManager -> [Integer] -> IO ()
checkPieces fm@FileManager {root, metadata, files, checking} targets = do
  state <- readTVarIO checking
  old <- case metadata.version of
    BT.V1 t -> recheckV1 root metadata files t.pieceHashes state targets
    BT.Hybrid t _ -> recheckV1 root metadata files t.pieceHashes state targets
    _ -> pure IntSet.empty
  (new, hashes) <- case metadata.version of
    BT.V2 t -> recheckV2 root metadata files t state targets
    BT.Hybrid _ t -> recheckV2 root metadata files t state targets
    _ -> pure (IntSet.empty, state.v2Hashes)
  publish fm (state
    { v1Valid = IntSet.union state.v1Valid old,
      v2Valid = IntSet.union state.v2Valid new,
      v2Hashes = hashes
    })

recheck :: FileManager -> IO ()
recheck fm@FileManager {root, metadata, files, lock} = withMVar lock $ \_ -> do
  -- Never retain stale verification if metadata validation or disk IO fails.
  publish fm emptyCheckState
  validateMetadata metadata
  ranges <- forM files $ \file -> do
    size <- if file.padding then pure file.fileSize else do
      let p = root </> file.path
      checkPath p
      withBinaryFile p ReadMode hFileSize `catchIOError` \err ->
        if isDoesNotExistError err then pure 0 else ioError err
    pure (file.path, [(0, min file.fileSize size) | size > 0])
  publish fm (emptyCheckState {received = Map.fromList ranges})
  let count = case metadata.version of
        BT.V1 t -> toInteger (length t.pieceHashes)
        BT.Hybrid t _ -> toInteger (length t.pieceHashes)
        BT.V2 t -> sum [(f.length + metadata.pieceLength - 1) `div` metadata.pieceLength | f <- t.files]
  checkPieces fm [0 .. count - 1]

recheckV1 :: FilePath -> BT.Torrent -> [FileMeta] -> [BS.ByteString] -> CheckState -> [Integer] -> IO IntSet
recheckV1 root metadata files hashes state targets = do
  let total = sum (map fileSize files)
  valid <- forM targets $ \i -> do
    let start = i * metadata.pieceLength
        end = min total (start + metadata.pieceLength)
        ranges = [(f, lo - f.offset, hi - lo)
                 | f <- files,
                   let lo = max start f.offset,
                   let hi = min end (f.offset + f.fileSize),
                   hi > lo]
    blocks <- if all (\(f, offset, size) -> covered state f offset size) ranges
      then forM ranges $ \(f, offset, size) -> readRange root f offset (fromInteger size)
      else pure [Nothing]
    pure $ case sequence blocks of
      Just bytes | expected : _ <- drop (fromInteger i) hashes,
                   SHA1.hash (BS.concat bytes) == expected -> Just (fromInteger i)
      _ -> Nothing
  pure (IntSet.fromList (catMaybes valid))

align :: Integer -> Integer -> Integer
align size n = ((n + size - 1) `div` size) * size

powerOfTwo :: Integer -> Bool
powerOfTwo n = n > 0 && (n == 1 || even n && powerOfTwo (n `div` 2))

treeWidth :: Integer -> Integer
treeWidth n = until (>= n) (* 2) 1

zeroHash :: BS.ByteString
zeroHash = BS.replicate 32 0

parentHash :: BS.ByteString -> BS.ByteString -> BS.ByteString
parentHash a b = SHA256.hash (a <> b)

-- Missing leaves are zero *hashes*, not hashes of zero-filled blocks.
-- Padding at each level avoids allocating a potentially enormous empty tree.
merkleRoot :: Integer -> BS.ByteString -> [BS.ByteString] -> BS.ByteString
merkleRoot 1 _ [h] = h
merkleRoot width pad hashes = merkleRoot (width `div` 2) (parentHash pad pad) (pairs hashes)
  where
    pairs [] = []
    pairs [a] = [parentHash a pad]
    pairs (a : b : rest) = parentHash a b : pairs rest

piecePad :: Integer -> BS.ByteString
piecePad size = go (size `div` 16384) zeroHash
  where
    go 1 h = h
    go n h = go (n `div` 2) (parentHash h h)

v2Layout :: Integer -> [BT.TorrentFile] -> [(BT.TorrentFile, Integer)]
v2Layout size = go 0
  where
    go :: Integer -> [BT.TorrentFile] -> [(BT.TorrentFile, Integer)]
    go _ [] = []
    go n (f : rest) = (f, n) : go (align size (n + f.length)) rest

-- Metadata received over the magnet protocol has no piece layers. In that
-- case recheck can still authenticate a complete file against its pieces root.
-- Supplied layers, however, must be authenticated before trusting any piece.
validateMetadata :: BT.Torrent -> IO ()
validateMetadata metadata = do
  when (metadata.pieceLength <= 0 || metadata.pieceLength > toInteger (maxBound :: Int)) (fail "Invalid piece length")
  case metadata.version of
    BT.V1 _ -> pure ()
    BT.V2 t -> validateV2 t
    BT.Hybrid old t -> do
      validateV2 t
      let actual = filter (not . BT.padding . BT.attributes . fst) (v1Layout 0 old.files)
          wanted = v2Layout size t.files
          same :: (BT.TorrentFile, Integer) -> (BT.TorrentFile, Integer) -> Bool
          same (a, x) (b, y) = a.path == b.path && a.length == b.length && (a.length == 0 || x == y)
          total = sum (map BT.length old.files)
          count = sum [(f.length + size - 1) `div` size | f <- t.files]
      unless
        ( length actual == length wanted
            && and (zipWith same actual wanted)
            && toInteger (length old.pieceHashes) == count
            && (total + size - 1) `div` size == count
        )
        (fail "Inconsistent hybrid file layouts")
  where
    size = metadata.pieceLength
    v1Layout :: Integer -> [BT.TorrentFile] -> [(BT.TorrentFile, Integer)]
    v1Layout _ [] = []
    v1Layout n (f : rest) = (f, n) : v1Layout (n + f.length) rest
    validateV2 :: BT.TorrentV2 -> IO ()
    validateV2 t = do
      unless (size >= 16384 && powerOfTwo size) (fail "Invalid V2 piece length")
      when
        (sum [(f.length + size - 1) `div` size | f <- t.files] > toInteger (maxBound :: Int))
        (fail "Too many V2 pieces")
      let roots = Set.fromList [r | f <- t.files, f.length > size, Just r <- [f.piecesRoot]]
      unless (all (`Set.member` roots) (Map.keys t.pieceLayers)) (fail "Unexpected V2 piece layer")
      mapM_ (validateFile t) t.files
    validateFile :: BT.TorrentV2 -> BT.TorrentFile -> IO ()
    validateFile t f = do
      when (f.length < 0) (fail "Invalid V2 file length")
      when (f.length > 0) $ do
        r <- maybe (fail "Missing V2 pieces root") pure f.piecesRoot
        unless (BS.length r == 32) (fail "Invalid V2 pieces root")
        when (f.length > size) $ case Map.lookup r t.pieceLayers of
          Nothing -> pure ()
          Just hs -> do
            let count = (f.length + size - 1) `div` size
            unless
              (toInteger (length hs) == count && all ((== 32) . BS.length) hs)
              (fail "Invalid V2 piece layer length")
            unless
              (merkleRoot (treeWidth count) (piecePad size) hs == r)
              (fail "V2 piece layer does not match pieces root")

recheckV2 :: FilePath -> BT.Torrent -> [FileMeta] -> BT.TorrentV2 -> CheckState -> [Integer] -> IO (IntSet, Map.Map Integer BS.ByteString)
recheckV2 root metadata files torrent state targets = do
  results <- forM (v2Layout size torrent.files) $ \(entry, position) -> do
    let count = (entry.length + size - 1) `div` size
        first = position `div` size
        selected = Set.toAscList (Set.filter (\i -> i >= first && i < first + count) wanted)
    if null selected
      then pure ([], Map.empty)
      else do
        file <-
          maybe
            (fail "V2 file is not in storage layout")
            pure
            (find ((== joinPath (map Text.unpack entry.path)) . path) files)
        hashes <- forM selected $ \index -> do
          let start = (index - first) * size
              len = min size (entry.length - start)
              width = if entry.length <= size then treeWidth ((len + 16383) `div` 16384) else size `div` 16384
          bytes <- if covered state file start len
            then readRange root file start (fromInteger len)
            else pure Nothing
          case bytes of
            Nothing -> pure Nothing
            Just content -> do
              -- Force each root before reading the next piece so lazy hashes
              -- do not retain the contents of the entire file in memory.
              let h = merkleRoot width zeroHash (blockHashes content)
              h `seq` pure (Just (index, h))
        let computed = Map.fromList (catMaybes hashes)
            cached = Map.union computed state.v2Hashes
            indices = [first .. first + count - 1]
            valid = case entry.piecesRoot of
              Nothing -> [] -- Rejected by validateMetadata.
              Just r -> case Map.lookup r torrent.pieceLayers of
                Just expected
                  | entry.length > size ->
                      [fromInteger i | (i, h) <- Map.toList computed,
                                       e : _ <- [drop (fromInteger (i - first)) expected], h == e]
                _ -> case traverse (`Map.lookup` cached) indices of
                  Just hs | merkleRoot (treeWidth count) (piecePad size) hs == r -> map fromInteger indices
                  _ -> []
        pure (valid, computed)
  pure (IntSet.fromList (concatMap fst results), Map.unions (map snd results ++ [state.v2Hashes]))
  where
    size = metadata.pieceLength
    wanted = Set.fromList targets
    blockHashes bytes
      | BS.null bytes = []
      | otherwise = SHA256.hash (BS.take 16384 bytes) : blockHashes (BS.drop 16384 bytes)

readRange :: FilePath -> FileMeta -> Integer -> Int -> IO (Maybe BS.ByteString)
readRange root file start size
  | file.padding = pure (Just (BS.replicate size 0))
  | otherwise = do
      let p = root </> file.path
      checkPath p
      withBinaryFile
        p
        ReadMode
        ( \handle -> do
            hSeek handle AbsoluteSeek start
            bytes <- BS.hGet handle size
            pure $ if BS.length bytes == size then Just bytes else Nothing
        )
        `catchIOError` \err -> if isDoesNotExistError err then pure Nothing else ioError err
