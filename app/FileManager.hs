{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}

module FileManager (FileManager (..), FileMeta (..), fromTorrent, readChunk, writeChunk, recheck) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, writeTVar)
import Control.Monad (forM, unless, when)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Data.BitTorrent as BT
import qualified Data.ByteString as BS
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (find, inits)
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute, pathIsSymbolicLink)
import System.FilePath (joinPath, takeDirectory, (</>))
import System.IO (IOMode (ReadMode, ReadWriteMode), SeekMode (AbsoluteSeek), hSeek, withBinaryFile)
import System.IO.Error (catchIOError, isDoesNotExistError)

data FileManager = FileManager
  { root :: FilePath,
    metadata :: BT.Torrent,
    files :: [FileMeta],
    verified :: TVar IntSet,
    lock :: MVar ()
  }

data FileMeta = FileMeta
  { path :: FilePath,
    offset :: Integer,
    fileSize :: Integer,
    padding :: Bool
  }
  deriving (Show, Eq)

fromTorrent :: FilePath -> BT.Torrent -> IO FileManager
fromTorrent base metadata = do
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
          : layout (n + f.length) rest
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
  lock <- newMVar ()
  pure FileManager {root, metadata, files, verified, lock}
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

writeChunk :: FileManager -> FilePath -> Integer -> BS.ByteString -> IO ()
writeChunk FileManager {root, metadata, files, verified, lock} relative start bytes = withMVar lock $ \_ -> do
  file <- maybe (fail "File is not in torrent metadata") pure (find ((== relative) . path) files)
  when file.padding (fail "Cannot write to a padding file")
  let size = toInteger (BS.length bytes)
  when (start < 0 || start > file.fileSize || size > file.fileSize - start) (fail "Chunk is outside file bounds")
  let p = root </> file.path
  checkPath p
  createDirectoryIfMissing True (takeDirectory p)
  unless (BS.null bytes) $ atomically $ case metadata.version of
    BT.V2 _ -> writeTVar verified IntSet.empty
    _ -> do
      let first = (file.offset + start) `div` metadata.pieceLength
          lastPiece = (file.offset + start + size - 1) `div` metadata.pieceLength
      modifyTVar' verified (IntSet.filter (\i -> toInteger i < first || toInteger i > lastPiece))
  withBinaryFile p ReadWriteMode $ \handle -> do
    hSeek handle AbsoluteSeek start
    BS.hPut handle bytes

recheck :: FileManager -> IO ()
recheck FileManager {root, metadata, files, verified, lock} = withMVar lock $ \_ -> do
  hashes <- case metadata.version of
    BT.V1 t -> pure t.pieceHashes
    BT.Hybrid t _ -> pure t.pieceHashes
    BT.V2 _ -> fail "V2 piece verification is not implemented"
  when (metadata.pieceLength > toInteger (maxBound :: Int)) (fail "Piece length is too large")
  let total = sum (map fileSize files)
  valid <- forM (zip [0 ..] hashes) $ \(i, expected) -> do
    let start = toInteger i * metadata.pieceLength
        end = min total (start + metadata.pieceLength)
    blocks <- forM files $ \f -> do
      let lo = max start f.offset
          hi = min end (f.offset + f.fileSize)
          size = fromInteger (max 0 (hi - lo))
      if size == 0
        then pure (Just BS.empty)
        else
          if f.padding
            then pure (Just (BS.replicate size 0))
            else do
              let p = root </> f.path
              checkPath p
              exists <- doesFileExist p
              if not exists
                then pure Nothing
                else withBinaryFile p ReadMode $ \handle -> do
                  hSeek handle AbsoluteSeek (lo - f.offset)
                  bytes <- BS.hGet handle size
                  pure $ if BS.length bytes == size then Just bytes else Nothing
    pure $ case sequence blocks of
      Just bytes | SHA1.hash (BS.concat bytes) == expected -> Just i
      _ -> Nothing
  atomically (writeTVar verified (IntSet.fromList (catMaybes valid)))
