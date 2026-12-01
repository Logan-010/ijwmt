{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE NamedFieldPuns #-}

module FileManager (FileMeta (..), new, newEmpty, join) where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, throwSTM, writeTVar)
import Control.Monad (unless)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Crypto.Hash.SHA256 as SHA256
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (catMaybes)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), hFileSize, withFile)

newtype FileManager = FileManager (TVar (Map String (Map Int ByteString)))

data FileMeta = FileMeta
  { path :: String,
    hashes :: [ByteString],
    fileSize :: Integer
  }
  deriving (Show, Eq)

newEmpty :: IO FileManager
newEmpty = FileManager <$> newTVarIO Map.empty

new :: String -> Int -> [FileMeta] -> IO FileManager
new dir chunkSize files
  | null files = fail "No files"
  | otherwise =
      FileManager <$> (mapM index files >>= newTVarIO . Map.fromList)
  where
    index FileMeta {path, hashes, fileSize} =
      let p = dir </> path
       in doesFileExist p >>= \b ->
            if b
              then withFile p ReadMode \f -> do
                s <- hFileSize f

                unless
                  (fileSize /= s)
                  ( fail $
                      unlines ["The file at \"", p, "\" does not match size in metadata. Expected ", show fileSize, " got ", show s, "."]
                  )

                hsh <- collectHashes f chunkSize hashes

                pure (path, Map.fromList hsh)
              else pure (path, Map.empty)
    collectHashes handle size expected
      | null expected = fail "No hashes"
      | any (\e -> BS.length e == 20) expected =
          catMaybes
            <$> mapM
              ( \(i, h) ->
                  BS.hGet handle size >>= \b ->
                    if SHA1.hash b == h
                      then
                        pure $ Just (i, h)
                      else pure Nothing
              )
              (zip [0 ..] expected)
      | any (\e -> BS.length e == 32) expected && size == 16384 =
          catMaybes
            <$> mapM
              ( \(i, h) ->
                  BS.hGet handle size >>= \b ->
                    if SHA256.hash b == h
                      then
                        pure $ Just (i, h)
                      else pure Nothing
              )
              (zip [0 ..] expected)
      | otherwise = fail "Invalid hash"

join :: FileManager -> FileManager -> IO ()
join (FileManager to) (FileManager from) = atomically $ do
  f <- readTVar from
  t <- readTVar to
  if Map.null (Map.intersection t f)
    then writeTVar to (Map.union t f)
    else throwSTM (userError "Duplicate key")
