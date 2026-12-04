{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

module WebSeed (task) where

import Control.Concurrent.Async (replicateConcurrently_)
import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Exception (mask_)
import Control.Monad (forM_, unless)
import Data.BitTorrent (Torrent)
import qualified Data.BitTorrent as TR
import qualified Data.ByteString as BS
import Data.List (intercalate)
import qualified Data.Text as T
import FileManager (FileManager)
import qualified FileManager as FM
import qualified Network.BitTorrent.WebSeed as WB
import Network.HTTP.Client (Manager)
import Network.URL (URL, exportURL)
import Pb (Bars, countChunk, getBar, inc)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (catchIOError)
import System.FilePath (joinPath)

chunkSize :: Integer
chunkSize = 16384

task :: Bars -> Manager -> URL -> Torrent -> FileManager -> IO ()
task bars manager url torrent fm = do
  let tf = case TR.version torrent of
        TR.V1 t -> t.files
        TR.V2 t -> t.files
        TR.Hybrid _ t -> t.files
      files = filter (not . TR.padding . TR.attributes) tf
      multiFile = case TR.version torrent of
        TR.V1 t -> not t.singleFile
        TR.Hybrid t _ -> not t.singleFile
        TR.V2 _ -> True
  bar <- getBar bars (T.unpack torrent.name) (sum (map TR.length files))
  forM_ files $ \f -> do
    let components = map T.unpack (TR.path f)
        path = joinPath components
        remote = intercalate "/" (if multiFile then T.unpack torrent.name : components else components)
        size = TR.length f
        chunks = (size + chunkSize - 1) `div` chunkSize
        download c = do
          let offset = c * chunkSize
              len = min chunkSize (size - offset)
          has <- FM.hasChunk fm path offset len
          unless has $ do
            bytes <- retry (WB.fetchFile manager url multiFile remote offset len) 3
            FM.writeChunk fm path offset bytes
            mask_ $ do
              added <- countChunk bars fm.root path offset (BS.length bytes)
              inc bar added
    -- Keep a fixed number of workers, rather than spawning one async per block.
    pending <- newMVar [0 .. chunks - 1]
    let worker = do
          next <- modifyMVar pending $ \case
            [] -> pure ([], Nothing)
            c : cs -> pure (cs, Just c)
          forM_ next $ \c -> download c >> worker
    replicateConcurrently_ 4 worker `catchIOError` \err ->
      hPutStrLn stderr ("Web seed " ++ exportURL url ++ " failed for " ++ remote ++ ": " ++ show err)
  where
    retry m n =
      m >>= \case
        Nothing -> if n == (0 :: Int) then fail "Could not fetch a valid HTTP range" else retry m (n - 1)
        Just bytes -> pure bytes
