{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

module WebSeed (task) where

import Control.Concurrent.Async (async)
import Control.Exception (mask_, throw)
import Control.Monad (forM_, unless)
import Data.BitTorrent (Torrent)
import qualified Data.BitTorrent as TR
import qualified Data.ByteString as BS
import Data.Functor (void)
import qualified Data.Text as T
import FileManager (FileManager)
import qualified FileManager as FM
import qualified Network.BitTorrent.WebSeed as WB
import Network.HTTP.Client (Manager)
import Network.URL (URL)
import Pb (Bars, countChunk, getBar, inc)
import System.Directory.Internal.Prelude (tryIOError)
import System.FilePath ((</>))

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
  forM_ files $ \f ->
        void $
          async $
            let path = foldr ((</>) . T.unpack) "" (TR.path f)
                size = TR.length f
                chunks = (size + chunkSize - 1) `div` chunkSize
                tasks =
                  map
                    ( \c ->
                        let offset = c * chunkSize
                            len = min chunkSize (size - offset)
                         in FM.hasChunk fm path offset len >>= \has ->
                               unless has $
                                 retry (WB.fetchFile manager url multiFile path offset len) 3 >>= \chunk ->
                                   forM_ chunk $ \bytes -> do
                                     FM.writeChunk fm path offset bytes
                                     mask_ $ do
                                       added <- countChunk bars fm.root path offset (BS.length bytes)
                                       inc bar added
                    )
                    [0 .. chunks - 1]
             in mapM_ async tasks
  where
    retry m n =
      tryIOError m >>= \case
        Left e -> if n == 0 then throw e else retry m $ n - (1 :: Int)
        Right v -> pure v
