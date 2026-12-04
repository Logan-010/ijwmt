{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

module WebSeed (task) where

import Control.Concurrent.Async (async)
import Control.Exception (throw)
import Control.Monad (forM_, when)
import Data.BitTorrent (Torrent)
import qualified Data.BitTorrent as TR
import Data.Functor (void)
import qualified Data.Text as T
import FileManager (FileManager)
import qualified FileManager as FM
import qualified Network.BitTorrent.WebSeed as WB
import Network.HTTP.Client (Manager)
import Network.URL (URL)
import System.Directory.Internal.Prelude (tryIOError)
import System.FilePath ((</>))

chunkSize :: Integer
chunkSize = 16384

task :: Manager -> URL -> Torrent -> FileManager -> IO ()
task manager url torrent fm =
  let tf = case TR.version torrent of
        TR.V1 t -> t.files
        TR.V2 t -> t.files
        TR.Hybrid _ t -> t.files
   in forM_ tf $ \f ->
        void $
          async $
            let path = foldr ((</>) . T.unpack) "" (TR.path f)
                size = TR.length f
                chunks = size `div` chunkSize
                tasks =
                  map
                    ( \c ->
                        let offset = c * chunkSize
                            len = min chunkSize (size - offset)
                         in FM.hasChunk fm path offset len >>= \has ->
                              when has $
                                retry (WB.fetchFile manager url (null tf) path (toInteger offset) len) 3 >>= \chunk ->
                                  mapM_ (FM.writeChunk fm path offset) chunk
                    )
                    [0 .. chunks - 1]
             in mapM_ async tasks
  where
    retry m n =
      tryIOError m >>= \case
        Left e -> if n == 0 then throw e else retry m $ n - (1 :: Int)
        Right v -> pure v
