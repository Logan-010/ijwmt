module Pb (Bars, bars, getBar, countChunk, inc) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, writeTVar)
import Data.Map (Map)
import qualified Data.Map as Map
import System.Console.AsciiProgress (Options (..), ProgressBar, def, newProgressBar, tick)

data Bars = Bars
  (MVar (Map String ProgressBar))
  (TVar (Map (FilePath, FilePath) [(Integer, Integer)]))

bars :: IO Bars
bars = Bars <$> newMVar Map.empty <*> newTVarIO Map.empty

getBar :: Bars -> String -> Integer -> IO ProgressBar
getBar (Bars registry _) name size =
  modifyMVar registry $ \m -> case m Map.!? name of
    Just b -> pure (m, b)
    Nothing ->
      newProgressBar
        def
          { pgTotal = size,
            pgWidth = 30,
            pgFormat = name ++ " [:bar] :percent",
            pgCompletedChar = '█',
            pgPendingChar = '░',
            pgOnCompletion = Just (name ++ " [:bar] Done!")
          }
        >>= \b -> pure (Map.insert name b m, b)

-- Credit only previously uncounted bytes. Ranges are half-open, sorted and
-- disjoint; the torrent root keeps identically named files independent.
countChunk :: Bars -> FilePath -> FilePath -> Integer -> Int -> IO Int
countChunk (Bars _ downloaded) root path start size
  | size <= 0 = pure 0
  | otherwise = atomically $ do
      entries <- readTVar downloaded
      let key = (root, path)
          ranges = Map.findWithDefault [] key entries
          end = start + toInteger size
          overlap = sum [max 0 (min end hi - max start lo) | (lo, hi) <- ranges]
          insert lo hi [] = [(lo, hi)]
          insert lo hi ((a, b) : rest)
            | b < lo = (a, b) : insert lo hi rest
            | hi < a = (lo, hi) : (a, b) : rest
            | otherwise = insert (min lo a) (max hi b) rest
      writeTVar downloaded (Map.insert key (insert start end ranges) entries)
      pure (size - fromInteger overlap)

inc :: ProgressBar -> Int -> IO ()
inc bar by =
  if by == 0
    then
      pure ()
    else
      tick bar
        >> inc bar (by - 1)
