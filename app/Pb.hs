module Pb (bars, getBar, inc) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar, newTVarIO, readTVarIO)
import Data.Map (Map)
import qualified Data.Map as Map
import System.Console.AsciiProgress (Options (..), ProgressBar, def, newProgressBar, tick)

bars :: IO (TVar (Map String ProgressBar))
bars = newTVarIO Map.empty

getBar :: TVar (Map String ProgressBar) -> String -> Integer -> IO ProgressBar
getBar barst name size =
  readTVarIO barst >>= \m -> case m Map.!? name of
    Just b -> pure b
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
        >>= \b -> atomically (modifyTVar barst $ \mm -> Map.insert name b mm) >> pure b

inc :: ProgressBar -> Int -> IO ()
inc bar by =
  if by == 0
    then
      pure ()
    else
      tick bar
        >> inc bar (by - 1)
