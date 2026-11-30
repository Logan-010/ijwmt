module Pb (newBar, inc) where

import System.Console.AsciiProgress (Options (..), ProgressBar, def, newProgressBar, tick)

newBar :: String -> Integer -> IO ProgressBar
newBar name size =
  newProgressBar
    def
      { pgTotal = size,
        pgWidth = 30,
        pgFormat = name ++ " [:bar] :percent",
        pgCompletedChar = '█',
        pgPendingChar = '░',
        pgOnCompletion = Just (name ++ " [:bar] Done!")
      }

inc :: ProgressBar -> Int -> IO ()
inc bar by =
  if by == 0
    then
      pure ()
    else
      tick bar
        >> inc bar (by - 1)
