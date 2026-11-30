{-# LANGUAGE ScopedTypeVariables #-}

module Network.TrackerSelection (firstSuccessful) where

import Control.Exception (Handler (..), IOException, catches, displayException)
import Network.HTTP.Client (HttpException)
import System.Timeout (timeout)

firstSuccessful :: Int -> (String -> IO ()) -> [IO a] -> IO a
firstSuccessful deadline report = go (1 :: Int)
  where
    go _ [] = fail "There are no viable trackers"
    go n (action : rest) = do
      report ("Trying tracker " ++ show n ++ "...")
      result <- timeout deadline $
        (Right <$> action) `catches`
          [ Handler (\(err :: IOException) -> pure (Left (displayException err))),
            Handler (\(err :: HttpException) -> pure (Left (displayException err)))
          ]
      case result of
        Just (Right value) -> pure value
        Just (Left err) -> report ("Tracker failed: " ++ err) >> go (n + 1) rest
        Nothing -> report "Tracker timed out; trying the next tracker." >> go (n + 1) rest
