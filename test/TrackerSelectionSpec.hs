module TrackerSelectionSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (AsyncException (ThreadKilled), IOException, throwIO, try)
import Network.HTTP.Client (HttpException (InvalidUrlException))
import Network.TrackerSelection (firstSuccessful)
import System.Timeout (timeout)
import TestSupport

tests :: [Test]
tests =
  [ ("Tracker selection skips a stalled announce", do
        result <- timeout 1000000 $ select [threadDelay 2000000 >> pure 1, pure 2]
        assertEqual (Just 2) result),
    ("Tracker selection skips IO failures", select [fail "unreachable", pure 2] >>= assertEqual 2),
    ("Tracker selection skips HTTP exceptions", select [throwIO (InvalidUrlException "bad" "invalid URL"), pure 2] >>= assertEqual 2),
    ("Tracker selection stops after first success", select [pure 1, error "Must not try another tracker"] >>= assertEqual 1),
    ("Tracker selection rejects an empty list", rejected []),
    ("Tracker selection rejects exhausted trackers", rejected [fail "offline", threadDelay 2000000 >> pure 1]),
    ("Tracker selection preserves cancellation", do
        result <- try (select [throwIO ThreadKilled, pure 2]) :: IO (Either AsyncException Int)
        assertEqual (Left ThreadKilled) result)
  ]
  where
    select :: [IO Int] -> IO Int
    select = firstSuccessful 20000 (const (pure ()))
    rejected actions = do
      result <- try (select actions) :: IO (Either IOException Int)
      case result of
        Left _ -> pure ()
        Right value -> fail ("Expected selection failure, got " ++ show value)
