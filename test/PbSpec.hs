module PbSpec (tests) where

import Control.Concurrent.Async (mapConcurrently)
import qualified Pb
import TestSupport

tests :: [Test]
tests =
  [ ( "progress: duplicate and overlapping chunks count only new bytes",
      do
        bars <- Pb.bars
        let count = Pb.countChunk bars "torrent" "file"
        assertEqual 10 =<< count 10 10
        assertEqual 0 =<< count 10 10
        assertEqual 5 =<< count 5 10
        assertEqual 5 =<< count 15 10
        assertEqual 0 =<< count 12 3
        assertEqual 10 =<< count 0 30
        assertEqual 0 =<< count 0 30
    ),
    ( "progress: disjoint ranges merge without double counting",
      do
        bars <- Pb.bars
        let count = Pb.countChunk bars "torrent" "file"
        assertEqual 5 =<< count 0 5
        assertEqual 5 =<< count 10 5
        assertEqual 5 =<< count 20 5
        assertEqual 10 =<< count 3 20
        assertEqual 0 =<< count 0 25
        assertEqual 0 =<< count 0 0
    ),
    ( "progress: files and torrents are independent",
      do
        bars <- Pb.bars
        assertEqual 10 =<< Pb.countChunk bars "torrent-a" "file-a" 0 10
        assertEqual 10 =<< Pb.countChunk bars "torrent-a" "file-b" 0 10
        assertEqual 10 =<< Pb.countChunk bars "torrent-b" "file-a" 0 10
    ),
    ( "progress: concurrent duplicate downloads count once",
      do
        bars <- Pb.bars
        counts <- mapConcurrently (\_ -> Pb.countChunk bars "torrent" "file" 0 16384) ([1 .. 100] :: [Int])
        assertEqual 16384 (sum counts)
    )
  ]
