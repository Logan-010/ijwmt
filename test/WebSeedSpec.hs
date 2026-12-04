{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module WebSeedSpec (tests) where

import Control.Concurrent.Async (link, withAsync)
import Control.Exception (bracket)
import Control.Monad (forever)
import qualified Crypto.Hash.SHA1 as SHA1
import qualified Data.BitTorrent as BT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as CBS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (find)
import qualified FileManager as FM
import Network.BitTorrent.Util (initManager)
import qualified Network.BitTorrent.WebSeed as HTTP
import Network.Socket (Family (AF_INET), SockAddr (..), SocketType (Stream), accept, bind, close, defaultProtocol, getSocketName, listen, socket, tupleToHostAddress)
import Network.Socket.ByteString (recv, sendAll)
import Network.URL (importURL)
import qualified Pb
import System.Directory (createDirectory, getTemporaryDirectory, removeFile, removePathForcibly)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)
import TestSupport
import qualified WebSeed

tests :: [Test]
tests =
  [ ( "web seed: " ++ label,
      withHTTP
        ( \request -> do
            assertEqual target (CBS.words request !! 1)
            assertEqual True ("Range: bytes=2-4\r\n" `BS.isInfixOf` request)
            assertEqual True ("Accept-Encoding: identity\r\n" `BS.isInfixOf` request)
            pure (response "206 Partial Content" "bytes 2-4/6" "cde")
        )
        $ \base -> do
          manager <- initManager
          url <- maybe (fail "Invalid URL") pure (importURL (base ++ suffix))
          assertEqual (Just "cde") =<< HTTP.fetchFile manager url multi remote 2 3
    )
  | (label, suffix, multi, remote, target) <-
      [ ("single-file direct URL", "/file", False, "file", "/file"),
        ("single-file directory URL", "/seed/", False, "file", "/seed/file"),
        ("multi-file nested path", "/seed/", True, "torrent/sub/file", "/seed/torrent/sub/file"),
        ("multi-file base without slash", "/seed", True, "torrent/file", "/seed/torrent/file")
      ]
  ]
    ++ [ ( "web seed: reject " ++ label,
           withHTTP (const (pure (response status range body))) $ \base -> do
             manager <- initManager
             url <- maybe (fail "Invalid URL") pure (importURL base)
             assertEqual Nothing =<< HTTP.fetchFile manager url False "file" 2 3
         )
       | (label, status, range, body) <-
           [ ("ignored Range", "200 OK", "", "abcdef"),
             ("wrong range", "206 Partial Content", "bytes 0-2/6", "abc"),
             ("missing range", "206 Partial Content", "", "cde"),
             ("short body", "206 Partial Content", "bytes 2-4/6", "cd"),
             ("HTTP failure", "503 Service Unavailable", "", "unavailable")
           ]
       ]
    ++ [ ( "web seed: task downloads and verifies multi-file chunks before returning",
           withBase $ \base -> do
             let large = BS.replicate 32769 97
                 small = "xyz"
                 content = large <> small
                 hashes bytes
                   | BS.null bytes = []
                   | otherwise = SHA1.hash (BS.take 16384 bytes) : hashes (BS.drop 16384 bytes)
                 file path bytes = BT.TorrentFile path (toInteger (BS.length bytes)) (BT.FileAttributes False False False False) Nothing Nothing Nothing
                 torrent =
                   BT.Torrent
                     "bundle"
                     Nothing
                     []
                     []
                     Nothing
                     Nothing
                     Nothing
                     16384
                     False
                     Nothing
                     ( BT.V1
                         ( BT.TorrentV1
                             (BS.replicate 20 1)
                             (hashes content)
                             [file ["large"] large, file ["sub", "small"] small]
                             False
                         )
                     )
             attempts <- newIORef (0 :: Int)
             let serve request = do
                   n <- atomicModifyIORef' attempts (\n -> (n + 1, n))
                   -- A failed HTTP response must actually be retried.
                   if n == 0
                     then pure (response "503 Service Unavailable" "" "busy")
                     else do
                       bytes <- case CBS.words request !! 1 of
                         "/seed/bundle/large" -> pure large
                         "/seed/bundle/sub/small" -> pure small
                         target -> fail ("Wrong multi-file URL: " ++ show target)
                       rangeLine <- maybe (fail "Missing Range header") pure (find (BS.isPrefixOf "Range: bytes=") (CBS.lines request))
                       let (lo, hi) = CBS.break (== '-') (BS.drop 13 rangeLine)
                           start = read (CBS.unpack lo) :: Int
                           end = read (CBS.unpack (BS.drop 1 hi)) :: Int
                           body = BS.take (end - start + 1) (BS.drop start bytes)
                           range = CBS.pack ("bytes " ++ show start ++ "-" ++ show end ++ "/" ++ show (BS.length bytes))
                       pure (response "206 Partial Content" range body)
             withHTTP serve $ \address -> do
               manager <- initManager
               url <- maybe (fail "Invalid URL") pure (importURL (address ++ "/seed/"))
               fm <- FM.fromTorrent base torrent
               bars <- Pb.bars
               WebSeed.task bars manager url torrent fm
               assertEqual large =<< BS.readFile (fm.root </> "large")
               assertEqual small =<< BS.readFile (fm.root </> "sub" </> "small")
               assertEqual True =<< FM.hasChunk fm "large" 0 32769
               assertEqual True =<< FM.hasChunk fm "sub/small" 0 3
               assertEqual 5 =<< readIORef attempts
               -- Verified data is not downloaded again.
               WebSeed.task bars manager url torrent fm
               assertEqual 5 =<< readIORef attempts
         )
       ]

response :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
response status range body =
  "HTTP/1.1 "
    <> status
    <> "\r\nContent-Length: "
    <> CBS.pack (show (BS.length body))
    <> "\r\nContent-Range: "
    <> range
    <> "\r\nConnection: close\r\n\r\n"
    <> body

withHTTP :: (BS.ByteString -> IO BS.ByteString) -> (String -> IO ()) -> IO ()
withHTTP serve client = bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
  bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen listener 16
  SockAddrInet port _ <- getSocketName listener
  let headers peer bytes
        | "\r\n\r\n" `BS.isInfixOf` bytes = pure bytes
        | otherwise = do
            chunk <- recv peer 4096
            if BS.null chunk then fail "Incomplete HTTP request" else headers peer (bytes <> chunk)
      server = forever $ bracket (fst <$> accept listener) close $ \peer ->
        headers peer "" >>= serve >>= sendAll peer
  withAsync server $ \worker -> do
    link worker
    result <- timeout 10000000 (client ("http://127.0.0.1:" ++ show port))
    assertEqual (Just ()) result

withBase :: (FilePath -> IO a) -> IO a
withBase = bracket acquire removePathForcibly
  where
    acquire = do
      temporary <- getTemporaryDirectory
      (path, handle) <- openTempFile temporary "ijwmt-web-seed"
      hClose handle
      removeFile path
      createDirectory path
      pure path
