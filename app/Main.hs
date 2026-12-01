{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Concurrent (putMVar)
import Control.Concurrent.Async (cancel, waitAny)
import Control.Concurrent.MVar (newMVar)
import Control.Exception (Handler (..), IOException, bracket, catches, displayException, onException)
import Control.Monad (unless, void, (>=>))
import Data.BitTorrent (TorrentV1 (infoHash), TorrentV2 (infoHash))
import qualified Data.BitTorrent as BT
import Data.BitTorrent.Magnet (Topic (..))
import qualified Data.BitTorrent.Magnet as MG
import Data.BitTorrent.Wire (generatePeerId)
import qualified Data.List as List
import Data.Maybe (catMaybes, maybeToList)
import qualified FileManager as FM
import qualified Magnet as M
import Network.BitTorrent.Socket (getPort, newTcp, newUdp)
import Network.BitTorrent.Tracker (Event (Started))
import qualified Network.BitTorrent.Tracker as TR
import qualified Network.BitTorrent.Transport.TCP as TCP
import qualified Network.BitTorrent.Transport.UTP as UTP
import Network.BitTorrent.Util (initManager)
import Network.HTTP.Client (HttpException)
import Network.PeerPool (acceptTCPTask, acceptUTPTask, newPeerPool, registerTorrent)
import Network.Socket (close)
import qualified System.Args as AG
import System.Console.AsciiProgress (displayConsoleRegions)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)
import qualified Torrent as T
import Data.Foldable (for_)

firstSuccessful :: Int -> [IO a] -> IO a
firstSuccessful deadline = go (1 :: Int)
  where
    go _ [] = fail "There are no viable trackers"
    go n (action : rest) = do
      result <-
        timeout deadline $
          (Right <$> action)
            `catches` [ Handler (\(err :: IOException) -> pure (Left (displayException err))),
                        Handler (\(err :: HttpException) -> pure (Left (displayException err)))
                      ]
      case result of
        Just (Right value) -> pure value
        Just (Left err) -> putStrLn ("Tracker failed: " ++ err) >> go (n + 1) rest
        Nothing -> putStrLn "Tracker timed out; trying the next tracker." >> go (n + 1) rest

main :: IO ()
main = do
  args <- getArgs
  cli <- AG.parse args

  case cli of
    Left err -> hPutStrLn stderr $ "CLI parse error: " ++ err
    Right c ->
      if AG.help c
        then
          hPutStrLn stderr AG.helpStr
        else
          if AG.version c
            then
              hPutStrLn stderr AG.versionStr
            else
              for_ (AG.out c) (createDirectoryIfMissing True)
                >> newPeerPool
                >>= \pool ->
                  let listenAddr port =
                        (if ':' `elem` AG.interface c then "[" ++ AG.interface c ++ "]" else AG.interface c)
                          ++ ":"
                          ++ show (port :: Int)
                   in bracket
                        ( if AG.noTcp c
                            then pure Nothing
                            else do
                              newTcp (listenAddr (AG.port c)) >>= \socket ->
                                Just <$> TCP.newTcpSocket socket `onException` close socket
                        )
                        (mapM_ (close . TCP.inner))
                        $ \tcp ->
                          bracket
                            ( if AG.noUtp c
                                then pure Nothing
                                else do
                                  port <- maybe (pure (AG.port c)) (fmap fromIntegral . getPort . TCP.inner) tcp
                                  newUdp (listenAddr port) >>= \socket ->
                                    Just <$> UTP.newUTPSocket socket `onException` close socket
                            )
                            (mapM_ UTP.closeUTPSocket)
                            $ \utp ->
                              bracket
                                (traverse (acceptTCPTask pool) tcp)
                                (mapM_ cancel)
                                $ \tcpTask ->
                                  bracket
                                    (traverse (UTP.newUTP >=> acceptUTPTask pool) utp)
                                    (mapM_ cancel)
                                    $ \utpTask ->
                                      displayConsoleRegions $ do
                                        let tasks = catMaybes [tcpTask, utpTask]

                                        port <- case (tcp, utp) of
                                          (Just t, _) -> getPort t.inner
                                          (_, Just t) -> UTP.localPort t
                                          _ -> fail "No listeners"
                                        manager <- initManager
                                        peerId <- generatePeerId

                                        -- Magnets
                                        let mg =
                                              [ ( nm,
                                                  ifh,
                                                  [ TR.new manager url ifh peerId port 0 0 1 Started True 50
                                                  | url <- MG.trackerUrl m
                                                  ]
                                                )
                                              | m <- AG.magnets c,
                                                tpc <- MG.topic m,
                                                let nm = MG.displayName m
                                                    ifh = case tpc of
                                                      V1 b -> b
                                                      V2 b -> b
                                              ]

                                        -- Torrents
                                        let tr =
                                              [ ( nm,
                                                  ifh,
                                                  [ TR.new manager url ifh peerId port 0 0 remaining Started True 50
                                                  | url <-
                                                      List.concat $
                                                        maybeToList (BT.announce to) : BT.announceList to
                                                  ]
                                                )
                                              | to <- AG.files c,
                                                let nm = BT.name to,
                                                (ifh, remaining) <- case BT.version to of
                                                  BT.V1 t -> [(t.infoHash, bytesLeft t.files)]
                                                  BT.V2 t -> [(t.infoHash, bytesLeft t.files)]
                                                  BT.Hybrid f t -> [(f.infoHash, bytesLeft f.files), (t.infoHash, bytesLeft t.files)]
                                              ]

                                        sig <- newMVar False
                                        fileManager <- FM.newEmpty

                                        -- Magnets
                                        mapM_
                                          ( \(nm, hsh, tra) -> do
                                              state <- M.newState sig hsh
                                              registerTorrent pool hsh $ M.callback state

                                              case nm of
                                                Just n ->
                                                  putStrLn $ "Getting peers for your magnet \"" ++ n ++ "\"."
                                                Nothing -> putStrLn "Getting peers for a magnet"

                                              pl <- selectTracker (catMaybes tra)

                                              putStrLn $ "Got some peers (" ++ show (length (TR.peers pl)) ++ "), starting to download."

                                              pure ()
                                          )
                                          mg

                                        -- Torrents
                                        mapM_
                                          ( \(nm, hsh, tra) -> do
                                              registerTorrent pool hsh $ T.callback sig

                                              putStrLn $ "Getting peers for your torrent \"" ++ show nm ++ "\"."

                                              pl <- selectTracker (catMaybes tra)

                                              putStrLn $ "Got some peers (" ++ show (length (TR.peers pl)) ++ "), starting to download."

                                              pure ()
                                          )
                                          tr

                                        putMVar sig True

                                        unless (null tasks) (void $ waitAny tasks)
  where
    bytesLeft files = fromInteger $ min (toInteger (maxBound :: Int)) (sum (map BT.length files))
    selectTracker trackers = firstSuccessful 20000000 (map TR.announce trackers)
