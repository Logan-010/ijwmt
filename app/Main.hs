{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Concurrent (newEmptyMVar, putMVar)
import Control.Concurrent.Async (async, cancel, mapConcurrently_, waitAny, withAsync)
import Control.Exception (Handler (..), IOException, bracket, catches, displayException, onException)
import Control.Monad (forM, unless, void, when, (>=>))
import Data.BitTorrent (TorrentV1 (infoHash), TorrentV2 (infoHash))
import qualified Data.BitTorrent as BT
import qualified Data.BitTorrent.Bencode as BE
import Data.BitTorrent.Magnet (Topic (..))
import qualified Data.BitTorrent.Magnet as MG
import Data.BitTorrent.Wire (generatePeerId)
import qualified Data.ByteString as BS
import Data.Foldable (for_)
import qualified Data.List as List
import Data.Maybe (catMaybes, fromMaybe, maybeToList)
import qualified FileManager as FM
import qualified Magnet as M
import Network.BitTorrent.Socket (getPort, newTcp, newUdp)
import Network.BitTorrent.Tracker (Event (Started))
import qualified Network.BitTorrent.Tracker as TR
import qualified Network.BitTorrent.Transport.TCP as TCP
import qualified Network.BitTorrent.Transport.UTP as UTP
import Network.BitTorrent.Util (initManager)
import Network.HTTP.Client (HttpException)
import Network.PeerPool (acceptTCPTask, acceptUTPTask, connectToPeerWith, newPeerPool, registerTorrent)
import Network.Socket (close)
import Pb (bars)
import qualified System.Args as AG
import System.Console.AsciiProgress (displayConsoleRegions)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (tryIOError)
import System.Timeout (timeout)
import qualified Torrent as T
import qualified WebSeed as WB

firstSuccessful :: Int -> [IO a] -> IO (Maybe a)
firstSuccessful deadline = go (1 :: Int)
  where
    go _ [] = pure Nothing
    go n (action : rest) = do
      result <-
        timeout deadline $
          (Right <$> action)
            `catches` [ Handler (\(err :: IOException) -> pure (Left (displayException err))),
                        Handler (\(err :: HttpException) -> pure (Left (displayException err)))
                      ]
      case result of
        Just (Right value) -> pure $ Just value
        Just (Left err) -> putStrLn ("Tracker failed: " ++ err) >> go (n + 1) rest
        Nothing -> putStrLn "Tracker timed out; trying the next tracker." >> go (n + 1) rest

main :: IO ()
main =
  getArgs >>= \args ->
    case AG.parse args of
      Left e -> hPutStrLn stderr $ "CLI parse error: " ++ e
      Right c
        | AG.help c || (null (AG.magnets c) && null (AG.files c)) -> hPutStrLn stderr AG.helpStr
        | AG.version c -> hPutStrLn stderr AG.versionStr
        | otherwise -> do
            for_ (AG.out c) (createDirectoryIfMissing True)
            pool <- newPeerPool

            let listenAddr port =
                  (if ':' `elem` AG.interface c then "[" ++ AG.interface c ++ "]" else AG.interface c)
                    ++ ":"
                    ++ show (port :: Int)

            torrentFiles <-
              forM (AG.files c) $
                BS.readFile
                  >=> (\d -> either fail pure $ BE.decode d >>= BT.decode)

            bracket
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
                              bs <- bars

                              sig <- newEmptyMVar
                              let base = fromMaybe "." (AG.out c)

                              magnets <-
                                forM (AG.magnets c) $
                                  \m -> do
                                    let hashes = List.nub [case topic of V1 b -> b; V2 b -> b | topic <- MG.topic m]
                                    state <- M.newState sig manager base hashes bs
                                    pure (m, state, hashes)
                              torrents <- forM torrentFiles $ \to -> do
                                fm <- FM.fromTorrent base to
                                FM.recheck fm
                                pure (to, fm)

                              let mg =
                                    [ ( m, nm,
                                        ifh,
                                        state,
                                        MG.webSeed m,
                                        [ TR.new manager url ifh peerId port 0 0 1 Started True 50
                                        | url <- MG.trackerUrl m
                                        ]
                                      )
                                    | (m, state, hashes) <- magnets,
                                      let nm = MG.displayName m,
                                      ifh <- hashes
                                    ]

                              let tr =
                                    [ ( nm,
                                        ifh,
                                        fm,
                                        to,
                                        [ TR.new manager url ifh peerId port 0 0 remaining Started True 50
                                        | url <-
                                            List.concat $
                                              maybeToList (BT.announce to) : BT.announceList to
                                        ]
                                      )
                                    | (to, fm) <- torrents,
                                      let nm = BT.name to,
                                      (ifh, remaining) <- case BT.version to of
                                        BT.V1 t -> [(t.infoHash, bytesLeft t.files)]
                                        BT.V2 t -> [(t.infoHash, bytesLeft t.files)]
                                        BT.Hybrid f t -> [(f.infoHash, bytesLeft f.files), (t.infoHash, bytesLeft t.files)]
                                    ]

                              magnetPeers <-
                                forM
                                  mg
                                  $ \(m, nm, hsh, state, seeds, tra) -> do
                                    registerTorrent pool (BS.take 20 hsh) $ M.callback state seeds

                                    case nm of
                                      Just n ->
                                        putStrLn $ "Getting peers for your magnet \"" ++ n ++ "\"."
                                      Nothing -> putStrLn "Getting peers for a magnet"

                                    pl <- selectTracker (catMaybes tra)

                                    unless (null $ MG.webSeed m) $ putStrLn $ "Found " ++ show (length $ MG.webSeed m) ++ " web seeds."
                                    
                                    case pl of
                                      Just l -> do
                                        putStrLn $ "Got " ++ show (length (TR.peers l)) ++ " peers, connecting."
                                        pure (BS.take 20 hsh, TR.peers l)
                                      Nothing ->
                                        fail "No peers found for magnet; peers are required to download metadata."


                              torrentPeers <-
                                forM tr $
                                  \(nm, hsh, fm, tf, tra) -> do
                                    registerTorrent pool (BS.take 20 hsh) $ T.callback sig bs tf fm 

                                    putStrLn $ "Getting peers for your torrent \"" ++ show nm ++ "\"."

                                    pl <- selectTracker (catMaybes tra)

                                    let addresses = maybe [] TR.peers pl
                                    if null addresses
                                      then
                                        putStrLn $
                                          if null (BT.webSeeds tf)
                                            then "No peers found. Waiting for incoming peers."
                                            else "No peers found. Web seeds are available."
                                      else putStrLn $ "Got " ++ show (length addresses) ++ " peers, connecting."

                                    let seeds = BT.webSeeds tf
                                    unless (null seeds) $ putStrLn $ "Found " ++ show (length seeds) ++ " web seeds."
                                    mapM_ (\u -> void $ async $ WB.task bs manager u tf fm) seeds

                                    pure (BS.take 20 hsh, addresses)

                              putMVar sig ()

                              outgoing <- traverse UTP.newUTP utp

                              let peers = List.nub [(hsh, TR.ip peer) | (hsh, addresses) <- magnetPeers ++ torrentPeers, peer <- addresses]
                                  connect (hsh, addr) =
                                    void $
                                      tryIOError (connectToPeerWith pool outgoing (not (AG.noTcp c)) hsh addr)

                              withAsync (mapConcurrently_ connect peers) $ \_ ->
                                unless (null tasks) (void $ waitAny tasks)
  where
    bytesLeft files = fromInteger $ min (toInteger (maxBound :: Int)) (sum (map BT.length files))
    selectTracker trackers = firstSuccessful 20000000 (map announcePeers trackers)
    announcePeers tracker = do
      response <- TR.announce tracker
      when (null (TR.peers response)) (fail "Tracker returned no peers")
      pure response
