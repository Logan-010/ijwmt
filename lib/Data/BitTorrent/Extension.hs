{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Data.BitTorrent.Extension where

import Data.BitTorrent.Bencode (BencodeValue (..), DecodeResult (DecodeResult))
import qualified Data.BitTorrent.Bencode as BE
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Map as Map

data Capability = Metadata Integer deriving (Show, Eq)

encodeHandshake :: [Capability] -> ByteString
encodeHandshake capabilities =
  BE.encode $
    BDict
      ( Map.fromList
          [ ( "m",
              BDict
                ( Map.fromList
                    [ ( "ut_metadata",
                        if any
                          ( \case
                              Metadata _ -> True
                              _ -> False
                          )
                          capabilities
                          then BInt 1
                          else BInt 0
                      )
                    ]
                )
            )
          ]
      )

decodeHandshake :: ByteString -> Maybe [(Capability, Int)]
decodeHandshake dat =
  case BE.decode dat of
    Right (BDict m) ->
      m Map.!? "m" >>= \case
        BDict cap -> do
          let metadata =
                cap Map.!? "ut_metadata" >>= \case
                  BInt c ->
                    m Map.!? "metadata_size" >>= \case
                      BInt s -> Just (s, c)
                      _ -> Nothing
                  _ -> Nothing
          pure $ case metadata of
            Just (s, n) -> [(Metadata s, fromInteger n)]
            Nothing -> []
        _ -> Nothing
    _ -> Nothing

data UtMetaMessage = UtMetaRequest Int | UtMetaData Int ByteString | UtMetaReject Int deriving (Show, Eq)

data Message = UtMetadata UtMetaMessage deriving (Show, Eq)

encode :: Message -> (Int, ByteString)
encode msg = case msg of
  UtMetadata (UtMetaRequest p) -> (1, BE.encode $ BDict $ Map.fromList [("msg_type", BInt 0), ("piece", BInt $ fromIntegral p)])
  UtMetadata (UtMetaData p b) ->
    ( 1,
      BS.concat
        [ BE.encode $
            BDict $
              Map.fromList
                [ ("msg_type", BInt 1),
                  ("piece", BInt $ fromIntegral p),
                  ("total_size", BInt $ fromIntegral $ BS.length b)
                ],
          b
        ]
    )
  UtMetadata (UtMetaReject p) -> (1, BE.encode $ BDict $ Map.fromList [("msg_type", BInt 2), ("piece", BInt $ fromIntegral p)])

decode :: ByteString -> Maybe Message
decode dat =
  case BE.decodeOne dat of
    Right (DecodeResult (BDict d) rd) ->
      case d Map.!? "msg_type" of
        Just (BInt i) -> case d Map.!? "piece" of
          Just (BInt p) -> case i of
            0 -> Just $ UtMetadata $ UtMetaRequest $ fromIntegral p
            1 -> case d Map.!? "total_size" of
              Just (BInt s) ->
                if BS.length dat /= rd + fromIntegral s
                  then Nothing
                  else
                    Just $ UtMetadata $ UtMetaData (fromIntegral p) $ BS.drop rd dat
              _ -> Nothing
            2 -> Just $ UtMetadata $ UtMetaReject $ fromIntegral p
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing
    _ -> Nothing
