{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}


module Cardano.Tools.DB
  ( StandardBlock,
    StandardPoint,
    pattern StandardPoint,
    Result (..),
    DBError (..),
    DB,
    DBTrace,
    LedgerDbBackend(..),
    LedgerDbConfig(..),
    SlotNo,
    Hash,
    asInteger,
    withDB,
    getHeader,
    getParent,
    getBlock,
    getSnapshot,
    listSnapshots,
    parsePoint,
    makePoint,
    makeSlot,
    mkPoint,
    listBlocks,
    parseLedgerDbConfig,
    toBytestring,
  )
where

import Cardano.Protocol.Crypto (StandardCrypto)
import Cardano.Ledger.Binary (serialize)
import Cardano.Slotting.Slot (SlotNo (..), WithOrigin (..))
import Cardano.Tools.DBAnalyser.Block.Cardano (Args (CardanoBlockArgs))
import Cardano.Tools.DBAnalyser.HasAnalysis (mkProtocolInfo)
import Control.Tracer (Tracer (..))
import Data.Aeson (FromJSON (..), ToJSON, object, toJSON, withObject, (.:), (.=), eitherDecodeFileStrict', Value (Object))
import qualified Data.ByteString.Base16 as Hex
import qualified Data.ByteString.Lazy as LBS
import Data.String (IsString (fromString))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Ouroboros.Consensus.Block (ChainHash (..), ConvertRawHash (fromRawHash), Proxy (..), headerPrevHash, toRawHash, WithOrigin (..))
import Ouroboros.Consensus.Block.Abstract (HeaderHash, Point (GenesisPoint))
import Ouroboros.Consensus.Block.RealPoint
import Ouroboros.Consensus.Cardano (CardanoBlock)
import Ouroboros.Consensus.Cardano.Block (LedgerState (..))
import Ouroboros.Consensus.Config (configStorage)
import Ouroboros.Consensus.Ledger.Extended (ExtLedgerState (ledgerState))
import qualified Ouroboros.Consensus.Node as Node
import qualified Ouroboros.Consensus.Node.InitStorage as Node
import Ouroboros.Consensus.Node.ProtocolInfo (ProtocolInfo (..))
import Ouroboros.Consensus.Shelley.Ledger (LedgerState (shelleyLedgerState))
import Ouroboros.Consensus.Storage.ChainDB
    ( BlockComponent(..),
      ChainDB,
      TraceEvent,
      defaultArgs,
      getBlockComponent,
      streamAll,
      cdbImmDbArgs )
import qualified Ouroboros.Consensus.Storage.ChainDB as ChainDB
import Ouroboros.Consensus.Storage.ChainDB.Impl.Args (completeChainDbArgs, updateTracer)
import Ouroboros.Consensus.Storage.LedgerDB (LedgerDbFlavorArgs (LedgerDbFlavorArgsV2))
import Ouroboros.Consensus.Util.IOLike (atomically)
import Control.ResourceRegistry (withRegistry, runWithTempRegistry)
import Text.Read (readMaybe)
import qualified Data.Aeson.Types as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (fromJSON)
import qualified Ouroboros.Consensus.Storage.LedgerDB.V2.Args as V2
import qualified Ouroboros.Consensus.Storage.ImmutableDB.API as ImmutableDB
import qualified Ouroboros.Consensus.Storage.ImmutableDB.Impl as ImmutableDB
import Ouroboros.Consensus.Storage.ImmutableDB.API (ImmutableDB (getBlockComponent_), stream_, getTip_, tipToRealPoint, IteratorResult(..))
import Ouroboros.Consensus.Storage.ChainDB.API (StreamFrom(StreamFromExclusive), StreamTo (StreamToInclusive))

type StandardBlock = CardanoBlock StandardCrypto

asInteger :: SlotNo -> Integer
asInteger (SlotNo slot) = fromIntegral slot

type StandardPoint = RealPoint StandardBlock

type Hash = HeaderHash StandardBlock

{-# COMPLETE StandardPoint #-}
pattern StandardPoint :: SlotNo -> HeaderHash StandardBlock -> StandardPoint
pattern StandardPoint slot hash = RealPoint slot hash

mkPoint :: Word64 -> Text -> StandardPoint
mkPoint slot hash =
  StandardPoint
    (SlotNo slot)
    ( fromRawHash (Proxy @StandardBlock) $
        either error id $
          Hex.decode (encodeUtf8 hash)
    )

instance ToJSON StandardPoint where
  toJSON (RealPoint slot hash) =
    object ["slot" .= slot, "hash" .= decodeUtf8 (Hex.encode $ toRawHash (Proxy @StandardBlock) hash)]

instance FromJSON StandardPoint where
  parseJSON = withObject "StandardPoint" $ \o -> do
    slot <- o .: "slot"
    hash <- o .: "hash"
    case Hex.decode
      ( encodeUtf8
          hash
      ) of
      Right bytes -> pure $ RealPoint slot (fromRawHash (Proxy @StandardBlock) bytes)
      Left _ -> fail "cannot decode hash"

type DBTrace = TraceEvent StandardBlock

newtype DB = DB {db :: ImmutableDB IO StandardBlock}

withDB ::
  FilePath ->
  FilePath ->
  Tracer IO DBTrace ->
  (DB -> IO a) ->
  IO a
withDB configurationFile databaseDir tracer k = do
  let args = CardanoBlockArgs configurationFile Nothing
  ldbArgs <- parseLedgerDbConfig configurationFile >>= \case
    Left err -> error $ "Failed to parse LedgerDB config: " ++ show err
    Right cfg -> case backend cfg of
      V2InMemory -> pure $ LedgerDbFlavorArgsV2 $ V2.V2Args V2.InMemoryHandleArgs
  protocolInfo <- mkProtocolInfo args
  withRegistry $ \registry -> do
    let ProtocolInfo {pInfoInitLedger = genesisLedger, pInfoConfig = cfg} = protocolInfo
    let chunkInfo = Node.nodeImmutableDbChunkInfo (configStorage cfg)
        chainDbArgs =
          updateTracer tracer $
            completeChainDbArgs
              registry
              cfg
              genesisLedger
              chunkInfo
              (const True)
              (Node.stdMkChainDbHasFS databaseDir)
              (Node.stdMkChainDbHasFS databaseDir)
              ldbArgs
              defaultArgs
        immutableDbArgs = cdbImmDbArgs chainDbArgs
    ImmutableDB.withDB
      (ImmutableDB.openDB immutableDbArgs runWithTempRegistry)
        $ \chainDB -> k (DB chainDB)

parsePoint :: Text -> Maybe StandardPoint
parsePoint txt =
  case Text.splitOn "." txt of
    [slotTxt, hashTxt] -> makePoint slotTxt hashTxt
    _other -> Nothing

makePoint :: Text -> Text -> Maybe (RealPoint StandardBlock)
makePoint slotTxt hashTxt =
  readMaybe (Text.unpack slotTxt)
    >>= \(fromInteger -> slot) ->
      case Hex.decode (encodeUtf8 hashTxt) of
        Right bytes -> Just $ RealPoint slot (fromRawHash (Proxy @StandardBlock) bytes)
        Left _ -> Nothing

data DBError
  = NotFound
  | Malformed
  | MalformedQuery Text
  | InitialHeader
  | UnknownStateType
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

toBytestring :: (IsString s) => DBError -> s
toBytestring = fromString . show

data Result a = Err DBError | Found a
  deriving stock (Eq, Show)

getHeader :: DB -> StandardPoint -> IO (Result LBS.ByteString)
getHeader (DB db') point =
  either (const $ Err NotFound) Found <$> getBlockComponent_ db' GetRawHeader point


getParent :: DB -> StandardPoint -> IO (Result LBS.ByteString)
getParent chainDB@(DB db') point@(StandardPoint slot _) =
  getBlockComponent_ db' GetHeader point >>= \case
    Left _ -> pure (Err NotFound)
    Right header ->
      case headerPrevHash header of
        BlockHash headerHash ->
          findParent slot 1 headerHash
        GenesisHash -> pure (Err InitialHeader)
  where
    -- FIXME this should always terminate in healthy database but should be resistant
    -- to a 'tampered' or artificial database --> add a stop condition.
    findParent startSlot offset hash = do
      getHeader chainDB (StandardPoint (startSlot - offset) hash) >>= \case 
        Err _ -> findParent startSlot (offset + 1) hash
        hdr -> pure hdr

getBlock :: DB -> StandardPoint -> IO (Result LBS.ByteString)
getBlock (DB db') point =
  either (const $ Err NotFound) Found <$> getBlockComponent_ db' GetRawBlock point

--pointOfState :: LedgerState StandardBlock -> StandardPoint
--pointOfState = \case
--  LedgerStateConway state ->
--    makePointOfState state
--  LedgerStateBabbage state ->
--    makePointOfState state
--  _ -> error "snapshots older than conway are not supported"
--  where
--    makePointOfState state =
--      case shelleyLedgerTip state of
--        At shelleyTip ->
--          RealPoint
--            (shelleyTipSlotNo shelleyTip)
--            ( fromRawHash (Proxy @StandardBlock)
--                . hashToBytes
--                . unShelleyHash @StandardCrypto
--                $ shelleyTipHash shelleyTip
--            )
--        Origin -> error "ledger state is at origin"

makeSlot :: Text -> Maybe SlotNo
makeSlot slotTxt = fromInteger <$> readMaybe (Text.unpack slotTxt)

listSnapshots :: DB -> IO [StandardPoint]
listSnapshots db = do
  --LedgerDB {getPastLedgerState} <- atomically $ ChainDB.getCurrentLedger db
  --let snapshotsList :: [LedgerState StandardBlock] = ledgerState . unCheckpoint <$> Seq.toOldestFirst getPastLedgerState
  --pure $ pointOfState <$> snapshotsList
  pure []

listBlocks :: DB -> IO [StandardPoint]
listBlocks (DB db) = do
  withRegistry $ \registry -> do
    atomically (getTip_ db) >>= \case
      Origin -> pure []
      NotOrigin pt -> do
        let from = StreamFromExclusive GenesisPoint
        let to = StreamToInclusive (tipToRealPoint pt)
        stream_ db registry GetHeader from to >>= \case
          Left _ -> pure []
          Right iter -> go [] iter
  where
    go acc iter = do
      ImmutableDB.iteratorNext iter >>= \case
        IteratorResult hdr -> go (headerRealPoint hdr : acc) iter
        IteratorExhausted -> pure acc

getSnapshot :: DB -> StandardPoint -> IO (Result LBS.ByteString)
getSnapshot (DB db) point = do
--  maybeLedgerState <- atomically $ ChainDB.getPastLedger db $ realPointToPoint point
--  case ledgerState <$> maybeLedgerState of
--    Just (LedgerStateConway state) ->
--      pure $ Found $ serialize (toEnum 10) $ shelleyLedgerState state
--    _other -> pure (Err NotFound)
  pure (Err NotFound)


-- # LedgerDb Configuration
-- We need to read the node's config file to get its LedgerDB options
-- There is no way to parse the node config without pulling in cardano-node code and dependencies,
-- which defeats the purpose of this code.

data LedgerDbConfig = LedgerDbConfig
  { backend :: LedgerDbBackend,
    numOfDiskSnapshots :: Int,
    queryBatchSize :: Int,
    snapshotInterval :: Int
  }
  deriving (Eq, Show)

data LedgerDbBackend = V2InMemory
  deriving (Eq, Show)

newtype LedgerDbConfigError = LedgerDbConfigError String
  deriving (Eq, Show)

instance FromJSON LedgerDbConfig where
  parseJSON = withObject "LedgerDbConfig" $ \v ->
    LedgerDbConfig
      <$> v .: "Backend"
      <*> v .: "NumOfDiskSnapshots"
      <*> v .: "QueryBatchSize"
      <*> v .: "SnapshotInterval"

instance FromJSON LedgerDbBackend where
  parseJSON "V2InMemory" = pure V2InMemory
  parseJSON _ = fail "Unsupported LedgerDbBackend"

parseLedgerDbConfig :: FilePath -> IO (Either LedgerDbConfigError LedgerDbConfig)
parseLedgerDbConfig nodeConfig = do
  eitherDecodeFileStrict' nodeConfig >>= \case
    Left _ ->
      undefined
    Right (Object config) ->
      case KeyMap.lookup "LedgerDB" config of
        Nothing ->
          undefined
        Just value ->
          case fromJSON value of
            Aeson.Error err ->
              fail err
            Aeson.Success v ->
              pure (Right v)
    Right _ ->
      undefined
