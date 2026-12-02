module GeniusYield.Providers.Blockfrost (
  Blockfrost.Project,
  BlockfrostEnv (..),
  blockfrostProtocolParams,
  blockfrostProtocolParamsEnv,
  blockfrostStakePools,
  blockfrostStakePoolsEnv,
  blockfrostSystemStart,
  blockfrostSystemStartEnv,
  blockfrostEraHistory,
  blockfrostEraHistoryEnv,
  blockfrostQueryUtxo,
  blockfrostQueryUtxoEnv,
  blockfrostLookupDatum,
  blockfrostLookupDatumEnv,
  blockfrostGetSlotOfCurrentBlock,
  blockfrostGetSlotOfCurrentBlockEnv,
  blockfrostSubmitTx,
  blockfrostSubmitTxEnv,
  blockfrostAwaitTxConfirmed,
  blockfrostAwaitTxConfirmedEnv,
  blockfrostStakeAddressInfo,
  blockfrostStakeAddressInfoEnv,
  networkIdToProject,
  newBlockfrostEnv,
  newCustomBlockfrostEnv,
  normalizeBlockfrostBaseUrl,
) where

import Blockfrost.Client (unQuantity)
import Blockfrost.Client qualified as Blockfrost
import Blockfrost.Client.Types qualified as Blockfrost
import Cardano.Api qualified as Api
import Cardano.Api.Ledger qualified as Api.L
import Cardano.Api.Ledger qualified as Ledger
import Cardano.Api.Shelley qualified as Api.S
import Cardano.Ledger.Alonzo.PParams qualified as Ledger
import Cardano.Ledger.Conway.PParams (
  ConwayPParams (..),
  THKD (..),
 )
import Cardano.Ledger.Plutus qualified as Ledger
import Cardano.Slotting.Slot qualified as CSlot
import Cardano.Slotting.Time qualified as CTime
import Control.Concurrent (threadDelay)
import Control.Monad ((<=<))
import Control.Monad.Except (catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (runReaderT)
import Data.Aeson qualified as Aeson
import Data.ByteString.Base16 qualified as BS16
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Either.Combinators (maybeToRight)
import Data.Foldable (fold)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Time.Clock.POSIX qualified as Time
import GeniusYield.Imports
import GeniusYield.Providers.Common
import GeniusYield.Types
import GeniusYield.Utils (serialiseToBech32WithPrefix)
import Money qualified
import Network.HTTP.Types.Header (hRetryAfter)
import Network.HTTP.Types.Status (statusCode)
import Ouroboros.Consensus.HardFork.History (EraParams (eraGenesisWin))
import Ouroboros.Consensus.HardFork.History qualified as Ouroboros
import PlutusTx.Builtins qualified as Plutus
import Servant.Client qualified as Servant
import Servant.Client.Core qualified as Servant
import Servant.Client.Internal.HttpClient qualified as ServantInternal
import System.IO (hPutStrLn, stderr)
import Test.Cardano.Ledger.Core.Rational (unsafeBoundRational)
import Text.Read (readMaybe)
import Web.HttpApiData qualified as Web

data BlockfrostProviderException
  = BlpvApiError !Text !Blockfrost.BlockfrostError
  | -- | This error should never actually happen (unless there's a bug).
    BlpvDeserializeFailure !Text !SomeDeserializeError
  | BlpvNoSlotInfo !Blockfrost.BlockHash
  | BlpvUnsupportedOperation !Text
  | BlpvIncorrectEraHistoryLength ![Blockfrost.NetworkEraSummary]
  deriving stock (Eq, Show)
  deriving anyclass Exception

throwBlpvApiError :: Text -> Blockfrost.BlockfrostError -> IO a
throwBlpvApiError locationInfo =
  throwIO . BlpvApiError locationInfo . silenceHeadersBlockfrostClientError

handleBlockfrostError :: Text -> Either Blockfrost.BlockfrostError a -> IO a
handleBlockfrostError locationInfo = either (throwBlpvApiError locationInfo) pure

silenceHeadersBlockfrostClientError :: Blockfrost.BlockfrostError -> Blockfrost.BlockfrostError
silenceHeadersBlockfrostClientError (Blockfrost.ServantClientError e) = Blockfrost.ServantClientError $ silenceHeadersClientError e
silenceHeadersBlockfrostClientError other = other

lovelacesToInteger :: Blockfrost.Lovelaces -> Integer
lovelacesToInteger = fromIntegral

gyAddressToBlockfrost :: GYAddress -> Blockfrost.Address
gyAddressToBlockfrost = Blockfrost.mkAddress . addressToText

gyPaymentCredentialToBlockfrost :: GYPaymentCredential -> Blockfrost.Address
gyPaymentCredentialToBlockfrost cred = Blockfrost.mkAddress $ case cred of
  GYPaymentCredentialByKey _ -> paymentCredentialToBech32 cred
  GYPaymentCredentialByScript sh -> serialiseToBech32WithPrefix "addr_vkh" $ scriptHashToApi sh -- A bug in BF.

-- | Creates a 'GYValue' from a 'Blockfrost.Amount', may fail parsing blockfrost returned asset class.
amountToValue :: Blockfrost.Amount -> Either Text GYValue
amountToValue (Blockfrost.AdaAmount lovelaces) = pure . valueSingleton GYLovelace $ lovelacesToInteger lovelaces
amountToValue (Blockfrost.AssetAmount sdiscr) = do
  cs <- Web.parseUrlPiece csPart
  tkName <- Web.parseUrlPiece tkNamePart
  pure . valueSingleton (GYToken cs tkName) $ Money.someDiscreteAmount sdiscr
 where
  csAndTkname = Money.someDiscreteCurrency sdiscr
  -- Blockfrost uses no separator between CS and TkName.
  (csPart, tkNamePart) = Text.splitAt 56 csAndTkname

{- | Blockfrost client environment pairing a reusable Servant 'Servant.ClientEnv'
(with transient retry middleware) and the target 'Blockfrost.Project'.
-}
data BlockfrostEnv = BlockfrostEnv
  { bfeClientEnv :: !Servant.ClientEnv
  , bfeProject :: !Blockfrost.Project
  }

-- | Retry middleware for transient Blockfrost / Demeter responses (HTTP 408, 429, 5xx) and connection errors.
retryMiddleware :: ServantInternal.ClientMiddleware
retryMiddleware app req = go [1, 2, 4, 8, 16]
 where
  retryableStatuses :: [Int]
  retryableStatuses = [408, 429, 500, 502, 503, 504, 520, 522, 524]

  go [] = app req
  go (delaySecs : rest) =
    app req `catchError` \err ->
      case transientDelaySecs err delaySecs of
        Nothing -> throwError err
        Just waitSecs -> do
          liftIO $ do
            hPutStrLn stderr $
              "Blockfrost request failed transiently; retrying in " <> show waitSecs <> "s"
            threadDelay (waitSecs * 1_000_000)
          go rest

  transientDelaySecs :: Servant.ClientError -> Int -> Maybe Int
  transientDelaySecs (Servant.ConnectionError _) d = Just d
  transientDelaySecs (Servant.FailureResponse _ res) d
    | statusCode (Servant.responseStatusCode res) `elem` retryableStatuses =
        let mRetryAfter = do
              raw <- lookup hRetryAfter (toList (Servant.responseHeaders res))
              secs <- readMaybe (BS8.unpack raw)
              guard (secs > 0)
              pure (min 60 secs)
         in Just (maybe d (max d) mRetryAfter)
  transientDelaySecs _ _ = Nothing

withRetryMiddleware :: Servant.ClientEnv -> Servant.ClientEnv
withRetryMiddleware cenv = cenv {ServantInternal.middleware = retryMiddleware}

{- | Normalize a custom Blockfrost base URL by trimming whitespace, trailing
slashes, and an optional trailing @/api/v0@ segment (since
@blockfrost-client@ appends @/api/v0@ automatically).
-}
normalizeBlockfrostBaseUrl :: Text -> String
normalizeBlockfrostBaseUrl rawUrl =
  let trimmed = Text.dropWhileEnd (== '/') (Text.strip rawUrl)
      stripped = fromMaybe trimmed (Text.stripSuffix "/api/v0" trimmed)
   in Text.unpack (Text.dropWhileEnd (== '/') stripped)

-- | Constructs a reusable 'BlockfrostEnv' for official Blockfrost endpoints.
newBlockfrostEnv :: GYNetworkId -> Text -> IO BlockfrostEnv
newBlockfrostEnv nid pid = projectToEnv (networkIdToProject nid pid)

{- | Constructs a reusable 'BlockfrostEnv' targeting a custom Blockfrost-compatible
base URL (such as Demeter, self-hosted Dolos with @route_prefix = "/api/v0"@,
or Blockfrost RYO).
-}
newCustomBlockfrostEnv :: Text -> Maybe Text -> IO BlockfrostEnv
newCustomBlockfrostEnv rawUrl mPid = do
  let baseUrlStr = normalizeBlockfrostBaseUrl rawUrl
  parsedUrl <- Servant.parseBaseUrl baseUrlStr
  mgr <- newManager parsedUrl
  let cenv = withRetryMiddleware (Servant.mkClientEnv mgr parsedUrl)
      proj =
        Blockfrost.Project
          { projectEnv = Blockfrost.Mainnet
          , projectId = fromMaybe "" mPid
          }
  pure (BlockfrostEnv cenv proj)

projectToEnv :: Blockfrost.Project -> IO BlockfrostEnv
projectToEnv proj = do
  cenv <- withRetryMiddleware <$> Blockfrost.newEnvByProject proj
  pure (BlockfrostEnv cenv proj)

runBlockfrostEnv :: BlockfrostEnv -> Blockfrost.BlockfrostClient a -> IO (Either Blockfrost.BlockfrostError a)
runBlockfrostEnv (BlockfrostEnv cenv proj) act =
  runReaderT (runExceptT (Blockfrost.unBlockfrostClientT act)) (cenv, proj)

-------------------------------------------------------------------------------
-- Submit
-------------------------------------------------------------------------------

blockfrostSubmitTx :: Blockfrost.Project -> GYSubmitTx
blockfrostSubmitTx proj tx =
  projectToEnv proj >>= \env -> blockfrostSubmitTxEnv env tx

blockfrostSubmitTxEnv :: BlockfrostEnv -> GYSubmitTx
blockfrostSubmitTxEnv env tx = do
  txId <-
    handleBlockfrostSubmitError
      <=< runBlockfrostEnv env
        . Blockfrost.submitTx
        . Blockfrost.CBORString
        . LBS.fromStrict
        . Api.serialiseToCBOR
      $ txToApi tx
  either
    (throwIO . BlpvDeserializeFailure locationIdent . DeserializeErrorHex . Text.pack)
    pure
    . txIdFromHexE
    . Text.unpack
    $ Blockfrost.unTxHash txId
 where
  locationIdent = "SubmitTx"
  handleBlockfrostSubmitError = either (throwIO . SubmitTxException . Text.pack . show . silenceHeadersBlockfrostClientError) pure

-------------------------------------------------------------------------------
-- Await tx confirmation
-------------------------------------------------------------------------------

-- | Awaits for the confirmation of a given 'GYTxId'
blockfrostAwaitTxConfirmed :: Blockfrost.Project -> GYAwaitTx
blockfrostAwaitTxConfirmed proj p txId =
  projectToEnv proj >>= \env -> blockfrostAwaitTxConfirmedEnv env p txId

-- | Awaits for the confirmation of a given 'GYTxId' using a reusable 'BlockfrostEnv'.
blockfrostAwaitTxConfirmedEnv :: BlockfrostEnv -> GYAwaitTx
blockfrostAwaitTxConfirmedEnv env p@GYAwaitTxParameters {..} txId = blpAwaitTx 0
 where
  blpAwaitTx :: Int -> IO ()
  blpAwaitTx attempt | maxAttempts <= attempt = throwIO $ GYAwaitTxException p
  blpAwaitTx attempt = do
    eTxInfo <- blockfrostQueryTx env txId
    case eTxInfo of
      Left Blockfrost.BlockfrostNotFound ->
        threadDelay checkInterval
          >> blpAwaitTx (attempt + 1)
      Left err -> throwBlpvApiError "AwaitTx" err
      Right txInfo ->
        blpAwaitBlock attempt $
          Blockfrost._transactionBlock txInfo

  blpAwaitBlock :: Int -> Blockfrost.BlockHash -> IO ()
  blpAwaitBlock attempt _ | maxAttempts <= attempt = throwIO $ GYAwaitTxException p
  blpAwaitBlock attempt blockHash = do
    eBlockInfo <- blockfrostQueryBlock env blockHash
    case eBlockInfo of
      Left Blockfrost.BlockfrostNotFound ->
        threadDelay checkInterval
          >> blpAwaitBlock (attempt + 1) blockHash
      Left err -> throwBlpvApiError "AwaitBlock" err
      Right blockInfo
        | attempt + 1 == maxAttempts ->
            when (Blockfrost._blockConfirmations blockInfo < toInteger confirmations) $
              throwIO $
                GYAwaitTxException p
      Right blockInfo ->
        when (Blockfrost._blockConfirmations blockInfo < toInteger confirmations) $
          threadDelay checkInterval >> blpAwaitBlock (attempt + 1) blockHash

blockfrostQueryBlock ::
  BlockfrostEnv ->
  Blockfrost.BlockHash ->
  IO (Either Blockfrost.BlockfrostError Blockfrost.Block)
blockfrostQueryBlock env =
  runBlockfrostEnv env
    . Blockfrost.getBlock
    . Right

blockfrostQueryTx ::
  BlockfrostEnv ->
  GYTxId ->
  IO (Either Blockfrost.BlockfrostError Blockfrost.Transaction)
blockfrostQueryTx env =
  runBlockfrostEnv env
    . Blockfrost.getTx
    . Blockfrost.TxHash
    . Api.serialiseToRawBytesHexText
    . txIdToApi

-------------------------------------------------------------------------------
-- Slot actions
-------------------------------------------------------------------------------

blockfrostGetSlotOfCurrentBlock :: Blockfrost.Project -> IO GYSlot
blockfrostGetSlotOfCurrentBlock proj =
  projectToEnv proj >>= blockfrostGetSlotOfCurrentBlockEnv

blockfrostGetSlotOfCurrentBlockEnv :: BlockfrostEnv -> IO GYSlot
blockfrostGetSlotOfCurrentBlockEnv env = do
  Blockfrost.Block {_blockSlot = slotMaybe, _blockHash = hash} <-
    runBlockfrostEnv env Blockfrost.getLatestBlock >>= handleBlockfrostError "Slot"
  case slotMaybe of
    Nothing -> throwIO $ BlpvNoSlotInfo hash
    Just x -> pure . slotFromApi . Api.SlotNo . fromInteger $ Blockfrost.unSlot x

-------------------------------------------------------------------------------
-- Query UTxO
-------------------------------------------------------------------------------

blockfrostQueryUtxo :: Blockfrost.Project -> GYQueryUTxO
blockfrostQueryUtxo proj =
  let withEnv f = projectToEnv proj >>= f
   in GYQueryUTxO
        { gyQueryUtxosAtTxOutRefs' = \refs -> withEnv (`blockfrostUtxosAtTxOutRefs` refs)
        , gyQueryUtxosAtTxOutRefsWithDatums' = Nothing
        , gyQueryUtxoAtTxOutRef' = \ref -> withEnv (`blockfrostUtxosAtTxOutRef` ref)
        , gyQueryUtxoRefsAtAddress' = gyQueryUtxoRefsAtAddressDefault $ \addr mac -> withEnv (\env -> blockfrostUtxosAtAddress env addr mac)
        , gyQueryUtxosAtAddresses' = gyQueryUtxoAtAddressesDefault $ \addr mac -> withEnv (\env -> blockfrostUtxosAtAddress env addr mac)
        , gyQueryUtxosAtAddress' = \addr mac -> withEnv (\env -> blockfrostUtxosAtAddress env addr mac)
        , gyQueryUtxosAtAddressWithDatums' = Nothing
        , gyQueryUtxosAtAddressesWithDatums' = Nothing
        , gyQueryUtxosAtPaymentCredential' = \cred mac -> withEnv (\env -> blockfrostUtxosAtPaymentCredential env cred mac)
        , gyQueryUtxosAtPaymentCredWithDatums' = Nothing
        , gyQueryUtxosAtPaymentCredentials' = gyQueryUtxoAtPaymentCredentialsDefault $ \cred mac -> withEnv (\env -> blockfrostUtxosAtPaymentCredential env cred mac)
        , gyQueryUtxosAtPaymentCredsWithDatums' = Nothing
        }

blockfrostQueryUtxoEnv :: BlockfrostEnv -> GYQueryUTxO
blockfrostQueryUtxoEnv env =
  GYQueryUTxO
    { gyQueryUtxosAtTxOutRefs' = blockfrostUtxosAtTxOutRefs env
    , gyQueryUtxosAtTxOutRefsWithDatums' = Nothing -- Will use the default implementation.
    , gyQueryUtxoAtTxOutRef' = blockfrostUtxosAtTxOutRef env
    , gyQueryUtxoRefsAtAddress' = gyQueryUtxoRefsAtAddressDefault $ blockfrostUtxosAtAddress env
    , gyQueryUtxosAtAddresses' = gyQueryUtxoAtAddressesDefault $ blockfrostUtxosAtAddress env
    , gyQueryUtxosAtAddress' = blockfrostUtxosAtAddress env
    , gyQueryUtxosAtAddressWithDatums' = Nothing
    , gyQueryUtxosAtAddressesWithDatums' = Nothing -- Will use the default implementation.
    , gyQueryUtxosAtPaymentCredential' = blockfrostUtxosAtPaymentCredential env
    , gyQueryUtxosAtPaymentCredWithDatums' = Nothing -- Will use the default implementation.
    , gyQueryUtxosAtPaymentCredentials' = gyQueryUtxoAtPaymentCredentialsDefault $ blockfrostUtxosAtPaymentCredential env
    , gyQueryUtxosAtPaymentCredsWithDatums' = Nothing -- Will use the default implementation.
    }

transformUtxo :: (Blockfrost.AddressUtxo, Maybe GYAnyScript) -> Either SomeDeserializeError GYUTxO
transformUtxo (Blockfrost.AddressUtxo {..}, ms) = do
  val <- bimap DeserializeErrorAssetClass fold $ traverse amountToValue _addressUtxoAmount
  addr <- maybeToRight DeserializeErrorAddress $ addressFromTextMaybe $ Blockfrost.unAddress _addressUtxoAddress
  ref <-
    first DeserializeErrorHex . Web.parseUrlPiece $
      Blockfrost.unTxHash _addressUtxoTxHash <> Text.pack ('#' : show _addressUtxoOutputIndex)
  d <- outDatumFromBlockfrost _addressUtxoDataHash _addressUtxoInlineDatum
  pure
    GYUTxO
      { utxoRef = ref
      , utxoAddress = addr
      , utxoValue = val
      , utxoOutDatum = d
      , utxoRefScript = ms
      }

blockfrostUtxosAtAddress :: BlockfrostEnv -> GYAddress -> Maybe GYAssetClass -> IO GYUTxOs
blockfrostUtxosAtAddress env addr mAssetClass = do
  let extractedAssetClass = extractAssetClass mAssetClass
  {- 'Blockfrost.getAddressUtxos' doesn't return all utxos at that address, only the first 100 or so.
  Have to handle paging manually for all. -}
  addrUtxos <- handler
    <=< runBlockfrostEnv env
      . Blockfrost.allPages
    $ \paged ->
      case extractedAssetClass of
        Nothing -> Blockfrost.getAddressUtxos' (gyAddressToBlockfrost addr) paged Blockfrost.Ascending
        Just (ac, tn) -> Blockfrost.getAddressUtxosAsset' (gyAddressToBlockfrost addr) (Blockfrost.mkAssetId $ ac <> tn) paged Blockfrost.Ascending
  addrUtxos' <- mapM (\x -> lookupScriptHashIO env (Blockfrost._addressUtxoReferenceScriptHash x) >>= \mrs -> return (x, mrs)) addrUtxos
  case traverse transformUtxo addrUtxos' of
    Left err -> throwIO $ BlpvDeserializeFailure locationIdent err
    Right x -> pure $ utxosFromList x
 where
  locationIdent = "AddressUtxos"
  -- This particular error is fine in this case, we can just return empty list.
  handler (Left Blockfrost.BlockfrostNotFound) = pure []
  handler other = handleBlockfrostError locationIdent other

blockfrostUtxosAtPaymentCredential :: BlockfrostEnv -> GYPaymentCredential -> Maybe GYAssetClass -> IO GYUTxOs
blockfrostUtxosAtPaymentCredential env cred mAssetClass = do
  let extractedAssetClass = extractAssetClass mAssetClass
  {- 'Blockfrost.getAddressUtxos' doesn't return all utxos at that address, only the first 100 or so.
  Have to handle paging manually for all. -}
  credUtxos <- handler
    <=< runBlockfrostEnv env
      . Blockfrost.allPages
    $ \paged ->
      case extractedAssetClass of
        Nothing -> Blockfrost.getAddressUtxos' (gyPaymentCredentialToBlockfrost cred) paged Blockfrost.Ascending
        Just (ac, tn) -> Blockfrost.getAddressUtxosAsset' (gyPaymentCredentialToBlockfrost cred) (Blockfrost.mkAssetId $ ac <> tn) paged Blockfrost.Ascending
  credUtxos' <- mapM (\x -> lookupScriptHashIO env (Blockfrost._addressUtxoReferenceScriptHash x) >>= \mrs -> return (x, mrs)) credUtxos
  case traverse transformUtxo credUtxos' of
    Left err -> throwIO $ BlpvDeserializeFailure locationIdent err
    Right x -> pure $ utxosFromList x
 where
  locationIdent = "PaymentCredentialUtxos"
  -- This particular error is fine in this case, we can just return empty list.
  handler (Left Blockfrost.BlockfrostNotFound) = pure []
  handler other = handleBlockfrostError locationIdent other

blockfrostUtxosAtTxOutRef :: BlockfrostEnv -> GYTxOutRef -> IO (Maybe GYUTxO)
blockfrostUtxosAtTxOutRef env ref = do
  let (Api.serialiseToRawBytesHexText -> txId, utxoIdx) = first txIdToApi $ txOutRefToTuple ref
  -- Get all UTxO outputs created by the tx id within the given tx out ref.
  txOutMaybe <-
    handler
      <=< runBlockfrostEnv env . Blockfrost.getTxUtxos
      $ Blockfrost.TxHash txId
  -- Get the specific UTxO for the given index.
  let res =
        txOutMaybe
          >>= find
            (\(Blockfrost._utxoOutputOutputIndex -> idx) -> idx == toInteger utxoIdx)
            . Blockfrost._transactionUtxosOutputs
  case res of
    Nothing -> pure Nothing
    Just Blockfrost.UtxoOutput {..} -> do
      val <-
        either
          (throwIO . BlpvDeserializeFailure locationIdent . DeserializeErrorAssetClass)
          (pure . fold)
          $ traverse amountToValue _utxoOutputAmount
      addr <-
        maybe
          (throwIO $ BlpvDeserializeFailure locationIdent DeserializeErrorAddress)
          pure
          . addressFromTextMaybe
          $ Blockfrost.unAddress _utxoOutputAddress
      d <-
        either
          (throwIO . BlpvDeserializeFailure locationIdent)
          return
          $ outDatumFromBlockfrost _utxoOutputDataHash _utxoOutputInlineDatum
      ms <- lookupScriptHashIO env _utxoOutputReferenceScriptHash
      pure $
        Just
          GYUTxO
            { utxoRef = ref
            , utxoAddress = addr
            , utxoValue = val
            , utxoOutDatum = d
            , utxoRefScript = ms
            }
 where
  -- This particular error is fine in this case, we can just return 'Nothing'.
  handler (Left Blockfrost.BlockfrostNotFound) = pure Nothing
  handler other = handleBlockfrostError locationIdent $ Just <$> other
  locationIdent = "TxUtxos(single)"

blockfrostUtxosAtTxOutRefs :: BlockfrostEnv -> [GYTxOutRef] -> IO GYUTxOs
blockfrostUtxosAtTxOutRefs env refs = do
  {- This combines utxo refs with the same tx id, yielding a 'Map Api.TxId (Set Integer)'.

  That is, a map from transaction hash to a set of utxo indices within that transaction,
  that the caller is interested in.
  -}
  let refMap =
        Map.fromListWith (<>) $
          map ((\(!txId, !utxoIdx) -> (txIdToApi txId, Set.singleton $ toInteger utxoIdx)) . txOutRefToTuple) refs
  {- For each tx id, query blockfrost for the utxo outputs produced by said tx.

  Once all the outputs are obtained, filter to only end up with the utxo indices the caller
  is interested in.
  -}
  txUtxoMap <- handleBlockfrostError locationIndent <=< runBlockfrostEnv env . flip Map.traverseWithKey refMap $
    \txId idxs -> do
      res <-
        Blockfrost.tryError $
          Blockfrost.getTxUtxos . Blockfrost.TxHash $
            Api.serialiseToRawBytesHexText txId
      case res of
        Left Blockfrost.BlockfrostNotFound -> pure []
        Left err -> throwError err
        Right (Blockfrost._transactionUtxosOutputs -> outs) ->
          pure $
            filter (\(Blockfrost._utxoOutputOutputIndex -> idx) -> idx `Set.member` idxs) outs
  -- Create a 'GYUTxOs' map from the 'Map Api.TxId [Blockfrost.UtxoOutput]', covering for deserialize failures.
  txUtxoMap' <- foldM f Map.empty $ Map.toList txUtxoMap
  case Map.traverseWithKey (traverse . transformUtxoOutput) txUtxoMap' of
    Left err -> throwIO $ BlpvDeserializeFailure locationIndent err
    Right res -> pure . utxosFromList . concat $ Map.elems res
 where
  locationIndent = "TxUtxos"

  f ::
    Map Api.S.TxId [(Blockfrost.UtxoOutput, Maybe GYAnyScript)] ->
    (Api.S.TxId, [Blockfrost.UtxoOutput]) ->
    IO (Map Api.S.TxId [(Blockfrost.UtxoOutput, Maybe GYAnyScript)])
  f m (tid, os) = do
    xs <- forM os $ \o -> lookupScriptHashIO env (Blockfrost._utxoOutputReferenceScriptHash o) >>= \ms -> return (o, ms)
    return $ Map.insert tid xs m

-- | Helper to transform a 'Blockfrost.UtxoOutput' into a 'GYUTxO'.
transformUtxoOutput :: Api.S.TxId -> (Blockfrost.UtxoOutput, Maybe GYAnyScript) -> Either SomeDeserializeError GYUTxO
transformUtxoOutput txId (Blockfrost.UtxoOutput {..}, ms) = do
  val <- bimap DeserializeErrorAssetClass fold $ traverse amountToValue _utxoOutputAmount
  addr <- maybeToRight DeserializeErrorAddress . addressFromTextMaybe $ Blockfrost.unAddress _utxoOutputAddress
  d <- outDatumFromBlockfrost _utxoOutputDataHash _utxoOutputInlineDatum
  pure
    GYUTxO
      { utxoRef = txOutRefFromApi . Api.TxIn txId . Api.TxIx $ fromInteger _utxoOutputOutputIndex
      , utxoAddress = addr
      , utxoValue = val
      , utxoOutDatum = d
      , utxoRefScript = ms
      }

-------------------------------------------------------------------------------
-- Parameters
-------------------------------------------------------------------------------

blockfrostProtocolParams :: Blockfrost.Project -> IO ApiProtocolParameters
blockfrostProtocolParams proj =
  projectToEnv proj >>= blockfrostProtocolParamsEnv

blockfrostProtocolParamsEnv :: BlockfrostEnv -> IO ApiProtocolParameters
blockfrostProtocolParamsEnv env = do
  Blockfrost.ProtocolParams {..} <-
    runBlockfrostEnv env Blockfrost.getLatestEpochProtocolParams
      >>= handleBlockfrostError "ProtocolParams"
  pure $
    Ledger.PParams $
      ConwayPParams
        { cppMinFeeA = THKD $ Ledger.Coin _protocolParamsMinFeeA
        , cppMinFeeB = THKD $ Ledger.Coin _protocolParamsMinFeeB
        , cppMaxBBSize = THKD $ fromIntegral _protocolParamsMaxBlockSize
        , cppMaxTxSize = THKD $ fromIntegral _protocolParamsMaxTxSize
        , cppMaxBHSize = THKD $ fromIntegral _protocolParamsMaxBlockHeaderSize
        , cppKeyDeposit = THKD $ Ledger.Coin $ lovelacesToInteger _protocolParamsKeyDeposit
        , cppPoolDeposit = THKD $ Ledger.Coin $ lovelacesToInteger _protocolParamsPoolDeposit
        , cppEMax =
            THKD $
              Ledger.EpochInterval . fromIntegral $
                _protocolParamsEMax
        , cppNOpt = THKD $ fromIntegral _protocolParamsNOpt
        , cppA0 = THKD $ fromMaybe (error "GeniusYield.Providers.Blockfrost.blockfrostProtocolParams: pool influence received from Blockfrost is out of bounds") $ Ledger.boundRational _protocolParamsA0
        , cppRho = THKD $ fromMaybe (error "GeniusYield.Providers.Blockfrost.blockfrostProtocolParams: monetory expansion parameter received from Blockfrost is out of bounds") $ Ledger.boundRational _protocolParamsRho
        , cppTau = THKD $ fromMaybe (error "GeniusYield.Providers.Blockfrost.blockfrostProtocolParams: treasury expansion parameter received from Blockfrost is out of bounds") $ Ledger.boundRational _protocolParamsTau
        , cppProtocolVersion =
            Ledger.ProtVer
              { Ledger.pvMajor = Ledger.mkVersion _protocolParamsProtocolMajorVer & fromMaybe (error "GeniusYield.Providers.Blockfrost.blockfrostProtocolParams: major version received from Blockfrost is out of bounds")
              , Ledger.pvMinor = fromIntegral _protocolParamsProtocolMinorVer
              }
        , cppMinPoolCost = THKD $ Ledger.Coin $ lovelacesToInteger _protocolParamsMinPoolCost
        , cppCoinsPerUTxOByte = THKD $ Api.L.CoinPerByte $ Ledger.Coin $ lovelacesToInteger _protocolParamsCoinsPerUtxoSize
        , cppCostModels =
            THKD $
              Ledger.mkCostModels $
                Map.fromList $
                  Map.foldlWithKey'
                    ( \acc k x -> case k of
                        Blockfrost.PlutusV1 -> (Ledger.PlutusV1, either (error (errPath <> "Couldn't build PlutusV1 cost models")) id $ Ledger.mkCostModel Ledger.PlutusV1 $ fromInteger <$> x) : acc
                        Blockfrost.PlutusV2 -> (Ledger.PlutusV2, either (error (errPath <> "Couldn't build PlutusV2 cost models")) id $ Ledger.mkCostModel Ledger.PlutusV2 $ fromInteger <$> x) : acc
                        Blockfrost.PlutusV3 -> (Ledger.PlutusV3, either (error (errPath <> "Couldn't build PlutusV3 cost models")) id $ Ledger.mkCostModel Ledger.PlutusV3 $ fromInteger <$> x) : acc
                        -- Don't care about non plutus cost models.
                        _ -> acc
                    )
                    []
                    (Blockfrost.unCostModelsRaw _protocolParamsCostModelsRaw)
        , cppPrices = THKD $ Ledger.Prices {Ledger.prSteps = fromMaybe (error (errPath <> "Couldn't bound Blockfrost's cpu steps")) $ Ledger.boundRational _protocolParamsPriceStep, Ledger.prMem = fromMaybe (error (errPath <> "Couldn't bound Blockfrost's memory units")) $ Ledger.boundRational _protocolParamsPriceMem}
        , cppMaxTxExUnits =
            THKD $
              Ledger.OrdExUnits $
                Ledger.ExUnits
                  { Ledger.exUnitsSteps =
                      fromInteger $ Blockfrost.unQuantity _protocolParamsMaxTxExSteps
                  , Ledger.exUnitsMem =
                      fromInteger $ Blockfrost.unQuantity _protocolParamsMaxTxExMem
                  }
        , cppMaxBlockExUnits =
            THKD $
              Ledger.OrdExUnits $
                Ledger.ExUnits
                  { Ledger.exUnitsSteps =
                      fromInteger $ Blockfrost.unQuantity _protocolParamsMaxBlockExSteps
                  , Ledger.exUnitsMem =
                      fromInteger $ Blockfrost.unQuantity _protocolParamsMaxBlockExMem
                  }
        , cppMaxValSize = THKD $ fromIntegral $ Blockfrost.unQuantity _protocolParamsMaxValSize
        , cppCollateralPercentage = THKD $ fromIntegral _protocolParamsCollateralPercent
        , cppMaxCollateralInputs = THKD $ fromIntegral _protocolParamsMaxCollateralInputs
        , cppPoolVotingThresholds =
            THKD $
              Ledger.PoolVotingThresholds
                { pvtPPSecurityGroup = unsafeBoundRational $ fj _protocolParamsPvtppSecurityGroup
                , pvtMotionNoConfidence = unsafeBoundRational $ fj _protocolParamsPvtMotionNoConfidence
                , pvtHardForkInitiation = unsafeBoundRational $ fj _protocolParamsPvtHardForkInitiation
                , pvtCommitteeNormal = unsafeBoundRational $ fj _protocolParamsPvtCommitteeNormal
                , pvtCommitteeNoConfidence = unsafeBoundRational $ fj _protocolParamsPvtCommitteeNoConfidence
                }
        , cppDRepVotingThresholds =
            THKD $
              Ledger.DRepVotingThresholds
                { dvtUpdateToConstitution = unsafeBoundRational $ fj _protocolParamsDvtUpdateToConstitution
                , dvtTreasuryWithdrawal = unsafeBoundRational $ fj _protocolParamsDvtTreasuryWithdrawal
                , dvtPPTechnicalGroup = unsafeBoundRational $ fj _protocolParamsDvtPPTechnicalGroup
                , dvtPPNetworkGroup = unsafeBoundRational $ fj _protocolParamsDvtPPNetworkGroup
                , dvtPPGovGroup = unsafeBoundRational $ fj _protocolParamsDvtPPGovGroup
                , dvtPPEconomicGroup = unsafeBoundRational $ fj _protocolParamsDvtPPEconomicGroup
                , dvtMotionNoConfidence = unsafeBoundRational $ fj _protocolParamsDvtMotionNoConfidence
                , dvtHardForkInitiation = unsafeBoundRational $ fj _protocolParamsDvtHardForkInitiation
                , dvtCommitteeNormal = unsafeBoundRational $ fj _protocolParamsDvtCommitteeNormal
                , dvtCommitteeNoConfidence = unsafeBoundRational $ fj _protocolParamsDvtCommitteeNoConfidence
                }
        , cppCommitteeMinSize = THKD $ fromIntegral $ unQuantity $ fj _protocolParamsCommitteeMinSize
        , cppCommitteeMaxTermLength = THKD (Ledger.EpochInterval $ fromIntegral $ unQuantity $ fj _protocolParamsCommitteeMaxTermLength)
        , cppGovActionLifetime = THKD (Ledger.EpochInterval $ fromIntegral $ unQuantity $ fj _protocolParamsGovActionLifetime)
        , cppGovActionDeposit = THKD $ Ledger.Coin $ fromIntegral $ lovelacesToInteger $ fj _protocolParamsGovActionDeposit
        , cppDRepDeposit = THKD $ Ledger.Coin $ fromIntegral $ lovelacesToInteger $ fj _protocolParamsDrepDeposit
        , cppDRepActivity = THKD (Ledger.EpochInterval $ fromIntegral $ unQuantity $ fj _protocolParamsDrepActivity)
        , cppMinFeeRefScriptCostPerByte = THKD $ unsafeBoundRational $ fj _protocolParamsMinFeeRefScriptCostPerByte
        }
 where
  errPath = "GeniusYield.Providers.Blockfrost.blockfrostProtocolParams: "
  fj = fromJust

blockfrostStakePools :: Blockfrost.Project -> IO (Set Api.S.PoolId)
blockfrostStakePools proj =
  projectToEnv proj >>= blockfrostStakePoolsEnv

blockfrostStakePoolsEnv :: BlockfrostEnv -> IO (Set Api.S.PoolId)
blockfrostStakePoolsEnv env = do
  {- 'Blockfrost.listPools' doesn't actually return all pools, only the first 100 or so.
  Have to handle paging manually for all. -}
  stkPools <- handleBlockfrostError locationIdent
    <=< runBlockfrostEnv env
      . Blockfrost.allPages
    $ \paged -> Blockfrost.listPools' paged Blockfrost.Ascending
  -- The pool ids returned by blockfrost are in bech32.
  let poolIdsEith =
        traverse
          (Api.deserialiseFromBech32 (Api.proxyToAsType $ Proxy @Api.S.PoolId) . Blockfrost.unPoolId)
          stkPools
  case poolIdsEith of
    -- Deserialization failure shouldn't happen on blockfrost returned pool id.
    Left err -> throwIO . BlpvDeserializeFailure locationIdent $ DeserializeErrorBech32 err
    Right has -> pure $ Set.fromList has
 where
  locationIdent = "ListPools"

blockfrostSystemStart :: Blockfrost.Project -> IO CTime.SystemStart
blockfrostSystemStart proj =
  projectToEnv proj >>= blockfrostSystemStartEnv

blockfrostSystemStartEnv :: BlockfrostEnv -> IO CTime.SystemStart
blockfrostSystemStartEnv env = do
  genesisParams <- runBlockfrostEnv env Blockfrost.getLedgerGenesis >>= handleBlockfrostError "LedgerGenesis"
  pure . CTime.SystemStart . Time.posixSecondsToUTCTime $ Blockfrost._genesisSystemStart genesisParams

blockfrostEraHistory :: Blockfrost.Project -> IO Api.EraHistory
blockfrostEraHistory proj =
  projectToEnv proj >>= blockfrostEraHistoryEnv

blockfrostEraHistoryEnv :: BlockfrostEnv -> IO Api.EraHistory
blockfrostEraHistoryEnv env = do
  eraSumms <- runBlockfrostEnv env Blockfrost.getNetworkEras >>= handleBlockfrostError "EraHistory"
  maybe (throwIO $ BlpvIncorrectEraHistoryLength eraSumms) pure $ parseEraHist mkEra eraSumms
 where
  mkBound Blockfrost.NetworkEraBound {_boundEpoch, _boundSlot, _boundTime} =
    Ouroboros.Bound
      { boundTime = CTime.RelativeTime _boundTime
      , boundSlot = CSlot.SlotNo $ fromIntegral _boundSlot
      , boundEpoch = CSlot.EpochNo $ fromIntegral _boundEpoch
      }
  mkEraParams Blockfrost.NetworkEraParameters {_parametersEpochLength, _parametersSlotLength, _parametersSafeZone} =
    Ouroboros.EraParams
      { eraEpochSize = CSlot.EpochSize $ fromIntegral _parametersEpochLength
      , eraSlotLength = CTime.mkSlotLength _parametersSlotLength
      , eraSafeZone = Ouroboros.StandardSafeZone _parametersSafeZone
      , eraGenesisWin = fromIntegral _parametersSafeZone -- TODO: Get it from provider? It is supposed to be 3k/f where k is security parameter (at present 2160) and f is active slot coefficient. Usually ledger set the safe zone size such that it guarantees at least k blocks...
      }
  mkEra Blockfrost.NetworkEraSummary {_networkEraStart, _networkEraEnd, _networkEraParameters} =
    Ouroboros.EraSummary
      { eraStart = mkBound _networkEraStart
      , eraEnd = Ouroboros.EraEnd $ mkBound _networkEraEnd
      , eraParams = mkEraParams _networkEraParameters
      }

-------------------------------------------------------------------------------
-- Datum lookup
-------------------------------------------------------------------------------

blockfrostLookupDatum :: Blockfrost.Project -> GYLookupDatum
blockfrostLookupDatum p dh =
  projectToEnv p >>= \env -> blockfrostLookupDatumEnv env dh

blockfrostLookupDatumEnv :: BlockfrostEnv -> GYLookupDatum
blockfrostLookupDatumEnv env dh = do
  datumMaybe <-
    handler
      <=< runBlockfrostEnv env
        . Blockfrost.getScriptDatum
        . Blockfrost.DatumHash
        . Text.pack
        . show
      $ datumHashToPlutus dh
  mapM
    ( \(Blockfrost.ScriptDatum v) -> case fromJson @Plutus.BuiltinData (Aeson.encode v) of
        Left err -> throwIO $ BlpvDeserializeFailure locationIdent err
        Right bd -> pure $ datumFromPlutus' bd
    )
    datumMaybe
 where
  -- This particular error is fine in this case, we can just return 'Nothing'.
  handler (Left Blockfrost.BlockfrostNotFound) = pure Nothing
  handler other = handleBlockfrostError locationIdent $ Just <$> other
  locationIdent = "LookupDatum"

-------------------------------------------------------------------------------
-- Account info
-------------------------------------------------------------------------------

blockfrostStakeAddressInfo :: Blockfrost.Project -> GYStakeAddress -> IO (Maybe GYStakeAddressInfo)
blockfrostStakeAddressInfo p saddr =
  projectToEnv p >>= \env -> blockfrostStakeAddressInfoEnv env saddr

blockfrostStakeAddressInfoEnv :: BlockfrostEnv -> GYStakeAddress -> IO (Maybe GYStakeAddressInfo)
blockfrostStakeAddressInfoEnv env saddr = do
  runBlockfrostEnv env (Blockfrost.getAccount (Blockfrost.mkAddress $ stakeAddressToText saddr)) >>= handler
 where
  -- This particular error is fine.
  handler (Left Blockfrost.BlockfrostNotFound) = pure Nothing
  handler other =
    handleBlockfrostError "Account" $
      other <&> \accInfo ->
        if Blockfrost._accountInfoActive accInfo
          then
            Just $
              GYStakeAddressInfo
                { gyStakeAddressInfoDelegatedPool = Blockfrost._accountInfoPoolId accInfo >>= stakePoolIdFromTextMaybe . Blockfrost.unPoolId
                , gyStakeAddressInfoAvailableRewards = fromInteger $ lovelacesToInteger $ Blockfrost._accountInfoWithdrawableAmount accInfo
                }
          else Nothing

-------------------------------------------------------------------------------
-- Auxiliary functions
-------------------------------------------------------------------------------

-- | Constructs a Blockfrost client.
networkIdToProject ::
  -- | The network identifier.
  GYNetworkId ->
  -- | The Blockfrost project identifier.
  Text ->
  Blockfrost.Project
networkIdToProject nid pid =
  Blockfrost.Project
    { projectEnv = networkIdToBlockfrost nid
    , projectId = pid
    }

networkIdToBlockfrost :: GYNetworkId -> Blockfrost.Env
networkIdToBlockfrost GYMainnet = Blockfrost.Mainnet
networkIdToBlockfrost GYTestnetPreprod = Blockfrost.Preprod
networkIdToBlockfrost GYTestnetPreview = Blockfrost.Preview
networkIdToBlockfrost GYTestnetLegacy = Blockfrost.Testnet
-- TODO: we need another mechanism to query private network data
networkIdToBlockfrost GYPrivnet {} = error "Private network is not supported by Blockfrost"

datumHashFromBlockfrost :: Blockfrost.DatumHash -> Either SomeDeserializeError GYDatumHash
datumHashFromBlockfrost = first (DeserializeErrorHex . Text.pack) . datumHashFromHexE . Text.unpack . Blockfrost.unDatumHash

datumFromBlockfrostCBOR :: Blockfrost.ScriptDatumCBOR -> Either SomeDeserializeError GYDatum
datumFromBlockfrostCBOR d = do
  bs <- fromEither $ BS16.decode $ Text.encodeUtf8 t
  api <- fromEither $ Api.deserialiseFromCBOR Api.AsHashableScriptData bs
  return $ datumFromApi' api
 where
  t = Blockfrost._scriptDatumCborCbor d
  e = DeserializeErrorHex t

  fromEither :: Either e a -> Either SomeDeserializeError a
  fromEither = first $ const e

outDatumFromBlockfrost :: Maybe Blockfrost.DatumHash -> Maybe Blockfrost.InlineDatum -> Either SomeDeserializeError GYOutDatum
outDatumFromBlockfrost mdh mind = do
  mdh' <- mapM datumHashFromBlockfrost mdh
  mind' <- mapM (datumFromBlockfrostCBOR . Blockfrost.unInlineDatum) mind
  return $ case (mind', mdh') of
    (Just ind, _) -> GYOutDatumInline ind
    (Nothing, Just h) -> GYOutDatumHash h
    (Nothing, Nothing) -> GYOutDatumNone

lookupScriptHash :: Blockfrost.ScriptHash -> Blockfrost.BlockfrostClient (Maybe GYAnyScript)
lookupScriptHash h = do
  t <- Blockfrost._scriptType <$> Blockfrost.getScript h
  case t of
    Blockfrost.Timelock -> do
      mjson <- Blockfrost._scriptJsonJson <$> Blockfrost.getScriptJSON h
      case mjson of
        Nothing -> return Nothing
        Just json -> return $ GYSimpleScript <$> simpleScriptFromJSON json
    _ -> do
      mcbor <- Blockfrost._scriptCborCbor <$> Blockfrost.getScriptCBOR h
      case mcbor of
        Nothing -> return Nothing
        Just cbor -> return $ case t of
          Blockfrost.PlutusV1 -> GYPlutusScript <$> scriptFromCBOR @'PlutusV1 cbor
          Blockfrost.PlutusV2 -> GYPlutusScript <$> scriptFromCBOR @'PlutusV2 cbor
          Blockfrost.PlutusV3 -> GYPlutusScript <$> scriptFromCBOR @'PlutusV3 cbor

lookupScriptHashIO :: BlockfrostEnv -> Maybe Blockfrost.ScriptHash -> IO (Maybe GYAnyScript)
lookupScriptHashIO _ Nothing = return Nothing
lookupScriptHashIO env (Just h) = do
  e <- runBlockfrostEnv env $ lookupScriptHash h
  handleBlockfrostError "lookupScriptHash" e

{-
compareCostModelText :: forall (a :: Type). (IsParamName a, Ord a) => Text -> Text -> Ordering
compareCostModelText (readParamName @a -> Just a) (readParamName -> Just b) = compare a b
compareCostModelText a b = error $ "GeniusYield.Providers.Blockfrost.compareCostModelText: Couldn't parse cost model text, received: " <> show a <> " and " <> show b
-}
