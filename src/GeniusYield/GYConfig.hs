{-# LANGUAGE TemplateHaskell #-}

{- |
Module      : GeniusYield.GYConfig
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.GYConfig (
  GYCoreConfig (..),
  Confidential (..),
  GYCoreProviderInfo (..),
  withCfgProviders,
  coreConfigIO,
  coreProviderIO,
  findMaestroTokenAndNetId,
  isNodeKupo,
  isMaestro,
  isBlockfrost,
  isBlockfrostCustom,
) where

import Control.Exception (SomeException, bracket, try)
import Data.Aeson qualified as Aeson
import Data.Aeson.TH
import Data.Aeson.Types
import Data.ByteString.Lazy qualified as LBS
import Data.Char (toLower)
import Data.Text qualified as Text
import Data.Time (
  NominalDiffTime,
  diffUTCTime,
  getCurrentTime,
 )

import Cardano.Api qualified as Api

import GeniusYield.Imports
import GeniusYield.Providers.Blockfrost qualified as Blockfrost

-- import qualified GeniusYield.Providers.CachedQueryUTxOs as CachedQuery
import GeniusYield.Providers.Kupo qualified as KupoApi
import GeniusYield.Providers.Maestro qualified as MaestroApi
import GeniusYield.Providers.Node (nodeGetDRepState, nodeGetDRepsState, nodeStakeAddressInfo)
import GeniusYield.Providers.Node qualified as Node
import GeniusYield.ReadJSON (readJSON)
import GeniusYield.Types

-- | How many seconds to keep slots cached, before refetching the data.
slotCachingTime :: NominalDiffTime
slotCachingTime = 5

-- | Newtype with a custom show instance that prevents showing the contained data.
newtype Confidential a = Confidential a
  deriving newtype (Eq, Ord, FromJSON, ToJSON)

instance Show (Confidential a) where
  showsPrec _ _ = showString "<Confidential>"

{- |
The supported providers. The options are:

- Local node.socket alongside Kupo
- Maestro blockchain API, provided its API token
- Blockfrost API, provided its API key
- Custom Blockfrost-compatible instance (e.g. Demeter, self-hosted Dolos, or Blockfrost RYO), provided its base URL and optional API key.

In JSON format, this essentially corresponds to:

= { socketPath: FilePath, kupoUrl: string }
| { maestroToken: string, turboSubmit: boolean }
| { blockfrostKey: string }
| { blockfrostUrl: string, blockfrostKey?: string }

The constructor tags don't need to appear in the JSON.
-}
data GYCoreProviderInfo
  = GYNodeKupo {cpiSocketPath :: !FilePath, cpiKupoUrl :: !Text}
  | GYMaestro {cpiMaestroToken :: !(Confidential Text), cpiTurboSubmit :: !(Maybe Bool)}
  | GYBlockfrost {cpiBlockfrostKey :: !(Confidential Text)}
  | GYBlockfrostCustom {cpiBlockfrostUrl :: !(Confidential Text), cpiBlockfrostCustomKey :: !(Maybe (Confidential Text))}
  deriving stock Show

instance FromJSON GYCoreProviderInfo where
  parseJSON = withObject "GYCoreProviderInfo" $ \o -> do
    mSocketPath <- o .:? "socketPath"
    mMaestroToken <- o .:? "maestroToken"
    mBlockfrostUrl <- o .:? "blockfrostUrl"
    mBlockfrostKey <- o .:? "blockfrostKey"
    case (mSocketPath, mMaestroToken, mBlockfrostUrl, mBlockfrostKey) of
      (Just path, _, _, _) ->
        GYNodeKupo path <$> o .: "kupoUrl"
      (Nothing, Just token, _, _) ->
        GYMaestro token <$> o .:? "turboSubmit"
      (Nothing, Nothing, Just bfUrl, mKey) ->
        pure $ GYBlockfrostCustom bfUrl mKey
      (Nothing, Nothing, Nothing, Just bfKey) ->
        pure $ GYBlockfrost bfKey
      _ ->
        fail "Invalid coreProvider: expected socketPath+kupoUrl, maestroToken, blockfrostUrl (+ optional blockfrostKey), or blockfrostKey"

coreProviderIO :: FilePath -> IO GYCoreProviderInfo
coreProviderIO = readJSON

isNodeKupo :: GYCoreProviderInfo -> Bool
isNodeKupo GYNodeKupo {} = True
isNodeKupo _ = False

isMaestro :: GYCoreProviderInfo -> Bool
isMaestro GYMaestro {} = True
isMaestro _ = False

isBlockfrost :: GYCoreProviderInfo -> Bool
isBlockfrost GYBlockfrost {} = True
isBlockfrost GYBlockfrostCustom {} = True
isBlockfrost _ = False

isBlockfrostCustom :: GYCoreProviderInfo -> Bool
isBlockfrostCustom GYBlockfrostCustom {} = True
isBlockfrostCustom _ = False

findMaestroTokenAndNetId :: [GYCoreConfig] -> IO (Text, GYNetworkId)
findMaestroTokenAndNetId configs = do
  let config = find (isMaestro . cfgCoreProvider) configs
  case config of
    Nothing -> throwIO $ userError "Missing Maestro Configuration"
    Just conf -> do
      let netId = cfgNetworkId conf
      case cfgCoreProvider conf of
        GYMaestro (Confidential token) _ -> return (token, netId)
        _ -> throwIO $ userError "Missing Maestro Token"

{- |
The config to initialize the GY framework with.
Should include information on the providers to use, as well as the network id.

In JSON format, this essentially corresponds to:

= { coreProvider: GYCoreProviderInfo, networkId: NetworkId, logging: [GYLogScribeConfig], utxoCacheEnable: boolean }
-}
data GYCoreConfig = GYCoreConfig
  { cfgCoreProvider :: !GYCoreProviderInfo
  , cfgNetworkId :: !GYNetworkId
  , cfgLogging :: ![GYLogScribeConfig]
  -- ^ List of scribes to register.
  , cfgLogTiming :: !(Maybe Bool)
  -- ^ Optional switch to enable timing and logging of requests sent to provider.
  }
  -- , cfgUtxoCacheEnable :: !Bool

  deriving stock Show

$( deriveFromJSON
     defaultOptions
       { fieldLabelModifier = \fldName -> case drop 3 fldName of x : xs -> toLower x : xs; [] -> []
       }
     ''GYCoreConfig
 )

coreConfigIO :: FilePath -> IO GYCoreConfig
coreConfigIO file = do
  bs <- LBS.readFile file
  case Aeson.eitherDecode' bs of
    Left err -> throwIO $ userError err
    Right cfg -> pure cfg

nodeConnectInfo :: FilePath -> GYNetworkId -> Api.LocalNodeConnectInfo
nodeConnectInfo path netId = Node.networkIdToLocalNodeConnectInfo netId path

withCfgProviders :: GYCoreConfig -> GYLogNamespace -> (GYProviders -> IO a) -> IO a
withCfgProviders
  GYCoreConfig
    { cfgCoreProvider
    , cfgNetworkId
    , cfgLogging
    , cfgLogTiming
    }
  ns
  f =
    do
      (gyGetParameters, gySlotActions', gyQueryUTxO', gyLookupDatum, gySubmitTx, gyAwaitTxConfirmed, gyGetStakeAddressInfo, gyGetDRepState, gyGetDRepsState, gyGetStakePools) <- case cfgCoreProvider of
        GYNodeKupo path kupoUrl -> do
          let info = nodeConnectInfo path cfgNetworkId
          kEnv <- KupoApi.newKupoApiEnv $ Text.unpack kupoUrl
          nodeSlotActions <- makeSlotActions slotCachingTime $ Node.nodeGetSlotOfCurrentBlock info
          nodeGetParams <- Node.nodeGetParameters info
          pure
            ( nodeGetParams
            , nodeSlotActions
            , KupoApi.kupoQueryUtxo kEnv
            , KupoApi.kupoLookupDatum kEnv
            , Node.nodeSubmitTx info
            , KupoApi.kupoAwaitTxConfirmed kEnv
            , nodeStakeAddressInfo info
            , nodeGetDRepState info
            , nodeGetDRepsState info
            , Node.nodeStakePools info
            )
        GYMaestro (Confidential apiToken) turboSubmit -> do
          maestroApiEnv <- MaestroApi.networkIdToMaestroEnv apiToken cfgNetworkId
          maestroSlotActions <- makeSlotActions slotCachingTime $ MaestroApi.maestroGetSlotOfCurrentBlock maestroApiEnv
          maestroGetParams <-
            makeGetParameters
              (MaestroApi.maestroProtocolParams maestroApiEnv)
              (MaestroApi.maestroSystemStart maestroApiEnv)
              (MaestroApi.maestroEraHistory maestroApiEnv)
              (MaestroApi.maestroGetSlotOfCurrentBlock maestroApiEnv)
          pure
            ( maestroGetParams
            , maestroSlotActions
            , MaestroApi.maestroQueryUtxo maestroApiEnv
            , MaestroApi.maestroLookupDatum maestroApiEnv
            , MaestroApi.maestroSubmitTx (Just True == turboSubmit) maestroApiEnv
            , MaestroApi.maestroAwaitTxConfirmed maestroApiEnv
            , MaestroApi.maestroStakeAddressInfo maestroApiEnv
            , const (pure Nothing) -- Maestro does not support DRep state
            , const (pure mempty) -- Maestro does not support DReps state
            , MaestroApi.maestroStakePools maestroApiEnv
            )
        GYBlockfrost (Confidential key) ->
          Blockfrost.newBlockfrostEnv cfgNetworkId key >>= resolveBlockfrostEnv
        GYBlockfrostCustom (Confidential url) mKey ->
          Blockfrost.newCustomBlockfrostEnv url (coerce <$> mKey) >>= resolveBlockfrostEnv

      bracket (mkLogEnv ns cfgLogging) closeScribes $ \logEnv -> do
        let gyLog' =
              GYLogConfiguration
                { cfgLogNamespace = mempty
                , cfgLogContexts = mempty
                , cfgLogDirector = Left logEnv
                }
        (gyQueryUTxO, gySlotActions) <-
          {-if cfgUtxoCacheEnable
          then do
              (gyQueryUTxO, purgeCache) <- CachedQuery.makeCachedQueryUTxO gyQueryUTxO' gyLog'
              -- waiting for the next block will purge the utxo cache.
              let gySlotActions = gySlotActions' { gyWaitForNextBlock' = purgeCache >> gyWaitForNextBlock' gySlotActions'}
              pure (gyQueryUTxO, gySlotActions, f)
          else -} pure (gyQueryUTxO', gySlotActions')
        let f' =
              maybe
                f
                ( \case
                    True -> f . logTiming
                    False -> f
                )
                cfgLogTiming
        e <- try $ f' GYProviders {..}
        case e of
          Right a -> pure a
          Left (err :: SomeException) -> do
            logRun gyLog' GYError ((printf "ERROR: %s" $ show err) :: String)
            throwIO err
   where
    resolveBlockfrostEnv env = do
      blockfrostSlotActions <- makeSlotActions slotCachingTime $ Blockfrost.blockfrostGetSlotOfCurrentBlockEnv env
      blockfrostGetParams <-
        makeGetParameters
          (Blockfrost.blockfrostProtocolParamsEnv env)
          (Blockfrost.blockfrostSystemStartEnv env)
          (Blockfrost.blockfrostEraHistoryEnv env)
          (Blockfrost.blockfrostGetSlotOfCurrentBlockEnv env)
      pure
        ( blockfrostGetParams
        , blockfrostSlotActions
        , Blockfrost.blockfrostQueryUtxoEnv env
        , Blockfrost.blockfrostLookupDatumEnv env
        , Blockfrost.blockfrostSubmitTxEnv env
        , Blockfrost.blockfrostAwaitTxConfirmedEnv env
        , Blockfrost.blockfrostStakeAddressInfoEnv env
        , const (pure Nothing) -- "Blockfrost provider does not support DRep state"
        , const (pure mempty) -- "Blockfrost provider does not support DReps state"
        , Blockfrost.blockfrostStakePoolsEnv env
        )

logTiming :: GYProviders -> GYProviders
logTiming providers@GYProviders {..} =
  GYProviders
    { gyLookupDatum = gyLookupDatum'
    , gySubmitTx = gySubmitTx'
    , gyAwaitTxConfirmed = gyAwaitTxConfirmed'
    , gySlotActions = gySlotActions'
    , gyGetParameters = gyGetParameters'
    , gyQueryUTxO = gyQueryUTxO'
    , gyGetStakeAddressInfo = gyGetStakeAddressInfo'
    , gyGetDRepState = gyGetDRepState'
    , gyGetDRepsState = gyGetDRepsState'
    , gyLog' = gyLog'
    , gyGetStakePools = gyGetStakePools'
    }
 where
  wrap :: String -> IO a -> IO a
  wrap msg m = do
    (!a, !t) <- duration m
    gyLog providers "" GYDebug $ msg <> " took " <> show t
    pure a

  gyLookupDatum' :: GYLookupDatum
  gyLookupDatum' = wrap "gyLookupDatum" . gyLookupDatum

  gySubmitTx' :: GYSubmitTx
  gySubmitTx' = wrap "gySubmitTx" . gySubmitTx

  gyAwaitTxConfirmed' :: GYAwaitTx
  gyAwaitTxConfirmed' p = wrap "gyAwaitTxConfirmed" . gyAwaitTxConfirmed p

  gySlotActions' :: GYSlotActions
  gySlotActions' =
    GYSlotActions
      { gyGetSlotOfCurrentBlock' = wrap "gyGetSlotOfCurrentBlock" $ gyGetSlotOfCurrentBlock providers
      , gyWaitForNextBlock' = wrap "gyWaitForNextBlock" $ gyWaitForNextBlock providers
      , gyWaitUntilSlot' = wrap "gyWaitUntilSlot" . gyWaitUntilSlot providers
      }

  gyGetParameters' :: GYGetParameters
  gyGetParameters' =
    GYGetParameters
      { gyGetProtocolParameters' = wrap "gyGetProtocolParameters" $ gyGetProtocolParameters providers
      , gyGetSystemStart' = wrap "gyGetSystemStart" $ gyGetSystemStart providers
      , gyGetEraHistory' = wrap "gyGetEraHistory" $ gyGetEraHistory providers
      , gyGetSlotConfig' = wrap "gyGetSlotConfig" $ gyGetSlotConfig providers
      }

  gyGetStakePools' = wrap "gyGetStakePools" gyGetStakePools

  gyQueryUTxO' :: GYQueryUTxO
  gyQueryUTxO' =
    GYQueryUTxO
      { gyQueryUtxosAtTxOutRefs' = wrap "gyQueryUtxosAtTxOutRefs" . gyQueryUtxosAtTxOutRefs providers
      , gyQueryUtxosAtTxOutRefsWithDatums' = case gyQueryUtxosAtTxOutRefsWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ wrap "gyQueryUtxosAtTxOutRefsWithDatums" . q
      , gyQueryUtxoAtTxOutRef' = wrap "gyQueryUtxoAtTxOutRef" . gyQueryUtxoAtTxOutRef providers
      , gyQueryUtxoRefsAtAddress' = wrap "gyQueryUtxoRefsAtAddress" . gyQueryUtxoRefsAtAddress providers
      , gyQueryUtxosAtAddress' = \addr mac -> wrap "gyQueryUtxosAtAddress'" $ gyQueryUtxosAtAddress providers addr mac
      , gyQueryUtxosAtAddressWithDatums' = case gyQueryUtxosAtAddressWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ \addr mac -> wrap "gyQueryUtxosAtAddressWithDatums'" $ q addr mac
      , gyQueryUtxosAtAddresses' = wrap "gyQueryUtxosAtAddresses" . gyQueryUtxosAtAddresses providers
      , gyQueryUtxosAtAddressesWithDatums' = case gyQueryUtxosAtAddressesWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ wrap "gyQueryUtxosAtAddressesWithDatums" . q
      , gyQueryUtxosAtPaymentCredential' = \cred -> wrap "gyQueryUtxosAtPaymentCredential" . gyQueryUtxosAtPaymentCredential providers cred
      , gyQueryUtxosAtPaymentCredWithDatums' = case gyQueryUtxosAtPaymentCredWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ \cred mac -> wrap "gyQueryUtxosAtPaymentCredWithDatums" $ q cred mac
      , gyQueryUtxosAtPaymentCredentials' = wrap "gyQueryUtxosAtPaymentCredentials" . gyQueryUtxosAtPaymentCredentials providers
      , gyQueryUtxosAtPaymentCredsWithDatums' = case gyQueryUtxosAtPaymentCredsWithDatums' gyQueryUTxO of
          Nothing -> Nothing
          Just q -> Just $ wrap "gyQueryUtxosAtPaymentCredsWithDatums" . q
      }

  gyGetStakeAddressInfo' :: GYStakeAddress -> IO (Maybe GYStakeAddressInfo)
  gyGetStakeAddressInfo' = wrap "gyGetStakeAddressInfo" . gyGetStakeAddressInfo

  gyGetDRepState' :: GYCredential 'GYKeyRoleDRep -> IO (Maybe GYDRepState)
  gyGetDRepState' = wrap "gyGetDRepState" . gyGetDRepState

  gyGetDRepsState' :: Set (GYCredential 'GYKeyRoleDRep) -> IO (Map (GYCredential 'GYKeyRoleDRep) (Maybe GYDRepState))
  gyGetDRepsState' = wrap "gyGetDRepsState" . gyGetDRepsState

duration :: IO a -> IO (a, NominalDiffTime)
duration m = do
  start <- getCurrentTime
  a <- m
  end <- getCurrentTime
  pure (a, end `diffUTCTime` start)
