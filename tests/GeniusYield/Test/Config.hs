{-# LANGUAGE OverloadedStrings #-}

module GeniusYield.Test.Config (
  configTests,
) where

import System.FilePath

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import GeniusYield.GYConfig
import GeniusYield.Providers.Blockfrost (normalizeBlockfrostBaseUrl)

-- | These tests check that we can parse configs
configTests :: TestTree
configTests =
  testGroup
    "Config"
    [ testCase "core-local" $ testParseResult isNodeKupo "core-local.json"
    , testCase "core-maestro" $ testParseResult isMaestro "core-maestro.json"
    , testCase "core-blockfrost" $
        testParseResult (\cp -> isBlockfrost cp && not (isBlockfrostCustom cp)) "core-blockfrost.json"
    , testCase "core-blockfrost-custom" $
        testParseResult
          ( \case
              GYBlockfrostCustom (Confidential url) (Just (Confidential key)) ->
                url == "https://cardano-mainnet.blockfrost-m1.dmtr.host" && key == "QED"
              _ -> False
          )
          "core-blockfrost-custom.json"
    , testCase "core-blockfrost-custom-no-key" $
        testParseResult
          ( \case
              GYBlockfrostCustom (Confidential url) Nothing ->
                url == "http://localhost:3000"
              _ -> False
          )
          "core-blockfrost-custom-no-key.json"
    , testCase "normalizeBlockfrostBaseUrl" $ do
        normalizeBlockfrostBaseUrl "https://cardano-mainnet.blockfrost-m1.dmtr.host"
          @?= "https://cardano-mainnet.blockfrost-m1.dmtr.host"
        normalizeBlockfrostBaseUrl "https://cardano-mainnet.blockfrost-m1.dmtr.host/"
          @?= "https://cardano-mainnet.blockfrost-m1.dmtr.host"
        normalizeBlockfrostBaseUrl "https://cardano-mainnet.blockfrost-m1.dmtr.host/api/v0"
          @?= "https://cardano-mainnet.blockfrost-m1.dmtr.host"
        normalizeBlockfrostBaseUrl "  http://localhost:3000/api/v0/  "
          @?= "http://localhost:3000"
    ]

testParseResult :: (GYCoreProviderInfo -> Bool) -> FilePath -> IO ()
testParseResult expectation filePath =
  coreProviderIO (mockConfigDir </> filePath) >>= assertBool "parses as expected" . expectation

mockConfigDir :: FilePath
mockConfigDir = "tests/mock-configs"
