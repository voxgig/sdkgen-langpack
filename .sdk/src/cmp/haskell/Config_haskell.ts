import {
  Content,
  File,
  cmp,
  configDefinition,
  configReprSetting,
  isConfigData,
} from '@voxgig/sdkgen'


import {
  Model,
} from '@voxgig/apidef'


import {
  formatHsValue,
  hsSecrets,
  hsString,
} from './utility_haskell'


// The full set of feature constructors in SdkFeatures (name -> <name>Feature).
const FEATURE_NAMES = [
  'log', 'test', 'retry', 'timeout', 'ratelimit', 'cache', 'idempotency',
  'paging', 'streaming', 'proxy', 'telemetry', 'metrics', 'debug', 'audit',
  'clienttrack', 'rbac', 'netsim', 'cost',
]


// SdkConfig.hs: makeConfig gives the embedded API model as a struct Value,
// built once a process; makeFeature(name) is the N-feature-safe factory the
// client uses to instantiate features named in the options.
const Config = cmp(async function Config(props: any) {
  const ctx$ = props.ctx$
  const target = props.target

  const model: Model = ctx$.model

  // The same config as an OBJECT, built by the shared helper so this target's
  // literal and the data that replaces it above the threshold are the same
  // config by construction. The JSON is what the threshold is measured on -
  // emitted source size varies by language, the model does not.
  const { def: configDef, json: configJson } = configDefinition(model, target.name)
  const secrets = hsSecrets(model, target).active
  const asData = isConfigData(configJson, configReprSetting(model))

  const configBody = asData
    ? `-- THE API MODEL, EMBEDDED AS DATA (sdkgen rung L1).
--
-- Emitted only above a size threshold, or when \`main.kit.config.repr\` pins
-- it: for a small model the CV literal is smaller and far easier to read when
-- debugging.
configData :: T.Text
configData = T.pack ${hsString(configJson)}

buildConfig :: IO Value
buildConfig = jsonRead configData`
    : `buildConfig :: IO Value
buildConfig = buildCV ${formatHsValue(configDef)}`

  File({ name: 'SdkConfig.' + target.ext }, () => {

    Content(`{-# OPTIONS_GHC -O0 #-}
-- Generated API configuration (make_config) and the feature factory.
--
-- Compiled unoptimised: a constant read once gains nothing from the
-- optimiser, whose memory grows with the config.

module SdkConfig (makeConfig, makeFeature) where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import System.IO.Unsafe (unsafePerformIO)

import VoxgigStruct (Value)
${asData ? 'import qualified Data.Text as T\n' : ''}import ${asData ? 'SdkJson (jsonRead)' : 'SdkHelpers (CV (..), buildCV)'}
import SdkTypes (Feature)
import qualified SdkFeatures as F
${secrets ? 'import qualified SecretsFeature\n' : ''}
-- The config every client in this process reads: built on first use and
-- shared after. Nothing writes into it; a client changes copies of its own.
makeConfig :: IO Value
makeConfig = do
  held <- readIORef sharedConfig
  case held of
    Just config -> pure config
    Nothing -> do
      config <- buildConfig
      atomicModifyIORef' sharedConfig $ \\now -> case now of
        Just first -> (now, first)
        Nothing -> (Just config, config)

{-# NOINLINE sharedConfig #-}
sharedConfig :: IORef (Maybe Value)
sharedConfig = unsafePerformIO (newIORef Nothing)

${configBody}

makeFeature :: String -> IO Feature
makeFeature name = case name of
`)

    for (const fname of FEATURE_NAMES) {
      Content(`  "${fname}" -> F.${fname}Feature\n`)
    }

    if (secrets) {
      Content(`  "secrets" -> SecretsFeature.secretsFeature\n`)
    }

    Content(`  _ -> F.baseFeature\n`)
  })
})


export {
  Config
}
