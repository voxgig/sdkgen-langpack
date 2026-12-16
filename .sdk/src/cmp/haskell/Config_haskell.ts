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


// SdkConfig.hs: makeConfig builds the embedded API model as a struct Value;
// makeFeature(name) is the N-feature-safe factory the client uses to
// instantiate features named in the options.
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
-- debugging. Held as Text: the String the literal unpacks to is garbage as
-- soon as it is packed.
configData :: T.Text
configData = T.pack ${hsString(configJson)}

makeConfig :: IO Value
makeConfig = jsonReadText configData`
    : `makeConfig :: IO Value
makeConfig = buildCV ${formatHsValue(configDef)}`

  File({ name: 'SdkConfig.' + target.ext }, () => {

    Content(`-- Generated API configuration (make_config) and the feature factory.
-- Compiled unoptimised: near the size threshold the optimiser doubles the
-- memory the config literal takes to compile, to save a millisecond or two
-- each time the config is built.
{-# OPTIONS_GHC -O0 #-}

module SdkConfig (makeConfig, makeFeature, sharedConfig) where

import System.IO.Unsafe (unsafePerformIO)

import VoxgigStruct (Value)
${asData ? 'import qualified Data.Text as T\nimport SdkJson (jsonReadText)' :
  'import SdkHelpers (CV (..), buildCV)'}
import SdkTypes (Feature)
import qualified SdkFeatures as F
${secrets ? 'import qualified SecretsFeature\n' : ''}
${configBody}

-- | The config every client reads: built on first use, then shared, since no
-- client writes to it. makeConfig builds a copy of its own each time.
{-# NOINLINE sharedConfig #-}
sharedConfig :: Value
sharedConfig = unsafePerformIO makeConfig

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
