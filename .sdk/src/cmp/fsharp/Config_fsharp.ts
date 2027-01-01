
import {
  Content,
  File,
  cmp,
  configDefinition,
  configReprSetting,
  each,
  isConfigData,
  targetFeatures,
  templateSafe,
  JSON_LANG,
} from '@voxgig/sdkgen'

import {
  Model,
  nom,
} from '@voxgig/apidef'

import { LANG } from './Language_fsharp'

import { fsString, fsValue } from './utility_fsharp'


// The compiler takes far longer over a nested list than over the same text.
const DATA_THRESHOLD = 8 * 1024


const Config = cmp(async function Config(props: any) {
  const ctx$ = props.ctx$
  const target = props.target
  const model: Model = ctx$.model
  const Name = model.const.Name

  const features: any[] = each(targetFeatures(model, target)).filter((f: any) => 'base' !== f.name)

  const { def, json } = configDefinition(model, target.name)
  const text = templateSafe(JSON_LANG, json)
  const asData = isConfigData(text, configReprSetting(model), DATA_THRESHOLD)

  File({ name: 'Config.' + target.ext }, () => {
    Content(`// ${Name} SDK - what the API's model configures, and the features by name. Generated
// from the model: do not edit by hand.

[<RequireQualifiedAccess>]
module ${Name}Sdk.SdkConfig

open ${Name}Sdk
open ${Name}Sdk.Feature
${asData ? `open ${Name}Sdk.Util
` : ''}
/// The configuration: a new one for each call.
let makeConfig () : Props =
    ${asData ? `readJson ${fsString(text)} :?> Props` : templateSafe(LANG, fsValue(def, 1))}

let private shared = lazy (makeConfig ())

/// One for the process, made on first use. No one may write to it.
let sharedConfig () : Props = shared.Value

/// The plugins of a feature that the model switches on.
let featurePlugins (name: string) : obj list =
    match name with
${features.map((f: any) => [f.name, pluginNames(f)]).filter(([, plugins]: any) => 0 < plugins.length)
        .map(([name, plugins]: any) => `    | ${fsString(name)} -> [ ${plugins.join('; ')} ]
`).join('')}    | _ -> []

let makeFeature (name: string) : BaseFeature =
    match name with
${features.map((f: any) => `    | ${fsString(f.name)} -> ${nom(f, 'Name')}Feature()
`).join('')}    | _ -> BaseFeature()
`)
  })
})


// Only the active plugins: the source of any other is not in this SDK.
function pluginNames(feature: any): string[] {
  return each(feature.plugin).filter((plugin: any) => true === plugin.active)
    .flatMap((plugin: any) => Object.keys(plugin.def?.fsharp || {})).sort()
}


export {
  Config
}
