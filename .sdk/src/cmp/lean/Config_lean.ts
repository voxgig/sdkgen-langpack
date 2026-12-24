import {
  Content,
  File,
  cmp,
  each,
  targetFeatures,
  configDefinition,
  optionTable,
} from '@voxgig/sdkgen'

import {
  Model,
} from '@voxgig/apidef'

import {
  leanString,
} from './utility_lean'


// SdkConfig.lean: the API model as JSON, parsed by SdkRuntime into a struct
// `Value` when a client is made. The SDK is data-driven, with no per-entity code.
const Config = cmp(async function Config(props: any) {
  const ctx$ = props.ctx$
  const target = props.target

  const model: Model = ctx$.model

  const { def: configDef } = configDefinition(model, target.name)
  // Gated by the applicability tags, so this target never imports or
  // registers a feature it has no source for. One rule, one place:
  // helpers/applicability.
  const feature = targetFeatures(model, target)
  const table = optionTable(model, target.name)
  const featureConfig: any = {}
  each(feature, (f: any) => {
    const raw = f.config || {}
    const fdef: any = { ...raw }
    const placed = configDef.feature?.[f.name]?.options
    if (undefined !== placed) fdef.options = placed
    // An option the API fills through the spec keeps the feature model's default.
    for (const key of Object.values(f.spec || {}) as string[]) {
      const entry: any = table.find((e: any) => f.name === e.feature && key === e.key && e.active)
      if (null == entry) continue
      const keys = String(entry.path).split('.')
      const within = 'feature' === keys[0] && f.name === keys[1] && null != fdef.options
      setAt(within ? fdef.options : configDef.options, within ? keys.slice(2) : keys, raw.options?.[key])
    }
    featureConfig[f.name] = fdef
  })

  // The options, servers, schemes, sets and credential placement are
  // configDefinition's, as every other target's config carries them.
  const config = {
    main: { name: model.const.Name },
    feature: featureConfig,
    options: configDef.options,
    credential: configDef.credential ?? [],
    needs: configDef.needs ?? [],
    ...(null == configDef.servers ? {} : { servers: configDef.servers }),
    ...(null == configDef.schemes ? {} : { schemes: configDef.schemes }),
    ...(null == configDef.sets ? {} : { sets: configDef.sets }),
    entity: configDef.entity,
  }

  File({ name: 'SdkConfig.' + target.ext }, () => {
    Content(`-- Generated API configuration for the config-driven runtime.
-- The embedded model is parsed into a struct Value at client construction.

namespace SdkConfig

def configJson : String :=
  ${leanString(JSON.stringify(config))}

end SdkConfig
`)
  })
})


function setAt(node: any, keys: string[], val: any): void {
  for (const key of keys.slice(0, -1)) {
    if (null == node[key] || 'object' !== typeof node[key]) {
      if (undefined === val) return
      node[key] = {}
    }
    node = node[key]
  }
  if (undefined === val) delete node[keys[keys.length - 1]]
  else node[keys[keys.length - 1]] = JSON.parse(JSON.stringify(val))
}


export {
  Config
}
