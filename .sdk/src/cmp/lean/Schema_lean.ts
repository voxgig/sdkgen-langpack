import {
  Content,
  File,
  cmp,
  optionSpec,
  optionTable,
} from '@voxgig/sdkgen'

import {
  Model,
} from '@voxgig/apidef'

import {
  leanString,
} from './utility_lean'


const CLEAN = ['active', 'keys', 'values', 'mask', 'hint', 'min']


// SdkSchema.lean: the option table, from the option records this SDK carries,
// and the redaction defaults from the option spec they assemble.
const Schema = cmp(async function Schema(props: any) {
  const ctx$ = props.ctx$
  const target = props.target

  const model: Model = ctx$.model

  const table = optionTable(model, target.name)
  const option = table.map(optionEntry).join(',\n')

  File({ name: 'SdkSchema.' + target.ext }, () => {
    Content(`-- ${model.const.Name} SDK: the option table. Generated; do not edit.

import SdkTypes

namespace SdkSchema

open SdkTypes

/-- Each option in slot order: the path a caller sets it at, the earlier paths
    a caller is refused at, and its flags. -/
def optionTable : Array OptionEntry := #[
${option}
]

/-- The defaults of the \`clean\` options, by key, as JSON. -/
def cleanSpec : String := ${leanString(JSON.stringify(cleanDefaults(model, target.name, table)))}

end SdkSchema
`)
  })
})


// Each clean option's default, read from the spec at the option's path.
function cleanDefaults(model: Model, targetname: string, table: any[]): Record<string, any> {
  const spec = optionSpec(model, targetname)
  const out: Record<string, any> = {}
  for (const key of CLEAN) {
    const path = table.find((entry: any) => 'clean.' + key === entry.id)?.path ?? 'clean.' + key
    const val = String(path).split('.')
      .reduce((node: any, k: string) => null == node ? undefined : node[k], spec)
    if (undefined !== val) out[key] = val
  }
  return out
}


// Only what differs from a blank entry is written.
function optionEntry(entry: any): string {
  const list = (vals: string[]) => '#[' + vals.map(leanString).join(', ') + ']'
  const some = (val: any) => 'some ' + leanString(String(val))
  const fields = ['id := ' + leanString(entry.id), 'slot := ' + entry.slot,
    'path := ' + leanString(entry.path), 'keys := ' + list(String(entry.path).split('.'))]
  if (null != entry.home) fields.push('home := ' + some(entry.home))
  if (0 < entry.was.length) fields.push('was := ' + list(entry.was))
  for (const flag of ['active', 'required', 'secret']) {
    if (true === entry[flag]) fields.push(flag + ' := true')
  }
  if (null != entry.retired) fields.push('retired := ' + some(entry.retired))
  if (undefined !== entry.default) fields.push('dflt := ' + some(JSON.stringify(entry.default)))
  if (null != entry.feature) fields.push('feature := ' + some(entry.feature))
  if (null != entry.key) fields.push('key := ' + some(entry.key))
  return '  { ' + fields.join(', ') + ' }'
}


export {
  Schema
}
