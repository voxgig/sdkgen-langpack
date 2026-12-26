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


// SdkSchema.lean: the option spec and the option table, from the option
// records this SDK carries.
const Schema = cmp(async function Schema(props: any) {
  const ctx$ = props.ctx$
  const target = props.target

  const model: Model = ctx$.model

  const option = optionTable(model, target.name).map(optionEntry).join(',\n')
  const optspec = optionSpec(model, target.name)

  File({ name: 'SdkSchema.' + target.ext }, () => {
    Content(`-- ${model.const.Name} SDK: the option spec and table. Generated; do not edit.

import SdkTypes

namespace SdkSchema

open SdkTypes

/-- The spec makeOptions validates a client's options against, as JSON. -/
def optSpecJson : String :=
  ${leanString(JSON.stringify(optspec))}

/-- Each option in slot order: the path a caller sets it at, the earlier paths
    a caller is refused at, and its flags. -/
def optionTable : Array OptionEntry := #[
${option}
]

end SdkSchema
`)
  })
})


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
  if (null != entry.earlier) fields.push('earlier := some { ' +
    [['path', 'at'], ['kind', 'from'], ['code', 'code'], ['text', 'text']]
      .map(([field, key]) => field + ' := ' + leanString(String(entry.earlier[key]))).join(', ') + ' }')
  if (null != entry.unused) fields.push('unused := ' + some(entry.unused))
  if (undefined !== entry.default) fields.push('dflt := ' + some(JSON.stringify(entry.default)))
  if (undefined !== entry.example) fields.push('sample := ' + some(JSON.stringify(entry.example)))
  if (null != entry.feature) fields.push('feature := ' + some(entry.feature))
  if (null != entry.key) fields.push('key := ' + some(entry.key))
  return '  { ' + fields.join(', ') + ' }'
}


export {
  Schema
}
