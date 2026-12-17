import {
  Content,
  File,
  cmp,
  fact,
  optionTable,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { formatHsValue, hsString } from './utility_haskell'


// SdkSchema.hs: the client option spec, from `main.kit.optspec`, and the
// option table. The feature half of the spec is open here: makeOptions
// refuses a key a feature's model does not declare, and checks each value the
// feature's `optspec` types.
const Schema = cmp(function Schema(props: any) {
  const { target, ctx$: { model } } = props

  const table = optionTable(model, target.name)
  const featureAt = String(table.find((entry: any) => 'feature' === entry.id)?.path ?? 'feature')

  const optspec = JSON.parse(JSON.stringify(getModelPath(model, `main.${KIT}.optspec`,
    { required: false, only_active: false }) || {}))
  place(optspec, featureAt.split('.'), { '`$CHILD`': { '`$OPEN`': true, active: false } })

  File({ name: 'SdkSchema.' + target.ext }, () => {
    Content(`-- ${model.const.Name} ${fact(target, 'title')} SDK: the client option spec and
-- table. Generated; do not edit.
--
-- From the model's \`main.kit.optspec\`, which makeOptions validates the
-- options against, and its option records, one entry each in slot order.

module SdkSchema (optSpec, optionTable) where

import VoxgigStruct (Value)
import SdkHelpers (CV (..), OptionEntry (..), blankOption, buildCV)

optSpec :: IO Value
optSpec = buildCV ${formatHsValue(optspec)}

optionTable :: [OptionEntry]
optionTable =
${table.map((entry: any, i: number) => (0 === i ? '  [ ' : '  , ') + optionEntry(entry)).join('\n')}
  ]
`)
  })
})


// Only what differs from a blank entry is written.
function optionEntry(entry: any): string {
  const list = (vals: string[]) => '[' + vals.map(hsString).join(', ') + ']'
  const just = (val: any) => 'Just ' + hsString(String(val))
  const fields = ['oeId = ' + hsString(entry.id), 'oeSlot = ' + entry.slot,
    'oePath = ' + hsString(entry.path), 'oeKeys = ' + list(String(entry.path).split('.'))]
  if (null != entry.home) fields.push('oeHome = ' + just(entry.home))
  if (0 < entry.was.length) fields.push('oeWas = ' + list(entry.was))
  for (const flag of ['active', 'required', 'secret']) {
    if (true === entry[flag]) fields.push('oe' + flag[0].toUpperCase() + flag.slice(1) + ' = True')
  }
  if (null != entry.retired) fields.push('oeRetired = ' + just(entry.retired))
  if (undefined !== entry.default) fields.push('oeDefault = Just ' + formatHsValue(entry.default))
  if (null != entry.feature) fields.push('oeFeature = ' + just(entry.feature))
  if (null != entry.key) fields.push('oeKey = ' + just(entry.key))
  return 'blankOption { ' + fields.join(', ') + ' }'
}


function place(node: any, keys: string[], val: any): void {
  for (const key of keys.slice(0, -1)) {
    node = node[key] = null != node[key] && 'object' === typeof node[key] ? node[key] : {}
  }
  node[keys[keys.length - 1]] = val
}


export {
  Schema
}
