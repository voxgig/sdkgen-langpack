import {
  Content,
  File,
  cmp,
  fact,
  optionSpec,
  optionTable,
} from '@voxgig/sdkgen'

import { formatHsValue, hsString } from './utility_haskell'


// SdkSchema.hs: the client option spec and the option table, from the option
// records.
const Schema = cmp(function Schema(props: any) {
  const { target, ctx$: { model } } = props

  const table = optionTable(model, target.name)
  const optspec = optionSpec(model, target.name)

  File({ name: 'SdkSchema.' + target.ext }, () => {
    Content(`-- ${model.const.Name} ${fact(target, 'title')} SDK: the client option spec and
-- table. Generated; do not edit.
--
-- From the model's option records: makeOptions validates the options against
-- the spec, and builds the table each option is read from, one entry each in
-- slot order.

module SdkSchema (optSpec, optionTable) where

import VoxgigStruct (Value)
import SdkHelpers (CV (..), OptionEarlier (..), OptionEntry (..), blankOption, buildCV)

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
  if (null != entry.earlier) fields.push('oeEarlier = Just (OptionEarlier ' +
    ['at', 'from', 'code', 'text'].map((key) => hsString(entry.earlier[key])).join(' ') + ')')
  if (null != entry.unused) fields.push('oeUnused = ' + just(entry.unused))
  if (undefined !== entry.default) fields.push('oeDefault = Just ' + formatHsValue(entry.default))
  if (undefined !== entry.example) fields.push('oeExample = Just ' + formatHsValue(entry.example))
  if (null != entry.feature) fields.push('oeFeature = ' + just(entry.feature))
  if (null != entry.key) fields.push('oeKey = ' + just(entry.key))
  return 'blankOption { ' + fields.join(', ') + ' }'
}


export {
  Schema
}
