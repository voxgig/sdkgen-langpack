
import {
  Content,
  File,
  cmp,
  entitySpecMap,
  optionSpec,
  optionTable,
  templateSafe,
  JSON_LANG,
} from '@voxgig/sdkgen'

import {
  Model,
} from '@voxgig/apidef'

import { LANG } from './Language_fsharp'

import { fsString, fsValue } from './utility_fsharp'


const Schema = cmp(async function Schema(props: any) {
  const ctx$ = props.ctx$
  const target = props.target
  const model: Model = ctx$.model
  const Name = model.const.Name

  const spec = (value: any) => 'readSpec ' + fsString(templateSafe(JSON_LANG, JSON.stringify(value)))

  File({ name: 'Schema.' + target.ext }, () => {
    Content(`// ${Name} SDK - what an option and an entity's data may hold. Generated from the API's
// model: do not edit by hand.

[<RequireQualifiedAccess>]
module ${Name}Sdk.SdkSchema

open System.Collections.Generic
open ${Name}Sdk
open ${Name}Sdk.Util

// Each is made once and never written to: makeOptions validates against it, and
// writes to the options alone.
let private readSpec (json: string) : Props = readJson json :?> Props

/// The spec of a client's options.
let optspec: Props =
    ${spec(optionSpec(model, target.name))}

/// The spec of each entity's data and of its requests, by the entity's name.
let entityspec: Props =
    ${spec(entitySpecMap(model, target.name) || {})}

/// Each option by its id: its slot in the table that makeOptions builds, the path
/// that a caller sets it at, and the earlier paths and form that are refused.
let option: IReadOnlyDictionary<string, OptionEntry> =
    dict
        [ ${optionTable(model, target.name).map((entry: any) =>
      `${fsString(entry.id)}, ${templateSafe(LANG, optionEntry(entry))}`).join('\n          ')} ]
    |> Dictionary
    :> IReadOnlyDictionary<string, OptionEntry>
`)
  })
})


// Names only what it sets.
function optionEntry(entry: any): string {
  const text = (name: string, value: any) => null == value ? [] : [`${name} = ${fsString(value)}`]
  const flag = (name: string, value: any) => value ? [name + ' = true'] : []
  const value = (name: string, held: any) => undefined === held ? [] : [`${name} = ${fsValue(held, 4)}`]

  return 'OptionEntry(' + [
    'Slot = ' + entry.slot,
    ...text('Path', entry.path),
    ...text('Home', entry.home),
    ...(0 === entry.was.length ? [] : [`Was = [ ${entry.was.map(fsString).join('; ')} ]`]),
    ...flag('Active', entry.active),
    ...flag('Required', entry.required),
    ...flag('Secret', entry.secret),
    ...text('Retired', entry.retired),
    ...(null == entry.earlier ? [] : [`Earlier = OptionEarlier(${[
      ...text('At', entry.earlier.at), ...text('From', entry.earlier.from),
      ...text('Code', entry.earlier.code), ...text('Text', entry.earlier.text)].join(', ')})`]),
    ...value('Default', entry.default),
    ...value('Example', entry.example),
    ...text('Feature', entry.feature),
    ...text('Key', entry.key),
    ...text('Unused', entry.unused),
  ].join(', ') + ')'
}


export {
  Schema
}
