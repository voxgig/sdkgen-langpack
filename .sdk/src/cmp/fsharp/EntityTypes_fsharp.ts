
import {
  cmp, each,
  File, Content,
  canonToType, opTypeName, opTypeShape, warnEntityTypeCollisions, deriveEntityNames,
  omittedMembers,
} from '@voxgig/sdkgen'

import type { OmittedMembers } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { LANG, fsharpField } from './Language_fsharp'
import { OPERATIONS } from './EntityOperation_fsharp'


const EntityTypes = cmp(function EntityTypes(props: any) {
  const { model, log } = props.ctx$
  const { target } = props

  // Inactive entities too, as the other targets' typed models have them.
  const entity = getModelPath(model, `main.${KIT}.entity`, { only_active: false, required: false })
  warnEntityTypeCollisions(entity, log, LANG)

  const omitted = omittedMembers(log, LANG.name, 'F# has no way to write their names')

  File({ name: model.const.Name + 'Types.' + target.ext }, () => {
    Content(`/// The shapes of each entity's record, and of what each operation takes, by the
/// API's definition. Generated from the API's model: do not edit by hand.
///
/// They are for reading, and for typing a program's own values: an operation takes
/// pairs, and an entity's Data is a map, whose names are those of the fields here.
namespace ${model.const.Name}Sdk.Types

open ${model.const.Name}Sdk
`)

    deriveEntityNames(entity).forEach((ent: any) => {
      const fields = (ent.fields ? each(ent.fields) : []).filter((f: any) => f.a !== false)
      record(ent.Name, fields.map((f: any) => ({ name: f.n, type: f.t, optional: false === f.r })), omitted)

      OPERATIONS.filter((opname) => null != ent.op?.[opname]).forEach((opname) => {
        record(opTypeName(ent.Name, opname), opTypeShape(ent, opname).items, omitted)
      })
    })
  })

  omitted.report()
})


function record(typeName: string, items: any[], omitted: OmittedMembers): void {
  const held = items.filter((it: any) => null != it?.name)
  const left = held.filter((it: any) => null == fsharpField(it.name))
  left.forEach((it: any) => omitted.skip(typeName, it.name))

  const members = held.filter((it: any) => !left.includes(it)).map((it: any) =>
    `${fsharpField(it.name)}: ${canonToType(it.type, LANG)}${it.optional ? ' option' : ''}`)

  Content('\n' + (0 === left.length ? '' :
    `// It also has ${left.map((it: any) => JSON.stringify(it.name)).join(', ')}, which no F# name can be.\n`))

  // A record of F# has a field at least.
  Content(0 === members.length ? `type ${typeName} = ${typeName}
` : `[<NoComparison>]
type ${typeName} =
    { ${members.join('\n      ')} }
`)
}


export {
  EntityTypes,
}
