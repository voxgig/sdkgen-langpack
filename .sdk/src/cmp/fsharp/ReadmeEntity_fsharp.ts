import {
  cmp, each, Content, ReadmeEntityActions, ReadmeEntityFiles, entityIdField, entityOps,
  entitySlots, fact, matchExampleItems, requestExampleItems, requiredItems,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { fsharpAccessor } from './Language_fsharp'
import { fileLang } from './fileexample_fsharp'
import { declarePlugins } from './plugins_fsharp'
import {
  fenced, fsPairCall, fsPairLet, opHead, printed, typeCell, typed, varOf,
} from './readme_fsharp'


const OPERATIONS: Record<string, [string, string]> = {
  load: ['Load(?reqmatch)', 'Load the record that the match names.'],
  list: ['List(?reqmatch)', 'List records, those of the match where one is given.'],
  create: ['Create(reqdata)', 'Create a record with the data given.'],
  update: ['Update(reqdata)', 'Replace a record.'],
  patch: ['Patch(reqdata)', 'Change part of a record.'],
  remove: ['Remove(?reqmatch)', 'Remove the record that the match names.'],
}


const ReadmeEntity = cmp(function ReadmeEntity(props: any) {
  const { target, ctx$: { model } } = props
  const kit = model.main[KIT]
  const entities: any[] = each(getModelPath(model, `main.${KIT}.entity`))
    .filter((one: any) => false !== one.active)
  if (0 === entities.length) {
    return
  }
  declarePlugins(model)

  Content(`

## Entities

`)

  // A README shows the files of one entity: the first that has a slot.
  const filer = entities.find((one: any) => 0 < entitySlots(one).length)

  entities.forEach((entity: any) => {
    const ops = entityOps(entity)
    const fields: any[] = Object.values(entity.fields || {})
    const idF = entityIdField(entity)
    const own = varOf(entity)
    const desc = fact(entity, 'desc').inline

    Content(`
### ${entity.Name}

${desc ? desc + '\n\n' : ''}Create one: \`let ${own} = client.${fsharpAccessor(entity.Name)}()\`

`)

    if (0 < ops.length) {
      Content(`#### Operations

| Method | Description |
| --- | --- |
${ops.filter((op: string) => OPERATIONS[op]).map((op: string) =>
    `| \`${OPERATIONS[op][0]}\` | ${OPERATIONS[op][1]} |\n`).join('')}
`)
    }

    ReadmeEntityActions({ entity })

    if (0 < fields.length) {
      Content(`#### Fields

| Field | Type | Description |
| --- | --- | --- |
${each(fields).map((field: any) => `| \`${field.n}\` | \`${typeCell(field.t)}\` | ` +
    `${fact(kit, 'field')[entity.name]?.[field.n]?.desc.cell ?? ''} |\n`).join('')}
`)
    }

    if (ops.includes('load')) {
      const isOwn = (item: any) => Number(item.name === idF)
      const match = [...matchExampleItems(entity, 'load', idF)]
        .sort((a: any, b: any) => isOwn(b) - isOwn(a))
        .map((item: any): [string, string] =>
          [item.name, typed(item.type, item.name === idF ? entity.name + '_id' : item.name)])
      Content(`#### Example: Load

${fenced(fsPairLet(own, opHead(entity, 'load'), 0 === match.length ? null : match))}`)
    }

    if (ops.includes('list')) {
      const match = requiredItems(entity, 'list').map((item: any): [string, string] =>
        [item.name, typed(item.type)])
      Content(`#### Example: List

${fenced(`for ${own} in ${fsPairCall(opHead(entity, 'list'), 0 === match.length ? null : match)} do\n` +
    `    ${printed(own)}`)}`)
    }

    if (ops.includes('create')) {
      const given = requestExampleItems(entity, 'create').filter((item: any) => !item.optional)
        .map((item: any): [string, string, string] =>
          [item.name, typed(item.type, 'example_' + item.name), typeCell(item.type)])
      Content(`#### Example: Create

${fenced(fsPairLet(own, opHead(entity, 'create'), given))}`)
    }

    if (entity === filer) {
      ReadmeEntityFiles({ target, entity, lang: fileLang(model, entity, target) })
    }
  })
})


export {
  ReadmeEntity
}
