import type { Grammar } from '@voxgig/sdkgen'
import {
  cmp, each, Content, File, entityIdField, entityOps, entitySession, entitySlots,
  exampleValue, fact, fileExampleText, fileMethods, matchExampleItems, ownFetchLoad,
  requestExampleItems, requiredItems, slotMatchItems, slotMedia,
} from '@voxgig/sdkgen'

import { KIT, getModelPath } from '@voxgig/apidef'

import { fsharpAccessor } from './Language_fsharp'
import { declarePlugins } from './plugins_fsharp'
import { examplePairs, fsPairLet, opHead } from './readme_fsharp'
import { fsLet, fsList, fsString, indent } from './utility_fsharp'


const JSON_GRAMMAR: Grammar = {
  str: JSON.stringify, int: '1', float: '1.0', bool: 'true', nul: 'null', arr: '[]', obj: '{}',
  map: () => '{}', none: () => '',
}

const plainValue = (type: any, text: string): any => JSON.parse(exampleValue(JSON_GRAMMAR, type, text))


// The text that the documents give an argument, by where they show it: in an entity's
// own section, in a tutorial, and in an example of a few words.
const TEXTS: ((name: string, isOwn: boolean, entity: string) => string)[] = [
  (name, isOwn, entity) => isOwn ? entity + '_id' : name,
  (name, isOwn) => isOwn ? 'example_id' : 'example_' + name,
  (_name, isOwn) => isOwn ? 'example_id' : 'example',
  () => 'example',
]


// Every argument by which an example of the entity names a record.
function namedItems(entity: any, idF: string | null): any[] {
  const items = entityOps(entity).flatMap((op: string) =>
    'list' === op ? requiredItems(entity, op) :
      'load' === op || 'remove' === op ? matchExampleItems(entity, op, idF) :
        requestExampleItems(entity, op).filter((item: any) => !item.optional || item.name === idF))
  return [...new Map(items.map((item: any) => [item.name, item])).values()]
}


// The record that each example of the entity reads: one for each way in which they
// name it.
function recordsOf(entity: any): Record<string, any>[] {
  const idF = entityIdField(entity)
  const declared = entity.id?.field
  return TEXTS.map((text) => {
    const record: Record<string, any> = { id: text('id', true, entity.name) }
    for (const item of namedItems(entity, idF)) {
      record[item.name] = plainValue(item.type, text(item.name, item.name === idF, entity.name))
    }
    if ('string' === typeof declared && '' !== declared) {
      record[declared] = record[idF ?? 'id'] ?? record.id
    }
    return record
  })
}


// The attempts of one save, the first included.
function attempts(model: any): number {
  const given = getModelPath(model, `main.${KIT}.feature.binary.config.options.attempts`, { required: false })
  return Number.isSafeInteger(given) && 0 < given ? given : 5
}


// The records that the examples of its slots read. A slot whose route names no record
// reads the entity's first, so each argument's value is an id as well.
function slotRecordsOf(entity: any): Record<string, any>[] {
  const named: Record<string, any> = {}
  const slots = entitySlots(entity)
  for (const slot of slots) {
    for (const way of (['read', 'write'] as const).filter((way) => null != slot[way])) {
      for (const item of slotMatchItems(entity, slot, way)) {
        named[item.name] = plainValue(item.type, fileExampleText(entity, item))
      }
    }
  }
  const given = Object.values(named).filter((value) => 'object' !== typeof value)
  return 0 === slots.length ? [] : ['example_id', ...given.map(String)].map((id) => ({ ...named, id }))
}


// How many records the documents name by one id, each with other arguments beside it. A
// client is seeded with one of them, so the examples need as many seeds.
function seedCount(entities: any[]): number {
  return Math.max(1, ...entities.map((one) => Math.max(...[...byId(one).values()]
    .map((records) => records.length))))
}


function byId(entity: any): Map<string, Record<string, any>[]> {
  const records = recordsOf(entity)
  const ofSlots = slotRecordsOf(entity)
    .map((one) => ({ ...records.find((other) => one.id === String(other.id)), ...one }))
  const held = new Map<string, Record<string, any>[]>()
  for (const record of [...ofSlots, ...records]) {
    const same = held.get(String(record.id)) ?? []
    if (!same.some((one) => JSON.stringify(one) === JSON.stringify(record))) same.push(record)
    held.set(String(record.id), same)
  }
  return held
}


// Each seed of a client. Where a download resumes, the mock cuts each attempt of a first
// save short, so that the example has a token to resume from. A file that is only read
// whole needs a seed that cuts none.
function seedsOf(model: any, entities: any[], target: any): any[] {
  const { plugins } = fileMethods(model, target)
  const resumes = plugins.includes('fs') && plugins.includes('resume')
  const whole = Array.from({ length: seedCount(entities) }, (_, at) => seedOf(entities, resumes, at))
  const net = { body: { cut: { after: 8, times: attempts(model) } } }
  return [...(resumes && whole[0].binary ? whole.map((one) => ({ ...one, net })) : []), ...whole]
}


// Each entity's records, this one of those that share an id, and each slot's content.
function seedOf(entities: any[], resumes: boolean, at: number): any {
  const content = 'Example file content' +
    (resumes ? ', long enough to break and resume a download.' : '.')
  const entity: Record<string, any> = {}
  const binary: Record<string, any> = {}

  for (const one of entities) {
    const records: Record<string, any> = entity[one.name] = {}
    for (const [id, same] of byId(one)) {
      records[id] = same[at] ?? same[0]
    }

    const contents = Object.fromEntries(entitySlots(one).map((slot: any) =>
      ['' === slot.name ? '$body' : slot.name,
      { data: content, type: slotMedia(one, slot).read || 'application/octet-stream' }]))
    if (0 < Object.keys(contents).length) {
      binary[one.name] = Object.fromEntries(Object.keys(records).map((id) => [id, contents]))
    }
  }

  return { entity, ...(0 === Object.keys(binary).length ? {} : { binary }) }
}


// What the model says of the examples in the documents, which their test runs.
const ReadmeExamplesTest = cmp(function ReadmeExamplesTest(props: any) {
  const { target, ctx$: { model } } = props
  const { Name } = model.const
  declarePlugins(model)
  const entities: any[] = each(getModelPath(model, `main.${KIT}.entity`))
    .filter((one: any) => false !== one.active)

  const link = fact(target, 'link').readme
  const documents = [
    ...('' === link ? [] : [['the root README.md', link]]),
    ...(!fact(target, 'phase').readme ? [] : [
      [`${target.name}/README.md`, 'README.md'], [`${target.name}/REFERENCE.md`, 'REFERENCE.md']]),
  ]
  const sessions = entities.filter((one: any) => null != entitySession(one))
    .map((one: any) => fsharpAccessor(one.Name)).sort()
  const own = ownFetchLoad(model)
  const load = null == own ? ' null' : '\n' + indent(fsPairLet('loaded', opHead(own.ent, 'load'),
    examplePairs({ model, ent: own.ent, op: 'load', idF: own.idF })) + '\n\nloaded.Data()')

  File({ name: 'ExampleFacts.' + target.ext }, () => Content(
    `// ${Name} SDK test: what the model says of the examples in the documents.

module ${Name}Sdk.Test.ExampleFacts

open ${Name}Sdk

/// The documents, each with its path from the folder of the SDK.
let documents: (string * string) list =
    ${fsList(documents.map((one) => one.map(fsString).join(', ')), 4)}

/// The entities that are an upload session, which the mock does not answer.
let sessions: string list =
    ${fsList(sessions.map(fsString), 4)}

/// The records and the files that the examples read, as the options of a client in test
/// mode. Each seed holds one of the records that the documents name by the same id.
let seeds: string list =
    ${fsList(seedsOf(model, entities, target).map((one) => `"""${JSON.stringify(one)}"""`), 4)}

/// Where a client's options hold a transport of the program's own, and the record that
/// an operation reads through one.
${fsLet('let fetch: string list', (own?.at ?? []).map(fsString))}

let load (${null == own ? '_' : 'client'}: ${Name}SDK) : Props =${load}
`))
})


export {
  ReadmeExamplesTest,
}
