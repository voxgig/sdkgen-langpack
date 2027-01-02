import {
  cmp, each, Content, entityOps, entityPath, fact, featureDocs, graphqlRow, introOps, optionDocs,
  pathLabel,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { fsharpAccessor } from './Language_fsharp'
import { fenced } from './readme_fsharp'


const cap = (text: string) => text.charAt(0).toUpperCase() + text.slice(1)

const OPERATIONS: Record<string, [string, string]> = {
  load: ['(?reqmatch, ?ctrl) : \'Entity', 'Load the record that the match names, and give this entity, which holds it.'],
  list: ['(?reqmatch, ?ctrl) : \'Entity list', 'List the records of the match, each as an entity.'],
  create: ['(reqdata, ?ctrl) : \'Entity', 'Create a record, and give this entity, which holds it.'],
  update: ['(reqdata, ?ctrl) : \'Entity', 'Replace a record, and give this entity, which holds it.'],
  patch: ['(reqdata, ?ctrl) : \'Entity', 'Change what is given of a record, and give this entity, which holds it.'],
  remove: ['(?reqmatch, ?ctrl) : \'Entity', 'Remove a record, and give this entity, marked as deleted.'],
}


const ReadmeModel = cmp(function ReadmeModel(props: any) {
  const { target, ctx$: { model } } = props
  const { Name } = model.const
  const kit = model.main[KIT]
  const entities: any[] = each(getModelPath(model, `main.${KIT}.entity`))
    .filter((one: any) => false !== one.active)
  const shared = introOps(model)
  const hasSecrets = featureDocs(model, target).some((one: any) => 'secrets' === one.name)

  Content(`### ${Name}SDK

${fenced(`open ${Name}Sdk\n\nlet client = ${Name}SDK(options)`)}Creates a client. \`options\` is a \`(string * obj) list\`, which may be left out. A map
within it is a \`props [ … ]\` of its own, or any other dictionary or record.

| Option | Type | Description |
| --- | --- | --- |
${optionDocs(model, [], target).map((one: any) =>
    '| `' + one.name + '` | ' + one.typeCell + ' | ' + one.desc + ' |\n').join('')}
### TestSDK

${fenced(`let client = ${Name}SDK.TestSDK(testopts, sdkopts)`)}Creates a client in test mode, whose transport is a mock in memory. \`testopts\` are the
options of the \`test\` feature and \`sdkopts\` the client's. Either may be left out.

### ${Name}SDK methods

| Method | Signature | Description |
| --- | --- | --- |
| \`Options\` | \`() : Props\` | A copy of the options that the client runs with. |
| \`GetUtility\` | \`() : Utility\` | A copy of the SDK's utility object. |
| \`Prepare\` | \`(fetchargs) : Props\` | Build a request without sending it. Raises an error where it fails. |
| \`Direct\` | \`(fetchargs) : Props\` | Build and send a request. Its result says in \`ok\` whether it succeeded. |${graphqlRow(model, target)}
${!hasSecrets ? '' : '| `Secrets` | `() : Sekreto option` | The chain of stores that the `secrets` ' +
    'feature asks, or `None` where it is off. |\n'}${entities.map((one: any) => `| \`${fsharpAccessor(one.Name)}\` | \`(?entopts) : ${one.Name}Entity\` | Create ${/^[aeiou]/i.test(one.Name) ? 'an' : 'a'} ${one.Name} entity. |\n`).join('')}
### Entity interface

${0 === entities.length ? '' : (fact(kit, 'sharedOps') ? 'All entities share the same interface.' :
    'Each entity has only the operations its model declares; see its section below.') +
    '\n`\'Entity` stands for the entity\'s own class.\n\n'}| Method | Signature | Description |
| --- | --- | --- |
${Object.entries(OPERATIONS).filter(([op]) => shared.includes(op)).map(([op, [signature, desc]]) =>
    `| \`${cap(op)}\` | \`${signature}\` | ${desc} |\n`).join('')}| \`Data\` | \`(?newdata) : Props\` | A copy of the entity's data, which the argument replaces. |
| \`Match\` | \`(?newmatch) : Props\` | A copy of the entity's match, which the argument replaces. |
| \`Deleted\` | \`() : bool\` | Whether the entity is marked as deleted. |
| \`Make\` | \`() : IEntity\` | A new entity with the same options, which holds nothing yet. |
| \`GetName\` | \`() : string\` | The entity's name. |

### Result shape

An entity operation gives the entity${shared.includes('list') ? ', and `List` an F# list of them, one per record' : ''}. Its \`Data()\`
reads the record as a map, \`Props\`, by the names of the API. An operation raises an
error where it fails, which \`try\` … \`with\` handles.

\`Direct\` never raises. Its result is a map, whose \`ok\` says what follows:

| Key | Type | Description |
| --- | --- | --- |
| \`ok\` | \`bool\` | Whether the HTTP status is 2xx. |
| \`status\` | \`int\` | The HTTP status. |
| \`headers\` | \`Props\` | The response headers. |
| \`data\` | \`obj\` | The body, parsed as JSON. |
| \`text\` | \`string\` | The body as received. |

\`text\` is empty where the response has no body, and absent where the body is
bytes rather than text, or the client is in test mode.
Where no response came, \`ok\` is \`false\` and \`err\` holds the error.

`)

  if (0 < entities.length) {
    Content(`### Entities

`)
  }
  entities.forEach((one: any) => {
    const fields: any[] = Object.values(one.fields || {})
    const ops = entityOps(one)
    const path = entityPath(one)

    Content(`#### ${one.Name}

${0 === fields.length ? '' : `| Field | Description |
| --- | --- |
`}${each(fields).map((field: any) =>
    `| \`${field.n}\` | ${fact(kit, 'field')[one.name]?.[field.n]?.desc.cell ?? ''} |\n`).join('')}
${0 === ops.length ? '' : `Operations: ${ops.map(cap).join(', ')}.

`}${'' === path ? '' : `${pathLabel(model)}: \`${path}\`

`}`)
  })
})


export {
  ReadmeModel
}
