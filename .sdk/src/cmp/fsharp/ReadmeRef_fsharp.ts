import {
  cmp, each, Content, File,
  ReadmeRefActions, ReadmeRefEvents, ReadmeRefFeatures, ReadmeRefFieldUse, ReadmeRefFiles,
  ReadmeRefGraphql, ReadmeRefOptions, ReadmeRefServers, ReadmeRefValues,
  activationNote, bodyNote, codecTier, entityClassName, entityCollection, entityIdField, entityOps,
  fact, featureDocs, fieldsComment, matchExampleItems, optionDocs, optionPath, requestExampleItems,
  requiredItems, seriesList,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { fsharpAccessor } from './Language_fsharp'
import { fileLang } from './fileexample_fsharp'
import { declarePlugins } from './plugins_fsharp'
import {
  clientLet, fenced, fsEachListed, fsPairLet, opHead, opens, quickOptions, typeCell, typed, varOf,
} from './readme_fsharp'
import { fsString } from './utility_fsharp'


const quotedList = (names: string[]) => names.map((name) => '`' + name + '`').join(', ')


// What an operation takes and gives, where `cls` is the entity's class and `needs` what
// its call must name.
const OPERATIONS: Record<string, (cls: string, needs: string[], id: string | null) => [string, string]> = {
  load: (cls) => [`Load(?reqmatch, ?ctrl) : ${cls}`,
    'Load the record that the match names. Gives this entity, whose `Data()` reads the record, and ' +
    'raises an error where it fails.'],
  list: (cls, needs) => [`List(?reqmatch, ?ctrl) : ${cls} list`,
    'List records.' + (0 === needs.length ? ' The match is optional: `List()` lists them all.' :
      ` The match must name ${quotedList(needs)}.`) +
    ' Gives an F# list of entities, one per record, and raises an error where it fails.'],
  create: (cls) => [`Create(reqdata, ?ctrl) : ${cls}`,
    'Create a record with the data given. Gives this entity, which then holds the record, and ' +
    'raises an error where it fails.'],
  update: (cls, needs, id) => [`Update(reqdata, ?ctrl) : ${cls}`,
    'Replace a record.' + identified(needs, id) + ' Gives this entity, which then holds the record, ' +
    'and raises an error where it fails.'],
  patch: (cls, needs, id) => [`Patch(reqdata, ?ctrl) : ${cls}`,
    'Change part of a record: only the fields given are sent.' + identified(needs, id) +
    ' Gives this entity, which then holds the record, and raises an error where it fails.'],
  remove: (cls) => [`Remove(?reqmatch, ?ctrl) : ${cls}`,
    'Remove the record that the match names. Gives this entity, marked as deleted, and raises an ' +
    'error where it fails.'],
}

const identified = (needs: string[], id: string | null) =>
  null != id && needs.includes(id) ? ` The data must name its \`${id}\`.` : ''


// What goes out for a value of .NET's own types, and of F#'s.
const FORMS: [string, string][] = [
  ['an option', 'its value, or `null` for `None`'],
  ['an F# list, an array, a set, a sequence, a tuple or another collection', 'a list'],
  ['a list of pairs, a `Map`, a `dict` or any other dictionary', 'an object, with each key as text'],
  ['a record, an anonymous record or an object of another class', 'an object that holds its properties'],
  ['a case of a union that has no fields', 'its name, as text'],
  ['a union of a single case with a single field, such as `PlanetId of string`', 'the value of that field'],
  ['a `DateTime`, a `DateTimeOffset`, a `DateOnly` or a `TimeOnly`', 'its ISO 8601 text'],
  ['a `TimeSpan`, a `Guid`, a `Uri`, an `IPAddress` or a `char`', 'its text'],
  ['a `bigint` or a `decimal`', 'a number, with every digit'],
  ['an enum', 'its number, or its name where the enum has a `JsonStringEnumConverter`'],
  ['an object whose type writes a `ToString` of its own, in a path, a header or a cookie', 'its text'],
]


// The functions that an option takes, by the last part of its name.
const FUNCTIONS: [string[], string, string][] = [
  [['now'], 'unit -> int64', 'Gives the time, in milliseconds.'],
  [['sleep'], 'int -> unit', 'Waits for so many milliseconds.'],
  [['exporter', 'logger', 'sink'], 'Props -> unit', 'Takes a record.'],
  [['idgen'], 'string -> string', 'Takes the kind of an id, and gives a new id.'],
  [['keygen'], 'unit -> string', 'Gives a new key.'],
]

// Those that JavaScript alone has a use for.
const UNREAD = ['agent', 'timer.clear', 'timer.set']


const ReadmeRef = cmp(function ReadmeRef(props: any) {
  const { target, ctx$: { model } } = props
  const { Name } = model.const
  const kit = model.main[KIT]
  const entities: any[] = each(getModelPath(model, `main.${KIT}.entity`))
    .filter((one: any) => false !== one.active)
  const classOf = (one: any) => entityClassName(one, entityCollection(model))
  const features = featureDocs(model, target)
  declarePlugins(model)

  File({ name: 'REFERENCE.md' }, () => {
    Content(`# ${model.Name} ${target.title} SDK Reference

Complete API reference for the ${model.Name} ${target.title} SDK.

An argument whose name starts with \`?\` may be left out. A list of pairs is a
\`(string * obj) list\`, and \`Props\` is the SDK's map, a \`Dictionary<string, obj>\`.


## ${Name}SDK

### Constructor

${fenced(`open ${Name}Sdk\nopen Voxgig.Struct\n\nlet client = ${Name}SDK(options)`)}Create a client.

**Parameters:**

| Name | Type | Description |
| --- | --- | --- |
| \`options\` | \`(string * obj) list\` | The client's options${0 === optionDocs(model, [], target).length ? '' :
    ', listed under [Client options](#client-options)'}. It may be left out. |
`)

    ReadmeRefServers({ target })

    Content(`
### Static methods

#### \`${Name}SDK.TestSDK(?testopts, ?sdkopts) : ${Name}SDK\`

Create a client in test mode, whose transport is a mock in memory. \`testopts\` are the
options of the \`test\` feature, and \`sdkopts\` those of the client.

${fenced(`let client = ${Name}SDK.TestSDK()`)}

### Instance methods

${entities.map((one: any) => `#### \`${fsharpAccessor(one.Name)}(?entopts) : ${classOf(one)}\`

Create a \`${one.Name}\` entity. In \`entopts\`, a list of pairs, \`active\` is an option of
the entity. Any other name starts its match, such as a path parameter of its parent.

`).join('')}#### \`Options() : Props\`

Give a copy of the options that the client runs with.

#### \`GetUtility() : Utility\`

Give a copy of the SDK's utility object.

#### \`Direct(fetchargs) : Props\`

Send a request of your own to any endpoint. Gives a map with \`ok\`, \`status\`,
\`headers\`, \`data\` and \`text\`, or with \`ok\` and \`err\` where no response came. It never
raises an error: branch on \`result["ok"]\`.

**Parameters**, as a list of pairs:

| Name | Type | Description |
| --- | --- | --- |
| \`path\` | \`string\` | URL path with optional \`{param}\` placeholders. It can hold a query. |
| \`method\` | \`string\` | HTTP method (default: \`GET\`). |
| \`params\` | \`Props\` | Path parameter values. |
| \`query\` | \`Props\` | Query parameters, added after a query in the path. |
| \`headers\` | \`Props\` | Request headers, merged with the client's. |
| \`body\` | \`obj\` | Request body. A map goes out as JSON. |
| \`ctrl\` | \`Props\` | Control options, such as a \`signal\`. |

#### \`Prepare(fetchargs) : Props\`

Give what \`Direct\` would send for the same arguments, without sending it. Raises an
error where it fails.

`)

    ReadmeRefGraphql({ target })

    const has = (name: string) => features.some((one: any) => name === one.name)
    if (has('secrets')) {
      Content(`#### \`Secrets() : Voxgig.Sekreto.Sekreto option\`

Give the chain of stores that the \`secrets\` feature asks, or \`None\` where the feature is off.
Its \`TryGet\` takes the name of any other secret that your program keeps there, and gives its value or
\`None\`.

`)
    }

    if (0 < entities.length) {
      const actors = ['audit', 'cost'].filter(has)
      Content(`#### The control of a call

Every operation takes a control, \`ctrl\`, as its last argument: a list of pairs, for that
call alone.

| Name | Type | Description |
| --- | --- | --- |
| \`signal\` | \`CancellationToken\` | Cancels the call. |
| \`throw\` | \`bool\` | With \`false\`, a call that fails raises no error: it gives the entity as it was, or an empty list. |
| \`headers\` | \`Props\` | Request headers, in place of the client's own of the same name. |
| \`accept\` | \`string\` | The type of answer to ask for, one of those that the operation declares. |
| \`explain\` | \`Props\` | A map of yours, which receives what the call did: its \`spec\`, \`fetchdef\`, \`result\` and \`err\`, with each credential masked. |
${0 === actors.length ? '' : `| \`actor\` | \`string\` | Who makes the call, for the ${seriesList(actors.map((name) => '`' + name + '`'))} ` +
    `feature${1 === actors.length ? '' : 's'}. |\n`}${!has('paging') ? '' : '| `paging` | `Props` | A map of yours, ' +
    'which receives what the answer says of its page, such as `hasMore`, where the `paging` feature is active. ' +
    'Given to the next call, it asks for the next page. |\n'}
#### Cancelling a call

The \`signal\` of a call cancels its request in flight. The call then raises an error of
the code \`request_aborted\`, whose \`Cause\` is the cancellation. One that is cancelled
before it starts sends nothing. \`Stream\` takes the signal in its \`callopts\`, and ends
without an error where it is cancelled.
${features.some((one: any) => 'secrets' === one.name) ? `
One that waits for its credential leaves that wait, and the lookup or the refresh goes
on for the other calls that wait for it.
` : ''}
`)
    }

    ReadmeRefEvents({ target, data: '`Data()`', direct: '`Direct()`' })

    ReadmeRefValues({
      target,
      forms: FORMS,
      map: 'a map',
      formless: 'a function, a stream or a case of a union with several fields',
      direct: '`Direct()`',
      names: 'a list of pairs, a map, an object or an `HttpRequestHeaders`',
    })

    const words = () => ({
      tier: codecTier(target),
      values: 'a `byte[]`, a `string` or a `Stream`',
      once: 'a `Stream`',
      source: 'a source that `BinarySource.Bytes` makes',
      feature: features.some((one: any) => 'binary' === one.name),
    })

    entities.forEach((entity: any) => {
      const ops = entityOps(entity)
      const fields: any[] = Object.values(entity.fields || {})
      const idF = entityIdField(entity)
      const own = varOf(entity)
      const cls = classOf(entity)
      const desc = fact(entity, 'desc').inline
      const isOwn = (item: any) => Number(item.name === idF)
      const ownFirst = (items: any[]) => [...items].sort((a, b) => isOwn(b) - isOwn(a))
      const valued = (item: any): [string, string] =>
        [item.name, typed(item.type, item.name === idF ? entity.name + '_id' : item.name)]

      Content(`
---

## ${entity.Name}

${desc ? desc + '\n\n' : ''}${fenced(`let ${own} = client.${fsharpAccessor(entity.Name)}()`)}`)

      if (0 < fields.length) {
        Content(`### Fields

| Field | Type | Required | Description |
| --- | --- | --- | --- |
${each(fields).map((field: any) => `| \`${field.n}\` | \`${typeCell(field.t)}\` | ${field.r ? 'Yes' : 'No'} | ` +
    `${fact(kit, 'field')[entity.name]?.[field.n]?.desc.cell ?? ''} |\n`).join('')}
`)
        ReadmeRefFieldUse({ entity })
      }

      ReadmeRefActions({
        target,
        entity,
        words,
        call: (op: string, args: any[]) => {
          const given = args.map((item): [string, string] => [item.name, typed(item.type, item.text)])
          return 'list' === op ?
            fsEachListed(own, entity, given) :
            fsPairLet(own, opHead(entity, op), given)
        },
      })

      const shown = ops.filter((op: string) => OPERATIONS[op])
      if (0 < shown.length) {
        Content(`### Operations

`)
      }
      shown.forEach((op: string) => {
        const needs = requiredItems(entity, op).map((item: any) => item.name)
        const [signature, does] = OPERATIONS[op](cls, needs, idF)
        const head = opHead(entity, op)
        let code = ''

        if ('list' === op) {
          const match = requiredItems(entity, op).map((item: any): [string, string] =>
            [item.name, typed(item.type)])
          code = fsEachListed(own, entity, 0 === match.length ? null : match)
        }
        else if ('create' === op) {
          code = fsPairLet(own, head, requestExampleItems(entity, op)
            .filter((item: any) => !item.optional)
            .map((item: any) => [item.name, typed(item.type, 'example_' + item.name), typeCell(item.type)]))
        }
        else if ('update' === op || 'patch' === op) {
          const given = ownFirst(requestExampleItems(entity, op)
            .filter((item: any) => !item.optional || item.name === idF)).map(valued)
          const rest = fieldsComment(entity.op[op], op, '').trim()
          // A list that holds no pair cannot hold a line of its own for a comment.
          code = '' === rest ? fsPairLet(own, head, given) :
            0 === given.length ? `let ${own} = ${head} [ (* ${rest} *) ]` :
            `let ${own} = ${head} [\n` + given.map(([name, value]) =>
              `    ${1 === given.length ? '(' : ''}${fsString(name)}, ${value}${1 === given.length ? ')' : ''}\n`)
              .join('') + `    // ${rest}\n]`
        }
        else {
          const match = ownFirst(matchExampleItems(entity, op, idF)).map(valued)
          code = fsPairLet(own, head, 0 === match.length ? null : match)
        }

        Content(`#### \`${signature}\`

${does}

${fenced(code)}${'create' === op || 'update' === op || 'patch' === op ? bodyNote(entity.op[op], words()) : ''}`)
      })

      ReadmeRefFiles({ target, entity, lang: fileLang(model, entity, target) })

      Content(`### Common methods

#### \`Data(?newdata) : Props\`

Give a copy of the entity's data, which a list of pairs replaces.

#### \`Match(?newmatch) : Props\`

Give a copy of the entity's match, which a list of pairs replaces.

#### \`Deleted() : bool\`

Whether the entity is marked as deleted, as \`Remove\` leaves it.

#### \`Stream(action, ?args, ?callopts) : obj seq\`

Run an operation by its name, such as \`"list"\`, each time the sequence is read. Gives the
items as they arrive where the \`streaming\` feature is active, else those of the whole
result. \`args\` is the match or the data, and \`callopts\` takes a \`ctrl\` and a \`signal\`.

#### \`Make() : IEntity\`

Give a new \`${entity.Name}\` entity of the same client and options, which holds nothing yet.

#### \`GetName() : string\`

Give the entity's name.

`)
    })

    ReadmeRefOptions({ target })

    const named: string[] = [...new Set<string>(features.flatMap((one: any) =>
      one.extras.map((extra: any) => extra.name)))].sort()
    const last = (name: string) => name.slice(name.lastIndexOf('.') + 1)
    const unread = UNREAD.filter((name) => named.includes(name))
    const others = FUNCTIONS
      .map(([ends, type, does]): [string[], string, string] =>
        [named.filter((name) => ends.includes(last(name)) && !UNREAD.includes(name)), type, does])
      .filter(([names]) => 0 < names.length)

    const fetch = optionPath(model, 'system.fetch')
    const utility = optionPath(model, 'utility')
    const transports: [string[], string, string][] = [
      [null == fetch ? [] : [fetch], 'string -> Props -> obj',
        'Takes a URL and its fetch definition, and gives the answer.'],
      [null == utility ? [] : [utility + '.fetcher'], 'Context -> string -> Props -> obj',
        'Takes the context of the call as well, and stands in for the whole transport.'],
    ].filter(([names]) => 0 < names.length) as [string[], string, string][]
    const rows = [...transports, ...others]

    if (0 < rows.length) {
      const refusal = '`options_invalid` when the client is created'
      Content(`
### Options that are functions

| Option | Type | The function |
| --- | --- | --- |
${rows.map(([names, type, does]) => `| ${quotedList(names)} | \`${type}\` | ${does} |\n`).join('')}
${0 === transports.length || 0 === others.length ? '' :
    `${1 === transports.length ? 'Each row but the first is' : 'Each row but the first two is'} an option of a feature. `
}A function of another type is refused${null == fetch ? ` with ${refusal}.` : `:
\`${fetch}\` with the code \`fetch_invalid\` once a request goes out, and any other
with ${refusal}.`}${0 === unread.length ? '' : ` This SDK passes over
${seriesList(unread.map((name) => '`' + name + '`'))}, which JavaScript alone has a use for.`}

${0 === transports.length ? '' : `The answer is a map: \`status\`, an \`int\`, \`statusText\`, \`headers\`, a map, and its body.
A body of JSON is \`json\`, a \`unit -> obj\` that gives it parsed. A text, an event stream
or a file is \`body\`, a \`string\` or a \`Stream\`. \`Direct\` reads a \`Stream\` only through
\`json\`.

`}`)
    }

    if (0 < features.length) {
      Content(`
---

## Features

| Feature | Version | Description |
| --- | --- | --- |
${features.map((one: any) => `| \`${one.name}\` | ${one.version} | ${one.titleCell} |\n`).join('')}`)

      const off = features.filter((one: any) => !one.on)
      if (0 < off.length) {
        const auth = fact(kit, 'auth')
        const options = quickOptions(model, target, auth.refuses, auth.refuses && auth.secret,
          off.map((one: any): [string, any] => [`feature.${one.name}.active`, 'true']),
          off.map((one: any) => one.name))
        const code = clientLet(model, options)
        Content(`

${activationNote(off)}

${fenced((/Environment/.test(code) ? opens(model, 'Environment') + '\n' : '') + code)}`)
      }
      ReadmeRefFeatures({ target })
    }
  })
})


export {
  ReadmeRef,
}
