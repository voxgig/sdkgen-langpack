
import { cmp, each, Content, bodyNote, codecTier, canonToType, canonKey, canonScalarKey, File, entityIdField, opRequestShape, safeVarName, exampleVarName, optionDocs, featureDocs, fact, entityOps, entityClassName, entityCollection, requiredItems } from '@voxgig/sdkgen'
import { ReadmeRefFeatures, ReadmeRefOptions } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { dartOpArg, unreadOptions } from './utility_dart'

import { dartPackageName } from './Package_dart'

import { LANG } from './Language_dart'


// Type names are those of `LANG`, which the typed models read too.

// A type-correct Dart literal for a field's canonical type. Strings render
// the quoted placeholder (single-quoted, matching the generated Dart style).
function dartLit(type: any, placeholder: string = 'example'): string {
  const k = canonScalarKey(type)
  if ('INTEGER' === k || 'NUMBER' === k) return '1'
  if ('BOOLEAN' === k) return 'true'
  if ('ARRAY' === k) return '<dynamic>[]'
  if ('OBJECT' === k) return '<String, dynamic>{}'
  return `'${placeholder}'`
}




const LIST_ALL = ' The match is optional — call `list()` with no argument to list all records.'

const OP_SIGNATURES: Record<string, { sig: string, returns: string, desc: string }> = {
  load: {
    sig: 'load(reqmatch, [ctrl]) -> Future<dynamic>',
    returns: 'the entity',
    desc: 'Load a single entity matching the given criteria. Returns the entity, whose record `data()` reads, and throws on error.',
  },
  list: {
    sig: 'list([reqmatch, ctrl]) -> Future<List>',
    returns: 'one entity per record',
    desc: 'List entities matching the given criteria.' + LIST_ALL + ' Returns a list of entities, one per record, and throws on error.',
  },
  create: {
    sig: 'create(reqdata, [ctrl]) -> Future<dynamic>',
    returns: 'the created entity',
    desc: 'Create a new entity with the given data. Returns the created entity and throws on error.',
  },
  update: {
    sig: 'update(reqdata, [ctrl]) -> Future<dynamic>',
    returns: 'the updated entity',
    desc: 'Update an existing entity. The data must include the entity `id`. Returns the updated entity and throws on error.',
  },
  patch: {
    sig: 'patch(reqdata, [ctrl]) -> Future<dynamic>',
    returns: 'the patched entity',
    desc: 'Change part of an existing entity: only the fields given are sent. The data must include the entity `id`. Returns the patched entity and throws on error.',
  },
  remove: {
    sig: 'remove(reqmatch, [ctrl]) -> Future<dynamic>',
    returns: 'the removed entity',
    desc: 'Remove the entity matching the given criteria. Returns the entity, marked as deleted (`deleted()`); it keeps the data it held. Throws on error.',
  },
}


const ReadmeRef = cmp(function ReadmeRef(props: any) {
  const { target } = props
  const { model } = props.ctx$

  const entity = getModelPath(model, `main.${KIT}.entity`)
  const pkg = dartPackageName(model, target.name)

  const publishedEntities = each(entity).filter((e: any) => e.active !== false)


  File({ name: 'REFERENCE.md' }, () => {

    Content(`# ${model.Name} ${target.title} SDK Reference

Complete API reference for the ${model.Name} ${target.title} SDK.

## ${model.const.Name}SDK

### Constructor

`)

    const listed = 0 === optionDocs(model, unreadOptions(model), target).length ? '' :
      ', listed under [Client options](#client-options)'

    Content(`\`\`\`dart
import 'package:${pkg}/${model.const.Name}SDK.dart';

final client = ${model.const.Name}SDK(options);
\`\`\`

Create a new SDK client instance.

**Parameters:**

| Name | Type | Description |
| --- | --- | --- |
| \`options\` | \`Map\` | SDK configuration options${listed}. |
`)


    Content(`
### Static Methods

`)

    Content(`#### \`${model.const.Name}SDK.test([testopts, sdkopts])\`

Create a test client with mock features active. Both arguments may be \`null\`.

\`\`\`dart
final client = ${model.const.Name}SDK.test();
\`\`\`

`)


    Content(`
### Instance Methods

`)


    // Entity factory methods
    publishedEntities.map((ent: any) => {
      Content(`#### \`${ent.Name}([entopts])\`

Create a new \`${entityClassName(ent, entityCollection(model))}\` instance. Pass no argument for no initial data.

`)
    })


    Content(`#### \`options() -> Map\`

Return a deep copy of the current SDK options.

#### \`utility() -> Utility\`

Return the SDK utility object.

#### \`direct([fetchargs]) -> Future<Map>\`

Make a direct HTTP request to any API endpoint. Returns a result \`Map\` with \`ok\`, \`status\`, \`headers\`, \`data\`, and \`text\` (or \`err\` on failure). This escape hatch never throws — branch on \`result['ok']\`.

**Parameters:**

| Name | Type | Description |
| --- | --- | --- |
| \`fetchargs['path']\` | \`String\` | URL path with optional \`{param}\` placeholders. |
| \`fetchargs['method']\` | \`String\` | HTTP method (default: \`'GET'\`). |
| \`fetchargs['params']\` | \`Map\` | Path parameter values. |
| \`fetchargs['query']\` | \`Map\` | Query string parameters. |
| \`fetchargs['headers']\` | \`Map\` | Request headers (merged with defaults). |
| \`fetchargs['body']\` | \`dynamic\` | Request body. A map or a list is sent as JSON, a \`String\` as it is, in UTF-8 unless the content type names another charset, and a \`Uint8List\` as its bytes. |

**Returns:** \`Future<Map>\`

#### \`prepare([fetchargs]) -> Future\`

Prepare a fetch definition without sending. Returns the \`fetchdef\` (or an error value on failure).

#### \`close({force}) -> void\`

Close the connections the client keeps open between requests. Idle ones close at once, and one carrying a request closes when its response ends; with \`force: true\`, a request still in flight is cut off. The client stays usable: a later request opens a new connection. A program that never calls \`close()\` still exits, about a second after its last response.

`)


    // Entity reference sections
    publishedEntities.map((ent: any) => {
      const opnames = entityOps(ent)
      const fields = Object.values(ent.fields || {})
      const idF = entityIdField(ent)
      const eVar = exampleVarName(ent.name, LANG)

      Content(`
---

## ${entityClassName(ent, entityCollection(model))}

`)

      if (fact(ent, 'desc').inline) {
        Content(`${fact(ent, 'desc').inline}

`)
      }

      Content(`\`\`\`dart
final ${eVar} = client.${ent.Name}();
\`\`\`

`)


      // Field schema
      if (fields.length > 0) {
        Content(`### Fields

| Field | Type | Required | Description |
| --- | --- | --- | --- |
`)
        each(fields, (field: any) => {
          const req = field.r ? 'Yes' : 'No'
          const desc = fact(model.main[KIT], 'field')[ent.name]?.[field.n]?.desc.cell ?? ''
          Content(`| \`${field.n}\` | \`${canonToType(field.t, LANG).replace(/\|/g, '\\|')}\` | ${req} | ${desc} |
`)
        })

        Content(`
`)

        // Field operations breakdown
        const hasFieldOps = fields.some((f: any) => f.op && Object.keys(f.op).length > 0)
        if (hasFieldOps) {
          const opcols = ['load', 'list', 'create', 'update', 'patch', 'remove']
            .filter((op: string) => opnames.includes(op))
          Content(`### Field Usage by Operation

| Field | ${opcols.join(' | ')} |
| --- | ${opcols.map(() => '---').join(' | ')} |
`)
          each(fields, (field: any) => {
            const fops = field.op || {}
            const cols = opcols.map((op: string) => {
              const fop = fops[op]
              if (null == fop) return '-'
              if (fop.active === false) return '-'
              return 'Yes'
            })
            Content(`| \`${field.n}\` | ${cols.join(' | ')} |
`)
          })

          Content(`
`)
        }
      }


      // Operation details
      if (opnames.length > 0) {
        Content(`### Operations

`)

        opnames.map((opname: string) => {
          const info = OP_SIGNATURES[opname]
          if (!info) return
          const needs = requiredItems(ent, opname).map((it: any) => it.name)
          const desc = info.desc.replace(' The data must include the entity `id`.',
            null != idF && needs.includes(idF) ? ' The data must include the entity `' + idF + '`.' : '')
            .replace(LIST_ALL, 0 === needs.length ? LIST_ALL :
              ' The match must include ' + needs.map((n: string) => '`' + n + '`').join(', ') + '.')

          Content(`#### \`${info.sig}\`

${desc}

`)

          if ('load' === opname || 'remove' === opname) {
            const matchItems = opRequestShape(ent, opname).items
              .filter((it: any) => !it.optional || it.name === idF)
              .sort((a: any, b: any) =>
                (a.name === idF ? 0 : 1) - (b.name === idF ? 0 : 1))
            const arg = 0 < matchItems.length
              ? `{${matchItems.map((it: any) =>
                `'${it.name}': ${dartLit(it.type,
                  it.name === idF ? ent.name + '_id' : it.name)}`).join(', ')}}`
              : ''
            Content(`\`\`\`dart
final result = await client.${ent.Name}().${opname}(${arg});
\`\`\`

`)
          }
          else if ('list' === opname) {
            Content(`\`\`\`dart
final results = await client.${ent.Name}().list(${dartOpArg(ent, 'list')});
for (final ${eVar} in results) {
  print(${eVar}.data());
}
\`\`\`

`)
          }
          else if ('create' === opname) {
            const createItems = opRequestShape(ent, 'create').items
              .filter((it: any) => !it.optional)
            Content(`\`\`\`dart
final result = await client.${ent.Name}().create({
`)
            createItems.map((it: any) => {
              Content(`  '${it.name}': ${dartLit(it.type, 'example_' + it.name)},  // ${canonToType(it.type, LANG)}
`)
            })
            Content(`});
\`\`\`

`)
          }
          else if ('update' === opname || 'patch' === opname) {
            const updateItems = opRequestShape(ent, opname).items
              .filter((it: any) => !it.optional || it.name === idF)
              .sort((a: any, b: any) =>
                (a.name === idF ? 0 : 1) - (b.name === idF ? 0 : 1))
            const updateLines = updateItems.map((it: any) =>
              `  '${it.name}': ${dartLit(it.type,
                it.name === idF ? ent.name + '_id' : it.name)},\n`).join('')
            Content(`\`\`\`dart
final result = await client.${ent.Name}().${opname}({
${updateLines}  // ${'patch' === opname ? 'Only the fields to change' : 'Fields to update'}
});
\`\`\`

`)
          }

          if ('create' === opname || 'update' === opname || 'patch' === opname) {
            const note = bodyNote(ent.op[opname], {
              tier: codecTier(target),
              feature: featureDocs(model, target).some((f: any) => 'binary' === f.name),
              values: 'a `String`, a `Uint8List`, a `List<int>` of bytes, a `ByteBuffer` or a `Stream<List<int>>`',
              once: 'a stream',
            })
            if ('' !== note) Content(note)
          }
        })
      }


      // Common methods
      Content(`### Common Methods

#### \`data([d]) -> Map\`

Get the entity data, or set it when passed an argument.

#### \`match([m]) -> Map\`

Get the entity match criteria, or set it when passed an argument.

#### \`make() -> Entity\`

Create a new \`${entityClassName(ent, entityCollection(model))}\` instance with the same options.

#### \`entopts() -> Map\`

Return the entity options.

`)
    })


    ReadmeRefOptions({ target, omit: unreadOptions(model) })

    // Features section
    const activeFeatures = featureDocs(model, target)
    if (activeFeatures.length > 0) {
      Content(`
---

## Features

| Feature | Version | Description |
| --- | --- | --- |
`)

      activeFeatures.map((f: any) => {
        Content(`| \`${f.name}\` | ${f.version} | ${f.titleCell} |
`)
      })

      Content(`

Features are activated via the \`feature\` option:

`)

      Content(`\`\`\`dart
final client = ${model.const.Name}SDK({
  'feature': {
`)
      activeFeatures.map((f: any) => {
        Content(`    '${f.name}': {'active': true},
`)
      })
      Content(`  },
});
\`\`\`

`)
      ReadmeRefFeatures({ target })
    }

  })
})


export {
  ReadmeRef
}
