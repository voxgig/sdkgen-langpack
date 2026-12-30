
import { cmp, each, Content, bodyNote, canonKey, codecTier, File, entityIdField, opRequestShape, opTypeShape, featureDocs, fact, entityOps, ReadmeRefFeatures, requiredItems } from '@voxgig/sdkgen'
import * as Sdkgen from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { selectablePoints } from './mockExample_haskell'
import {
  bodyless, hsClientWith, hsCredential, hsDottedNote, hsLit, hsOpArg, hsOptionRows, hsString, hsVarName,
} from './utility_haskell'


// A readable Haskell type name for a field's canonical type.
function hsType(type: any): string {
  const k = canonKey(type)
  if ('STRING' === k) return 'String'
  if ('INTEGER' === k) return 'Int'
  if ('NUMBER' === k) return 'Double'
  if ('BOOLEAN' === k) return 'Bool'
  if ('ARRAY' === k) return '[Value]'
  return 'Value'
}


// The names a call of an operation takes, less those the model only assumes.
function taken(ent: any, op: string): string[] {
  const { items, fromParams } = opTypeShape(ent, op)
  const isData = 'create' === op || 'update' === op || 'patch' === op
  const sent = new Set(selectablePoints(ent.op[op]).flatMap((pt: any) => pt.bf ?? []))
  return items.filter((it: any) => isData ? !it.assumed :
    fromParams || null != it.in || sent.has(it.name)).map((it: any) => it.name)
}


// The table of the operations that take each field, where the model gives one
// a need or a type of its own in some operation.
function fieldUse(ent: any, fields: any[]): string {
  const ops = ['load', 'list', 'create', 'update', 'patch', 'remove']
    .filter((op) => entityOps(ent).includes(op))
  const by = ops.map((op) => taken(ent, op))
  if (!fields.some((f) => 0 < Object.keys(f.op ?? {}).length) ||
    !fields.some((f) => by.some((names) => names.includes(f.n)))) {
    return ''
  }
  const row = (cells: string[]) => '| ' + cells.join(' | ') + ' |\n'
  return `### Field Usage by Operation

This table shows the fields that a call of each operation takes, not those it returns.

` + row(['Field', ...ops]) + row(['---', ...ops.map(() => '---')]) + fields.map((f) =>
    row(['`' + f.n + '`', ...by.map((names) => names.includes(f.n) ? 'Yes' : '-')])).join('') + '\n'
}


const LIST_ALL = ' The match is optional \u2014 pass an empty map to list all records.'

const OP_SIGNATURES: Record<string, { sig: string, returns: string, desc: string }> = {
  load: {
    sig: 'eLoad ent match ctrl :: IO Entity',
    returns: 'the entity',
    desc: 'Load a single entity matching the given criteria. Resolves to the entity, whose record `eDataGet` reads, and raises on error.',
  },
  list: {
    sig: 'eList ent match ctrl :: IO [Entity]',
    returns: 'one entity per record',
    desc: 'List entities matching the given criteria.' + LIST_ALL + ' Resolves to one entity per record and raises on error.',
  },
  create: {
    sig: 'eCreate ent data ctrl :: IO Entity',
    returns: 'the created entity',
    desc: 'Create a new entity with the given data. Resolves to the created entity and raises on error.',
  },
  update: {
    sig: 'eUpdate ent data ctrl :: IO Entity',
    returns: 'the updated entity',
    desc: 'Update an existing entity. The data must include the entity `id`. Resolves to the updated entity and raises on error.',
  },
  patch: {
    sig: 'ePatch ent data ctrl :: IO Entity',
    returns: 'the patched entity',
    desc: 'Change part of an existing entity: only the fields given are sent. The data must include the entity `id`. Resolves to the patched entity and raises on error.',
  },
  remove: {
    sig: 'eRemove ent match ctrl :: IO Entity',
    returns: 'the removed entity',
    desc: 'Remove the entity matching the given criteria. Resolves to the entity, marked as deleted (`eDeleted`); it keeps the data it held. Raises on error.',
  },
}


const ReadmeRef = cmp(function ReadmeRef(props: any) {
  const { target } = props
  const { model } = props.ctx$

  const entity = getModelPath(model, `main.${KIT}.entity`)

  const publishedEntities = each(entity).filter((e: any) => e.active !== false)
  const client = hsCredential(model, target, [['base', 'Str "https://api.example.com"']])


  File({ name: 'REFERENCE.md' }, () => {

    Content(`# ${model.Name} ${target.title} SDK Reference

Complete API reference for the ${model.Name} ${target.title} SDK.


## Client

### Constructors

\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
import qualified SdkClient as Sdk
import VoxgigStruct (Value (..), pattern Str)
import SdkHelpers (jo${client.helpers})
${client.imports}
makeClient :: IO Sdk.Client
makeClient = do
${client.lines}  Sdk.newSdk opts
\`\`\`

Construct a live SDK client.

**Functions:**

| Function | Signature | Description |
| --- | --- | --- |
| \`newSdk\` | \`Value -> IO Client\` | Construct a client from an options map. |
| \`newSdk0\` | \`IO Client\` | Construct a client with defaults. |

**Options (map keys):**

| Key | Type | Description |
| --- | --- | --- |
${hsOptionRows(model, (name: string) => '`' + name + '`', target)}${hsDottedNote(model, target)}

### Test constructors

\`\`\`haskell
client <- Sdk.testSdk0
\`\`\`

\`testSdk :: Value -> Value -> IO Client\` constructs a test client with mock
features active (\`testSdk0 :: IO Client\` for the no-argument form). Pass
\`VNoval\` for defaults.


### Entity accessors

`)


    // Entity factory functions
    publishedEntities.map((ent: any) => {
      const eFn = hsVarName(ent.name)
      Content(`#### \`${eFn} :: Client -> Value -> IO Entity\`

Construct a \`${ent.Name}\` entity bound to the client. Pass \`VNoval\` for no initial options.

`)
    })


    Content(`### HTTP escape hatches

#### \`direct :: Client -> Value -> IO Value\` (module \`SdkFeatures\`)

Make a direct HTTP request to any API endpoint. Returns a result \`Value\` with
\`ok\`, \`status\`, \`headers\`, \`data\`, and \`text\` (or \`err\` on failure). This
escape hatch never raises — branch on \`getp result "ok"\`.

**Argument (map keys):**

| Key | Type | Description |
| --- | --- | --- |
| \`path\` | \`String\` | URL path with optional \`{param}\` placeholders. It can hold a query. |
| \`method\` | \`String\` | HTTP method (default: \`"GET"\`). |
| \`params\` | \`Value\` | Path parameter values. |
| \`query\` | \`Value\` | Query string parameters, added after a query in the path. |
| \`headers\` | \`Value\` | Request headers (merged with defaults). |
| \`body\` | \`Value\` | Request body (maps are JSON-serialized). |

#### \`prepare :: Client -> Value -> IO Value\` (module \`SdkFeatures\`)

Prepare a fetch definition without sending. Returns the \`fetchdef\` and raises on error.

`)

    ;(Sdkgen as any).ReadmeRefEvents?.({ target, data: '`eDataGet`', direct: '`direct`' })


    // Entity reference sections
    publishedEntities.map((ent: any) => {
      const opnames = entityOps(ent)
      const fields = Object.values(ent.fields || {})
      const idF = entityIdField(ent)
      const eFn = hsVarName(ent.name)

      Content(`
---

## ${ent.Name}

`)

      if (fact(ent, 'desc').inline) {
        Content(`${fact(ent, 'desc').inline}

`)
      }

      Content(`\`\`\`haskell
  ent <- Sdk.${eFn} sdk VNoval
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
          Content(`| \`${field.n}\` | \`${hsType(field.t)}\` | ${req} | ${desc} |
`)
        })

        Content(`
`)

        Content(fieldUse(ent, fields))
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
              ? `[${matchItems.map((it: any) =>
                `(${hsString(it.name)}, ${hsLit(it.type,
                  it.name === idF ? ent.name + '_id' : it.name)})`).join(', ')}]`
              : '[]'
            Content(`\`\`\`haskell
  ent <- Sdk.${eFn} sdk VNoval
  match <- jo ${arg}
  ctrl <- emptyMap
  result <- Sdk.e${opname.charAt(0).toUpperCase() + opname.slice(1)} ent match ctrl
\`\`\`

`)
          }
          else if ('list' === opname) {
            Content(`\`\`\`haskell
  ent <- Sdk.${eFn} sdk VNoval
  match <- ${hsOpArg(ent, 'list')}
  ctrl <- emptyMap
  results <- Sdk.eList ent match ctrl   -- one ENTITY per record
  datas <- mapM Sdk.eDataGet results
\`\`\`

`)
          }
          else if ('create' === opname) {
            const createItems = opRequestShape(ent, 'create').items
              .filter((it: any) => !it.optional)
            Content(`\`\`\`haskell
  ent <- Sdk.${eFn} sdk VNoval
  d <- jo
    [`)
            createItems.map((it: any, i: number) => {
              const bracket = 0 === i ? ' ' : ', '
              Content(`${bracket}(${hsString(it.name)}, ${hsLit(it.type, 'example_' + it.name)})   -- ${hsType(it.type)}
    `)
            })
            Content(`]
  ctrl <- emptyMap
  result <- Sdk.eCreate ent d ctrl   -- the ENTITY
  d2 <- Sdk.eDataGet result
\`\`\`

`)
          }
          else if ('update' === opname || 'patch' === opname) {
            const updateItems = opRequestShape(ent, opname).items
              .filter((it: any) => !it.optional || it.name === idF)
              .sort((a: any, b: any) =>
                (a.name === idF ? 0 : 1) - (b.name === idF ? 0 : 1))
            const updateLines = updateItems.map((it: any, i: number) => {
              const bracket = 0 === i ? ' ' : ', '
              return `${bracket}(${hsString(it.name)}, ${hsLit(it.type,
                it.name === idF ? ent.name + '_id' : it.name)})`
            }).join('\n    ')
            Content(`\`\`\`haskell
  ent <- Sdk.${eFn} sdk VNoval
  d <- jo
    [${updateLines}
    ]${bodyless(ent.op[opname]) ? '' :
              '  -- ' + ('patch' === opname ? 'only the fields to change' : 'fields to update')}
  ctrl <- emptyMap
  result <- Sdk.${'patch' === opname ? 'ePatch' : 'eUpdate'} ent d ctrl   -- the ENTITY
  d2 <- Sdk.eDataGet result
\`\`\`

`)
          }

          if ('create' === opname || 'update' === opname || 'patch' === opname) {
            const note = bodyNote(ent.op[opname], {
              tier: codecTier(target),
              values: 'a `VStr` holding the bytes',
              feature: featureDocs(model, target).some((f: any) => 'binary' === f.name),
            })
            if ('' !== note) Content(note)
          }
        })
      }


      // Common methods
      Content(`### Common Fields

#### \`eDataGet :: IO Value\`

Get a copy of the entity data.

#### \`eDataSet :: Value -> IO ()\`

Set the entity data to a copy of the value.

#### \`eStream :: String -> Value -> Value -> IO [Value]\`

Run an operation as a lazy stream of result items.

#### \`eMake :: IO Entity\`

Create a new \`${ent.Name}\` entity with the same options.

#### \`eName :: String\`

The entity name.

`)
    })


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

      const off = activeFeatures.filter((f: any) => !f.on)
      if (0 < off.length) {
        const auth = fact(model.main[KIT], 'auth')
        const client = hsClientWith(model, target, auth.refuses, auth.refuses && auth.secret,
          off.map((f: any): [string, string] => [`feature.${f.name}.active`, 'VBool True']),
          off.map((f: any) => f.name))
        Content(`

${(Sdkgen as any).activationNote?.(off) ?? 'Features are activated via the `feature` option:'}

\`\`\`haskell
${client.lines}\`\`\`

`)
      }
      ReadmeRefFeatures({ target })
    }

  })
})




export {
  ReadmeRef
}
