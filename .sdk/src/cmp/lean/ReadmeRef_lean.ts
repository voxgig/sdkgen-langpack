import {
  actionUses, cmp, Content, File, ReadmeRefActions, ReadmeRefFeatures, bodyNote, codecTier, entityOps,
  featureDocs, optionPath,
} from '@voxgig/sdkgen'
import { KIT, getModelPath } from '@voxgig/apidef'

import { leanLit, leanNamespace, leanOptions } from './utility_lean'


// Lean emitted no REFERENCE.md at all. Every other per-language ReadmeRef
// opens the File itself; this one only called Content(), so its module table
// was written into no file and dropped, and lean was the one target shipping
// no reference. Opening the File fixes that and gives the shared feature
// reference somewhere to land.
const ReadmeRef = cmp(function ReadmeRef(props: any) {
  const { target, ctx$ } = props
  const { model } = ctx$

  // A Lean string holds UTF-8 text, so bytes are not sent yet.
  const feature = featureDocs(model, target).some((f: any) => 'binary' === f.name)
  const entities = (Object.values(getModelPath(model, `main.${KIT}.entity`) || {}) as any[])
    .filter((e: any) => false !== e.active)
  const ops = entities.flatMap((e: any) => entityOps(e))
  const limit = optionPath(model, 'limit.buffer')
  const bodyWords = () => ({ tier: codecTier(target), feature, values: 'a `String`', binary: false })
  const notes = entities
    .flatMap((e: any) => entityOps(e)
      .filter((op: string) => 'create' === op || 'update' === op || 'patch' === op)
      .map((op: string) => ({
        call: leanNamespace(e) + '.' + op,
        note: bodyNote(e.op[op], bodyWords()),
      })))
    .filter((n: any) => '' !== n.note)

  File({ name: 'REFERENCE.md' }, () => {

    Content(`# ${model.Name} ${target.title} SDK Reference

Complete API reference for the ${model.Name} ${target.title} SDK.


## Modules

| Module | Purpose |
| --- | --- |
| \`SdkClient\` | \`Sdk.newSdk\` / \`Sdk.testSdk\` and the per-entity op namespaces |
| \`SdkConfig\` | the embedded API model (JSON) |
| \`SdkRuntime\` | the config-driven operation pipeline and curl transport |
| \`SdkUtility\` | request-shaping utilities (spec, url, params, transforms, result) |
| \`SdkJson\` | JSON text to struct \`Value\` |
| \`VoxgigStruct\` | the vendored voxgig struct value model |


## Memory

Each operation runs in \`VoxgigStruct.scope\` and releases the nodes and ids
it made, keeping its result and what it wrote into the \`ctrl\` options and
the client's \`track\` map. A handle kept past that raises
\`struct: a node handle (...) was used after the scope that made it ended\`.
Build a client outside any scope, keep nothing an operation made in Lean
state, use one \`Ctx\` per thread, and run long-lived work in scopes of your
own; the README's account of memory gives the reasons and the features that
keep records.


`)

    for (const entity of entities.filter((e: any) => 0 < actionUses(e).length)) {
      const ns = leanNamespace(entity)
      Content(`## ${ns}

`)
      ReadmeRefActions({
        target,
        entity,
        words: bodyWords,
        call: (op: string, args: any[]) =>
          `let ${'list' === op ? 'results' : 'result'} ← ${ns}.${op} sdk ${'update' === op || 'patch' === op ?
            '(← emptyMap) ' : ''}${leanOptions(args.map((it) => [it.name, leanLit(it.type, it.text)]))} (← emptyMap)`,
      })
    }

    if (0 < notes.length) {
      Content(`## Request bodies

${notes.map((n: any) => `### \`${n.call}\`\n\n${n.note}`).join('')}
`)
    }

    if (ops.some((op: string) => 'list' !== op)) {
      Content(`## Event streams

A server can answer a call with an event stream, a body of the type
\`text/event-stream\`, where the API declares JSON. The call returns when the
server has ended the stream. Its result then holds the text under \`$body\`:
read it with \`getprop result (.str "$body") .noval\`.
${null == limit ? '' : `A text longer than the \`${limit}\` option fails the operation with the
code \`response_too_large\`, and the SDK reads no more of it.
`}${ops.includes('list') ? `\
A \`list\` fails with the code \`response_content_type\`, because a stream is no
list.
` : ''}\
A body that is one JSON value is read as JSON, whatever its type says.
To read the events one by one, pass a transport of your own to
\`SdkRuntime.mkClientWith\`.

`)
    }

    Content(`## Features

`)

    ReadmeRefFeatures({ target })
  })
})

export { ReadmeRef }
