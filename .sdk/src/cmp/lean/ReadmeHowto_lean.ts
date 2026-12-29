import { cmp, Content, entityListVar, entityOps, fact, pickExampleEntity } from '@voxgig/sdkgen'
import { KIT, getModelPath, nom } from '@voxgig/apidef'

import { leanNamespace, leanTestCall, leanVarName } from './utility_lean'

import { LANG } from './Language_lean'

const ReadmeHowto = cmp(function ReadmeHowto(props: any) {
  const { target, ctx$ } = props
  const { model } = ctx$

  const entity = getModelPath(model, `main.${KIT}.entity`) || {}
  const active = Object.values(entity).filter((e: any) => e.active !== false) as any[]

  const loader = active.find((e: any) => entityOps(e).includes('load'))
  if (null != loader) {
    Content(`**Handle a missing record.** A \`load\` that finds nothing fails, as any
call the API refuses does. With \`throw\` set to \`false\` in its control map it
returns, and the map's \`err\` holds the \`status\` the API answered with, 404
for a missing record:

\`\`\`lean
let ctrl ← newMap #[("throw", .bool false)]
let record ← ${leanNamespace(loader)}.load sdk m ctrl
let err ← getprop ctrl (.str "err") .noval
if isNullish err then
  IO.println (← stringify record)
else
  IO.println s!"failed with status {← stringify (← getprop err (.str "status") .noval)}"
\`\`\`

`)
  }

  if (null != loader) {
    Content(`**Run a long-lived program.** Each operation releases what it made, but
a result it returns stays on the heap after you drop it. Run each unit of work
in a scope of your own that returns a scalar, and keep what you need as Lean
data. A scope releases nothing when an error leaves it, so read the error from
the control map there:

\`\`\`lean
for id in ids do
  let _ ← scope (do
    let ctrl ← newMap #[("throw", .bool false)]
    let _ ← ${leanNamespace(loader)}.load sdk (← newMap #[("id", .str id)]) ctrl
    let err ← getprop ctrl (.str "err") .noval
    IO.println (if isNullish err then s!"{id} found" else s!"{id} failed")
    pure .noval)
\`\`\`

Build \`sdk\` before the loop, outside every scope.

`)
  }

  const { entity: example, primaryOp } = pickExampleEntity(entity)
  if (null != example && null != primaryOp) {
    const { client, args } = leanTestCall(example, primaryOp, '    ')
    const one = leanVarName(example.name)
    const got = 'list' === primaryOp ? entityListVar(one, LANG) : one

    Content(`**Test without a server.** \`Sdk.testSdk0\` takes seed data and answers
operations from an in-memory store, so entity behaviour can be exercised
offline:

\`\`\`lean
import SdkClient

open VoxgigStruct

def main : IO Unit := do
  let ctx ← mkCtx
  (do
${client}
    let ${got} ← ${leanNamespace(example)}.${primaryOp} sdk ${args} (← emptyMap)
    IO.println (← stringify ${got})
  ).run ctx
\`\`\`

`)
  }

  // The build phase writes the per-entity test data under `.sdk/test/entity/`.
  if (fact(model.main[KIT], 'build') && 0 < active.length) {
    const sdkrel = null != ctx$.sdkrelpath ? ctx$.sdkrelpath : fact(target, 'sdkrel')
    const seed = ('.' === sdkrel ? '' : sdkrel + '/') + '.sdk/test/entity/' +
      active[0].name + '/' + nom(active[0], 'Name') + 'TestData.json'

    Content(`The generated test data has the shape of a seed, so one of its files serves too:

\`\`\`lean
let seed ← SdkJson.jsonRead (← IO.FS.readFile "${seed}")
let sdk ← Sdk.testSdk0 seed
\`\`\`

`)
  }
})

export { ReadmeHowto }
