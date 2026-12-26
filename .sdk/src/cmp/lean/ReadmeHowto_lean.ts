import { cmp, Content, entityListVar, entityOps, fact, pickExampleEntity } from '@voxgig/sdkgen'
import { KIT, getModelPath, nom } from '@voxgig/apidef'

import { leanTestCall, leanVarName } from './utility_lean'

import { LANG } from './Language_lean'

const ReadmeHowto = cmp(function ReadmeHowto(props: any) {
  const { target, ctx$ } = props
  const { model } = ctx$

  const entity = getModelPath(model, `main.${KIT}.entity`) || {}
  const active = Object.values(entity).filter((e: any) => e.active !== false) as any[]
  const ns = (e: any) => e.name.charAt(0).toUpperCase() + e.name.slice(1)

  const loader = active.find((e: any) => entityOps(e).includes('load'))
  if (null != loader) {
    Content(`**Handle a missing record.** A \`load\` that finds nothing yields a
non-map value, so match on it:

\`\`\`lean
match (← ${ns(loader)}.load sdk m (← emptyMap)) with
| .map _ => IO.println "found"
| _ => IO.println "not found"
\`\`\`

`)
  }

  if (null != loader) {
    Content(`**Run a long-lived program.** Each operation releases what it made, but
a result it returns stays on the heap after you drop it. Run each unit of work
in a scope of your own that returns a scalar, and keep what you need as Lean
data:

\`\`\`lean
for id in ids do
  let _ ← scope (do
    match (← ${ns(loader)}.load sdk (← newMap #[("id", .str id)]) (← emptyMap)) with
    | .map _ => IO.println s!"{id} found"
    | _ => IO.println s!"{id} not found"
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
    let ${got} ← ${ns(example)}.${primaryOp} sdk ${args} (← emptyMap)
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
