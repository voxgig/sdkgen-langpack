import { cmp, Content, entityIdField, entityOps, exampleParts } from '@voxgig/sdkgen'
import { KIT, getModelPath } from '@voxgig/apidef'

import { leanClientOptions } from './utility_lean'

import { LANG } from './Language_lean'

// The first entity with an operation: its list, or else its first operation.
function firstCall(model: any): string | null {
  const ents: any[] = Object.values(getModelPath(model, `main.${KIT}.entity`) || {})
  const ent = ents.find((e: any) => false !== e.active && 0 < entityOps(e).length)
  if (null == ent) return null
  const ops = entityOps(ent)
  const op = ops.includes('list') ? 'list' : ops[0]
  const { factory, arg } = exampleParts(LANG, { model, ent, op, idF: entityIdField(ent) })
  return `${factory}.${op} sdk ${'update' === op || 'patch' === op ? '(← emptyMap) ' : ''}${arg}`
}

const ReadmeQuick = cmp(function ReadmeQuick(props: any) {
  const { target, ctx$: { model } } = props
  const call = firstCall(model)

  Content(`Construct a client with \`Sdk.newSdk\`${null == call ? '' : ' and call an entity op'}. Everything runs
in struct's \`SIO\` monad, so wrap your calls and \`.run\` them on a fresh \`mkCtx\`:

\`\`\`lean
import SdkClient

open VoxgigStruct

def main : IO Unit := do
  let ctx ← mkCtx
  (do
    let sdk ← Sdk.newSdk ${leanClientOptions(model, target, '    ')}
${null == call ? '    IO.println "client ready"' : `    let result ← ${call} (← emptyMap)
    IO.println s!"result: {← stringify result}"`}
  ).run ctx
\`\`\`

`)
})

export { ReadmeQuick }
