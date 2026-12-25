import {
  cmp, Content, cdTarget, entityIdField, entityItemsPhrase, entityListVar, entityOps,
  entityPrimaryOp, exampleParts, fact,
} from '@voxgig/sdkgen'

import { KIT, getModelPath, nom } from '@voxgig/apidef'

import { leanClientOptions, leanCommands } from './utility_lean'

import { LANG } from './Language_lean'


// The calls a quick start makes on an entity: its list and load, or its
// primary operation where it has neither.
function quickCalls(model: any, ent: any): string {
  const primary = entityPrimaryOp(ent)
  const name = nom(ent, 'Name').toLowerCase()
  return entityOps(ent)
    .filter((op: string) => 'list' === op || 'load' === op || primary === op)
    .map((op: string) => {
      const { v, factory, arg } = exampleParts(LANG, { model, ent, op, idF: entityIdField(ent) })
      const result = 'list' === op ? entityListVar(v, LANG) : v
      const what = 'list' === op ? `List all ${entityItemsPhrase(name)} (one record each` :
        `${op.charAt(0).toUpperCase() + op.slice(1)} ${'create' === op ? 'a new' : 'a specific'} ` +
        `${name} (returns its record`
      const match = 'update' === op || 'patch' === op ? '(← emptyMap) ' : ''
      return `
    -- ${what}, throws on error)
    let ${result} ← ${factory}.${op} sdk ${match}${arg} (← emptyMap)
    IO.println (← stringify ${result})
`
    }).join('')
}


// The Lean stanza of the top-level (multi-language) README quick start.
const ReadmeTopQuick = cmp(function ReadmeTopQuick(props: any) {
  const { target, ctx$: { model } } = props

  // A generator that names no entity for this page leaves the client alone.
  const named = getModelPath(model, `main.${KIT}.entity`)[fact(model.main[KIT], 'quick').top.entity]
  const calls = null == named ? '' : quickCalls(model, named)

  Content(`\`\`\`lean
import SdkClient
open VoxgigStruct

def main : IO Unit := do
  let ctx ← mkCtx
  (do
    let sdk ← Sdk.newSdk ${leanClientOptions(model)}
${'' === calls ? '    IO.println s!"client ready"\n' : calls}  ).run ctx
\`\`\`

Build it with \`${cdTarget(target)}${leanCommands(model, target).build}\`.

`)
})

export { ReadmeTopQuick }
