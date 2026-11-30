
import { cmp, Content, entityIdField, matchExampleItems, requiredItems, canonScalarKey } from '@voxgig/sdkgen'

import { leanClientOptions, leanString } from './utility_lean'


function leanLit(type: any): string {
  const k = canonScalarKey(type)
  if ('INTEGER' === k || 'NUMBER' === k) return '.num 1'
  if ('BOOLEAN' === k) return '.bool true'
  return '.str "example"'
}


// An example call's arguments, after the client: a list's required
// parameters, else the operation's and the entity's id, and a data map for
// an operation that sends one.
function leanOpArgs(ent: any, op: string): string {
  const idF = entityIdField(ent)
  const items = 'list' === op ? requiredItems(ent, 'list') : matchExampleItems(ent, op, idF)
  const map = 0 === items.length ? '(← emptyMap)' : '(← newMap #[' + items.map((it: any) =>
    '(' + leanString(it.name) + ', ' + (it.name === idF ? '.str "example_id"' : leanLit(it.type)) +
    ')').join(', ') + '])'
  if ('create' === op) return map
  if ('update' === op || 'patch' === op) return '(← emptyMap) ' + map
  return map
}


// The README's error section. lean has no direct(): every call is an entity
// operation, which throws, or returns with the error in its control map.
const ReadmeErrors = cmp(function ReadmeErrors(props: any) {
  const { entity, op, ctx$: { model } } = props

  if (null == entity || null == op) {
    Content(`An entity operation throws an \`IO.userError\` on failure; with \`throw\` set
to \`false\` in its control map it returns instead, and the map's \`err\` holds
the error.

`)
    return
  }

  const ns = entity.name.charAt(0).toUpperCase() + entity.name.slice(1)
  const args = leanOpArgs(entity, op)

  Content(`Entity operations throw an \`IO.userError\` on failure, so wrap them in
\`try\` / \`catch\`:

\`\`\`lean
import SdkClient

open VoxgigStruct

def main : IO Unit := do
  let ctx ← mkCtx
  (do
    let sdk ← Sdk.newSdk ${leanClientOptions(model)}
    try
      let result ← ${ns}.${op} sdk ${args} (← emptyMap)
      IO.println s!"result: {← stringify result}"
    catch err =>
      IO.eprintln s!"${op} failed: {err}"
  ).run ctx
\`\`\`

With \`throw\` set to \`false\` in the control map the operation returns
instead, and the map's \`err\` holds the error:

\`\`\`lean
    let ctrl ← newMap #[("throw", .bool false)]
    let _ ← ${ns}.${op} sdk ${args} ctrl
    let err ← getprop ctrl (.str "err") .noval
    if !(isNullish err) then
      IO.eprintln s!"${op} failed: {← stringify err}"
\`\`\`

`)
})


export {
  ReadmeErrors
}
