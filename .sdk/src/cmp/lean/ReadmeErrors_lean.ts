
import {
  cmp, configDefinition, Content, entityIdField, fact, matchExampleItems, requiredItems,
  canonScalarKey, targetFeatures,
} from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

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


// The paragraph on a 401 or 403 sent without a credential: none without
// `needs`, as from an older sdkgen, or where the primary scheme signs.
function unauthenticated(model: any, target: any): string {
  const def = configDefinition(model, target.name).def
  const needs: string[] = def.needs ?? []
  const schemes: any[] = fact(model.main[KIT], 'schemes')
  if (0 === needs.length || schemes.some((s) => s.primary && 'hmac' === s.kind)) {
    return ''
  }
  const secrets = Object.values(targetFeatures(model, target))
    .some((f: any) => 'secrets' === f?.name && false !== f.active)
  const secretsLine = secrets ? `
Nor does a client whose \`secrets\` feature is active, since the feature
places its credential after the step that decides the ending.` : ''
  const bought = secrets && (fact(model.main[KIT], 'sets') as any[])
    .some((s: any) => (s.feature ?? []).includes('secrets')) ? `
Where the \`secrets\` feature is not active and the client holds no token, a
request of a set that buys its token goes without one, and the message ends
by naming the option and the feature.` : ''

  // Construction refuses a client without its credential.
  if (0 < (def.credential ?? []).length) {
    return `An operation answered \`401\` or \`403\` fails with the code
\`request_status\` and that status. A client made with its
${needs.map((need) => '`' + need + '`').join(' or ')} option unset is refused${secrets
    ? ' unless its `secrets` feature\nis active' : ''}, so outside test mode the one ending the message can gain
is for a client with auth switched off:
\`request: 401: Unauthorized: auth is switched off for this client\`.
The ending states a fact about the client's options, not about what
reached the server, so a credential added another way, such as another
header, a cookie, a hook or the caller's own transport, does not change
it. A request gets no ending where it carries a header the caller set in
the \`headers\` option under the scheme's own header name.${secretsLine}

`
  }

  const named = needs.map((need) => '`' + need + '`').join(' and ')
  const all = 'the ' + needs.join(' and ') + (1 < needs.length ? ' options are' : ' option is') + ' not set'
  return `An operation answered \`401\` or \`403\` fails with the code
\`request_status\` and that status. Where the client put no credential on
the request${1 < needs.length
    ? `, the message ends by naming whichever of its ${named} options
are not set. With ${2 === needs.length ? 'neither' : 'none of them'} set, it reads:`
    : ` and its ${named} option is not set, the message ends by saying
so:`}
\`request: 401: Unauthorized: ${all}\`.
With auth switched off, it ends \`auth is switched off for this client\`
instead. The ending states a fact about the client's options, not about
what reached the server, so a credential added another way, such as
another header, a cookie, a hook or the caller's own transport, does not
change it. A request gets neither ending where the client put a credential
on it from its options, or where it carries a header the caller set in
the \`headers\` option under the scheme's own header name.${secretsLine}${bought}

`
}


// The README's error section. lean has no direct(): every call is an entity
// operation, which throws, or returns with the error in its control map.
const ReadmeErrors = cmp(function ReadmeErrors(props: any) {
  const { entity, op, target, ctx$: { model } } = props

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
  Content(unauthenticated(model, target))
})


export {
  ReadmeErrors
}
