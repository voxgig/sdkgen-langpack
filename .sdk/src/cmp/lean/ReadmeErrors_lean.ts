
import {
  cmp, configDefinition, Content, entityIdField, fact, matchExampleItems, requiredItems,
  targetFeatures,
} from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { leanClientOptions, leanLit, leanOptions } from './utility_lean'


// What an example call takes before its control map: a list's required
// parameters, else the operation's and the entity's id.
function leanOpArgs(ent: any, op: string): string {
  const idF = entityIdField(ent)
  const items = 'list' === op ? requiredItems(ent, 'list') : matchExampleItems(ent, op, idF)
  const map = leanOptions(items.map((it: any) =>
    [it.name, leanLit(it.type, it.name === idF ? 'example_id' : 'example')]))
  return 'update' === op || 'patch' === op ? '(← emptyMap) ' + map : map
}


// The features that place the credential after the auth step.
const PLACERS = ['secrets', 'station']


// The paragraph on a 401 or 403 sent without a credential: none without
// `needs`, as from an older sdkgen, or where the primary scheme signs.
function unauthenticated(model: any, target: any): string {
  const def = configDefinition(model, target.name).def
  const needs: string[] = def.needs ?? []
  const schemes: any[] = fact(model.main[KIT], 'schemes')
  if (0 === needs.length || schemes.some((s) => s.primary && 'hmac' === s.kind)) {
    return ''
  }
  const placers = PLACERS.filter((name) => Object.values(targetFeatures(model, target))
    .some((f: any) => name === f?.name && false !== f.active))
  const features = placers.map((name) => '`' + name + '`').join(' or ')
  const placed = 0 === placers.length ? '' : 1 === placers.length ? `
Nor does a client whose ${features} feature is active, since the feature
places its credential after the step that decides the ending.` : `
Nor does a client whose ${features} feature is active,
since either feature places its credential after the step that decides
the ending.`
  // A set that buys its token goes without one where the feature is off.
  const bought = placers.includes('secrets') && (fact(model.main[KIT], 'sets') as any[])
    .some((s: any) => (s.feature ?? []).includes('secrets')) ? `
Where ${1 === placers.length ? 'the `secrets` feature is not active' :
      'neither the `secrets` nor the `station` feature is active'} and the client holds no token, a
request of a set that buys its token goes without one, and the message ends
by naming the option and the feature.` : ''

  // Construction refuses a client without its credential.
  if (0 < (def.credential ?? []).length) {
    return `An operation answered \`401\` or \`403\` fails with the code
\`request_status\` and that status. A client made with its
${needs.map((need) => '`' + need + '`').join(' or ')} option unset is refused${0 < placers.length
    ? ' unless its ' + features + ' feature\nis active' : ''}, so outside test mode the one ending the message can gain
is for a client with auth switched off:
\`request: 401: Unauthorized: auth is switched off for this client\`.
The ending states a fact about the client's options, not about what
reached the server, so a credential added another way, such as another
header, a cookie, a hook or the caller's own transport, does not change
it. A request gets no ending where it carries a header the caller set in
the \`headers\` option under the scheme's own header name.${placed}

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
on it, from its options or from a header the call passed, or where it
carries a header the caller set in the \`headers\` option under the
scheme's own header name.${placed}${bought}

`
}


// lean has no direct(): a call throws, or returns with the error in its control map.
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
    let sdk ← Sdk.newSdk ${leanClientOptions(model, target, '    ')}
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
