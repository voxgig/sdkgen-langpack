
import {
  cmp, configDefinition, Content, entityIdField, entityListVar, fact, matchExampleItems,
  requiredItems, targetFeatures,
} from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { hsClient, hsLit, hsString, hsVarName } from './utility_haskell'

import { LANG } from './Language_haskell'


// An example call's argument: a list's required parameters, else the
// operation's and the entity's id.
function hsOpArg(ent: any, op: string): string {
  const idF = entityIdField(ent)
  const items = 'list' === op ? requiredItems(ent, 'list') : matchExampleItems(ent, op, idF)
  if (0 === items.length) return 'emptyMap'
  return 'jo [' + items.map((it: any) => '(' + hsString(it.name) + ', ' +
    hsLit(it.type, it.name === idF ? 'example_id' : 'example') + ')').join(', ') + ']'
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


// The README's error section: an entity operation raises, and F.direct
// answers with the result Value instead.
const ReadmeErrors = cmp(function ReadmeErrors(props: any) {
  const { entity, op, route, target, ctx$: { model } } = props
  const { imports, helpers, lines } = hsClient(model, target)

  if (null != entity && null != op) {
    const eFn = hsVarName(entity.name)
    const fn = 'e' + op.charAt(0).toUpperCase() + op.slice(1)
    const done = 'list' === op ?
      `Right ${entityListVar(eFn, LANG)} -> mapM_ (\\en -> putStrLn =<< stringify =<< Sdk.eDataGet en) ${entityListVar(eFn, LANG)}` :
      'remove' === op ? 'Right _ -> putStrLn "removed"' :
        `Right ${eFn} -> putStrLn =<< stringify =<< Sdk.eDataGet ${eFn}`

    Content(`Entity operations raise on failure (via \`Control.Exception.throwIO\`), so
catch the exception with \`Control.Exception.try\`:

\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
import Control.Exception (SomeException, try)
${imports}import qualified SdkClient as Sdk
import VoxgigStruct (Value (..), pattern Str, emptyMap, stringify)
import SdkHelpers (jo${helpers})

main :: IO ()
main = do
${lines}  ent <- Sdk.${eFn} sdk VNoval
  arg <- ${hsOpArg(entity, op)}
  ctrl <- emptyMap
  got <- try (Sdk.${fn} ent arg ctrl)
  case got of
    Left err -> putStrLn ("${op} failed: " ++ show (err :: SomeException))
    ${done}
\`\`\`

`)
    Content(unauthenticated(model, target))
  }

  Content(`\`F.direct\` does **not** raise — it returns the result \`Value\`. Branch on
\`ok\`; on failure \`status\` holds the HTTP status (for error responses) and
\`err\` holds a transport error:

\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
${imports}import qualified SdkClient as Sdk
import qualified SdkFeatures as F
import VoxgigStruct (Value (..), pattern Str, stringify)
import SdkHelpers (jo${helpers}, getp)

main :: IO ()
main = do
${lines}  params <- jo [(${hsString(route.param)}, Str "example_id")]
  args <- jo [("path", Str ${hsString(route.path)}), ("method", Str ${hsString(route.method)}), ("params", params)]
  result <- F.direct sdk args
  ok <- getp result "ok"
  case ok of
    VBool True -> pure ()
    _ -> do
      status <- stringify =<< getp result "status"
      err <- stringify =<< getp result "err"
      putStrLn ("request failed: " ++ status ++ " " ++ err)
\`\`\`

`)
})


export {
  ReadmeErrors
}
