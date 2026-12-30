
import {
  cmp, configDefinition, Content, entityListVar, exampleVarName, fact, graphqlApi,
  ReadmeErrorsGraphql, ReadmeErrorsValues, targetFeatures,
} from '@voxgig/sdkgen'

import { KIT, nom } from '@voxgig/apidef'

import { dartOpArg, dartString } from './utility_dart'

import { LANG, dartAccessor } from './Language_dart'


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
  // A set that refreshes its token goes without one where the feature is off.
  const refreshed = placers.includes('secrets') && (fact(model.main[KIT], 'sets') as any[])
    .some((s: any) => (s.feature ?? []).includes('secrets')) ? `
Where ${1 === placers.length ? 'the `secrets` feature is not active' :
      'neither the `secrets` nor the `station` feature is active'} and the client holds no token, a
request of a set that refreshes its token goes without one, and the message ends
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
reached the server, so a credential added another way, such as under
another name, by a hook or by the caller's own transport, does not change
it. A request gets no ending where it carries a credential the caller set
under the scheme's own name.${placed}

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
under another name, by a hook or by the caller's own transport, does not
change it. A request gets neither ending where the client put a credential
on it, or where it carries one the caller set under the scheme's own name.${placed}${refreshed}

`
}


// The README's error section: an entity operation throws, and direct()
// answers with the result map instead.
const ReadmeErrors = cmp(function ReadmeErrors(props: any) {
  const { entity, op, route, target, ctx$: { model } } = props

  if (null != entity && null != op) {
    const eName = nom(entity, 'Name')
    const v = exampleVarName(eName.toLowerCase(), LANG)
    const call = `await client.${dartAccessor(eName)}().${op}(${dartOpArg(entity, op)})`
    const body = 'list' === op ? `  final ${entityListVar(v, LANG)} = ${call};
  for (final item in ${entityListVar(v, LANG)}) {
    print(item.data());
  }` : 'remove' === op ? `  ${call};
  print('removed');` : `  final ${v} = ${call};
  print(${v}.data());`

    Content(`Entity operations throw on failure, so wrap them in \`try\` / \`catch\`:

\`\`\`dart
try {
${body}
} catch (err) {
  print('${op} failed: $err');
}
\`\`\`

`)
    ReadmeErrorsValues({ target })
    Content(unauthenticated(model, target))
  }

  ReadmeErrorsGraphql({ target, kinds: null != entity && null != op })
  if (graphqlApi(model)) {
    return
  }

  Content(`\`direct()\` does **not** throw — it returns the result map. Branch on
\`ok\`; on failure \`status\` holds the HTTP status (for error responses) and
\`err\` holds a transport error:

\`\`\`dart
final result = await client.direct({
  'path': ${dartString(route.path)},
  'method': ${dartString(route.method)},
  'params': {${dartString(route.param)}: 'example_id'},
});

if (true != result['ok']) {
  print('request failed: \${result["status"]} \${result["err"]}');
}
\`\`\`

`)
})


export {
  ReadmeErrors
}
