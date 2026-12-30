import {
  cmp, Content, pickExampleEntity, exampleVarName, directRoute, cdTarget, fact, entityListVar,
  graphqlApi, ReadmeHowtoGraphql,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
  nom,
} from '@voxgig/apidef'

import {
  DART_FETCH_EXAMPLE, clientPairs, credentialPairs, dartEntries, dartString, dartTestCall,
} from './utility_dart'

import { LANG, dartAccessor } from './Language_dart'


const ReadmeHowto = cmp(function ReadmeHowto(props: any) {
  const { target, ctx$: { model } } = props
  const dx = directRoute(model)
  const directArgs = `'path': ${dartString(dx.path)},
  'method': ${dartString(dx.method)},
  'params': {${dartString(dx.param)}: 'example'},`
  const kit = model.main[KIT]
  const ENV = fact(kit, 'env')

  const entity = getModelPath(model, `main.${KIT}.entity`)
  // Pick an entity with a real op (prefer a read op) — never fabricate a
  // `load` on an op-less entity. primaryOp is null only when NO entity
  // exposes any op (a direct()-only SDK).
  const { entity: exampleEntity, primaryOp } = pickExampleEntity(entity)
  const eName = exampleEntity ? nom(exampleEntity, 'Name') : 'Entity'
  const eVar = exampleVarName(eName.toLowerCase(), LANG)
  const testCall = exampleEntity && primaryOp ? dartTestCall(model, exampleEntity, primaryOp, '') : null
  const testArg = testCall ? testCall.arg : ''

  // The op-driven test-mode line, shown only when the SDK has an entity op.
  // A direct()-only SDK (no ops anywhere) shows a direct() call instead.
  const testModeExample = 'list' === primaryOp
    ? `// list returns one entity per record and throws on error;
// data() reads each mock record.
final ${entityListVar(eVar, LANG)} = await client.${dartAccessor(eName)}().list(${testArg});
for (final item in ${entityListVar(eVar, LANG)}) {
  print(item.data());
}`
    : primaryOp
    ? `// Entity ops return the entity and throw on error;
// data() reads its mock record.
final ${eVar} = await client.${dartAccessor(eName)}().${primaryOp}(${testArg});
print(${eVar}.data());`
    : `final result = await client.direct({'path': ${dartString(dx.path)}, 'method': ${dartString(dx.method)}});
print(result);`

  // What the live tests read: the key, the Basic secret, the server variables.
  const apikeyEnvLine = fact(kit, 'auth').apikey
    ? `\nexport ${ENV.apikey}=<your-key>${fact(kit, 'auth').secret ? `\nexport ${ENV.secret}=<your-secret>` : ''}`
    : ''
  const serverEnvLine = fact(kit, 'server').filter((v: any) => v.required)
    .map((v: any) => `\nexport ${ENV.server[v.name]}=<${v.name}>`).join('')
  const defaulted = fact(kit, 'server').filter((v: any) => !v.required)
  const liveEnvNote = (0 === defaulted.length ? '' :
    defaulted.map((v: any) => '`' + ENV.server[v.name] + '`').join(', ') +
    (1 === defaulted.length ? ', when set, replaces its server variable\'s default.\n'
      : ', when set, replace their server variables\' defaults.\n')) +
    'Each entity\'s tests also read `' + ENV.prefix + '_TEST_<ENTITY>_ENTID`, with the\n' +
    'entity\'s name in capitals: a JSON object of the ids of existing records, for\n' +
    'the tests that do not create their own.\n\n'

  if (graphqlApi(model)) {
    ReadmeHowtoGraphql({ target })
  }
  else {
    Content(`### Make a direct HTTP request

For endpoints not covered by entity methods:

\`\`\`dart
final result = await client.direct({
  ${directArgs}
});

if (true == result['ok']) {
  print(result['status']);  // 200
  print(result['data']);    // response body
} else {
  // A non-2xx response carries status + data (the error body); a
  // transport-level failure carries err instead. direct() never throws —
  // branch on result['ok'].
  print(result['status']);
  print(result['err']);
}
\`\`\`

### Prepare a request without sending it

\`\`\`dart
// prepare() returns the fetch definition (or an error value on failure).
final fetchdef = await client.prepare({
  ${directArgs}
});

print(fetchdef['url']);
print(fetchdef['method']);
print(fetchdef['headers']);
\`\`\`

`)
  }

  Content(`### Use test mode

Create a mock client for unit testing — no server required:

\`\`\`dart
${testCall ? testCall.client : `final client = ${model.const.Name}SDK.test();`}

${testModeExample}
\`\`\`

### Use a custom fetch function

Replace the HTTP transport with your own function. It returns the
response as a map: its \`status\`, \`statusText\` and \`headers\`, its text
as \`body\`, and a \`json\` function that returns the parsed body. A
\`body\` of \`null\` says that there is nothing to read; without the key, the
answer is read by its \`json\`.

\`\`\`dart
${DART_FETCH_EXAMPLE}

final client = ${model.const.Name}SDK({${dartEntries(clientPairs(model, target, [...credentialPairs(model),
    ['base', "'http://localhost:8080'"], ['system.fetch', 'mockFetch']]), '  ', true)}
});
\`\`\`

### Run live tests

Set the live-mode environment variables:

\`\`\`bash
export ${ENV.live}=TRUE${apikeyEnvLine}${serverEnvLine}
\`\`\`

${liveEnvNote}Then run:

\`\`\`bash
${cdTarget(target)}dart run test/main.dart
\`\`\`

`)

})


export {
  ReadmeHowto
}
