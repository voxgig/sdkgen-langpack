import {
  cmp, Content, ReadmeHowtoGraphql, cdTarget, clientPairs, directRoute, envLocalAt, fact,
  graphqlApi, isAuthActive, optionPath, pickExampleEntity,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { LANG } from './Language_fsharp'
import {
  clientLet, credentialPairs, fenced, fsEachListed, fsPairLet, opHead, printed, signer, testExample,
  variablePairs, varOf,
} from './readme_fsharp'
import { failed } from './Wording_fsharp'
import { fsString } from './utility_fsharp'


const ReadmeHowto = cmp(function ReadmeHowto(props: any) {
  const { target, ctx$: { model } } = props
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const auth = fact(kit, 'auth')
  const server = fact(kit, 'server')
  const route = directRoute(model)
  const asked: [string, any][] = [
    ['path', fsString(route.path)],
    ['method', fsString(route.method)],
    ['params', [[route.param, '"example"']]],
  ]

  if (graphqlApi(model)) {
    ReadmeHowtoGraphql({ target })
  }
  else {
    Content(`### Make a direct HTTP request

For endpoints that no entity covers:

${fenced(fsPairLet('result', 'client.Direct', asked) + `

if unbox result["ok"] then
    printfn "%O" result["status"] // 200
    printfn "%O" result["data"] // the body, parsed
else
    // An answer that is an error has its status, and its body under data. Where no
    // answer came there is an err in their place.
    ${failed}`)}### Prepare a request without sending it

${fenced(`// Prepare gives what Direct would send, and raises an error where it fails.
${fsPairLet('fetchdef', 'client.Prepare', asked)}

printfn "%O" fetchdef["url"]
printfn "%O" fetchdef["method"]
printfn "%s" (StructUtils.jsonify (fetchdef["headers"]))`)}`)
  }

  const { entity, primaryOp } = pickExampleEntity(getModelPath(model, `main.${KIT}.entity`))
  const test = testExample(model, entity, primaryOp)
  const own = entity ? varOf(entity) : ''
  const tried = !(entity && primaryOp) ?
    fsPairLet('result', 'client.Direct', asked) + '\nprintfn "%O" result["status"]' :
    'list' === primaryOp ?
      fsEachListed(own, entity, test.call) :
      fsPairLet(own, opHead(entity, primaryOp), test.call) + `\n${printed(own)}`

  Content(`### Use test mode

Create a mock client for unit tests: no server required.${test.isSeeded ? ` A record that the
\`entity\` option seeds is found without one.` : ''}

${fenced(`${test.client}\n\n${tried}`)}`)

  // A client that requires its credential, or signs each request with it, is given it here
  // as well.
  const isSigning = signer(model, target)?.on
  const required = credentialPairs(model, target, (id) =>
    isSigning || auth.credential.includes(optionPath(model, id)))
  const options = clientPairs(model, target, LANG, [
    ...required,
    ['base', '"http://localhost:8080"'],
    ['system.fetch', 'mockFetch'],
  ])

  Content(`### Use a custom fetch function

Replace the HTTP transport with a function of your own. It takes the URL and the
fetch definition, and its answer gives the body through a \`json\` function:

${fenced(`let mockFetch (url: string) (fetchdef: Props) =
    let body () = box (props [ ("id", "mock01") ])

    props [
        "status", 200
        "statusText", "OK"
        "headers", props []
        "json", body
    ]

${clientLet(model, options)}`)}`)

  const extend = optionPath(model, 'extend')
  if (null != extend) {
    const switches = optionPath(model, 'feature')
    const extended = clientPairs(model, target, LANG, [
      ...required,
      ...variablePairs(model),
      ['feature', [['logger', [['active', 'true']]]]],
      ['extend', 'items [ logger ]'],
    ])

    Content(`### Add a feature of your own

A feature inherits \`BaseFeature\`, and overrides each stage of the
[pipeline](#the-operation-pipeline) that it hooks. Pass it in the \`${extend}\` option. Its
hooks run only while it is active: ${null == switches ? '' : `\`${switches}.<name>.active\` decides, and where the options
do not set it, `}the feature's own \`Active\` ${null == switches ? 'decides' : 'does'}:

${fenced(`let logger =
    { new BaseFeature(Name = "logger") with
        override _.PreRequest ctx = printfn $"asking: {ctx.Spec.Method} {ctx.Spec.Path}"
        override _.PreResponse ctx = printfn $"status: {ctx.Response.Status}" }

${clientLet(model, extended)}`)}`)
  }

  const credentials = isAuthActive(model) ?
    `\n${env.apikey}=<your-key>${auth.secret ? `\n${env.secret}=<your-secret>` : ''}` : ''
  const variables = server.filter((one: any) => one.required)
    .map((one: any) => `\n${env.server[one.name]}=<${one.name}>`).join('')
  const defaulted = server.filter((one: any) => !one.required).map((one: any) => '`' + env.server[one.name] + '`')

  Content(`### Run live tests

Create a \`.env.local\` file ${envLocalAt(props.ctx$, target)}:

\`\`\`
${env.live}=TRUE${credentials}${variables}
\`\`\`

${0 === defaulted.length ? '' : defaulted.join(', ') + (1 === defaulted.length ?
    ', when set, replaces its server variable\'s default.\n' :
    ', when set, replace their server variables\' defaults.\n')}Each entity's tests also read \`${env.prefix}_TEST_<ENTITY>_ENTID\`, with the
entity's name in capitals: a JSON object of the ids of existing records, for
the tests that do not create their own.

Then run:

\`\`\`bash
${cdTarget(target)}make test
\`\`\`

The suite is a program of its own, and runs the tests whose names hold a text that
it is given: \`dotnet run --project test -- <text>\`.

`)
})


export {
  ReadmeHowto
}
