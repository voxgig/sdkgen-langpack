
import { Content, File, cmp, fact, isAuthActive, liveStrict, liveStrictNote } from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { fsList, fsString } from './utility_fsharp'


// What the model says of a live run, which the harness reads.
const TestLive = cmp(function TestLive(props: any) {
  const { target } = props
  const { model } = props.ctx$
  const env = fact(model.main[KIT], 'env')
  const strict = liveStrict(model, target.name)

  const credential: string[] = !isAuthActive(model) ? [] :
    [env.apikey, ...(fact(model.main[KIT], 'auth').secret ? [env.secret] : [])]
  const server: any[] = fact(model.main[KIT], 'server')

  File({ name: 'LiveFacts.' + target.ext }, () => Content(`// ${model.const.Name} SDK test: what the model says of a live run.

module ${model.const.Name}Sdk.Test.LiveFacts

${liveStrictNote(strict, '///')}
let strict = ${strict}

/// The variables of the environment that give the credential, by its slots.
let credential: string list = ${fsList(credential.map(fsString))}

/// The variables of the server's URL, each with the one of the environment that gives
/// it, and its default.
let server: (string * string * string) list = ${fsList(server.map((one) =>
    [one.name, env.server[one.name], String(one.dflt ?? '')].map(fsString).join(', ')))}
`))
})


export {
  TestLive,
}
