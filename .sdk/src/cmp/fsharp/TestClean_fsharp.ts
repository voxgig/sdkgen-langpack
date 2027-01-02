import * as Path from 'node:path'

import { Content, File, Fragment, cleanSkips, cmp, fact } from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { fsString } from './utility_fsharp'


const TestClean = cmp(function TestClean(props: any) {
  const { target } = props
  const { model, stdrep } = props.ctx$
  const auth = fact(model.main[KIT], 'auth')
  const skips = cleanSkips(model)

  // A header's name has no case.
  const name = 'header' === auth.in ? auth.name.toLowerCase() : auth.name

  const facts = [
    '/// Where the credential goes, which is fixed once the SDK is generated.',
    `let private authSuppressed = ${true === auth.suppressed}`,
    `let private authWhere = ${fsString(auth.in)}`,
    `let private authName = ${fsString(name)}`,
    '',
    '/// Why no body of bytes is swept, empty where a write sends one, and why no answer is.',
    `let private noBody = ${fsString(skips.body)}`,
    `let private noAnswer = ${fsString(skips.answer)}`,
    '',
    '/// The operations that answer a plain call with text or bytes.',
    `let private rawAnswers: string list = [${skips.raw.map((one) => ' ' + fsString(one)).join(';')} ]`,
  ].join('\n')

  File({ name: 'CleanTest.' + target.ext }, () => {
    Fragment({
      from: Path.normalize(__dirname + '/../../../src/cmp/fsharp/fragment/CleanTest.fragment.fs'),
      replace: {
        ...stdrep,
        ProjectName: model.const.Name,
        '#Facts': ({ indent }: any) => Content({ indent }, facts),
      },
    })
  })
})


export {
  TestClean,
}
