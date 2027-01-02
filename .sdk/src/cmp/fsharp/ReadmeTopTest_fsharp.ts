import { cmp, Content, pickExampleEntity } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import {
  fenced, fsPairCall, fsPairLet, opHead, opens, printed, testExample, varOf,
} from './readme_fsharp'


const ReadmeTopTest = cmp(function ReadmeTopTest(props: any) {
  const { ctx$: { model } } = props
  const { entity, primaryOp } = pickExampleEntity(getModelPath(model, `main.${KIT}.entity`))
  const { client, call, isSeeded } = testExample(model, entity, primaryOp)

  const parts = [(isSeeded ? '// Seed a record, so that offline calls find it without a live server.\n' : '') +
    client]
  if (entity && primaryOp) {
    const own = varOf(entity)
    parts.push('list' === primaryOp ?
      `for ${own} in ${fsPairCall(opHead(entity, 'list'), call)} do\n    ${printed(own)}` :
      fsPairLet(own, opHead(entity, primaryOp), call) + `\n${printed(own)}`)
  }
  const code = parts.join('\n\n')
  Content(fenced(opens(model, code) + '\n' + code))
})


export {
  ReadmeTopTest
}
