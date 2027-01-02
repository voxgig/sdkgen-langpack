import { cmp, Content, directRoute } from '@voxgig/sdkgen'

import { fenced, fsPairLet } from './readme_fsharp'
import { fsString } from './utility_fsharp'


const ReadmeTopHowto = cmp(function ReadmeTopHowto(props: any) {
  const route = directRoute(props.ctx$.model)

  Content('**F#:**\n' + fenced(fsPairLet('result', 'client.Direct', [
    ['path', fsString(route.path)],
    ['method', fsString(route.method)],
    ['params', [[route.param, '"example"']]],
  ])))
})


export {
  ReadmeTopHowto
}
