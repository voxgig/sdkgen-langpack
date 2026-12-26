
import { cmp, Content, directRoute } from '@voxgig/sdkgen'

import { dartString } from './utility_dart'


const ReadmeTopHowto = cmp(function ReadmeTopHowto(props: any) {
  const dx = directRoute(props.ctx$.model)

  Content(`**Dart:**
\`\`\`dart
final result = await client.direct({
  'path': ${dartString(dx.path)},
  'method': ${dartString(dx.method)},
  'params': {${dartString(dx.param)}: 'example'},
});
\`\`\`

`)

})


export {
  ReadmeTopHowto
}
