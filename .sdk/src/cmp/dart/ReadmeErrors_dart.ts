
import { cmp, Content, entityListVar, exampleVarName } from '@voxgig/sdkgen'

import { nom } from '@voxgig/apidef'

import { dartOpArg, dartString } from './utility_dart'


// The README's error section: an entity operation throws, and direct()
// answers with the result map instead.
const ReadmeErrors = cmp(function ReadmeErrors(props: any) {
  const { entity, op, route } = props

  if (null != entity && null != op) {
    const eName = nom(entity, 'Name')
    const v = exampleVarName(eName.toLowerCase(), 'dart')
    const call = `await client.${eName}().${op}(${dartOpArg(entity, op)})`
    const body = 'list' === op ? `  final ${entityListVar(v, 'dart')} = ${call};
  for (final item in ${entityListVar(v, 'dart')}) {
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
