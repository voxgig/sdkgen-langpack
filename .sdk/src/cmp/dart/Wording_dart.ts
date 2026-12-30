import type { ErrorsWording, GraphqlWording, StationWording, Wording } from '@voxgig/sdkgen'

import { dartString } from './utility_dart'


const errors: ErrorsWording = {
  error: (Name) => ({
    code: 'err.code', status: 'err.status',
    missing: 'err.notFound', message: 'err.message',
    reach: `The error is a \`${Name}Error\`, so \`on ${Name}Error catch (err)\` gives what failed:`,
  }),
}


const graphql: GraphqlWording = {
  method: 'graphql()',
  direct: 'direct()',
  signature: () => 'graphql(query, [variables, ctrl]) -> Future<Map>',
  types: ['String', 'Map', 'Map'],
  row: () => ['graphql', '(query, [variables, ctrl]) -> Future<Map>'],
  example: (x) => {
    const vars = Object.entries(x.vars).map(([name, value]) => dartString(name) + ': ' + dartString(value))
    return `\`\`\`dart
final result = await client.graphql(
  ${dartString(x.text)},${0 === vars.length ? '' : `
  {${vars.join(', ')}},`}
);

if (true == result['ok']) {
  print(result['data']);
} else {
  print('request failed: \${result["status"]} \${result["err"]}');
}
\`\`\`

`
  },
}


const station: StationWording = {
  frontDoor: false,
  tagged: false,
  envSecret: true,
}


const WORDING: Wording = {
  errors,
  graphql,
  station,
}


export {
  WORDING,
}
