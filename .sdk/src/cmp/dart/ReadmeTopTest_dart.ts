
import { cmp, Content, pickExampleEntity, exampleVarName, entityListVar } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
  nom,
} from '@voxgig/apidef'

import { dartPackageName } from './Package_dart'
import { dartTestCall } from './utility_dart'

import { LANG, dartAccessor } from './Language_dart'


const ReadmeTopTest = cmp(function ReadmeTopTest(props: any) {
  const { target, ctx$: { model } } = props

  const entity = getModelPath(model, `main.${KIT}.entity`)
  const pkg = dartPackageName(model, target.name)

  // Pick an entity with a real op (prefer a read op) — never fabricate a
  // `load` on an op-less entity.
  const { entity: exampleEntity, primaryOp } = pickExampleEntity(entity)

  Content(`\`\`\`dart
import 'package:${pkg}/${model.const.Name}SDK.dart';

Future<void> main() async {
`)

  if (exampleEntity && primaryOp) {
    const eName = nom(exampleEntity, 'Name')
    const { client, arg } = dartTestCall(model, exampleEntity, primaryOp, '  ')
    const one = exampleVarName(eName.toLowerCase(), LANG)
    const eVar = 'list' === primaryOp ? entityListVar(one, LANG) : one
    Content(`${client}
  final ${eVar} = await client.${dartAccessor(eName)}().${primaryOp}(${arg});
${'list' === primaryOp
    ? `  for (final item in ${eVar}) {
    print(item.data());
  }`
    : `  print(${eVar}.data());`}
`)
  }
  else {
    Content(`  final client = ${model.const.Name}SDK.test();
`)
  }

  Content(`}
\`\`\`
`)

})


export {
  ReadmeTopTest
}
