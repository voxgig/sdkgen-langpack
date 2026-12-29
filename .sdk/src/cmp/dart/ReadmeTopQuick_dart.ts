
import { cmp, Content, entityIdField, entityOps, entityPrimaryOp, exampleParts, fact, opRequestShape, safeVarName, exampleVarName, entityListVar, entityItemsPhrase } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
  nom,
} from '@voxgig/apidef'

import { dartPackageName } from './Package_dart'
import { dartClient, dartLit, dartOpArg, dartString } from './utility_dart'

import { LANG, dartAccessor } from './Language_dart'


const ReadmeTopQuick = cmp(function ReadmeTopQuick(props: any) {
  const { target, ctx$: { model } } = props

  const entity = getModelPath(model, `main.${KIT}.entity`)
  const pkg = dartPackageName(model, target.name)

  const exampleEntity = entity[fact(model.main[KIT], 'quick').top.entity]
  const primary = entityPrimaryOp(exampleEntity)

  const { imports, ctor } = dartClient(model, target, '  ')

  Content(`\`\`\`dart
${imports}import 'package:${pkg}/${model.const.Name}SDK.dart';

Future<void> main() async {
  final client = ${ctor};

`)

  if (exampleEntity) {
    const eName = nom(exampleEntity, 'Name')
    const eVar = exampleVarName(eName.toLowerCase(), LANG)
    const opnames = entityOps(exampleEntity)
    // Null when the entity has no id-like field: the load then takes no argument.
    const idF = entityIdField(exampleEntity)

    if (opnames.includes('list')) {
      Content(`  // List all ${entityItemsPhrase(eName.toLowerCase())} (one entity per record, throws on error)
  final ${entityListVar(eVar, LANG)} = await client.${dartAccessor(eName)}().list(${dartOpArg(exampleEntity, 'list')});
  for (final item in ${entityListVar(eVar, LANG)}) {
    print(item.data());
  }
`)
    }

    if (opnames.includes('load')) {
      // Every REQUIRED load-match key (id first, then parent path params like
      // page_id) — the same shape the runtime resolves path params from, so
      // the example always works.
      const loadItems = opRequestShape(exampleEntity, 'load').items
        .filter((it: any) => !it.optional || it.name === idF)
        .sort((a: any, b: any) =>
          (a.name === idF ? 0 : 1) - (b.name === idF ? 0 : 1))
      const loadArg = 0 < loadItems.length
        ? `{${loadItems.map((it: any) =>
          `${dartString(it.name)}: ${dartLit(it.type,
            it.name === idF ? 'example_id' : 'example_' + it.name)}`).join(', ')}}`
        : ''
      Content(`
  // Load a specific ${eName.toLowerCase()} (returns the entity, throws on error)
  final ${eVar} = await client.${dartAccessor(eName)}().load(${loadArg});
  print(${eVar}.data());
`)
    }

    if (null != primary && 'list' !== primary && 'load' !== primary) {
      const { v, factory, arg } = exampleParts(LANG, { model, ent: exampleEntity, op: primary, idF })
      Content(`  // ${primary.charAt(0).toUpperCase() + primary.slice(1)} ${'create' === primary ?
        'a new' : 'a specific'} ${eName.toLowerCase()} (returns the entity, throws on error)
  final ${v} = await ${factory}.${primary}(${arg});
  print(${v}.data());
`)
    }
  }

  Content(`}
\`\`\`
`)

})


export {
  ReadmeTopQuick
}
