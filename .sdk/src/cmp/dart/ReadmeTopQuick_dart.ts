
import { cmp, Content, canonKey, canonScalarKey, entityIdField, entityOps, entityPrimaryOp, exampleParts, fact, opRequestShape, safeVarName, exampleVarName, entityListVar, entityItemsPhrase } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
  nom,
} from '@voxgig/apidef'

import { dartPackageName } from './Package_dart'
import { dartClient, dartOpArg } from './utility_dart'

import { LANG } from './Language_dart'


// A type-correct, executable Dart literal for a param: numeric/boolean/
// array/object params render a typed literal; strings render the quoted
// placeholder (single-quoted, matching the generated Dart style).
function dartLit(type: any, placeholder: string = 'example'): string {
  const k = canonScalarKey(type)
  if ('INTEGER' === k || 'NUMBER' === k) return '1'
  if ('BOOLEAN' === k) return 'true'
  if ('ARRAY' === k) return '<dynamic>[]'
  if ('OBJECT' === k) return '<String, dynamic>{}'
  return `'${placeholder}'`
}




const ReadmeTopQuick = cmp(function ReadmeTopQuick(props: any) {
  const { target, ctx$: { model } } = props

  const entity = getModelPath(model, `main.${KIT}.entity`)
  const pkg = dartPackageName(model, target.name)

  // Where the generator names no entity, the page shows a list and a load alone.
  const { entity: named } = fact(model.main[KIT], 'quick').top
  const exampleEntity = entity[named] ?? Object.values(entity).find((e: any) => e.active !== false) as any
  const primary = null == named ? undefined : entityPrimaryOp(exampleEntity)

  const { imports, ctor } = dartClient(model, '  ')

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
  final ${entityListVar(eVar, LANG)} = await client.${eName}().list(${dartOpArg(exampleEntity, 'list')});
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
          `'${it.name}': ${dartLit(it.type,
            it.name === idF ? 'example_id' : 'example_' + it.name)}`).join(', ')}}`
        : ''
      Content(`
  // Load a specific ${eName.toLowerCase()} (returns the entity, throws on error)
  final ${eVar} = await client.${eName}().load(${loadArg});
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
