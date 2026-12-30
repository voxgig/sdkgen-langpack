

import {
  cmp, each, names, snakify,
  File, Content,
} from '@voxgig/sdkgen'

import { canonKey, canonToType, opTypeName, opTypeShape, warnEntityTypeCollisions, deriveEntityNames } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { dartString } from './utility_dart'

import { LANG, dartTypeNames } from './Language_dart'


// No field's name: Dart's reserved words, and the members every class here has.
const DART_KEYWORDS = new Set([
  'hashCode', 'noSuchMethod', 'runtimeType', 'toJson', 'toMap', 'toString',
  'assert', 'break', 'case', 'catch', 'class', 'const', 'continue',
  'default', 'do', 'else', 'enum', 'extends', 'false', 'final', 'finally',
  'for', 'if', 'in', 'is', 'new', 'null', 'rethrow', 'return', 'super',
  'switch', 'this', 'throw', 'true', 'try', 'var', 'void', 'while', 'with',
])


function dartIdent(name: string): boolean {
  return /^[A-Za-z][A-Za-z0-9_]*$/.test(name) && !DART_KEYWORDS.has(name)
}


function dartWords(name: string): string {
  const words = snakify(name.replace(/\W/g, '_')).replace(/^_+|_+$/g, '')
  return '' === words ? 'field' : (/^\d/.test(words) ? 'n' : '') + words +
    (DART_KEYWORDS.has(words) ? '_' : '')
}


// The name itself where it is an identifier, else its words, numbered if taken.
function dartMembers(names: string[]): string[] {
  const taken = new Set(names.filter(dartIdent))
  return names.map((name) => {
    if (dartIdent(name)) {
      return name
    }
    const words = dartWords(name)
    let member = words
    for (let n = 2; taken.has(member); n++) {
      member = words + n
    }
    taken.add(member)
    return member
  })
}


function emitClass(typeName: string, items: any[], open = false): void {
  const usable = items.filter((it: any) => null != it?.name)
  const members = dartMembers(usable.map((it: any) => it.name))

  Content(`${open ? `/// The API's definition names no field of the body: a map can hold any.
` : ''}class ${typeName} {
`)
  usable.forEach((it: any, i: number) => {
    const base = canonToType(it.type, LANG)
    const t = 'dynamic' === base ? 'dynamic' : base + '?'
    const req = it.optional ? '' : ' (required at the API)'
    const key = it.name === members[i] ? '' : ', under the key ' + JSON.stringify(it.name)
    Content(`  /// ${canonKey(it.type) || 'ANY'}${key}${req}
  ${t} ${members[i]};
`)
  })

  if (0 === usable.length) {
    Content(`  ${typeName}();

  factory ${typeName}.fromMap(Map<String, dynamic> m) => ${typeName}();

  Map<String, dynamic> toMap() => <String, dynamic>{};
`)
  }
  else {
    Content(`
  ${typeName}({
`)
    members.forEach((member) => {
      Content(`    this.${member},
`)
    })
    Content(`  });

  factory ${typeName}.fromMap(Map<String, dynamic> m) => ${typeName}(
`)
    usable.forEach((it: any, i: number) => {
      const base = canonToType(it.type, LANG)
      const held = `m[${dartString(it.name)}]`
      Content(`        ${members[i]}: ${'dynamic' === base ? held : `${held} is ${base} ? ${held} : null`},
`)
    })
    Content(`      );

  Map<String, dynamic> toMap() {
    final m = <String, dynamic>{};
`)
    usable.forEach((it: any, i: number) => {
      Content(`    if (null != ${members[i]}) {
      m[${dartString(it.name)}] = ${members[i]};
    }
`)
    })
    Content(`    return m;
  }
`)
  }

  Content(`
  Map<String, dynamic> toJson() => toMap();
}

`)
}


const EntityTypes = cmp(function EntityTypes(props: any) {
  const { model, log } = props.ctx$
  const { target } = props

  // only_active:false — getModelPath DROPS active:false entries by default,
  // but the consumer scaffold (create-sdkgen Root.ts) iterates the RAW entity
  // collection, so inactive entities still get generated entity code that
  // references these typed names. The typed model must cover them too.
  const entity = getModelPath(model, `main.${KIT}.entity`, { only_active: false, required: false })
  // Emit for EVERY entity that gets generated entity code: the consumer
  // scaffold (create-sdkgen Root.ts) iterates entities WITHOUT an active
  // filter, so inactive entities still get class files referencing these
  // typed names. Filter on `name` (always present), NOT `active` — parity
  // with the go emitter's fix.
  const entityList = deriveEntityNames(entity)
  // Derive the PascalCase Name up-front — it is set LAZILY by names(), so an
  // entity not yet named (e.g. a fieldless placeholder) would otherwise read
  // `Name = undefined` below. Parity with the go emitter's fix.

  warnEntityTypeCollisions(entity, log, LANG)

  const typeNames = dartTypeNames(model)

  File({ name: model.const.Name + 'Types.' + target.ext }, () => {

    Content(`// Typed models for the ${model.const.Name} SDK.
//
// GENERATED from the API model: main.${KIT}.entity.<e>.fields{} and per-op
// params (op.<name>.points[].g.params[]). Field/param types come from the
// canonical type sentinels (source of truth: @voxgig/apidef VALID_CANON).
// Do not edit by hand.
//
// The operation pipeline passes plain maps; these classes are the typed,
// convertible view: \`fromMap(ent.data())\` makes one, and \`toMap()\` its map.
// An operation takes one as its data or its match.

`)

    entityList.forEach((ent: any) => {
      const Name = ent.Name
      const fields = (ent.fields ? each(ent.fields) : [])
        .filter((f: any) => f.a !== false)

      emitClass(typeNames[Name] ?? Name, fields.map((f: any) => ({
        name: f.n,
        type: f.t,
        optional: false === f.r,
      })))

      const ops = ent.op || {}
      ;['load', 'list', 'create', 'update', 'patch', 'remove'].forEach((opname: string) => {
        if (null == ops[opname]) {
          return
        }

        const typeName = opTypeName(Name, opname)
        const { items, open } = opTypeShape(ent, opname)

        emitClass(typeName, items, open)
      })
    })
  })
})


export {
  EntityTypes,
}
