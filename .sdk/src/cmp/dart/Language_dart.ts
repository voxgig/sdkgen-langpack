import type { Language } from '@voxgig/sdkgen'

import { entityCollection, entityName, exampleVarName, typeNames } from '@voxgig/sdkgen'

import { dartString } from './utility_dart'


// The language's types that the client's class names, whose place an entity's
// accessor would take there, and its data type wherever the SDK is imported.
const CORE_TYPES = ['Exception', 'FormatException', 'Function', 'Future', 'List', 'Map', 'String']

const CLIENT_NAMES = new Set([...CORE_TYPES, 'Spec'])


function dartAccessor(Name: string): string {
  return CLIENT_NAMES.has(Name) ? Name + '_' : Name
}


// The data type of each entity, by its Name.
function dartTypeNames(model: any): Record<string, string> {
  const { Name } = model.const
  const exported = ['BaseFeature', 'Config', Name + 'EntityBase', Name + 'Error']
  const taken = new Set([...CORE_TYPES, ...exported])
  return typeNames(entityCollection(model), 'dart', (name) => taken.has(name))
}


const LANG: Language = {
  name: 'dart',
  fence: 'dart',

  type: {
    canon: {
      STRING: 'String',
      INTEGER: 'int',
      NUMBER: 'num',
      BOOLEAN: 'bool',
      NULL: 'Object',
      ARRAY: 'List<dynamic>',
      OBJECT: 'Map<String, dynamic>',
      ANY: 'dynamic',
    },
    any: 'dynamic',
  },

  call: {
    varName: (name) => exampleVarName(name.toLowerCase(), LANG),
    factory: ({ ent }) => `client.${dartAccessor(entityName(ent))}()`,
    grammar: {
      str: dartString, int: '1', float: '1', bool: 'true', nul: 'null',
      arr: '<dynamic>[]', obj: '<String, dynamic>{}',
      map: (pairs) => `{${pairs.map(([k, v]) => `${dartString(k)}: ${v}`).join(', ')}}`,
      none: () => '',
    },
  },
}


export {
  LANG,
  dartAccessor,
  dartTypeNames,
}
