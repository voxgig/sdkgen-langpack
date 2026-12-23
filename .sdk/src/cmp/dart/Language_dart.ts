import type { Language } from '@voxgig/sdkgen'

import { entityName, exampleVarName } from '@voxgig/sdkgen'

import { dartString } from './utility_dart'


const LANG: Language = {
  name: 'dart',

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
    factory: ({ ent }) => `client.${entityName(ent)}()`,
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
}
