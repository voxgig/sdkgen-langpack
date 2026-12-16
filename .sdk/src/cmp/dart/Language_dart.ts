import type { Language } from '@voxgig/sdkgen'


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
}


export {
  LANG,
}
