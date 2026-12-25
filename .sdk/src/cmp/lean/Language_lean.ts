import type { Language } from '@voxgig/sdkgen'

import { leanString, leanVarName } from './utility_lean'


const LANG: Language = {
  name: 'lean',

  // An operation is a function over the client value: there is no entity
  // object, and no direct or prepare method. Features run in a fixed order.
  sdk: {
    direct: false,
    entity: false,
    ordered: false,
  },

  // `factory` is the namespace of an entity's operations.
  call: {
    varName: leanVarName,
    factory: ({ ent }) => ent.name.charAt(0).toUpperCase() + ent.name.slice(1),
    grammar: {
      str: (s) => `.str ${leanString(s)}`, int: '.num 1', float: '.num 1', bool: '.bool true',
      nul: '.null', arr: '← emptyList', obj: '← emptyMap',
      map: (pairs) => `(← newMap #[${pairs.map(([k, v]) => `(${leanString(k)}, ${v})`).join(', ')}])`,
      none: () => '(← emptyMap)',
    },
  },
}


export {
  LANG,
}
