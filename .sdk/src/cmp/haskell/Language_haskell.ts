import type { Language } from '@voxgig/sdkgen'

import { hsString, hsVarName } from './utility_haskell'


const LANG: Language = {
  name: 'haskell',
  fence: 'haskell',

  // `factory` makes the entity handle that `Sdk.eCreate` and the rest take.
  call: {
    varName: hsVarName,
    factory: ({ ent }) => `Sdk.${hsVarName(ent.name)} sdk VNoval`,
    grammar: {
      str: (s) => `Str ${hsString(s)}`, int: 'VNum 1', float: 'VNum 1', bool: 'VBool True',
      nul: 'VNull', arr: 'VNoval', obj: 'VNoval',
      map: (pairs) => `jo [${pairs.map(([k, v]) => `(${hsString(k)}, ${v})`).join(', ')}]`,
      none: () => 'emptyMap',
    },
  },
}


export {
  LANG,
}
