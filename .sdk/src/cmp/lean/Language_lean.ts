import type { Language } from '@voxgig/sdkgen'


const LANG: Language = {
  name: 'lean',

  // An operation is a function over the client value: there is no entity
  // object, and no direct or prepare method. Features run in a fixed order.
  sdk: {
    direct: false,
    entity: false,
    ordered: false,
  },
}


export {
  LANG,
}
