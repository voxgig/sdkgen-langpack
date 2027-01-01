
import { cmp, Content, entityClassName, entityCollection } from '@voxgig/sdkgen'

import { fsharpAccessor } from './Language_fsharp'


const MainEntity = cmp(async function MainEntity(props: any) {
  const { entity } = props
  const { model } = props.ctx$

  const cls = entityClassName(entity, entityCollection(model))

  Content(`
    member this.${fsharpAccessor(entity.Name)}(?entopts: (string * obj) list) : ${cls} =
        ${cls}(this, ?entopts = entopts)
`)
})


export {
  MainEntity
}
