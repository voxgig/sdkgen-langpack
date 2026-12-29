

import { cmp, Content, entityClassName, entityCollection } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath
} from '@voxgig/apidef'

import { dartAccessor } from './Language_dart'


const MainEntity = cmp(async function MainEntity(props: any) {
  const { entity } = props
  const { model } = props.ctx$

  const cls = entityClassName(entity, entityCollection(model))
  const accessor = dartAccessor(entity.Name)

  Content(`
  // Entity access: \`client.${accessor}().list()\` / \`client.${accessor}().load({'id': ...})\`.
  ${cls} ${accessor}([dynamic entopts]) {
    return ${cls}(this, entopts);
  }

`)

})


export {
  MainEntity
}
