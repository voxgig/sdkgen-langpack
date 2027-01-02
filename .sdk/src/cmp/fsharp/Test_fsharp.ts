
import { cmp, Folder, TestControl } from '@voxgig/sdkgen'

import { ReadmeExamplesTest } from './ReadmeExamplesTest_fsharp'
import { TestClean } from './TestClean_fsharp'
import { TestDirect, isAsked } from './TestDirect_fsharp'
import { TestEntity } from './TestEntity_fsharp'
import { TestLive } from './TestLive_fsharp'
import { testedEntities } from './testModules_fsharp'


const Test = cmp(function Test(props: any) {
  const { target } = props
  const { model } = props.ctx$

  Folder({ name: 'test' }, () => {
    // Written once: a project's own edits of it stay.
    TestControl({ target, dir: 'test' })
    TestLive({ target })
    TestClean({ target })
    ReadmeExamplesTest({ target })

    for (const entity of testedEntities(model)) {
      TestEntity({ target, entity })
      if (isAsked(entity)) TestDirect({ target, entity })
    }
  })
})


export {
  Test
}
