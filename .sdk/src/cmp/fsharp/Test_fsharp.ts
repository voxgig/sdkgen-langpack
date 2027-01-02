
import { cmp, Folder, TestControl } from '@voxgig/sdkgen'

import { TestClean } from './TestClean_fsharp'


const Test = cmp(function Test(props: any) {
  const { target } = props

  Folder({ name: 'test' }, () => {
    // Written once: a project's own edits of it stay.
    TestControl({ target, dir: 'test' })
    TestClean({ target })
  })
})


export {
  Test
}
