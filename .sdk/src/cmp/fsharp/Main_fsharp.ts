
import * as Path from 'node:path'

import {
  cmp, each,
  File, Copy, Folder, Fragment,
  codecExcludes,
  copiedFiles,
  inactiveFeatureExcludes,
  pluginExcludes,
  LICENSE_EXCLUDE,
  TEST_CONTROL_EXCLUDE,
  TargetLicense,
  TargetVersion,
  VERSION_EXCLUDE,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath
} from '@voxgig/apidef'

import { CodecIndex } from './CodecIndex_fsharp'
import { Config } from './Config_fsharp'
import { EntityTypes } from './EntityTypes_fsharp'
import { Gitignore } from './Gitignore_fsharp'
import { MainEntity } from './MainEntity_fsharp'
import { Package } from './Package_fsharp'
import { PrepareAuth } from './PrepareAuth_fsharp'
import { Schema } from './Schema_fsharp'


const Main = cmp(async function Main(props: any) {
  const { target } = props
  const { model, stdrep } = props.ctx$
  const Name = model.const.Name

  const from = 'tm/' + target.name
  const exclude = [
    LICENSE_EXCLUDE, VERSION_EXCLUDE, TEST_CONTROL_EXCLUDE,
    ...inactiveFeatureExcludes(props.ctx$, target), ...pluginExcludes(model), ...codecExcludes(model),
  ]

  Package({ target, copied: copiedFiles(props.ctx$, from, exclude) })
  Gitignore({})
  TargetLicense({ target })
  TargetVersion({ target })

  Copy({ from, exclude, replace: { ...stdrep } })

  PrepareAuth({ target })
  CodecIndex({ target })

  Folder({ name: 'core' }, () => {
    Config({ target })
    Schema({ target })
    EntityTypes({ target })

    File({ name: Name + 'SDK.' + target.ext }, () => {
      Fragment({
        from: Path.normalize(__dirname + '/../../../src/cmp/fsharp/fragment/Main.fragment.fs'),
        replace: { ...stdrep, ProjectName: Name },
      }, () => {
        each(getModelPath(model, `main.${KIT}.entity`), (entity: any) => MainEntity({ target, entity }))
      })
    })
  })
})


export {
  Main
}
