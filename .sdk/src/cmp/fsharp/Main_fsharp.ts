
import * as Path from 'node:path'

import {
  cmp, each,
  Content, File, Copy, Folder, Fragment,
  codecExcludes,
  copiedFiles,
  inactiveFeatureExcludes,
  pluginExcludes,
  targetFeatures,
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

import { groupExcludes } from './plugins_fsharp'
import { indent } from './utility_fsharp'


const SECRETS = `/// The chain of stores that the secrets feature asks, for any other secret that a
/// program keeps there, and none where the feature is off.
member this.Secrets() : Voxgig.Sekreto.Sekreto option =
    match this.Credentials with
    | :? Feature.Credentials as held -> Some held.Chain
    | _ -> None

`


const Main = cmp(async function Main(props: any) {
  const { target } = props
  const { model, stdrep } = props.ctx$
  const Name = model.const.Name

  const from = 'tm/' + target.name
  const exclude = [
    LICENSE_EXCLUDE, VERSION_EXCLUDE, TEST_CONTROL_EXCLUDE,
    ...inactiveFeatureExcludes(props.ctx$, target), ...pluginExcludes(model), ...groupExcludes(model),
    ...codecExcludes(model),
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
        replace: {
          ...stdrep, ProjectName: Name,
          '#Secrets': () => null == targetFeatures(model, target).secrets ? undefined :
            Content(indent(SECRETS)),
        },
      }, () => {
        each(getModelPath(model, `main.${KIT}.entity`), (entity: any) => MainEntity({ target, entity }))
      })
    })
  })
})


export {
  Main
}
