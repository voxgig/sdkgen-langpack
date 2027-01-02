import * as Path from 'node:path'

import {
  cmp, Content, cdTarget, fact, installCommand, isPublished, readerDir, registryNote, repoInfo,
} from '@voxgig/sdkgen'


const ReadmeInstall = cmp(function ReadmeInstall(props: any) {
  const { target, ctx$ } = props
  const { model } = ctx$
  const project = model.const.Name + 'SDK.fsproj'
  const library = Path.posix.join(readerDir(target), 'bin/Debug/net8.0', model.const.Name + 'SDK.dll')

  if (isPublished(model, target.name)) {
    Content(`\`\`\`bash
${installCommand(model, target.name)}
\`\`\`

Or add a project reference to a source checkout:

\`\`\`bash
dotnet add reference ${Path.posix.join('..', repoInfo(model).repo, readerDir(target), project)}
\`\`\`

`)
    return
  }

  const { hostName, tagsUrl } = repoInfo(model)
  const tag = fact(target, 'tag')
  Content(`${registryNote(model, target.name)} Install it from ${'' === tag ? '' : `the ${hostName}
release tag (\`${tag}X.Y.Z\`, see [Tags](${tagsUrl})) or
from `}a source checkout: build the library, and add a project reference to it.

\`\`\`bash
${cdTarget(target)}dotnet build ${project}
\`\`\`

An F# script refers to the library that this build made, with
\`#r "${library}"\`.

`)
})


export {
  ReadmeInstall
}
