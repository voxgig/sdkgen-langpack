import { cmp, Content, isPublished, repoInfo, cdTarget, registryNote, fact } from '@voxgig/sdkgen'

import { leanCommands } from './utility_lean'

const ReadmeInstall = cmp(function ReadmeInstall(props: any) {
  const { target, ctx$ } = props
  const { model } = ctx$
  const run = leanCommands(model, target)

  if (isPublished(model, target.name)) {
    Content(`\`\`\`bash
${cdTarget(target)}${run.build}
\`\`\`

`)
    return
  }

  const { hostName, tagsUrl } = repoInfo(model, target.name)
  const tag = fact(target, 'tag')
  // sdkgen names a registry it has no label for by its model name.
  const note = registryNote(model, target.name)
    .replace(/\breservoir\.$/, '[Reservoir](https://reservoir.lean-lang.org).')
  Content(`${note}
Install it from ${'' === tag ? '' : `the ${hostName} release tag (\`${tag}X.Y.Z\`, see
[Tags](${tagsUrl})) or from `}a source checkout. ${run.ffi
    ? `The runtime takes only the
Lean 4 prelude and Std, and its HTTP transport shells out to \`curl\`. This
SDK's secrets plugins also bind libcurl through two C stubs, which \`make ffi\`
compiles and Lake links with the system C compiler, so build and run it
through \`make\`:`
    : `The runtime is
dependency-free (only the Lean 4 prelude + Std; the HTTP transport shells out
to \`curl\`), so a plain Lake build is all that is needed:`}

\`\`\`bash
${cdTarget(target)}${run.build}
\`\`\`

Run the offline struct-corpus test (no server needed) and the live entity
tests (point them at a server with \`SDK_TEST_BASE\`):

\`\`\`bash
${run.exe('corpus', 'omnismoke')}
${run.exe('corpus', 'structcorpus')}
SDK_TEST_BASE=http://localhost:8901 ${run.exe('runner')}
\`\`\`

`)
})

export { ReadmeInstall }
