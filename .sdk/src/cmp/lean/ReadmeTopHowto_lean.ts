import { cmp, Content, cdTarget } from '@voxgig/sdkgen'

import { leanCommands } from './utility_lean'

// The Lean stanza of the top-level README how-to section.
const ReadmeTopHowto = cmp(function ReadmeTopHowto(props: any) {
  const { target, ctx$: { model } } = props
  Content(`For Lean, point the client at another server with the \`base\` option,
and run the entity suite against it with \`SDK_TEST_BASE\`:

\`\`\`bash
${cdTarget(target)}SDK_TEST_BASE=http://localhost:8901 ${leanCommands(model, target).exe('runner')}
\`\`\`

`)
})

export { ReadmeTopHowto }
