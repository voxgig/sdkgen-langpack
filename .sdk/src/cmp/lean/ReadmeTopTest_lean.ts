import { cmp, Content, cdTarget } from '@voxgig/sdkgen'

import { leanCommands } from './utility_lean'

// What each executable of the suite runs.
const SUITES: [string, string, string][] = [
  ['corpus', 'omnismoke', 'the vendored @voxgig/omni corpus engine itself'],
  ['corpus', 'primary', 'shared corpus: request-shaping utilities'],
  ['pipeline', '', 'request shaping driven directly: header, cookie and query arguments'],
  ['feature', '', 'the feature catalog (retry, cache, rbac, netsim, …)'],
  ['corpus', 'structcorpus', 'shared corpus: the vendored struct model'],
  ['runner', '', 'entity behaviour (offline; add SDK_TEST_BASE for live)'],
  ['clean', '', 'the secret-redaction sweep: credentials and bodies of bytes'],
]

// The Lean stanza of the top-level README test section.
const ReadmeTopTest = cmp(function ReadmeTopTest(props: any) {
  const { target, ctx$: { model } } = props
  const run = leanCommands(model, target)
  const lines = SUITES.map(([name, args, what]) => [run.exe(name, args), what])
  const width = Math.max(...lines.map(([cmd]) => cmd.length)) + 3
  Content(`\`\`\`bash
${cdTarget(target)}${run.build}
${lines.map(([cmd, what]) => cmd.padEnd(width) + '# ' + what).join('\n')}
\`\`\`

`)
})

export { ReadmeTopTest }
