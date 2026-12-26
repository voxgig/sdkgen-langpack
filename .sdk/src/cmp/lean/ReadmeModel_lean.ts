import { cmp, Content } from '@voxgig/sdkgen'

import { leanCredentialOptions, leanDottedNote, leanOptionRows } from './utility_lean'

const ReadmeModel = cmp(function ReadmeModel(props: any) {
  const { target, ctx$: { model } } = props

  Content(`Every value crossing the SDK boundary — options, request payloads,
responses and results — is a vendored voxgig \`Value\` (see \`VoxgigStruct.lean\`):
a JSON-shaped, heap-backed node. Operations run in struct's \`SIO\` monad
(\`ReaderT Ctx IO\`), so a single \`mkCtx\` is threaded through a run:

\`\`\`lean
let ctx ← mkCtx
(do
  let sdk ← Sdk.newSdk ${leanCredentialOptions(model, target, '  ')}
  ...
).run ctx
\`\`\`

Build values with \`newMap\` / \`newList\`, read them with \`getprop\` / \`getpath\`,
and render them with \`stringify\` (debug) or \`jsonify\` (strict JSON).

### Client options

\`Sdk.newSdk\` takes its options as a \`Value\` map:

| Option | Type | Description |
| --- | --- | --- |
${leanOptionRows(model, target)}${leanDottedNote(model, target)}
\`Sdk.options client\` returns a copy of the options the client resolved: a
write to the copy changes nothing.
`)
})

export { ReadmeModel }
