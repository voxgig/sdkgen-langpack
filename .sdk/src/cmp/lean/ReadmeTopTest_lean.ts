import { cmp, Content, cdTarget } from '@voxgig/sdkgen'

// The Lean stanza of the top-level README test section.
const ReadmeTopTest = cmp(function ReadmeTopTest(props: any) {
  const { target } = props
  Content(`\`\`\`bash
${cdTarget(target)}lake build
lake exe corpus omnismoke      # the vendored @voxgig/omni corpus engine itself
lake exe corpus primary        # shared corpus: request-shaping utilities
lake exe pipeline              # request shaping driven directly: header, cookie and query arguments
lake exe feature               # the feature catalog (retry, cache, rbac, netsim, …)
lake exe corpus structcorpus   # shared corpus: the vendored struct model
lake exe runner                # entity behaviour (offline; add SDK_TEST_BASE for live)
lake exe clean                 # the secret-redaction sweep: credentials and bodies of bytes
\`\`\`

`)
})

export { ReadmeTopTest }
