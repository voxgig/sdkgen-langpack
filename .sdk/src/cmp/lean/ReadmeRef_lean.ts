import { cmp, Content, File, ReadmeRefFeatures } from '@voxgig/sdkgen'


// Lean emitted no REFERENCE.md at all. Every other per-language ReadmeRef
// opens the File itself; this one only called Content(), so its module table
// was written into no file and dropped, and lean was the one target shipping
// no reference. Opening the File fixes that and gives the shared feature
// reference somewhere to land.
const ReadmeRef = cmp(function ReadmeRef(props: any) {
  const { target, ctx$ } = props
  const { model } = ctx$

  File({ name: 'REFERENCE.md' }, () => {

    Content(`# ${model.Name} ${target.title} SDK Reference

Complete API reference for the ${model.Name} ${target.title} SDK.


## Modules

| Module | Purpose |
| --- | --- |
| \`SdkClient\` | \`Sdk.newSdk\` / \`Sdk.testSdk\` and the per-entity op namespaces |
| \`SdkConfig\` | the embedded API model (JSON) |
| \`SdkRuntime\` | the config-driven operation pipeline and curl transport |
| \`SdkUtility\` | request-shaping utilities (spec, url, params, transforms, result) |
| \`SdkJson\` | JSON text to struct \`Value\` |
| \`VoxgigStruct\` | the vendored voxgig struct value model |


## Memory

Each operation runs in \`VoxgigStruct.scope\` and releases the nodes and ids
it made, keeping its result and what it wrote into the \`ctrl\` options and
the client's \`track\` map. A handle kept past that raises
\`struct: a node handle (...) was used after the scope that made it ended\`.
Build a client outside any scope, keep nothing an operation made in Lean
state, use one \`Ctx\` per thread, and run long-lived work in scopes of your
own; the README's account of memory gives the reasons and the features that
keep records.


## Features

`)

    ReadmeRefFeatures({ target })
  })
})

export { ReadmeRef }
