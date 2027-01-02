import { cmp, Content } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'


const ReadmeExplanation = cmp(function ReadmeExplanation(props: any) {
  const { target, ctx$: { model } } = props
  const { Name } = model.const
  const project = Name + 'SDK.fsproj'
  const width = project.length
  const entity: any = Object.values(getModelPath(model, `main.${KIT}.entity`) || {})
    .find((one: any) => false !== one.active)

  Content(`### Pairs in, maps out

A call takes an F# list of pairs, \`(string * obj) list\`, whose names are those of the
API. A map within one is a \`props [ … ]\` of its own, a list an \`items [ … ]\`, and an
option is its value or nothing. Any other dictionary, record, union or collection of
yours does as well: see the reference for how each goes out.

The parentheses around a lone pair, \`[ ("id", "example_id") ]\`, are optional. Without
them, a newer F# compiler asks whether its comma was meant as a semicolon.

What comes back is a map of the SDK's own, \`Props\`, which is a
\`Dictionary<string, obj>\`, so a field that a newer version of the API adds is there
without a change to the SDK. \`core/${Name}Types.fs\` holds a record for the shape of each
entity${entity ? `, such as \`${entity.Name}\`,` : ''} and for what each operation takes. They are for reading, and for
typing a program's own values.

Every call is synchronous. To run several at once, start each in a task of its own with
an entity of its own: threads may share a client, and not an entity.

### Project structure

\`\`\`
${target.name}/
├── ${project}   -- the library: every file in the order F# reads it
├── ${'core/'.padEnd(width)}   -- the client, its configuration, the entity base and the error
├── ${'entity/'.padEnd(width)}   -- a class for each entity
├── ${'feature/'.padEnd(width)}   -- the features
├── ${'utility/'.padEnd(width)}   -- the steps of a call, and the struct library
└── ${'test/'.padEnd(width)}   -- the test suites, a program of their own
\`\`\`

\`open ${Name}Sdk\` gives the client, the error, \`props\` and \`items\`. The classes of the
entities stand in \`${Name}Sdk.Entity\` and the records of their shapes in
\`${Name}Sdk.Types\`, for where a program names one.

`)
})


export {
  ReadmeExplanation
}
