
import { each, entityCollection } from '@voxgig/sdkgen'

import { nom } from '@voxgig/apidef'

import { isAsked } from './TestDirect_fsharp'


// The files of the test project, in the order that F# reads them: the harness, the
// suites, and then the program that runs them.
const TEST_ORDER = [
  'vendor/omni/Util.fs',
  'vendor/omni/Pattern.fs',
  'vendor/omni/Runner.fs',
  'Suite.fs',
  'Runner.fs',
  'LiveFacts.fs',
  'ExampleFacts.fs',
  'Live.fs',
  'Server.fs',
  'Steps.fs',
  'Flow.fs',
  'OmniResolver.fs',
  'Slots.fs',
  'feature/Harness.fs',
  'feature/binary/BinarySupport.fs',
  '',
  'SharedConfigTest.fs',
  'Main.fs',
]


// The entities whose tests are written: those that the SDK has.
function testedEntities(model: any): any[] {
  return each(entityCollection(model)).filter((entity: any) => false !== entity.active)
}


// The files that Test_fsharp writes stand beside those that a template gives.
function testModules(model: any, _target: any, source: string[],
  compileOrder: (files: string[], order: string[]) => string[]): string[] {
  const copied = source.filter((path) => path.startsWith('test/')).map((path) => path.slice('test/'.length))
  const written = testedEntities(model).flatMap((entity) => {
    const Name = nom(entity, 'Name')
    return [`${Name}EntityTest.fs`, ...(isAsked(entity) ? [`${Name}DirectTest.fs`] : [])]
  })
  return compileOrder([...copied, 'LiveFacts.fs', 'ExampleFacts.fs', 'CleanTest.fs', ...written], TEST_ORDER)
}


export {
  testModules,
  testedEntities,
}
