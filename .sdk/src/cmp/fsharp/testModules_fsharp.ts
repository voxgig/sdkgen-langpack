
// The files of the test project, in the order that F# reads them: the harness, the
// suites, and then the program that runs them.
const TEST_ORDER = [
  'vendor/omni/Util.fs',
  'vendor/omni/Runner.fs',
  'Suite.fs',
  'Runner.fs',
  'Live.fs',
  'Server.fs',
  'Steps.fs',
  'OmniResolver.fs',
  '',
  'SharedConfigTest.fs',
  'Main.fs',
]


// The files that Test_fsharp writes stand beside those that a template gives.
function testModules(_model: any, _target: any, source: string[],
  compileOrder: (files: string[], order: string[]) => string[]): string[] {
  const copied = source.filter((path) => path.startsWith('test/')).map((path) => path.slice('test/'.length))
  return compileOrder([...copied, 'CleanTest.fs'], TEST_ORDER)
}


export {
  testModules,
}
