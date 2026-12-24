// A consumer project compiles this pack's components with the tsconfig and
// the TypeScript that create-sdkgen scaffolds, so the pack compiles them with
// the same, and a component that fails there fails here.

const { test } = require('node:test')
const { ok, strictEqual, deepStrictEqual } = require('node:assert')

const Fs = require('node:fs')
const Path = require('node:path')
const { spawnSync } = require('node:child_process')

const { stageConsumer } = require('@voxgig/sdkgen/testkit')

const { PKG, SCAFFOLD_SDK, TSC, TARGETS, compile } = require('./stage')


// The options tsc resolves from a tsconfig, less the paths, which name a
// different tree in each.
function options(config) {
  const res = spawnSync(process.execPath, [TSC, '--showConfig', '-p', config], { encoding: 'utf8' })
  strictEqual(res.status, 0, config + ': ' + res.stdout + res.stderr)
  const { rootDir, outDir, declarationDir, ...rest } = JSON.parse(res.stdout).compilerOptions
  return rest
}


test('the pack\'s tsconfig sets the options of the scaffold\'s', () => {
  deepStrictEqual(options(Path.join(PKG, 'tsconfig.json')),
    options(Path.join(SCAFFOLD_SDK, 'src', 'tsconfig.json')))
})


test('the pack installs the TypeScript and node types a scaffolded project installs', () => {
  const scaffold = JSON.parse(Fs.readFileSync(Path.join(SCAFFOLD_SDK, 'package.json'), 'utf8'))
  const pack = require('../package.json')
  for (const name of ['typescript', '@types/node']) {
    strictEqual(pack.devDependencies[name], scaffold.devDependencies[name],
      name + ': the scaffold declares ' + scaffold.devDependencies[name])
  }
})


test('every target\'s components compile as a scaffolded project compiles them', async () => {
  const consumer = stageConsumer()
  try {
    await consumer.addPackage(PKG)
    compile(consumer)

    for (const target of TARGETS) {
      const sources = Fs.readdirSync(Path.join(consumer.sdk, 'src', 'cmp', target))
        .filter((f) => f.endsWith('.ts'))
      ok(0 < sources.length, target + ': no components installed')
      for (const f of sources) {
        const out = Path.join(consumer.sdk, 'dist', 'cmp', target, f.replace(/\.ts$/, '.js'))
        ok(Fs.existsSync(out), target + ': ' + f + ' was not compiled')
      }
    }
  }
  finally {
    consumer.cleanup()
  }
})
