// The haskell target's own checks, on a consumer staged for them alone.

const { test, describe, before, after } = require('node:test')
const { ok, strictEqual, deepStrictEqual } = require('node:assert')

const Path = require('node:path')
const { spawnSync } = require('node:child_process')

const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')

const { PKG, CHILD, SHAPES, compile, consumerModel } = require('./stage')


// An entity beside planet for each name, with a list, load, create and
// remove, as apidef writes a collection under an id.
function entitiesNamed(names) {
  const point = (name, m, id) => `{
        g: { ${id ? 'params: [ { k: "param", n: "id", or: "id", r: true, t: "`$STRING`", ex: "t01" } ]' : ''} }
        m: "${m}", o: "/${name}${id ? '/{id}' : ''}"
        s: [{ lit: "${name}" }${id ? ', { var: "id" }' : ''}]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      }`
  return names.map((name) => {
    const Name = name.charAt(0).toUpperCase() + name.slice(1)
    return `
main: kit: entity: ${name}: {
  alias: field: {}
  name: "${name}"
  id: { field: "id", name: "id" }
  field: { id: { name: "id", kind: "field", type: "\`$STRING\`", required: true } }
  fields: { "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" } }
  op: {
    list: { name: "list", points: [ ${point(name, 'GET', false)} ] }
    load: { name: "load", points: [ ${point(name, 'GET', true)} ] }
    create: { name: "create", points: [ ${point(name, 'POST', false)} ] }
    remove: { name: "remove", points: [ ${point(name, 'DELETE', true)} ] }
  }
}
main: kit: flow: Basic${Name}Flow: {
  entity: "${name}", kind: "basic", name: "Basic${Name}Flow"
  step: [ { o: "list" } ]
}
`
  }).join('')
}


// The names a module declares at its top level or as record fields.
function declared(src) {
  return [...String(src).matchAll(/^(?:[ \t]*[{,][ \t]*)?([a-z_][A-Za-z0-9_']*)[ \t]*::/gm)]
    .map((m) => m[1])
}


describe('sdkgen-langpack: haskell', () => {

  let consumer
  let generated
  let hsVarName

  before(async () => {
    consumer = stageConsumer({ recordLog: false })
    await consumer.addPackage(PKG)
    compile(consumer)
    generated = (await generateInto(consumer, { model: consumerModel(consumer.sdk) })).files
    hsVarName = require(Path.join(consumer.sdk, 'dist', 'cmp', 'haskell', 'utility_haskell.js')).hsVarName
  })

  after(() => {
    if (null != consumer) consumer.cleanup()
  })


  test('an entity named like a Prelude function gets an accessor of its own', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, entitiesNamed(['init', 'product', 'return'])),
    })
    const client = String(files['haskell/src/SdkClient.hs'])
    const exported = client.slice(0, client.indexOf(') where'))
    for (const name of ['init', 'product', 'return']) {
      ok(new RegExp('^  , ' + name + '_$', 'm').test(exported),
        'haskell: SdkClient exports no ' + name + '_:\n' + exported)
      ok(!new RegExp('^  , ' + name + '$', 'm').test(exported),
        'haskell: SdkClient exports ' + name + ', which the Prelude exports too')
      ok(client.includes('\n' + name + '_ :: Client -> Value -> IO Entity\n'),
        'haskell: SdkClient declares no ' + name + '_ accessor')
    }
  })


  // Each name SdkClient declares besides the accessors, takes unqualified by
  // name, or takes with a whole module of the SDK's own.
  test('an accessor never takes a name SdkClient has in scope unqualified', () => {
    const client = String(generated['haskell/src/SdkClient.hs'])
    const names = new Set(declared(client.replace(/^\S+ :: Client -> Value -> IO Entity$/gm, '')))
    for (const m of client.matchAll(/^import (?!qualified)(\S+)(?: \((.*)\))?$/gm)) {
      if (null == m[2]) {
        const src = generated['haskell/src/' + m[1] + '.hs']
        ok(null != src, 'haskell: SdkClient imports ' + m[1] + ', which the SDK does not generate')
        declared(src).forEach((n) => names.add(n))
      }
      else {
        for (const n of m[2].replace(/\([^)]*\)/g, '').match(/\b[a-z_][A-Za-z0-9_']*/g) || []) names.add(n)
      }
    }
    ok(['newSdk', 'clientMode', 'makeConfig', 'eLoad', 'clMode'].every((n) => names.has(n)) &&
      50 < names.size, 'haskell: the names were not read from SdkClient: ' + [...names].join(' '))
    deepStrictEqual([...names].filter((n) => n === hsVarName(n)), [],
      'haskell: hsVarName gives these names back unchanged, so an entity of that name clashes')
  })


  test('a config embedded as data is held as packed text, and read from it', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, "main: kit: config: repr: 'data'"),
    })
    const config = String(files['haskell/src/SdkConfig.hs'])
    const held = /^configData :: (.+)$/m.exec(config)
    ok(null != held, 'haskell: SdkConfig.hs embeds no configData:\n' + config.slice(0, 800))
    strictEqual(held[1], 'T.Text', 'haskell: configData is held as ' + held[1] + ', not packed text')
    ok(/^import qualified Data\.Text as T$/m.test(config), 'haskell: SdkConfig.hs does not import Data.Text')
    ok(/^jsonRead :: T\.Text -> IO Value$/m.test(String(files['haskell/src/SdkJson.hs'])),
      'haskell: jsonRead does not read packed text')
  })


  for (const repr of ['literal', 'data']) {
    test('the config module compiles unoptimised (' + repr + ')', async () => {
      const { files } = await generateInto(consumer, {
        model: consumerModel(consumer.sdk, "main: kit: config: repr: '" + repr + "'"),
      })
      const config = String(files['haskell/src/SdkConfig.hs'])
      const head = config.slice(0, config.indexOf('\nmodule SdkConfig '))
      ok(-1 < config.indexOf('\nmodule SdkConfig ') && /^\{-# OPTIONS_GHC -O0 #-\}$/m.test(head),
        'haskell: SdkConfig.hs (' + repr + ') does not open with OPTIONS_GHC -O0:\n' + head)
      ok(('data' === repr) === /^configData :: /m.test(config),
        'haskell: SdkConfig.hs is not in the ' + repr + ' form')
    })
  }


  for (const repr of ['literal', 'data']) {
    test('every client reads the config the process built first (' + repr + ')', async () => {
      const { files } = await generateInto(consumer, {
        model: consumerModel(consumer.sdk, "main: kit: config: repr: '" + repr + "'"),
      })
      const config = String(files['haskell/src/SdkConfig.hs'])
      ok(/^\{-# NOINLINE sharedConfig #-\}\nsharedConfig :: IORef \(Maybe Value\)$/m.test(config),
        'haskell: SdkConfig.hs (' + repr + ') holds no config shared by the process')
      const make = /^makeConfig = do\n((?:  .*\n)+)/m.exec(config)
      ok(null != make && /readIORef sharedConfig/.test(make[1]) && /buildConfig/.test(make[1]),
        'haskell: makeConfig (' + repr + ') does not build once and share:\n' + (make?.[0] ?? config.slice(0, 800)))
      ok(/^  TConfig\.tests c config$/m.test(String(files['haskell/test/Runner.hs'])),
        'haskell: the runner does not check the shared config')
    })
  }


  test('a remove test loads the record before and finds it gone after', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, CHILD + SHAPES),
    })
    const tests = Object.keys(files).filter((f) => /^haskell\/test\/SdkGenTests\//.test(f))
      .map((f) => String(files[f])).join('\n')
    const removeTest = (name) => {
      const start = tests.indexOf('  runTest c "' + name + '.remove" $ do\n')
      ok(-1 < start, 'haskell: no remove test for ' + name)
      return tests.slice(start, tests.indexOf('\n\n', start))
    }

    const moon = removeTest('moon')
    const before = moon.indexOf('    held <- eDataGet =<< eLoad ent rm =<< emptyMap\n')
    const remove = moon.indexOf('    removed <- eRemove ent rm ctrl2\n')
    const after = moon.indexOf('    after <- try (eLoad ent rm =<< emptyMap) :: IO (Either SdkException Entity)\n')
    ok(-1 < before && before < remove && remove < after,
      'haskell: the moon remove is not loaded before and found gone after:\n' + moon)
    ok(moon.includes('setp rm "planet_id" =<< getp cd "planet_id"'),
      'haskell: the moon remove does not take its parent from the record:\n' + moon)
    ok(/&& vstring hid == vstring cid && absent\)$/m.test(moon),
      'haskell: the moon remove test does not require both loads:\n' + moon)

    const star = removeTest('star')
    ok(star.includes('eRemove ent rm ctrl2') && !star.includes('eLoad'),
      'haskell: the star remove loads although its only load is an action:\n' + star)
  })


  // GHC compiles a module whole, so a module that grew with the model would
  // set the test build's peak.
  test('no generated test module holds the tests of more than 20 entities', async () => {
    const names = Array.from({ length: 60 },
      (_, i) => 'item' + String.fromCharCode(97 + Math.floor(i / 26), 97 + (i % 26)))
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, entitiesNamed(names)),
    })
    const modules = Object.keys(files).filter((f) => /^haskell\/test\/.*\.hs$/.test(f))
    for (const file of modules) {
      const held = names.filter((n) => new RegExp('\\bC\\.' + n + '\\b').test(String(files[file])))
      ok(held.length <= 20, 'haskell: ' + file + ' holds the tests of ' + held.length + ' entities')
    }

    const parts = (dir) => modules.filter((f) => f.startsWith('haskell/test/' + dir + '/'))
      .map((f) => dir + '.' + Path.basename(f, '.hs')).sort()
    const text = (dir) => parts(dir).map((m) => String(files['haskell/test/' + m.replace('.', '/') + '.hs']))
    const gen = String(files['haskell/test/SdkGenTests.hs'])
    deepStrictEqual([...gen.matchAll(/^  (SdkGenTests\.Part\d+)\.tests c$/gm)].map((m) => m[1]).sort(),
      parts('SdkGenTests'), 'haskell: SdkGenTests.hs does not run every part')
    const clean = String(files['haskell/test/TClean.hs'])
    deepStrictEqual([...(/<- concat \[(.*)\]\]$/m.exec(clean)?.[1] ?? '').matchAll(/(TClean\.Ops\d+)\.ops/g)]
      .map((m) => m[1]).sort(), parts('TClean'), 'haskell: TClean.hs does not sweep every part')
    for (const name of names) {
      ok(text('SdkGenTests').some((src) => src.includes('"' + name + '.instance"')),
        'haskell: no generated module tests ' + name)
      ok(text('TClean').some((src) => src.includes('( "' + name + '.list", []')),
        'haskell: no generated module offers the sweep ' + name + '.list')
    }
  })


  test('an accessor never takes a name the Prelude exports', (t) => {
    const res = spawnSync('ghc', ['-e', ':browse Prelude'], { encoding: 'utf8' })
    if (null != res.error) {
      return t.skip('ghc is not on the PATH, so the Prelude\'s names were not read')
    }
    strictEqual(res.status, 0, 'ghc -e :browse Prelude failed: ' + res.stderr)
    const names = [...new Set([...res.stdout.matchAll(/^\s*([a-z_][A-Za-z0-9_]*)\s*::/gm)].map((m) => m[1]))]
    ok(100 < names.length && names.includes('init'),
      'haskell: the Prelude\'s names were not read: ' + names.join(' '))
    deepStrictEqual(names.filter((n) => n === hsVarName(n)), [],
      'haskell: hsVarName gives these Prelude names back unchanged')
  })
})
