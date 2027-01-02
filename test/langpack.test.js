// The language pack's suite: dart, F#, haskell and lean.
//
// ONE PACKAGE, FOUR TARGETS. `sdkgen-package.json` lists them all in
// `provides.target`, so a single `package add` installs them all and a
// consumer wanting one asks for it by path
// (`target add @voxgig/sdkgen-langpack/dart`). This suite exercises the first
// form, because it is the one that would break silently: a target present in
// the tree but missing from the manifest installs for nobody, and a target in
// the manifest with no tree fails at add time for everybody.
//
// The tests run on `@voxgig/sdkgen/testkit`, so the pipeline under test is the
// real one — `package add` installs this package into a staged consumer, the
// consumer's components are compiled the way its own build compiles them, and
// generation runs from `.sdk`.
//
// Two of these tests came from sdkgen's own suites and moved with their
// targets, which is the point of packaging: a target's coverage travels with
// the target.

const { test, describe, before, after } = require('node:test')
const { ok, strictEqual, deepStrictEqual } = require('node:assert')

const Fs = require('node:fs')
const Os = require('node:os')
const Path = require('node:path')
const { spawnSync } = require('node:child_process')

const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')
const { ReadmeRefEvents, isCallerArg, requiredOptions } = require('@voxgig/sdkgen')

const { OFFLINE, codeBlocks, documentExamples, offlineExamples, printed, runExamples } = require('./examples')
const {
  PKG, TARGETS, ACTS, BINARY, CHILD, GRAPHQL, SHAPES, NUMBERED, PLANET_PARENT, REQUIRED_OPTIONS, compile,
  consumerModel, docsRoot, named, only,
} = require('./stage')


const PLANET_REMOVE = `
main: kit: entity: planet: op: remove: {
  name: "remove"
  points: [ {
    g: { params: [
      { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`", ex: "p01" }
    ] }
    m: "DELETE", o: "/planet/{id}", s: [{ lit: "planet" }, { var: "id" }]
    t: { req: "\`reqdata\`", res: "\`body\`" }
  } ]
}
`


// A route whose literal segment holds a quote of each kind, a backslash and
// a `$`, as OData-style paths do.
const ODD_PATH = `
main: kit: entity: odd: {
  alias: field: {}
  name: "odd"
  fields: { "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" } }
  op: list: { name: "list", points: [ {
    g: {}, m: "GET", o: "/pkg"
    s: [{ lit: "pkg" }, { lit: "Packages\\\\(Id='*n',V=\\"v\\"\\\\)$x" }]
    t: { req: "\`reqdata\`", res: "\`body\`" }
  } ] }
}
main: kit: flow: BasicOddFlow: {
  entity: "odd", kind: "basic", name: "BasicOddFlow"
  step: [ { o: "list", i: {
    ref: "odd_ref01", srcdatavar: "odd_ref01_data", suffix: "_dt0" } } ]
}
`


// EVERY ENTITY OPERATION RETURNS THE ENTITY, whose record an accessor reads.
// These are the checks sdkgen's generate.test.ts runs over its bundled targets.
// lean has no entity object, so it returns the record and is not read here.
const ACCESSOR = { dart: 'data()', fsharp: 'Data()', haskell: 'eDataGet' }

const FSHARP_HOLDS = /\bthis entity, which then holds the record\b/

const RETURNS = (target) => 'fsharp' === target ? {
  load: /\bthis entity, whose `Data\(\)` reads the record\b/,
  list: /\bentities, one per record\b/,
  create: FSHARP_HOLDS,
  update: FSHARP_HOLDS,
  patch: FSHARP_HOLDS,
  remove: /\bthis entity, marked as deleted\b/,
} : ({
  load: new RegExp('\\bthe entity, whose record `' +
    ACCESSOR[target].replace(/[()]/g, '\\$&') + '` reads\\b'),
  list: /\bentities, one per record\b|\bone entity per record\b/,
  create: /\bthe created entity\b(?! data)/,
  update: /\bthe updated entity\b(?! data)/,
  patch: /\bthe patched entity\b(?! data)/,
  remove: /\bthe entity, marked as deleted\b/,
})

// A page leads with the first active entity, and a test-mode example with the
// first operation of the entity it picks, so each model shows other branches:
// every operation, a load-only singleton, and a load nested under a parent.
const DOC_MODELS = {
  crud: PLANET_REMOVE,
  singleton: `
main: kit: entity: planet: active: false
main: kit: entity: ambient: {
  alias: field: {}
  name: "ambient"
  fields: { "level": { h: 'Level', n: "level", r: false, t: "\`$NUMBER\`" } }
  op: load: { name: "load", points: [ {
    g: {}, m: "GET", o: "/ambient", s: [{ lit: "ambient" }]
    t: { req: "\`reqdata\`", res: "\`body\`" }
  } ] }
}
main: kit: flow: BasicAmbientFlow: {
  entity: "ambient", kind: "basic", name: "BasicAmbientFlow"
  step: [ { o: "load", i: {
    ref: "ambient_ref01", srcdatavar: "ambient_ref01_data", suffix: "_dt0" } } ]
}
`,
  nested: PLANET_REMOVE + `
main: kit: entity: satellite: {
  alias: field: {}
  name: "satellite"
  id: { field: "id", name: "id" }
  relations: ancestors: ${PLANET_PARENT}
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" }
    "planet_id": { h: 'PlanetId', n: "planet_id", r: false, t: "\`$STRING\`" }
  }
  op: load: { name: "load", points: [ {
    g: { params: [
      { k: "param", n: "planet_id", or: "planet_id", r: true, t: "\`$STRING\`", ex: "p01" }
      { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`", ex: "s01" }
    ] }
    m: "GET", o: "/planet/{planet_id}/satellite/{id}"
    s: [{ lit: "planet" }, { var: "planet_id" }, { lit: "satellite" }, { var: "id" }]
    t: { req: "\`reqdata\`", res: "\`body\`" }
  } ] }
}
main: kit: flow: BasicSatelliteFlow: {
  entity: "satellite", kind: "basic", name: "BasicSatelliteFlow"
  step: [ { o: "load", m: { planet_id: "planet01" }, i: {
    ref: "satellite_ref01", srcdatavar: "satellite_ref01_data", suffix: "_dt0" } } ]
}
`,
  graphql: GRAPHQL,
  actions: SHAPES + BINARY,
}

// One active entity, with a list and nothing else.
const LIST_ONLY = `
main: kit: entity: planet: active: false
main: kit: entity: comet: {
  alias: field: {}
  name: "comet"
  fields: { "name": { h: 'Name', n: "name", r: false, t: "\`$STRING\`" } }
  op: list: { name: "list", points: [ {
    g: {}, m: "GET", o: "/comet", s: [{ lit: "comet" }]
    t: { req: "\`reqdata\`", res: "\`body\`" }
  } ] }
}
main: kit: flow: BasicCometFlow: {
  entity: "comet", kind: "basic", name: "BasicCometFlow"
  step: [ { o: "list" } ]
}
`

// One active entity whose operations take arguments under names no language
// here can write as they are, one of them the name the client's own key goes by.
const DECLARED_NAMES = `
main: kit: config: auth: { active: true, prefix: '', in: 'query', name: 'token' }
main: kit: entity: planet: active: false
main: kit: entity: trip: {
  alias: field: {}
  name: "trip"
  id: { field: "id", name: "id" }
  fields: { "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" } }
  op: {
    list: { name: "list", points: [ {
      g: {
        query: [
          { k: "query", n: "page[size]", or: "page[size]", r: false, t: "\`$INTEGER\`" }
          { k: "query", n: "page_size", or: "page_size", r: false, t: "\`$INTEGER\`" }
          { k: "query", n: "$filter", or: "$filter", r: true, t: "\`$STRING\`" }
          { k: "query", n: "hashCode", or: "hashCode", r: false, t: "\`$INTEGER\`" }
          { k: "query", n: "for", or: "for", r: false, t: "\`$STRING\`" }
        ]
        header: [ { k: "header", n: "X-Request-Id", or: "X-Request-Id", r: false, t: "\`$STRING\`" } ]
      }
      m: "GET", o: "/trip", s: [{ lit: "trip" }], q: { exist: ["$filter"] }
      t: { req: "\`reqdata\`", res: "\`body\`" }
    } ] }
    load: { name: "load", points: [ {
      g: {
        params: [ { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" } ]
        query: [ { k: "query", n: "token", or: "token", r: true, t: "\`$STRING\`" } ]
      }
      m: "GET", o: "/trip/{id}", s: [{ lit: "trip" }, { var: "id" }], q: { exist: ["id", "token"] }
      t: { req: "\`reqdata\`", res: "\`body\`" }
    } ] }
    create: { name: "create", points: [ {
      g: { query: [
        { k: "query", n: "token", or: "token", r: true, t: "\`$STRING\`" }
        { k: "query", n: "$note", or: "$note", r: false, t: "\`$STRING\`" }
      ] }
      m: "POST", o: "/trip", s: [{ lit: "trip" }]
      t: { req: "\`reqdata\`", res: "\`body\`" }
    } ] }
  }
}
main: kit: flow: BasicTripFlow: { entity: "trip", kind: "basic", name: "BasicTripFlow", step: [] }
`

// `n` entities beside planet, each with the operations the lean runner
// drives offline and live, named thingaa, thingab, ...
function plainEntities(n) {
  const point = (name, m, id) => `{
        g: { ${id ? 'params: [ { k: "param", n: "id", or: "id", r: true, t: "`$STRING`", ex: "t01" } ]' : ''} }
        m: "${m}", o: "/${name}${id ? '/{id}' : ''}"
        s: [{ lit: "${name}" }${id ? ', { var: "id" }' : ''}]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      }`
  return Array.from({ length: n }, (_, i) =>
    'thing' + String.fromCharCode(97 + Math.floor(i / 26), 97 + i % 26)).map((name) => {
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

// The lakefile's targets: each `[[lean_lib]]` or `[[lean_exe]]` block's keys,
// and first the keys ahead of every block, as the target of kind `package`.
function lakeTargets(lakefile) {
  const parts = String(lakefile).split(/^\[\[(lean_lib|lean_exe)\]\]$/m)
  const keys = (text) => Object.fromEntries([...text.matchAll(/^(\w+) = (.*)$/gm)]
    .map((m) => [m[1], JSON.parse(m[2])]))
  const targets = [{ kind: 'package', ...keys(parts[0]) }]
  for (let i = 1; i < parts.length; i += 2) targets.push({ kind: parts[i], ...keys(parts[i + 1]) })
  return targets
}

// The modules a generated module imports, directly or not, found through
// the lakefile's source directories.
function leanImports(files, targets, root) {
  const dirs = [...new Set(targets.filter((t) => null != t.srcDir).map((t) => t.srcDir))]
  const seen = new Set()
  const visit = (mod) => {
    if (seen.has(mod)) return
    seen.add(mod)
    const rel = mod.replace(/\./g, '/') + '.lean'
    const src = dirs.map((d) => files['lean/' + d + '/' + rel]).find((f) => null != f)
    for (const m of String(src || '').matchAll(/^import (\S+)$/gm)) visit(m[1])
  }
  visit(root)
  return seen
}

// The credential and server shapes a constructor's options follow.
const AUTH_MODELS = {
  off: '',
  bearer: "main: kit: config: auth: { active: true, prefix: 'Bearer' }",
  query: "main: kit: config: auth: { active: true, prefix: '', in: 'query', name: 'api_key' }",
  basic: "main: kit: config: auth: { active: true, prefix: 'Basic', basic: true }",
  server: "main: kit: info: servers: [ { url: 'https://{tenant}.example.com/{version}', " +
    "variables: { tenant: { description: 'The tenant' }, version: { default: 'v1' } } } ]",
}

// Where each target places a credential, sweeps for one, and declares one.
const AUTH_FILES = {
  dart: ['lib/utility/PrepareAuthUtility.dart', 'test/clean_test.dart', 'lib/Config.dart'],
  fsharp: ['utility/PrepareAuth.fs', 'test/CleanTest.fs', 'core/Config.fs'],
  haskell: ['src/SdkRuntime.hs', 'test/TClean.hs', 'src/SdkConfig.hs'],
  lean: ['src/SdkUtility.lean', 'test/TClean.lean', 'src/SdkConfig.lean'],
}

// The option names each options table lists: a table headed Option, or one
// a constructor's Parameters or Options line leads into.
function optionTables(text) {
  const tables = []
  const lines = String(text).split('\n')
  lines.forEach((line, i) => {
    const head = /^\| ([^|]+?) \| Type \| Description \|$/.exec(line)
    const lead = lines.slice(Math.max(0, i - 2), i).join(' ')
    if (null == head || !(/^Option/.test(head[1]) ||
      (/^(Name|Key)$/.test(head[1]) && /\*\*(Parameters|Options)\b/.test(lead)))) return
    const rows = []
    for (let j = i + 2; j < lines.length && lines[j].startsWith('|'); j++) {
      const cell = /^\| `(?:options\['([a-z][a-z.]*)'\]|([a-z][a-z.]*))` \|/.exec(lines[j])
      if (null != cell && 'options' !== (cell[1] || cell[2])) rows.push({ name: cell[1] || cell[2], line: lines[j] })
    }
    if (0 < rows.length) tables.push(rows)
  })
  return tables
}

// The branch each model is there to show.
const DOC_MODEL_SHOWS = {
  crud: [['dart/README.md', 'client.Planet().remove('], ['fsharp/README.md', 'client.Planet().Remove ['],
    ['haskell/README.md', 'Sdk.eRemove ']],
  singleton: [['dart/README.md', 'client.Ambient().load()'], ['fsharp/README.md', 'client.Ambient().Load()'],
    ['haskell/README.md', 'Sdk.eLoad ent arg ctrl']],
  nested: [['dart/README.md', '### 3. Load a satellite'], ['fsharp/README.md', '### 3. Load a satellite'],
    ['haskell/README.md', '### 3. Load a satellite']],
  graphql: [['dart/README.md', 'client.Tier().list('], ['fsharp/README.md', 'client.Tier().List('],
    ['haskell/README.md', 'Sdk.eList ']],
  actions: [['dart/README.md', 'client.Planet().list('], ['fsharp/README.md', 'client.Planet().List('],
    ['haskell/README.md', 'Sdk.eList ']],
}

// Each heading under a reference's `### Operations`, with the paragraph below it.
function operationDocs(ref) {
  const docs = []
  const lines = ref.split('\n')
  let inOps = false
  lines.forEach((line, i) => {
    if (/^#{2,3} /.test(line)) {
      inOps = /^### Operations\s*$/.test(line)
    }
    else if (inOps && line.startsWith('#### ')) {
      const rest = lines.slice(i + 1)
      const start = rest.findIndex((l) => '' !== l.trim())
      const end = rest.findIndex((l, j) => start < j && '' === l.trim())
      docs.push({ heading: line, desc: rest.slice(start, end < 0 ? undefined : end).join(' ') })
    }
  })
  return docs
}

// How each target's examples call an operation, read a record, print, and bind
// a name.
const EXAMPLE = {
  dart: {
    call: /\.(load|list|create|update|patch|remove)(?=\()/,
    reads: /\.data\(\)/,
    print: /\bprint\(/,
    bound: /^\s*(?:final|var)\s+(\w+)\s*=/,
  },
  fsharp: {
    call: /\.(Load|List|Create|Update|Patch|Remove)(?=\(| \[)/,
    reads: /\.Data\(\)/,
    print: /\bprintfn\b/,
    bound: /^\s*let\s+(\w+)\s*=/,
  },
  haskell: {
    call: /\bSdk\.e(Load|List|Create|Update|Patch|Remove)\b/,
    reads: /\beDataGet\b/,
    print: /\b(?:print|putStrLn)\b/,
    bound: /^\s*(\w+)\s*<-/,
  },
}

// A line without the arguments of the operation it calls, which begin at `at`.
// A record read there is an argument, not what the operation returns.
function withoutArgs(line, at) {
  const own = '(' === line.slice(at).trimStart()[0]
  let depth = 0
  let end = at
  for (; end < line.length; end++) {
    if ('(' === line[end]) depth++
    else if (')' === line[end]) {
      if (0 === depth) break
      if (0 === --depth && own) { end++; break }
    }
  }
  return line.slice(0, at) + line.slice(end)
}

// Each print after an operation other than remove, up to the next one, that
// shows neither the record nor a name bound to it.
function entityPrints(target, code) {
  const { call, reads, print, bound } = EXAMPLE[target]
  const found = []
  let op = ''
  let recs = []
  for (const line of code.split('\n')) {
    if (/^\s*(?:\/\/|--)/.test(line)) continue
    const m = call.exec(line)
    if (null != m) {
      op = m[1].toLowerCase()
      recs = []
    }
    if ('' === op || 'remove' === op) continue
    if (reads.test(null == m ? line : withoutArgs(line, m.index + m[0].length))) {
      const name = bound.exec(line)
      if (null != name) recs.push(name[1])
    }
    else if (print.test(line) && !/fail|\berr\b|\berror\b/i.test(line) &&
      !recs.some((name) => new RegExp('\\b' + name + '\\b').test(line))) {
      found.push(op + ': ' + line.trim())
    }
  }
  return found
}

// The entity each documentation model's examples lead with.
const DOC_MODEL_LEADS = { crud: 'planet', singleton: 'ambient', nested: 'planet', graphql: 'tier', actions: 'ring' }

// What an offline example calls where an entity has one operation alone, and
// the key its record is seeded under: an update or a patch names the record it
// changes, a number id is a number, and a child names its parent.
const OFFLINE_CALLS = [
  ['ring', 'load', 'test01', {
    dart: "client.Ring().load({'planet_id': 'test01'})",
    fsharp: 'client.Ring().Load [ ("planet_id", "test01") ]',
    haskell: 'arg <- jo [("planet_id", Str "test01")]',
    lean: 'Ring.load sdk (← newMap #[("planet_id", .str "test01")]) (← emptyMap)',
  }],
  ['moon', 'list', 'test01', {
    dart: "client.Moon().list({'planet_id': 'example'})",
    fsharp: 'client.Moon().List [ ("planet_id", "example") ]',
    haskell: 'arg <- jo [("planet_id", Str "example")]',
    lean: 'Moon.list sdk (← newMap #[("planet_id", .str "example")]) (← emptyMap)',
  }],
  ['moon', 'patch', 'test01', {
    dart: "client.Moon().patch({'id': 'test01', 'planet_id': 'example', 'title': 'example'})",
    fsharp: 'client.Moon().Patch [\n    "id", "test01"\n    "planet_id", "example"\n    "title", "example"\n]',
    haskell: 'arg <- jo [("id", Str "test01"), ("planet_id", Str "example"), ("title", Str "example")]',
    lean: 'Moon.patch sdk (← emptyMap) (← newMap #[("id", .str "test01"), ' +
      '("planet_id", .str "example"), ("title", .str "example")]) (← emptyMap)',
  }],
  ['comet', 'load', '1', {
    dart: "client.Comet().load({'id': 1})",
    fsharp: 'client.Comet().Load [ ("id", 1) ]',
    haskell: 'arg <- jo [("id", VNum 1)]',
    lean: 'Comet.load sdk (← newMap #[("id", .num 1)]) (← emptyMap)',
  }],
  ['comet', 'update', '1', {
    dart: "client.Comet().update({'id': 1, 'title': 'example'})",
    fsharp: 'client.Comet().Update [ "id", 1; "title", "example" ]',
    haskell: 'arg <- jo [("id", VNum 1), ("title", Str "example")]',
    lean: 'Comet.update sdk (← emptyMap) (← newMap #[("id", .num 1), ("title", .str "example")]) (← emptyMap)',
  }],
]

function onPath(cmd) {
  return 0 === spawnSync('sh', ['-c', 'command -v ' + cmd], { stdio: 'ignore' }).status
}

const TOOL = { dart: 'dart', fsharp: 'dotnet', haskell: 'ghc' }

// What a program outside the SDK's own suite needs first.
const PREPARE = { dart: ['dart', 'pub', 'get', '--offline'], fsharp: ['make', 'build'] }


// Neither haskell's Value nor its Entity has a Show instance, so `print` takes
// only the flag remove sets; anything else is shown through stringify.
const HS_UNSHOWABLE = /^(?!\s*--).*\bprint\b(?! =<< readIORef\b).*$/gm

const RECORD_PHRASES = [
  /\(returns the record\b/i,
  /\bthe value is the loaded record\b/i,
  /\bbare (?:created )?record\b/i,
  /\bbare result\b/i,
  /\baggregate list\b/i,
  /\bValue list\b(?! of entities)/,
  /\bfor single-entity ops\b/i,
  /\bresult data directly\b/i,
  /\boperation's data\b/i,
  /\bentity records?\b/i,
  /\b(?:holds|contains) the mock response record\b/i,
  /\breturns the (?:created |updated |patched |removed )?entity data\b/i,
  /\bentity data (?:directly|map)\b/i,
  /\bresolves to (?:void|undefined|nil|None|null)\b/i,
  /\blist of records\b/i,
  /\breturned mock data\b/i,
  /\bis the returned data\b/i,
  /\bcast results\b/i,
  /\bread fields off results\b/i,
]


describe('sdkgen-langpack', () => {

  let consumer
  let generated

  before(async () => {
    consumer = stageConsumer({ recordLog: true })
    await consumer.addPackage(PKG)
    compile(consumer)

    // Generated ONCE and shared: generation is the slow part, and every test
    // below asks a different question of the same output.
    generated = await generateInto(consumer, { model: consumerModel(consumer.sdk) })
  })

  after(() => {
    if (null != consumer) consumer.cleanup()
  })


  test('one package add installs every target it provides', () => {
    const files = consumer.files()

    for (const t of TARGETS) {
      ok(files.includes('model/target/' + t + '.aontu'), t + ': no target model')
      ok(files.some((f) => f.startsWith('src/cmp/' + t + '/')), t + ': no components')
      ok(files.some((f) => f.startsWith('tm/' + t + '/')), t + ': no templates')
    }
  })


  // sdkgen reads a target's language from the target. A name passed to a
  // helper, or a missing module, falls back on tables sdkgen keeps only for
  // older copies of a target.
  for (const target of TARGETS) {
    test(target + ' states its own language, and names it to no helper', () => {
      const built = Path.join(consumer.sdk, 'dist', 'cmp', target)
      strictEqual(require(Path.join(built, 'Language_' + target + '.js')).LANG.name, target)
      strictEqual(typeof require(Path.join(built, 'Wording_' + target + '.js')).WORDING, 'object')

      const cmpdir = Path.join(PKG, '.sdk', 'src', 'cmp', target)
      const named = Fs.readdirSync(cmpdir)
        .filter((f) => f.endsWith('.ts') && !f.startsWith('Language_'))
        .flatMap((f) => Fs.readFileSync(Path.join(cmpdir, f), 'utf8').split('\n')
          .map((line, i) => ({ at: f + ':' + (i + 1), line })))
        .filter((l) => new RegExp("[(,]\\s*'" + target + "'\\s*[,)]").test(l.line))
        .map((l) => l.at)
      deepStrictEqual(named, [], target + ': a call passes the language by name')
    })
  }


  // Every target generates, and nothing leaks. This is the placeholder scan
  // sdkgen's `generate.test.ts` runs over the bundled targets — the only
  // content guard either suite has — and it has to run here now, or a Copy or
  // Fragment added without `...ctx$.stdrep` would ship an SDK naming itself
  // "ProjectName" at runtime with every suite green.
  for (const target of TARGETS) {
    test(target + ' generates, with no placeholder left in it', () => {
      const mine = Object.keys(generated.files).filter((p) => p.startsWith(target + '/'))

      ok(0 < mine.length,
        target + ': nothing generated:\n  ' +
        Object.keys(generated.files).join('\n  '))

      deepStrictEqual(generated.leaks.filter((l) => l.startsWith(target + '/')), [],
        target + ': a placeholder survived into generated output')
    })
  }


  test('each LICENSE names the model\'s publisher, and Voxgig when it names none', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, "main: kit: publisher: name: 'Acme Widgets Ltd'"),
    })
    const year = new Date().getFullYear()
    for (const target of TARGETS) {
      const holder = (out) => (/^Copyright \(c\) (.*)$/m.exec(String(out[target + '/LICENSE'])) || [])[1]
      strictEqual(holder(files), year + ' Acme Widgets Ltd', target + ': the LICENSE copyright holder')
      strictEqual(holder(generated.files), year + ' Voxgig', target + ': the default LICENSE copyright holder')
    }
  })


  // No target may generate into another's folder. With one package shipping
  // three targets, a component that hardcoded a sibling's directory name —
  // or a Copy pointed at the wrong `tm/` tree — would produce exactly this,
  // and every per-target assertion above would still pass.
  test('targets do not generate into each other', () => {
    const dirs = new Set(Object.keys(generated.files).map((p) => p.split('/')[0]))

    for (const t of TARGETS) {
      ok(dirs.has(t), t + ': generated nothing')
    }
  })


  // A path is model text: a quote, a backslash or a `$` in it must reach the
  // dart direct test as text, never end its literal or interpolate.
  test('the dart direct test writes a path through its string escape', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, ODD_PATH),
    })
    const [name, text] = Object.entries(files)
      .find(([p]) => /^dart\/.*OddDirect_test\.dart$/.test(p)) || []
    ok(name, 'no dart direct test for the odd entity')
    ok(text.includes(String.raw`'path': 'pkg/Packages\\(Id=\'*n\',V="v"\\)\$x',`),
      'path literal not escaped:\n' + text.split('\n').filter((l) => /'path'/.test(l)).join('\n'))
  })


  // THE .cabal MUST DECLARE EVERY MODULE IT SHIPS.
  //
  // `make test` drives ghc directly with `-isrc`, so it compiles whatever is
  // on disk and never notices an undeclared module — but `cabal build` needs
  // the declaration and `cabal sdist` does not reliably package a module the
  // library does not list. Promoting the JSON reader to `src/SdkJson.hs` for
  // the data path added a module and left it undeclared: `make test` stayed
  // green while a published data-path SDK could not compile its own
  // `SdkConfig` import.
  //
  // Checked on BOTH representations, because the data branch is what pulls
  // SdkJson in, and generically rather than by name, so the next promoted
  // module cannot repeat this.
  for (const repr of ['literal', 'data']) {
    test('the cabal library declares every src module (' + repr + ')',
      async () => {
        const { files } = await generateInto(consumer, {
          model: consumerModel(consumer.sdk,
            "main: kit: config: repr: '" + repr + "'"),
        })

        const entries = Object.entries(files)
          .filter(([p]) => p.startsWith('haskell/'))

        const cabal = entries.find(([n]) => /\.cabal$/.test(n))
        ok(cabal, 'no .cabal generated')
        const declared = String(cabal[1])

        const mods = entries
          .map(([n]) => n.match(/\/src\/([^/]+)\.hs$/))
          .filter(Boolean)
          .map((m) => m[1])
        ok(0 < mods.length, 'no src modules in the generated output')

        for (const mod of mods) {
          ok(new RegExp('\\b' + mod + '\\b').test(declared),
            repr + ': src/' + mod + '.hs is not declared in the .cabal, so ' +
            'cabal build/sdist would not package it')
        }
      })
  }


  // struct's Haskell `Value` holds a map as an ORDERED assoc list, so key
  // order is observable — it survives into keysof, iteration and stringify.
  //
  // formatHsValue used to sort, which was invisible while the literal was the
  // only representation. Above the threshold the same config arrives via
  // jsonRead in the JSON text's order, and the two would have described the
  // same config in a different order. Confirmed by dumping the materialised
  // config from both branches under GHC 9.4.7: with sorting the two disagreed
  // from the very first key, and only match with insertion order preserved.
  test('the dart direct test of a GraphQL operation sends the operation\'s own document', async () => {
    const { files } = await generateInto(consumer, { model: consumerModel(consumer.sdk, GRAPHQL) })
    const direct = String(files['dart/test/entity/tier/TierDirect_test.dart'])
    ok(!/client\.direct\(|'GET'/.test(direct), direct)
    ok(direct.includes("          'query Tier(\\$id: String!) { tier(id: \\$id) { ...TierFields } } "), direct)
    strictEqual(direct.split('await client.graphql(document, variables)').length, 3)
    ok(direct.includes("skipIfMissingIds(t, setup, ['tier01'])"), direct)
    ok(direct.includes("      ok('direct02' == sent['variables']['first']);\n"), direct)
  })


  test('the haskell config literal preserves key order, and does not sort', () => {
    // From the STAGED consumer's compiled tree, which is where a consumer's
    // own build puts it — the same place `requirePath` reads.
    const { formatHsValue } = require(
      Path.join(consumer.sdk, 'dist', 'cmp', 'haskell', 'utility_haskell.js'))

    // The canonical config's own top-level order: NOT alphabetical.
    const def = { main: {}, feature: {}, options: {}, entity: {} }
    const keys = (formatHsValue(def).match(/"(main|feature|options|entity)"/g) || [])
      .map((s) => s.replace(/"/g, ''))

    strictEqual(keys.join(','), 'main,feature,options,entity',
      'formatHsValue reordered the config keys, so the literal would ' +
      'disagree with jsonRead of the same config')
  })


  // lean HAS NO ENTITY OBJECT, by construction — see sdkgen's AGENTS.md.
  //
  // Its ops are namespaced free functions over the client value
  // (`Planet.load c m co`), dispatched by the config-driven SdkRuntime, so
  // there is no instance to return and no `.data()` hop. That is a boundary
  // rather than a gap, and it is worth pinning: the entity-returning contract
  // every other target honours would look like a missing feature here, and
  // "fixing" it means designing an entity layer for lean, not porting a
  // signature.
  test('lean emits namespaced functions, not an entity class', () => {
    const mine = Object.entries(generated.files)
      .filter(([p]) => p.startsWith('lean/'))

    ok(0 < mine.length, 'lean generated nothing')

    const entityFiles = mine.filter(([p]) => /Entity/i.test(Path.basename(p)))
    deepStrictEqual(entityFiles.map(([p]) => p), [],
      'lean generated an entity source file — if that is deliberate, this ' +
      'target has grown an entity layer and the contract note in sdkgen\'s ' +
      'AGENTS.md needs revisiting')
  })


  // lean writes its own section: it has no entity to hold the text, and reads
  // no `system.fetch` option.
  test('each reference says how an event stream reaches the caller, where the generator can', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, "main: kit: option: 'limit.buffer': path: 'bound.bytes'"), root: docsRoot(),
    })
    for (const target of null == ReadmeRefEvents ? ['lean'] : TARGETS) {
      const section = /^(#+) Event streams\n([\s\S]*?)^\1 /m.exec(String(files[target + '/REFERENCE.md']))?.[2]
      const said = ['`$body`', '`bound.bytes`', '`response_too_large`', '`response_content_type`'].filter((word) =>
        !String(section).replace(/\s+/g, ' ').includes(word))
      deepStrictEqual(said, [], target + ': the section on event streams leaves out ' + said + ':\n' + section)
      strictEqual(/system\.fetch|direct\(/.test(section), 'lean' !== target, target + ':\n' + section)
    }
  })


  // Prop, Sort and Type are words of the language, and name no namespace.
  test('lean names the operations of each entity with an identifier', async () => {
    const model = () => consumerModel(consumer.sdk, ['list', 'prop', 'sort', 'type'].map(named).join(''))
    const { files } = await generateInto(consumer, { model: model() })
    const pages = (await generateInto(consumer, { model: model(), root: docsRoot() })).files
    const spaces = [...String(files['lean/src/SdkClient.lean']).matchAll(/^namespace (\w+)$/gm)].map((m) => m[1])
    const called = [...new Set([files, pages].flatMap(Object.entries)
      .filter(([path]) => /^lean\/|^\w+\.md$/.test(path)).flatMap(([, text]) => [...String(text).matchAll(
        /\b([A-Z]\w*)\.(?:list|load|create|update|patch|remove) (?:c|client|sdk|tclient) /g)].map((m) => m[1])))]
    for (const name of ['List', 'Prop_', 'Sort_', 'Type_']) {
      ok(spaces.includes(name), 'lean: no namespace ' + name + ' in ' + spaces)
      ok(called.includes(name), 'lean: the documents and tests call no ' + name + ': ' + called)
    }
    deepStrictEqual(called.filter((name) => !spaces.includes(name)), [])
  })


  // GHC's readFile decodes with the locale's encoding, so under a C or POSIX
  // locale it cannot read the generated docs, and the README gate read them
  // as absent and passed. CI runs with a UTF-8 locale, where nothing else
  // would show a bare readFile coming back.
  test('the haskell tests read files as UTF-8, not through the locale', () => {
    const tests = Object.entries(generated.files)
      .filter(([p]) => /^haskell\/test\/[^/]+\.hs$/.test(p))
    ok(0 < tests.length, 'no haskell test sources generated')

    const code = (src) => String(src).split('\n')
      .filter((line) => !/^\s*--/.test(line)).join('\n')

    deepStrictEqual(
      tests.filter(([, src]) => /\breadFile\b/.test(code(src))).map(([p]) => p), [],
      'a haskell test reads a file with the locale-dependent readFile; use readUtf8')

    const util = tests.find(([p]) => p.endsWith('/Testutil.hs'))
    ok(util && /hSetEncoding h utf8/.test(String(util[1])),
      'Testutil.hs no longer decodes readUtf8 as UTF-8')
  })


  // The corpus comes from the scaffold, not the port's tag, so a case the
  // vendored port cannot settle can allocate without bound.
  test('the haskell test runner and the compiler that builds it cap their heaps', () => {
    const make = String(generated.files['haskell/Makefile'])
    const ghc = /^GHC := (.*)$/m.exec(make)?.[1]
    const build = make.split('\n').map((l) => null == ghc ? l : l.replace('$(GHC)', ghc))
      .find((l) => /^\tghc .*-o \$\(BUILDDIR\)\/runner /.test(l))
    ok(null != build, 'haskell: make test builds no runner:\n' + make)
    const runner = /-with-rtsopts=-M(\d+)([gm])\b/.exec(build)
    ok(null != runner && Number(runner[1]) * ('g' === runner[2] ? 1024 : 1) <= 512,
      'haskell: make test links the runner with no heap cap of 512 MB or less:\n' + build)
    ok(/^\tghc \+RTS -M\S+ -RTS /.test(build),
      'haskell: make test runs ghc with no heap cap of its own:\n' + build)
  })


  // A PATCH beside a PUT is a sixth operation, `patch`, which every target
  // generates as it does `update`: its own entry, under its own name.
  test('every target generates the patch operation', () => {
    const file = (path) => {
      ok(null != generated.files[path], 'not generated: ' + path)
      return generated.files[path]
    }

    const dart = file('dart/lib/entity/PlanetEntity.dart')
    ok(/Future<dynamic> patch\(\[dynamic reqdata, dynamic ctrl\]\)/.test(dart) &&
      /'opname': 'patch'/.test(dart), 'dart: no patch method')

    // sdkgen's opTypeName names the request type; before the floor's release
    // it fell back to Match for a patch.
    const types = file('dart/lib/DemoTypes.dart')
    ok(/^class PlanetPatchData \{/m.test(types) && !/PlanetPatchMatch/.test(types),
      'dart: the patch request type is not named PlanetPatchData')

    ok(file('lean/src/SdkClient.lean').includes(
      'def patch (c m d co : Value) : SIO Value := SdkRuntime.opPatch c "planet" m d co'),
    'lean: no patch wrapper')

    ok(file('haskell/REFERENCE.md').includes('ePatch ent data ctrl :: IO Entity'),
      'haskell: the reference does not document ePatch')
  })


  // A fixture need not hold a `new` record for every entity: one a project
  // wrote, or an older scaffold's, may not. haskell's newRefData and dart's
  // patch test then create from an empty map, and lean must too, or its
  // offline create and patch checks print nothing and the tally just shrinks.
  test('lean creates from an empty map when the fixture holds no new record', async () => {
    // A remove beside the create, so the create/load/remove check is emitted
    // as well as the patch check.
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, PLANET_REMOVE),
    })
    const runner = files['lean/test/Runner.lean']
    ok(null != runner, 'lean: no test/Runner.lean generated')
    const lines = String(runner).split('\n')

    const creates = lines.filter((l) => /\bPlanet\.create tclient\b/.test(l))
    strictEqual(creates.length, 2,
      'lean: expected the create/load/remove and the patch checks each to create:\n' +
      creates.join('\n'))
    for (const line of creates) {
      ok(line.includes('Planet.create tclient cd '),
        'lean: an offline check creates only from the data it built: ' + line.trim())
      const built = lines[lines.indexOf(line) - 1] || ''
      ok(built.includes('let cd ← newRefData seed "planet"'),
        'lean: the create data comes from a new record the fixture holds: ' + built.trim())
    }

    // The seed's new records are read in that one place, which falls back.
    const at = lines.findIndex((l) => l.startsWith('def newRefData '))
    ok(-1 < at, 'lean: test/Runner.lean defines no newRefData')
    const helper = lines.slice(at, lines.indexOf('', at))
    const reads = lines.filter((l) => l.includes('"new"'))
    ok(1 === reads.length && helper.includes(reads[0]),
      'lean: the seed\'s new records are not read once, in newRefData:\n' + reads.join('\n'))
    ok(helper.includes('  | none => emptyMap'),
      'lean: newRefData gives no empty map for a seed without a new record')
  })


  // makeUrl refuses a route with a {placeholder} left in it, so a child's test
  // call gives its parent's id beside its own, read from the record it acts on.
  test('a child entity\'s test calls give its parent\'s id', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, CHILD),
    })
    const hs = Object.keys(files).filter((f) => f.startsWith('haskell/test/SdkGenTests'))
      .map((f) => String(files[f])).join('\n')
    for (const line of [
      '    em1 <- emptyMap; em2 <- emptyMap\n    entmap <- getp existing "moon"',
      '    setp em1 "planet_id" =<< getp rec0 "planet_id"\n    lst <- eList ent em1 em2',
      '        rec0 <- seededRecord sdk "moon" entmap id0\n        setp m "planet_id" =<< getp rec0 "planet_id"\n' +
        '        loaded <- eLoad ent m ctrl',
      '  let parentVals = [("planet_id", Str "P1")]',
      '    setp d "planet_id" =<< getp rec0 "planet_id"\n    ctrl <- emptyMap\n    created <- eCreate ent d ctrl',
    ]) {
      ok(hs.includes(line), 'haskell: the moon test lacks:\n' + line)
    }

    const lean = String(files['lean/test/Runner.lean'])
    for (const line of [
      '    SdkUtility.sp lm "planet_id" (← SdkUtility.gp rec0 "planet_id")\n  let items ← Moon.list tclient lm',
      '    SdkUtility.sp m "planet_id" (← SdkUtility.gp rec0 "planet_id")\n    let got ← Moon.load tclient m',
      '    SdkUtility.sp cd "planet_id" (← SdkUtility.gp rec0 "planet_id")\n  let created ← Moon.create tclient cd',
      '    SdkUtility.sp m2 "planet_id" (← SdkUtility.gp created "planet_id")\n    let back ← Moon.load tclient m2',
      '    SdkUtility.sp mr "planet_id" (← SdkUtility.gp created "planet_id")\n    let _ ← Moon.remove tclient mr',
      '  SdkUtility.sp m "planet_id" (← SdkUtility.gp created "planet_id")\n  let d ← newMap',
    ]) {
      ok(lean.includes(line), 'lean: the moon test lacks:\n' + line)
    }

    const dartMoon = String(files['dart/test/entity/moon/MoonEntity_test.dart'])
    for (const line of [
      "      cdata['planet_id'] = rec0['planet_id'];",
      "        'planet_id': created['planet_id'],",
    ]) {
      ok(dartMoon.includes(line), 'dart: the moon patch test lacks:\n' + line)
    }

    // dart's stream test lists with no match, so a child has none.
    ok(!String(files['dart/test/entity/moon/MoonEntity_test.dart']).includes("test('stream'"),
      'dart: the moon test streams its list with no parent id')
    ok(String(files['dart/test/entity/planet/PlanetEntity_test.dart']).includes("test('stream'"),
      'dart: the planet test no longer streams its list')
  })


  // A call without an action reaches no route of star's list or load, and its
  // remove route names the parameter `star_id`, which the test mock gives a
  // created record.
  test('lean\'s runner calls only what a call without an action reaches', async () => {
    const { SHAPES } = require('./stage')
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, SHAPES),
    })
    const lean = String(files['lean/test/Runner.lean'])
    for (const call of ['Star.list ', 'Star.load ']) {
      ok(!lean.includes(call), 'lean: the runner calls an action-only operation: ' + call)
    }
    for (const line of [
      '    SdkUtility.sp mr "star_id" (← SdkUtility.gp created "star_id")\n    let _ ← Star.remove tclient mr',
      '    check (!(SdkUtility.isMapV (← stored tclient "star" cid))) s!"star.remove offline (id={cid})"',
    ]) {
      ok(lean.includes(line), 'lean: the star test lacks:\n' + line)
    }
  })


  // A tally that shrinks says nothing of what it left out.
  test('haskell and lean name an entity that the offline tests check nothing of', async () => {
    const { files } = await generateInto(consumer, { model: consumerModel(consumer.sdk, ACTS) })

    const lean = String(files['lean/test/Runner.lean'])
    for (const line of [
      '\ndef uncheckedEntities : Array String := #["depot", "label", "parcel"]\n',
      '\n  for suite in #[testClientCheck] ++ entityOfflineSuites do\n',
    ]) {
      ok(lean.includes(line), 'lean: the runner lacks:' + line)
    }

    const hs = Object.keys(files).filter((f) => f.startsWith('haskell/test/SdkGenTests'))
      .map((f) => String(files[f])).join('\n')
    deepStrictEqual([...hs.matchAll(/^  skipTest c "(\w+)\.basic" /gm)].map((m) => m[1]),
      ['depot', 'label', 'parcel'], 'haskell: the entities named without a check')
  })


  // Lean elaborates a definition as a unit, so the runner's main runs each
  // entity's checks from a list, and its size does not follow the model's.
  test('lean\'s runner main is the same size for 2 entities as for 40', async () => {
    const runner = async (n) => String((await generateInto(consumer, {
      model: consumerModel(consumer.sdk, plainEntities(n)),
    })).files['lean/test/Runner.lean'])
    const mainOf = (text) => {
      const lines = text.split('\n')
      const at = lines.findIndex((l) => l.startsWith('def main '))
      ok(-1 < at, 'lean: test/Runner.lean defines no main')
      return lines.slice(at).filter((l) => '' !== l.trim())
    }
    const two = await runner(1)
    const forty = await runner(39)
    strictEqual(mainOf(forty).length, mainOf(two).length,
      'lean: the runner\'s main grows with the model:\n' + mainOf(forty).join('\n'))
    for (const def of ['def offlineThingbm : SIO Unit', 'def liveThingbm (client : Value) : SIO Unit']) {
      ok(forty.includes(def), 'lean: the runner has no definition of its own for an entity: ' + def)
    }
  })


  // An executable that imports Omni links Lean's own compiler library, so the
  // suites that run on omni share one executable and the link happens once.
  test('lean links one test executable that imports Omni', () => {
    const { files } = generated
    const targets = lakeTargets(files['lean/lakefile.toml'])
    const exes = targets.filter((t) => 'lean_exe' === t.kind)
    ok(0 < exes.length, 'lean: the lakefile declares no executables')
    const omni = exes.filter((t) => leanImports(files, targets, t.root).has('Omni'))
    deepStrictEqual(omni.map((t) => t.name), ['corpus'],
      'lean: more than one executable imports Omni')
    const mk = String(files['lean/Makefile'])
    for (const suite of ['omnismoke', 'primary', 'structcorpus']) {
      ok(new RegExp('^\\tlake exe corpus ' + suite + '$', 'm').test(mk),
        'lean: `make test` does not run the ' + suite + ' suite')
    }
    ok(/^test: ffi\n\tlake exe corpus omnismoke$/m.test(mk), 'lean: the omni smoke test does not run first')
  })


  // A test target's C runs once, for a test, so it is compiled at -O0; the
  // shipped libraries keep Lake's release build, as a user gets them.
  test('lean compiles test-only targets at -O0 and the shipped libraries as released', () => {
    const targets = lakeTargets(generated.files['lean/lakefile.toml'])
    const pkg = targets.find((t) => 'package' === t.kind)
    ok(null == pkg.buildType && null == pkg.moreLeancArgs,
      'lean: the package sets a build type or C flags of its own: ' + JSON.stringify(pkg))
    const testOnly = (t) => 'lean_exe' === t.kind || String(t.srcDir).startsWith('test')
    const libs = targets.filter((t) => 'lean_lib' === t.kind)
    ok(libs.some((t) => 'SdkClient' === t.name) && libs.some((t) => 'Omni' === t.name),
      'lean: the lakefile lacks the libraries this test reads')
    for (const t of targets.filter((t) => 'package' !== t.kind)) {
      const flags = t.moreLeancArgs || []
      if (testOnly(t)) {
        deepStrictEqual(flags, ['-O0'], 'lean: test-only ' + t.kind + ' ' + t.name + ' is not compiled at -O0')
      }
      else {
        ok(null == t.buildType && !flags.some((f) => /^-O/.test(f)),
          'lean: shipped library ' + t.name + ' is not built as released: ' + JSON.stringify(t))
      }
    }
  })


  // prepareAuth base64-encodes the user and password only where the config's
  // scheme is HTTP Basic.
  for (const repr of ['literal', 'data']) {
    test('the dart config marks HTTP Basic (' + repr + ')', async () => {
      const BASIC = /['"]kind\\?['"]\s*:\s*\\?['"]basic\\?['"]/
      const config = async (auth) => String((await generateInto(consumer, {
        model: consumerModel(consumer.sdk, "main: kit: config: repr: '" + repr + "'\n" +
          'main: kit: config: auth: ' + auth),
      })).files['dart/lib/Config.dart'])

      ok(BASIC.test(await config("{ active: true, prefix: 'Basic', basic: true }")),
        'dart: an HTTP Basic config does not mark its scheme basic')
      ok(!BASIC.test(await config("{ active: true, prefix: 'Bearer' }")),
        'dart: a Bearer config is marked as Basic')
    })
  }


  const docsOut = new Map()
  const docs = (shape) => {
    if (!docsOut.has(shape)) {
      docsOut.set(shape, generateInto(consumer, {
        model: consumerModel(consumer.sdk, DOC_MODELS[shape]), root: docsRoot(),
      }).then((res) => res.files))
    }
    return docsOut.get(shape)
  }


  test('the reference says each operation returns the entity', async () => {
    const out = await docs('crud')
    const wrong = []
    for (const target of Object.keys(ACCESSOR)) {
      const ref = out[target + '/REFERENCE.md']
      ok(null != ref, target + ': no REFERENCE.md generated')
      const expect = RETURNS(target)
      const documented = []
      for (const { heading, desc } of operationDocs(ref)) {
        const named = /^#### `e?(load|list|create|update|patch|remove)\b/i.exec(heading)
        ok(null != named, target + ': an operation heading names no operation: ' + heading)
        const op = named[1].toLowerCase()
        documented.push(op)
        if (!expect[op].test(desc) || /\bentity data\b/.test(desc)) {
          wrong.push(target + ' ' + op + ': ' + desc)
        }
      }
      deepStrictEqual(documented.sort(), Object.keys(expect).sort(),
        target + ': the operations its reference documents')
    }
    deepStrictEqual(wrong, [], 'operations the reference says return a record')
  })


  // dart declares every operation Future<dynamic>, so its doc comment says what
  // the operation returns; F#'s class and haskell's Entity type declare it.
  test('each operation is declared to return the entity', async () => {
    const out = await docs('crud')
    const expect = RETURNS('dart')
    const wrong = []

    const dart = out['dart/lib/entity/PlanetEntity.dart']
    ok(null != dart, 'dart: no entity source generated')
    const declared = []
    for (const [, comment, type, op] of dart.matchAll(
      /((?:^[ \t]*\/\/\/.*\n)+)[ \t]*(\S+) (load|list|create|update|patch|remove)\(/gm)) {
      declared.push(op)
      const says = comment.replace(/^[ \t]*\/\/\/ ?/gm, '').replace(/\s+/g, ' ').trim()
      if ('Future<dynamic>' !== type || !expect[op].test(says) || /\bentity data\b/.test(says)) {
        wrong.push('dart ' + op + ': ' + type + ' /// ' + says)
      }
    }
    deepStrictEqual(declared.sort(), Object.keys(expect).sort(), 'dart: the operations declared')

    const members = [...String(out['fsharp/entity/PlanetEntity.fs']).matchAll(
      /^ +member this\.(Load|List|Create|Update|Patch|Remove)\(.*\) : (.+) =$/gm)]
    for (const [, op, type] of members) {
      if ('PlanetEntity' + ('List' === op ? ' list' : '') !== type) wrong.push('fsharp ' + op + ': ' + type)
    }
    deepStrictEqual(members.map((m) => m[1].toLowerCase()).sort(), Object.keys(expect).sort(),
      'fsharp: the operations declared')

    const types = Fs.readFileSync(Path.join(PKG, '.sdk', 'tm', 'haskell', 'src', 'SdkTypes.hs'), 'utf8')
    const fields = []
    for (const [, op, type] of types.matchAll(
      /^\s*, e(Load|List|Create|Update|Patch|Remove)\s+:: (.+)$/gm)) {
      fields.push(op.toLowerCase())
      const want = 'Value -> Value -> IO ' + ('List' === op ? '[Entity]' : 'Entity')
      if (want !== type.trim()) wrong.push('haskell ' + op + ': ' + type.trim())
    }
    deepStrictEqual(fields.sort(), Object.keys(expect).sort(), 'haskell: the operations declared')

    deepStrictEqual(wrong, [], 'operations declared to return a record')
  })


  test('every example prints the record of the entity an operation returns', async () => {
    const wrong = []
    for (const shape of Object.keys(DOC_MODELS)) {
      const out = await docs(shape)
      for (const [path, text] of DOC_MODEL_SHOWS[shape]) {
        ok(String(out[path]).includes(text), shape + ': ' + path + ' no longer shows ' + text)
      }
      for (const target of Object.keys(ACCESSOR)) {
        for (const path of ['README.md', target + '/README.md', target + '/REFERENCE.md']) {
          ok(null != out[path], shape + ' ' + target + ': no ' + path)
          for (const code of codeBlocks(out[path], target)) {
            for (const line of entityPrints(target, code)) {
              wrong.push(shape + ' ' + path + ' ' + target + ': ' + line)
            }
            if ('haskell' === target) {
              for (const [line] of code.matchAll(HS_UNSHOWABLE)) {
                wrong.push(shape + ' ' + path + ' haskell, no Show instance: ' + line.trim())
              }
            }
          }
        }
      }
    }
    deepStrictEqual([...new Set(wrong)], [], 'examples that print the entity, not its record')
  })


  // A test client's mock starts empty, so an offline example that did not
  // seed it would throw on a load and list nothing.
  test('each offline example seeds the mock with the record its call reads', async () => {
    for (const shape of Object.keys(DOC_MODELS)) {
      const out = await docs(shape)
      for (const target of Object.keys(OFFLINE)) {
        const found = offlineExamples(out, target)
        deepStrictEqual(found.map((f) => f.path), OFFLINE[target].pages,
          shape + ' ' + target + ': the offline examples')
        for (const { path, code } of found) {
          ok(OFFLINE[target].seeds(DOC_MODEL_LEADS[shape], 'test01').test(code),
            shape + ' ' + path + ' ' + target + ': the example does not seed the mock with ' +
            DOC_MODEL_LEADS[shape] + ':\n' + code)
        }
      }
    }
  })


  // The mock finds a record by its key, by its id and by the parameter its own
  // route is named by, so a call that gives none of them finds nothing.
  test('each offline example names the record it seeds, a number id by a number', async () => {
    for (const [entity, op, key, call] of OFFLINE_CALLS) {
      const { files } = await generateInto(consumer, {
        model: only(consumerModel(consumer.sdk, CHILD + SHAPES + NUMBERED), entity, op), root: docsRoot(),
      })
      for (const target of TARGETS) {
        const found = offlineExamples(files, target)
        const which = entity + ' ' + op + ' ' + target
        deepStrictEqual(found.map((f) => f.path), OFFLINE[target].pages, which + ': the offline examples')
        for (const { path, code } of found) {
          ok(OFFLINE[target].seeds(entity, key).test(code),
            which + ' ' + path + ': no record under ' + key + ':\n' + code)
          ok(code.includes(call[target]), which + ' ' + path + ': the call is not ' + call[target] + ':\n' + code)
        }
      }
    }
  })


  test('an argument keeps the name the API declares, in each example and dart type', async () => {
    const make = (root) => generateInto(consumer, { model: consumerModel(consumer.sdk, DECLARED_NAMES), root })
    const { files } = await make(docsRoot())
    const call = {
      dart: "client.Trip().list({'\\$filter': 'example'})",
      fsharp: 'client.Trip().List [ ("$filter", "example") ]',
      haskell: '<- jo [("$filter", Str "example")]',
      lean: 'Trip.list sdk (← newMap #[("$filter", .str "example")])',
    }
    const LISTS = { dart: /\.list\(/, fsharp: /\.List\b/, haskell: /\bSdk\.eList /, lean: /\bTrip\.list / }
    for (const target of TARGETS) {
      const codes = ['README.md', target + '/README.md', target + '/REFERENCE.md']
        .flatMap((path) => codeBlocks(files[path], target))
      ok(codes.some((code) => code.includes(call[target])), target + ': no example lists by $filter')
      deepStrictEqual(codes.filter((code) => LISTS[target].test(code) && !code.includes('$filter')), [],
        target + ': a list without the parameter it requires')
      deepStrictEqual(codes.filter((code) => /['"]filter['"]/.test(code)), [], target + ': $filter by another name')
      // The generator marks the argument that carries the client's own key.
      if (null != isCallerArg) {
        deepStrictEqual(codes.filter((code) => /['"]token['"]/.test(code)), [], target + ': an example passes the key')
      }
    }

    const types = String((await make()).files['dart/lib/DemoTypes.dart'])
    const list = /^class TripListMatch \{[\s\S]*?^\}/m.exec(types)?.[0]
    for (const [name, type, member] of [
      ['page[size]', 'int', 'page_size2'], ['page_size', 'int', 'page_size'], ['$filter', 'String', 'filter'],
      ['hashCode', 'int', 'hash_code'], ['for', 'String', 'for_'], ['X-Request-Id', 'String', 'x_request_id'],
    ]) {
      const held = `m['${name.replace('$', '\\$')}']`
      for (const line of [`  ${type}? ${member};`, `${member}: ${held} is ${type} ? ${held} : null,`,
        `${held} = ${member};`]) {
        ok(list.includes(line), name + ' is not held as ' + member + ':\n' + list)
      }
      strictEqual(list.includes(`, under the key ${JSON.stringify(name)}`), name !== member, name)
    }
    for (const [text, name] of types.matchAll(/^class (\w+) \{[\s\S]*?^\}/gm)) {
      const members = [...text.matchAll(/^ {2}(?:dynamic|\w+\?) (\w+);$/gm)].map((m) => m[1])
      strictEqual(new Set(members).size, members.length, name + ' declares a member twice: ' + members)
    }
  })


  // Such a call takes its arguments alone, so it has no field to change.
  test('an update that declares no body shows no field to change', async () => {
    const comments = async (nb) => {
      const model = consumerModel(consumer.sdk, '')
      const { update, patch } = model.main.kit.entity.planet.op
      for (const op of nb ? [update, patch] : []) op.points[0].nb = true
      const { files } = await generateInto(consumer, { model, root: docsRoot() })
      return Object.fromEntries(['dart', 'fsharp', 'haskell'].map((target) => [target,
        [...String(files[target + '/REFERENCE.md']).matchAll(/(?:\/\/|--) (fields to update|only the fields to change)$/gim)]
          .map((m) => m[1].toLowerCase())]))
    }
    const each = ['fields to update', 'only the fields to change']
    deepStrictEqual(await comments(false), { dart: each, fsharp: each, haskell: each })
    deepStrictEqual(await comments(true), { dart: [], fsharp: [], haskell: [] })
  })


  // Outside test mode a client made without one of them is refused, so each
  // documented one gives them all, and the tables say which they are.
  test('each documented client sets the options its project requires, where the generator gives examples',
    { skip: null == requiredOptions && 'the installed sdkgen gives no example of a required option' }, async () => {
      const READY = "main: kit: feature: ready: { active: true, title: 'Ready', " +
        "config: { options: { active: false }, optspec: level: '`$STRING`' }, option: level: desc: 'How much.' }\n"
      const MAKES = {
        dart: /\bDemoSDK\(/, fsharp: /\bDemoSDK [[(]/, haskell: /\bSdk\.newSdk\b/, lean: /\bSdk\.newSdk\b/,
      }
      const LIVE = { dart: 3, fsharp: 4, haskell: 10, lean: 4 }
      const SET = ['buffer', '16777216', 'ratio', '0.5', 'region', 'eu-west-1', 'sandbox', 'shard', 'span', 'count',
        'from', 'tags', 'zones', 'west', 'east', 'weight']
      const make = async (extra) => (await generateInto(consumer, {
        model: consumerModel(consumer.sdk, AUTH_MODELS.server + '\n' + READY + extra), root: docsRoot(),
      })).files
      const live = (files, target) => ['README.md', target + '/README.md', target + '/REFERENCE.md']
        .flatMap((path) => codeBlocks(files[path], target))
        .filter((code) => MAKES[target].test(code) && !/[( ]options(?:\)| :)/.test(code) && !/\btest\b/.test(code))

      const plain = await make('')
      const asked = await make(REQUIRED_OPTIONS + "main: kit: option: 'feature.ready.level': required: true\n")
      for (const target of TARGETS) {
        const [without, shown] = [live(plain, target), live(asked, target)]
        deepStrictEqual([without.length, shown.length], [LIVE[target], LIVE[target]], target + ': the live clients')
        for (const code of shown) {
          deepStrictEqual(SET.filter((word) => !code.includes(word)), [], target + ': a client is refused:\n' + code)
        }
        deepStrictEqual(without.filter((code) => /16777216|eu-west-1/.test(code)), [], target)

        for (const path of [target + '/README.md', target + '/REFERENCE.md']) {
          const marked = [...String(asked[path]).matchAll(/^\| `([^`]+)` \|.* \*\*Required\.\*\*/gm)].map((m) => m[1])
          // lean lists its client options in the README alone.
          deepStrictEqual(marked, 'lean/REFERENCE.md' === path ? [] : ['server.variable', 'limit.buffer', 'ratio',
            'region', 'sandbox', 'shard', 'span', 'tags', 'zones'], path)
          const note = '\nWith `ready` on, a client made without `level` is refused, except in test mode.\n'
          ok(String(asked[path]).includes(note), path + ' does not say when `level` is required')
          ok(!String(plain[path]).includes('is refused, except in test mode'), path)
        }
      }
    })


  // A project installs one target alone, so each carries its own copy. F# reads
  // both from sdkgen, which did not export them when the others were written.
  test('the targets plan their examples and word a rule alike', () => {
    const OWN = ['dart', 'haskell', 'lean']
    const text = (target, file, name) => {
      const src = Fs.readFileSync(Path.join(PKG, '.sdk', 'src', 'cmp', target, file + '_' + target + '.ts'), 'utf8')
      return null == name ? src : new RegExp('^function ' + name + '\\([\\s\\S]*?^}$', 'm').exec(src)?.[0]
    }
    for (const [file, name, targets] of [
      ['mockExample', null, OWN],
      ['ReadmeErrors', 'unauthenticated', OWN],
    ]) {
      const texts = targets.map((target) => text(target, file, name))
      ok(texts[0], file + ': no ' + name)
      texts.forEach((other, i) => strictEqual(other, texts[0], targets[i] + ': ' + file + ' ' + (name ?? '')))
    }
  })


  // Run where the toolchain is: a load-led and a list-led model, each example
  // built against its own generated SDK, printing the record seeded for it.
  for (const target of Object.keys(TOOL)) {
    test(target + ': each offline example runs and prints its seeded record',
      { skip: !onPath(TOOL[target]) && TOOL[target] + ' is not on PATH' }, async () => {
        const tmp = Fs.mkdtempSync(Path.join(Os.tmpdir(), 'langpack-readme-'))
        try {
          for (const shape of ['singleton', 'crud']) {
            const sdk = await generateInto(consumer, {
              model: consumerModel(consumer.sdk, DOC_MODELS[shape]),
            })
            const dir = Path.join(tmp, shape)
            for (const [rel, content] of Object.entries(sdk.files)) {
              if (!rel.startsWith(target + '/')) continue
              Fs.mkdirSync(Path.dirname(Path.join(dir, rel)), { recursive: true })
              Fs.writeFileSync(Path.join(dir, rel), content)
            }
            const examples = offlineExamples(await docs(shape), target)
            ok(0 < examples.length, shape + ' ' + target + ': no offline example')
            const exec = ([cmd, ...args]) => {
              const res = spawnSync(cmd, args,
                { cwd: Path.join(dir, target), encoding: 'utf8', maxBuffer: 64 * 1024 * 1024 })
              return { code: res.status, output: String(res.stdout) + String(res.stderr) }
            }
            if (null != PREPARE[target]) {
              const got = exec(PREPARE[target])
              strictEqual(got.code, 0, PREPARE[target].join(' ') + ' failed:\n' + got.output)
            }
            for (const res of await runExamples(target, Path.join(dir, target), examples, exec)) {
              strictEqual(res.code, 0, shape + ' ' + res.path + ' ' + target +
                ': the example failed:\n' + res.output)
              ok(printed('id: test01').test(res.output), shape + ' ' + res.path + ' ' + target +
                ': the example printed no seeded record:\n' + res.output)
            }
          }
        }
        finally {
          Fs.rmSync(tmp, { recursive: true, force: true })
        }
      })
  }


  // A project's own wording, under main.kit.text, words over the spec's.
  test('each README takes the project\'s tagline over the spec\'s', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk,
        "main: kit: info: tagline: 'Tagline from the spec.'\n" +
        "main: kit: text: tagline: 'Tagline from the project.'"),
      root: docsRoot(),
    })
    for (const target of TARGETS) {
      const readme = String(files[target + '/README.md'])
      ok(readme.includes('Tagline from the project.'),
        target + ': the README does not show main.kit.text.tagline')
      ok(!readme.includes('Tagline from the spec.'),
        target + ': the README shows main.kit.info.tagline over main.kit.text.tagline')
    }
  })


  // sdkgen's ReadmeIntro writes the title and the alongside note around each
  // target's ReadmeIntroBody; a body that wrote either too would double it.
  test('each README opens with one title and names its siblings once', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, ''),
      root: docsRoot(),
    })
    for (const target of TARGETS) {
      const readme = String(files[target + '/README.md'])
      const title = readme.split('\n')[0]
      ok(/^# .+ SDK$/.test(title), target + ': the README opens with ' + title)
      strictEqual(readme.split(title + '\n').length - 1, 1, target + ': the title appears more than once')
      strictEqual(readme.split('alongside this one').length - 1, 1,
        target + ': the README does not name its siblings exactly once')
      ok(readme.includes('> Other languages'), target + ': the note does not name the other languages')
    }
  })


  // introOps names what the active entities have, and no default set.
  test('each introduction names only the operations the entities have', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, LIST_ONLY), root: docsRoot(),
    })
    const VERBS = { dart: '`list`', fsharp: '`list`', haskell: '`eList`', lean: '`list`' }
    for (const target of TARGETS) {
      const intro = String(files[target + '/README.md']).split('\n## ')[0]
      ok(intro.includes('(' + VERBS[target] + ')'),
        target + ': the introduction does not name the list operation alone:\n' + intro)
      ok(!/`e?(?:[Ll]oad|[Cc]reate|[Uu]pdate|[Pp]atch|[Rr]emove)`/.test(intro),
        target + ': the introduction names an operation no entity has:\n' + intro)
    }
  })


  // The rows come from sdkgen's optionDocs, less what a runtime does not read.
  test('each options table lists what the constructor takes', async () => {
    const LISTED = ['apikey', 'token', 'username', 'password', 'server.name', 'server.variable']
    // F# lists them for every API, as sdkgen's own targets do.
    const SERVER = ['server.name', 'server.variable']
    const LISTS = {
      off: { dart: [], fsharp: SERVER, haskell: [], lean: [] },
      bearer: { dart: ['token'], fsharp: ['token', ...SERVER], haskell: ['token'], lean: ['token'] },
      query: { dart: ['apikey'], fsharp: ['apikey', ...SERVER], haskell: ['apikey'], lean: ['apikey'] },
      basic: {
        dart: ['password', 'username'], fsharp: ['password', 'username', ...SERVER],
        haskell: ['password', 'username'], lean: ['password', 'username'],
      },
      server: { dart: SERVER, fsharp: SERVER, haskell: SERVER, lean: SERVER },
    }
    for (const [shape, extra] of Object.entries(AUTH_MODELS)) {
      const { files } = await generateInto(consumer, {
        model: consumerModel(consumer.sdk, extra), root: docsRoot(),
      })
      for (const target of TARGETS) {
        // F#'s table of a direct call's arguments names each as it is given.
        const tables = ['README.md', 'REFERENCE.md']
          .flatMap((page) => optionTables(files[target + '/' + page]))
          .filter((rows) => 'path' !== rows[0].name)
        ok(0 < tables.length, shape + ' ' + target + ': no options table')
        for (const rows of tables) {
          const names = rows.map((r) => r.name)
          ok(names.includes('base'), shape + ' ' + target + ': a table without base: ' + names)
          deepStrictEqual(names.filter((n) => LISTED.includes(n)),
            LISTS[shape][target], shape + ' ' + target + ': the credential and server rows')
          deepStrictEqual(rows.filter((r) => /authorization/i.test(r.line)).map((r) => r.line), [],
            shape + ' ' + target + ': a row names the authorization header')
        }
      }
    }
  })


  // Both lean quick starts construct the client from the same options.
  test('lean quick starts pass the credential the API needs, from <ENV>_APIKEY', async () => {
    const TOKEN = '("token", .str ((← IO.getEnv "DEMO_APIKEY").getD ""))'
    for (const [shape, extra] of [['off', AUTH_MODELS.off], ['bearer', AUTH_MODELS.bearer]]) {
      const { files } = await generateInto(consumer, {
        model: consumerModel(consumer.sdk, extra), root: docsRoot(),
      })
      const starts = ['README.md', 'lean/README.md'].map((path) =>
        codeBlocks(files[path], 'lean').find((code) => /^def main\b/m.test(code)))
      for (const code of starts) {
        ok(null != code, shape + ': a lean quick start is missing')
        const ctor = (/Sdk\.newSdk (.*)$/m.exec(code) || [])[1]
        strictEqual(ctor, 'bearer' === shape ? '(← newMap #[' + TOKEN + '])' : '(← emptyMap)',
          shape + ': the lean client options:\n' + code)
      }
    }
  })


  // A README describes its own target, and names no sibling the project may lack.
  test('the lean README compares its Value to no other SDK', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, ''), root: docsRoot(),
    })
    const readme = String(files['lean/README.md'])
    ok(/vendored voxgig `Value`/.test(readme), 'lean: the README no longer describes its Value')
    ok(!/\b(Go|Python) SDKs?\b/.test(readme), 'lean: the README names the Go or Python SDK')
  })


  // lean's runtime reads `params`; it has no entity state and no direct().
  test('the lean options tables list params', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, ''), root: docsRoot(),
    })
    const tables = ['README.md', 'REFERENCE.md'].flatMap((page) => optionTables(files['lean/' + page]))
    ok(0 < tables.length, 'lean: no options table')
    for (const rows of tables) {
      const row = rows.find((r) => 'params' === r.name)
      ok(null != row, 'lean: a table without params: ' + rows.map((r) => r.name))
      ok(!/\bentity\b|\bdirect\b/.test(row.line), 'lean: the params row names what lean lacks: ' + row.line)
    }
  })


  // The per-entity test data exists only where the build phase writes it.
  test('the lean how-to names a seed file only where the build phase writes one', async () => {
    const readme = async (extra) => String((await generateInto(consumer, {
      model: consumerModel(consumer.sdk, extra), root: docsRoot(),
    })).files['lean/README.md'])

    ok((await readme('')).includes(
      'IO.FS.readFile "../.sdk/test/entity/planet/PlanetTestData.json"'),
    'lean: the how-to does not read the planet test data from the path back to .sdk')
    const off = await readme('main: kit: phase: build: active: false')
    ok(!off.includes('.sdk/test/entity'), 'lean: the how-to names test data the build did not write')
    ok(off.includes('let record ← Planet.load sdk m ctrl'),
      'lean: the missing-record how-to does not load a planet')

    const atRoot = String((await generateInto(consumer, {
      model: consumerModel(consumer.sdk, 'main: kit: phase: top: active: false\n' +
        'main: kit: target: lean: output: root: true'),
      root: docsRoot(),
    })).files['README.md'])
    ok(atRoot.includes('IO.FS.readFile ".sdk/test/entity/planet/PlanetTestData.json"'),
      'lean: at the project root, the how-to does not read the test data from .sdk')
  })


  // One package name, whichever route a reader takes to it.
  test('the haskell install and layout name the package the cabal file declares', async () => {
    for (const state of ['active', 'pending']) {
      const { files } = await generateInto(consumer, {
        model: consumerModel(consumer.sdk, 'active' === state ?
          'main: kit: target: haskell: publish: registry: active: true' : ''),
      })
      const cabal = Object.keys(files).filter((p) => /^haskell\/[^/]+\.cabal$/.test(p))
      strictEqual(cabal.length, 1, state + ': the cabal files: ' + cabal)
      const name = (/^name:\s+(\S+)$/m.exec(files[cabal[0]]) || [])[1]
      strictEqual(cabal[0], 'haskell/' + name + '.cabal', state + ': the cabal file is named for its package')
      const readme = String(files['haskell/README.md'])
      ok(readme.includes('└── ' + name + '.cabal '), state + ': the layout names another cabal file')
      deepStrictEqual(codeBlocks(readme, 'bash').filter((code) => '' === code.trim()), [],
        state + ': an empty install block')
      if ('active' === state) {
        ok(readme.includes('cabal install ' + name + '\n'), 'the install command names another package')
      }
    }
  })


  // sdkgen's packageName reads a declared name first, and so does the pubspec.
  test('a declared dart package name is the one the pubspec and the root README give', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk,
        "main: kit: target: dart: publish: registry: package: 'acme_demo'"),
      top: true,
    })
    strictEqual((/^name: (\S+)$/m.exec(files['dart/pubspec.yaml']) || [])[1], 'acme_demo',
      'dart: the pubspec name')
    ok(/^\| Dart \| `acme_demo` \|/m.test(String(files['README.md'])),
      'the root README Packages row names another dart package')
    ok(String(files['dart/README.md']).includes("import 'package:acme_demo/DemoSDK.dart';"),
      'dart: the README imports another package')
  })


  // A feature a target cannot carry is in no table of that target's.
  test('the reference feature tables list the features that apply to the target', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk,
        "main: kit: feature: elsewhere: { active: true, title: 'Elsewhere only', " +
        'needs: { nonesuch: true } }'),
      root: docsRoot(),
    })
    for (const target of ['dart', 'fsharp', 'haskell']) {
      const ref = String(files[target + '/REFERENCE.md'])
      ok(/^\| `test` \| [^|]+ \| /m.test(ref), target + ': the reference lists no test feature')
      ok(!/`elsewhere`/.test(ref), target + ': the reference lists a feature that does not apply')
    }
  })


  // A client that starts with a feature on has nothing to switch.
  test('each reference switches on, by example, the features that start off and no other', async () => {
    const READY = "main: kit: feature: ready: { active: true, title: 'Ready', config: options: active: true }\n"
    const TESTING = 'main: kit: feature: test: config: options: active: true\n'
    const SWITCH = {
      dart: ["final client = DemoSDK({\n  'feature': {\n    'test': {'active': true},\n  },\n});\n", /'ready': \{/],
      fsharp: ['let client = DemoSDK [ ("feature", props [ ("test", props [ ("active", true) ]) ]) ]\n', /\("ready",/],
      haskell: ['  featureTest <- jo [("active", VBool True)]\n  feature <- jo [("test", featureTest)]\n', /\("ready",/],
    }
    const some = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, READY), root: docsRoot(),
    })
    const none = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, READY + TESTING), root: docsRoot(),
    })
    for (const [target, [code, started]] of Object.entries(SWITCH)) {
      const ref = String(some.files[target + '/REFERENCE.md'])
      ok(/^\| `ready` \| /m.test(ref), target + ': the reference lists no feature that starts on')
      ok(ref.includes('Features are activated via the `feature` option:\n\n```' + target + '\n'),
        target + ': the reference shows no switch')
      ok(ref.includes(code), target + ': the switch is not the test feature\'s alone:\n' + code)
      ok(!started.test(ref), target + ': the reference switches on a feature that starts on')
      ok(!String(none.files[target + '/REFERENCE.md']).includes('Features are activated'),
        target + ': the reference switches on what every client starts with')
    }
  })


  // What a call takes: its parameters and the fields its body declares.
  test('each reference marks the fields a call of each operation takes', async () => {
    const model = consumerModel(consumer.sdk, '')
    const { fields, op } = model.main.kit.entity.planet
    fields.title.op = { create: { r: true } }
    op.create.points[0].bf = ['radius', 'title']
    op.update.points[0].bf = ['title']
    const { files } = await generateInto(consumer, { model, root: docsRoot() })
    const plain = await docs('crud')
    for (const target of ['dart', 'fsharp', 'haskell']) {
      ok(String(files[target + '/REFERENCE.md']).includes(`### Field Usage by Operation

This table shows the fields that a call of each operation takes, not those it returns.

| Field | load | list | create | update | patch |
| --- | --- | --- | --- | --- | --- |
| \`id\` | Yes | - | - | Yes | Yes |
| \`radius\` | - | - | Yes | - | Yes |
| \`title\` | - | - | Yes | Yes | Yes |

`), target + ': the fields each operation takes')
      ok(!String(plain[target + '/REFERENCE.md']).includes('Field Usage'),
        target + ': a table where no field differs between operations')
    }
  })


  // Each feature that places a credential does so after the step that decides
  // how the message ends.
  test('each README names the features that leave a 401 without an ending', async () => {
    const paragraph = (readme) => /^An operation answered `401`[\s\S]*?\n\n/m.exec(readme)?.[0]
    const plain = {}
    const feature = (name) => 'main: kit: feature: ' + name + ": { active: true, title: '" + name + "' }\n"
    for (const [names, said] of [
      [[], null],
      [['secrets'], 'Nor does a client whose `secrets` feature is active, since the feature\n'],
      [['station'], 'Nor does a client whose `station` feature is active, since the feature\n'],
      [['secrets', 'station'], 'Nor does a client whose `secrets` or `station` feature is active,\n'],
    ]) {
      const { files } = await generateInto(consumer, {
        model: consumerModel(consumer.sdk, AUTH_MODELS.bearer + '\n' + names.map(feature).join('')),
        root: docsRoot(),
      })
      const told = (target) => paragraph(String(files[target + '/README.md']))
      // F# carries no `station`, so its paragraph leaves that feature out.
      const carried = names.filter((name) => 'station' !== name)
      const texts = TARGETS.filter((target) => 'fsharp' !== target).map(told)
      plain[names] = texts[0]
      strictEqual(told('fsharp'), plain[carried], names + ': fsharp')
      ok(null != texts[0], names + ': no paragraph on a 401')
      deepStrictEqual(texts.slice(1), texts.slice(0, -1), names + ': the targets\' paragraphs differ')
      ok(texts[0].includes("or where it carries one the caller set under the scheme's own name."),
        names + ': the paragraph leaves out a credential the caller set')
      ok(null == said ? !/feature/.test(texts[0]) : texts[0].includes(said), names + ':\n' + texts[0])
    }
  })


  test('the documents of a GraphQL API show its documents, and no route', async () => {
    const out = await docs('graphql')
    const plain = await docs('crud')
    const kinds = ['request_notfound', 'request_auth', 'request_ratelimit', 'request_invalid', 'request_graphql']
    const howto = '### Send a GraphQL document of your own'
    const row = { dart: '| `graphql` | `(query, [variables, ctrl]) -> Future<Map>` |',
      fsharp: '| `Graphql` | `(query, ?variables, ?ctrl) : Props` |',
      haskell: '| `graphql` | `Client -> String -> Value -> Value -> IO Value` |' }
    const heading = { dart: '#### `graphql(query, [variables, ctrl]) -> Future<Map>`',
      fsharp: '#### `Graphql(query, ?variables, ?ctrl) : Props`',
      haskell: '#### `graphql :: Client -> String -> Value -> Value -> IO Value`' }
    for (const target of TARGETS) {
      const [readme, ref] = ['README', 'REFERENCE'].map((name) => String(out[target + '/' + name + '.md']))
      const rest = ['README', 'REFERENCE'].map((name) => String(plain[target + '/' + name + '.md'])).join('')
      kinds.forEach((code) => ok(readme.includes('\n| `' + code + '` | '), target + ': no ' + code))
      ok(!/GraphQL field|request_graphql/.test(rest), target + ': a REST API reads as a GraphQL one')
      ok(!/^API path:|\/api\/resource|'path':|"path"/m.test(readme + ref), target + ': a route')

      // Lean has no raw request, and its README names no entity's route.
      const sends = 'lean' !== target
      strictEqual(readme.includes('\nGraphQL field: `tiers`\n'), sends, target)
      strictEqual(readme.includes(howto), sends, target)
      strictEqual(rest.includes(howto), false, target)
      strictEqual(documentExamples(out, target).length, sends ? 1 : 0, target)
      if (sends) {
        ok(readme.includes(row[target]) && !rest.includes(row[target]), target + ': the client methods')
        ok(ref.includes(heading[target]) && !rest.includes(heading[target]), target + ': the reference')
      }
    }
  })


  test('each error section names what the SDK\'s error holds, in its own language', async () => {
    const said = {
      dart: ['err.code', 'err.status', 'err.notFound', 'err.message'],
      fsharp: ['err.Code', 'err.Status', 'err.NotFound', 'err.Message'],
      haskell: ['errCode failure', 'errStatus failure', 'errNotFound failure', 'errMsg failure'],
      lean: ['getprop err (.str "code") .noval', 'getprop err (.str "status") .noval',
        'SdkUtility.errNotFound err', 'getprop err (.str "message") .noval'],
    }
    for (const shape of ['crud', 'graphql']) {
      const out = await docs(shape)
      for (const [target, exprs] of Object.entries(said)) {
        const readme = String(out[target + '/README.md'])
        exprs.forEach((expr) => ok(readme.includes('\n| `' + expr + '` | '), target + ': ' + expr))
        Object.entries(said).filter(([other]) => other !== target).forEach(([, others]) => others.forEach((expr) =>
          ok(!readme.includes('| `' + expr + '` |'), target + ': another language\'s ' + expr)))
      }
    }
  })


  test('each reference lists the actions of an entity, and each README says that it has some', async () => {
    const out = await docs('actions')
    const plain = await docs('crud')
    const rows = [
      '| `by_label` | `list` | `GET /star/byLabel` | `label` |',
      '| `by_size` | `list` | `GET /star/bySize` | `size` |',
      '| `brightest` | `load` | `GET /star/brightest` | none |',
      '| `image` | `update` | `PUT /scan/{id}/image` | `id`, `if_match`, `$body` |',
    ]
    const call = { dart: "'\\$action': 'by_label'", fsharp: '"$action", "by_label"', haskell: '("$action", Str "by_label")',
      lean: '("$action", .str "by_label")' }
    for (const target of TARGETS) {
      const [readme, ref] = ['README', 'REFERENCE'].map((name) => String(out[target + '/' + name + '.md']))
      rows.forEach((row) => ok(ref.includes('\n' + row + '\n'), target + ': ' + row))
      ok(ref.includes('Call `by_label`:\n\n```' + target + '\n') && ref.includes(call[target]), target)
      for (const Name of ['Star', 'Scan']) {
        ok(readme.includes('`' + Name + '` has actions: '), target + ': ' + Name)
      }
      ok(!/has actions: |### Actions/.test(['README', 'REFERENCE']
        .map((name) => String(plain[target + '/' + name + '.md'])).join('')), target + ': an action no entity has')
    }
  })


  test('the dart type of a body whose fields the definition leaves out says so', async () => {
    const free = `
main: kit: entity: planet: op: create: points: [ {
  g: {}, m: "POST", o: "/planet", s: [{ lit: "planet" }], bf: false
  t: { req: "\`reqdata\`", res: "\`body\`" }
} ]
`
    const { files } = await generateInto(consumer, { model: consumerModel(consumer.sdk, free) })
    const types = (out) => String(out[Object.keys(out).find((path) => /^dart\/lib\/.*Types\.dart$/.test(path))])
    const said = "/// The API's definition names no field of the body: a map can hold any.\nclass PlanetCreateData {\n"
    ok(types(files).includes(said), types(files).slice(0, 600))
    ok(!types(generated.files).includes('names no field of the body'))
  })


  test('each reference says how an operation sends a raw body, and only where one does', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, BINARY), root: docsRoot(),
    })
    const said = {
      dart: 'A call of `image` sends its body unencoded, as `image/png`: pass it as `$body`, a `String`, a `Uint8List`, ' +
        'a `List<int>` of bytes, a `ByteBuffer` or a `Stream<List<int>>`. A stream is read in full ' +
        'before the request is sent, so that a retry sends the same bytes.\n',
      fsharp: 'A call of `image` sends its body unencoded, as `image/png`: pass it as `$body`, a `byte[]`, ' +
        'a `string` or a `Stream`. A `Stream` is read in full before the request is sent, so that a retry sends ' +
        'the same bytes.\n',
      haskell: 'A call of `image` sends its body unencoded, as `image/png`: pass it as `$body`, ' +
        'a `VStr` holding the bytes.',
      lean: 'A call of `image` takes a binary `image/png` body, which this SDK cannot send yet.',
    }
    const plain = await docs('crud')
    for (const [target, line] of Object.entries(said)) {
      ok(String(files[target + '/REFERENCE.md']).includes(line),
        target + ': the reference does not say how the scan image is sent')
      ok(!/body unencoded|binary `/.test(String(plain[target + '/REFERENCE.md'])),
        target + ': the reference names a raw body no operation sends')
    }
  })


  // Text from the spec reaches a table cell escaped, from sdkgen's facts.
  test('table rows keep their cell count with a pipe and a newline in a description', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk,
        'main: kit: entity: planet: fields: title: sh: "First line | with a pipe\\nsecond line"\n' +
        "main: kit: text: entity_desc: planet: 'A planet, as the project says.'"),
      root: docsRoot(),
    })
    const cells = (row) => row.split(/(?<!\\)\|/).length
    for (const target of ['dart', 'fsharp', 'haskell']) {
      for (const page of ['README.md', 'REFERENCE.md']) {
        const lines = String(files[target + '/' + page]).split('\n')
        const broken = []
        lines.forEach((line, i) => {
          if (!/^\| ?-+/.test(line) || !lines[i - 1].startsWith('|')) return
          const want = cells(lines[i - 1])
          for (let j = i + 1; j < lines.length && lines[j].startsWith('|'); j++) {
            if (want !== cells(lines[j])) broken.push(lines[j])
          }
        })
        deepStrictEqual(broken, [], target + ' ' + page + ': rows that lost their cell count')
        ok(String(files[target + '/' + page]).includes('First line \\| with a pipe<br>second line'),
          target + ' ' + page + ': the description is not in its escaped cell form')
      }
      ok(String(files[target + '/README.md']).includes('A planet, as the project says.'),
        target + ': the README does not take the project\'s entity description')
    }
  })


  // Operation prose follows each entity's operations, as sdkgen's does.
  test('the reference prose names only the operations the entities have', async () => {
    const docs = async (extra) => (await generateInto(consumer, {
      model: consumerModel(consumer.sdk, extra), root: docsRoot(),
    })).files

    const only = await docs(LIST_ONLY)
    for (const [target, op] of [['dart', 'list'], ['fsharp', 'List'], ['haskell', 'eList']]) {
      const readme = String(only[target + '/README.md'])
      const iface = readme.split('### Entity interface')[1].split('###')[0]
      ok(/All entities share the same/.test(iface), target + ': one entity shares its own interface')
      deepStrictEqual([...iface.matchAll(/^\| `(e?(?:[Ll]oad|[Ll]ist|[Cc]reate|[Uu]pdate|[Pp]atch|[Rr]emove))` \|/gm)]
        .map((m) => m[1]), [op],
        target + ': the interface rows for a list-only API')
      const shape = readme.split('### Result shape')[1].split('###')[0]
      ok(!/remove|eRemove|deleted/.test(shape), target + ': the result shape describes a remove no entity has')
      ok(readme.includes('Operations: ' + op + '.\n'), target + ': the Operations line spells another method')
    }
    ok(/^### Comet$/m.test(String(only['lean/README.md'])) &&
      String(only['lean/README.md']).includes('| `list` | `Comet.list sdk match (← emptyMap)` |'),
    'lean: the README has no section for the comet entity')

    const mixed = await docs(CHILD)
    for (const target of ['dart', 'fsharp', 'haskell']) {
      ok(/Each entity has only the operations its model declares/.test(String(mixed[target + '/README.md'])),
        target + ': entities with different operations are said to share one interface')
      const ref = String(mixed[target + '/REFERENCE.md'])
      const moon = (ref.split(/^## (?:Moon\b.*|MoonEntity)$/m)[1] || '').split(/^## /m)[0]
      ok('' !== moon, target + ': no moon section in the reference')
      ok(/The match must (?:include|name) `planet_id`\./.test(moon) && !/lists? (?:them )?all/.test(moon),
        target + ': the moon list is said to need no argument')
    }
  })


  // A quick start's steps are numbered without a gap, and the constructor
  // takes what the API needs from the caller.
  test('the quick starts number their steps and pass what the constructor needs', async () => {
    const docs = async (extra) => (await generateInto(consumer, {
      model: consumerModel(consumer.sdk, extra), root: docsRoot(),
    })).files
    const steps = (readme) => [...String(readme).split('## Tutorial')[1].split('\n## ')[0]
      .matchAll(/^### (\d+)\. (.*)$/gm)].map((m) => m[1] + ' ' + m[2])

    const only = await docs(LIST_ONLY)
    for (const target of ['dart', 'fsharp', 'haskell']) {
      deepStrictEqual(steps(only[target + '/README.md']), ['1 Create a client', '2 List comet records'],
        target + ': the list-only tutorial steps')
    }
    const crud = await docs('')
    for (const target of ['dart', 'fsharp', 'haskell']) {
      deepStrictEqual(steps(crud[target + '/README.md']).slice(-1), ['4 Create, update, and patch'],
        target + ': the last step names the operations it shows')
    }

    const quick = (files, target) => ['README.md', target + '/README.md']
      .map((path) => codeBlocks(files[path], target).find((code) => /newSdk|\bDemoSDK(?:\(| \[)/.test(code)))
    const server = await docs(AUTH_MODELS.server)
    for (const code of quick(server, 'dart')) {
      ok(/'server': \{'variable': \{'tenant': '<tenant>'\}\},/.test(code) && !/'version'/.test(code),
        'dart: the quick start does not pass the required server variable alone:\n' + code)
    }
    for (const code of quick(server, 'fsharp')) {
      ok(code.includes('("server", props [ ("variable", props [ ("tenant", "<tenant>") ]) ])') && !/"version"/.test(code),
        'fsharp: the quick start does not pass the required server variable alone:\n' + code)
    }
    for (const code of quick(server, 'haskell')) {
      ok(code.includes('serverVariable <- jo [("tenant", Str "<tenant>")]') &&
        code.includes('server <- jo [("variable", serverVariable)]') && code.includes('("server", server)'),
        'haskell: the quick start does not pass the required server variable:\n' + code)
    }
    const basic = await docs(AUTH_MODELS.basic)
    for (const code of quick(basic, 'dart')) {
      ok(code.includes("'username': Platform.environment['DEMO_APIKEY'],") &&
        code.includes("'password': Platform.environment['DEMO_SECRET'],"),
      'dart: the quick start does not pass the Basic user and password:\n' + code)
    }
    for (const code of quick(basic, 'fsharp')) {
      ok(code.includes('"username", Environment.GetEnvironmentVariable "DEMO_APIKEY"') &&
        code.includes('"password", Environment.GetEnvironmentVariable "DEMO_SECRET"'),
      'fsharp: the quick start does not pass the Basic user and password:\n' + code)
    }
    for (const code of quick(basic, 'haskell')) {
      ok(code.includes('msecret <- lookupEnv "DEMO_SECRET"') &&
        code.includes('("username", maybe VNoval Str mkey), ("password", maybe VNoval Str msecret)'),
      'haskell: the quick start does not pass the Basic user and password:\n' + code)
    }
  })


  // A nested entity is one a path parameter links to its parent, held in the
  // chain as a string or as a record of kind `param`.
  describe('the links by path parameter', () => {
    const PLANET = '$.main.kit.entity.planet'
    const PARAM = { kind: 'param', entity: PLANET }
    const OTHERS = [
      { kind: 'segment', entity: PLANET },
      { kind: 'query', via: 'planet_id', entity: PLANET },
      { kind: 'body', via: 'planet_id', entity: PLANET },
      { kind: 'field', via: 'planet_id', entity: PLANET },
    ]

    test('dart and haskell read them alike, from either form', () => {
      const linked = (ancestors) => ({ name: 'satellite', relations: { ancestors } })
      const CASES = [
        [undefined, false],
        [{ name: 'satellite' }, false],
        [{ name: 'satellite', relations: { area: '$.main.kit.area.core' } }, false],
        [linked(null), false],
        [linked([]), false],
        [linked([[]]), false],
        [linked([[PLANET]]), true],
        [linked([['planet']]), true],
        [linked(['planet']), true],
        [linked([[PARAM]]), true],
        [linked([PARAM]), true],
        [linked([[{ kind: 'param' }]]), false],
        [linked([[{ entity: PLANET }]]), false],
        [linked(OTHERS.map((link) => [link])), false],
        [linked([OTHERS]), false],
        [linked([[OTHERS[0]], [OTHERS[1], PARAM, OTHERS[2]]]), true],
      ]
      for (const target of ['dart', 'haskell']) {
        const { hasParamAncestors } = require(
          Path.join(consumer.sdk, 'dist', 'cmp', target, 'utility_' + target + '.js'))
        for (const [entity, want] of CASES) {
          strictEqual(hasParamAncestors(entity), want, target + ': ' + JSON.stringify(entity))
        }
      }
    })

    test('the quick starts take their nested entity from them', async () => {
      const docs = async (ancestors) => {
        const model = consumerModel(consumer.sdk, DOC_MODELS.nested)
        if (null != ancestors) {
          model.main.kit.entity.satellite.relations = { ancestors, area: '$.main.kit.area.core' }
          model.main.kit.area = { core: { name: 'core', segment: 'core' } }
        }
        return (await generateInto(consumer, { model, root: docsRoot() })).files
      }
      const tutorial = (files, target) =>
        String(files[target + '/README.md']).split('## Tutorial')[1].split('\n## ')[0]

      const plain = await docs()
      const typed = await docs([[PARAM]])
      const mixed = await docs([[OTHERS[0]], [OTHERS[1], PARAM, OTHERS[2]], [OTHERS[3]]])
      const others = await docs(OTHERS.map((link) => [link]))

      for (const target of ['dart', 'fsharp', 'haskell']) {
        ok(tutorial(plain, target).includes('### 3. Load a satellite'),
          target + ': the string form shows no nested load')
        ok(!/satellite/i.test(tutorial(others, target)),
          target + ': a link of another kind made a nested entity:\n' + tutorial(others, target))
      }
      // lean shows no nested entity, and writes the same page.
      for (const target of TARGETS) {
        const page = target + '/README.md'
        strictEqual(typed[page], plain[page], target + ': a `param` record reads unlike its string form')
        strictEqual(mixed[page], plain[page], target + ': links of other kinds beside it changed the page')
      }
    })
  })


  // sdkgen's explanation has no row for a pack language's entity state.
  test('dart, F# and haskell explain their entity state, lean has none to explain', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, ''), root: docsRoot(),
    })
    for (const [target, make] of [['dart', '`make()`'], ['fsharp', '`Make()`'], ['haskell', '`eMake`']]) {
      const state = String(files[target + '/README.md']).split('### Entity state')[1]
      ok(null != state, target + ': the README has no entity state section')
      ok(state.split('\n### ')[0].includes('Call ' + make), target + ': the section names no ' + make)
    }
    ok(!/### Entity state|Entity instances are stateful/.test(String(files['lean/README.md'])),
      'lean: the README explains an entity state lean does not have')
    ok(!/--\s*Built-in features|\b(?:base|test|log), \.\.\./.test(String(files['dart/README.md'])),
      'dart: the package tree names features the SDK may not have')
  })


  // A how-to names what the tests read, a route the API has, and the
  // directory the target is in.
  test('the how-tos name the tests\' variables, a real route and the target\'s directory', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, AUTH_MODELS.basic + '\n' + AUTH_MODELS.server),
      top: true,
    })
    const code = Object.entries(files)
      .filter(([p]) => p.startsWith('dart/') && !p.endsWith('.md')).map(([, v]) => v).join('\n')
    const named = [...new Set([...String(files['dart/README.md'])
      .matchAll(/\bDEMO_[A-Z0-9_]*[A-Z0-9]\b/g)].map((m) => m[0]))]
    deepStrictEqual(named.filter((n) => !code.includes("'" + n + "'")), [],
      'dart: the README names variables no generated test reads')
    for (const n of ['DEMO_TEST_LIVE', 'DEMO_APIKEY', 'DEMO_SECRET', 'DEMO_SERVER_TENANT']) {
      ok(named.includes(n), 'dart: the live how-to does not name ' + n)
    }
    ok(!/_TEST_LIVE/.test(String(files['haskell/README.md'])),
      'haskell: the README documents a live suite haskell does not have')

    const routes = new Set(['/planet', '/planet/{id}'])
    for (const path of ['README.md', 'dart/README.md', 'haskell/README.md']) {
      const used = [...String(files[path]).matchAll(/'path': '([^']*)'|\("path", Str "([^"]*)"\)/g)]
        .map((m) => m[1] || m[2])
      ok(0 < used.length, path + ': no direct example')
      deepStrictEqual(used.filter((r) => !routes.has(r)), [], path + ': a direct example calls a route the API lacks')
    }

    const atRoot = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, 'main: kit: phase: top: active: false\n' +
        'main: kit: target: dart: output: root: true'),
      root: docsRoot(),
    })
    const rootReadme = atRoot.files['README.md']
    ok(null != rootReadme && null == atRoot.files['dart/README.md'],
      'dart: a target at the project root does not write its README there')
    ok(!/\bcd dart\b/.test(String(rootReadme)),
      'dart: the README enters a dart directory a root target does not have')
  })


  // lean's config carries what the other targets' configs carry.
  test('the lean config carries the server defaults and the credential placement', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, AUTH_MODELS.query + '\n' + AUTH_MODELS.server),
    })
    const config = String(files['lean/src/SdkConfig.lean'])
    ok(config.includes('\\"server\\":{\\"variable\\":{\\"tenant\\":\\"\\",\\"version\\":\\"v1\\"}}'),
      'lean: the config has no server defaults:\n' + config.slice(0, 600))
    ok(config.includes('\\"in\\":\\"query\\"') && config.includes('\\"name\\":\\"api_key\\"'),
      'lean: the config has no credential placement')
  })


  // What a client is refused without: what the project requires, never what
  // the scheme merely declares.
  test('each config names the credential a client needs only where the project requires it', async () => {
    const open = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, AUTH_MODELS.bearer),
    })
    const required = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, AUTH_MODELS.bearer.replace(' }', ', required: true }')),
    })
    const named = {
      dart: (files) => /final List<dynamic> credential = <dynamic>\[\s*'token',\s*\];/
        .test(String(files['dart/lib/Config.dart'])),
      fsharp: (files) => String(files['fsharp/core/Config.fs']).includes('"credential", listOf [ "token" ]'),
      haskell: (files) => String(files['haskell/src/SdkConfig.hs'])
        .includes('("credential", (CVList [(CVStr "token")]))'),
      lean: (files) => String(files['lean/src/SdkConfig.lean'])
        .includes('\\"credential\\":[\\"token\\"]'),
    }
    for (const target of TARGETS) {
      ok(named[target](required.files), target + ': a required credential is not in the config')
      ok(!named[target](open.files), target + ': a declared scheme alone names a credential')
    }
  })


  // An API that declares no auth, with no project switch, is the project's
  // switch-off: the documents say so, and the code places no credential.
  test('every target generates for an API with no auth what it does with auth switched off', async () => {
    const off = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, 'main: kit: config: auth: active: false'),
    })
    const on = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, AUTH_MODELS.bearer),
    })
    const tree = (files, target) => Object.keys(files).filter((f) => f.startsWith(target + '/')).sort()
    for (const target of TARGETS) {
      deepStrictEqual(tree(off.files, target), tree(generated.files, target),
        target + ': the file sets differ')
      const auth = AUTH_FILES[target].map((file) => target + '/' + file)
      for (const file of auth) {
        ok(null != generated.files[file], file + ' was not generated')
        strictEqual(off.files[file], generated.files[file], file)
      }
      ok(auth.some((file) => on.files[file] !== generated.files[file]),
        target + ': none of ' + auth.join(', ') + ' changes when the API declares auth')
    }
  })


  // The option spec is the model's, so an option the model adds is accepted.
  test('an option added under main.kit.option reaches each runtime\'s option spec', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, "main: kit: option: region: { default: '' }"),
    })
    ok(/^\s+'region': '',$/m.test(String(files['dart/lib/Schema.dart'])),
      'dart: the generated option spec has no region')
    ok(String(files['haskell/src/SdkSchema.hs']).includes('("region", (CVStr ""))'),
      'haskell: the generated option spec has no region')
    ok(/^import '\.\.\/Schema\.dart';$/m.test(String(files['dart/lib/utility/MakeOptionsUtility.dart'])) &&
      String(files['dart/lib/utility/MakeOptionsUtility.dart'])
        .includes('opts = vs.validate(opts, _givenOptspec(OPTSPEC, opts));'),
    'dart: makeOptions does not validate against the generated spec')
    ok(String(files['haskell/src/SdkRuntime.hs']).includes('validate INone merged =<< givenOptspec inner merged\n') &&
      String(files['haskell/src/SdkRuntime.hs']).includes('givenOptspec inner opts = do\n  whole <- optSpec\n') &&
      !/^optSpecValue\b/m.test(String(files['haskell/src/SdkRuntime.hs'])),
    'haskell: makeOptions does not validate against the generated spec')

    const dartSpec = String(files['dart/lib/Schema.dart'])
    ok(['name', 'prefix'].every((key) => new RegExp("^\\s+'" + key + "': '',$", 'm').test(dartSpec)),
      'dart: the generated option spec refuses the placement a caller sets')
    const hsSpec = String(files['haskell/src/SdkSchema.hs'])
    ok(['name', 'prefix'].every((key) => hsSpec.includes('("' + key + '", (CVStr ""))')),
      'haskell: the generated option spec refuses the placement a caller sets')

    ok(String(files['dart/lib/utility/CleanUtility.dart'])
      .includes("vs.clone(vs.getpath(OPTSPEC, optionPath('clean.' + key)))"),
    'dart: the clean defaults are not the generated spec\'s')
    ok(String(files['haskell/src/SdkRuntime.hs']).includes('cleanDefaults = do\n  spec <- optSpec\n') &&
      String(files['haskell/src/SdkRuntime.hs']).includes('dflts <- cleanDefaults\n'),
      'haskell: the clean defaults are not the generated spec\'s')
    const lean = String(files['lean/src/SdkUtility.lean'])
    ok(lean.includes('def optSpec : SIO Value := SdkJson.jsonRead SdkSchema.optSpecJson\n') &&
      lean.includes('  let spec ← optSpec\n') && lean.includes('makeCleanConfig (← cleanDefaults)'),
    'lean: the clean defaults are not the generated spec\'s')
    const makeOptions = lean.slice(lean.indexOf('def makeOptions '), lean.indexOf('def makeContext '))
    ok(!/\bvalidate\b/.test(makeOptions), 'lean: makeOptions validates the options')
  })


  // A default the project's own model gives a clean option reaches lean's
  // schema: in the option spec where the option's record declares no type,
  // else in its entry of the option table, where cleanDefaults reads it.
  test('lean\'s schema carries the clean defaults the option records give', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk,
        "main: kit: option: { 'clean.mask': default: '#', 'clean.min': default: 2 }"),
    })
    const schema = String(files['lean/src/SdkSchema.lean'])
    const at = schema.indexOf('def optSpecJson : String :=\n')
    ok(-1 < at, 'lean: the schema has no option spec:\n' + schema.slice(0, 600))
    const spec = JSON.parse(JSON.parse(schema.slice(at).split('\n')[1].trim()))
    const dflt = (key) => {
      const entry = schema.split('\n').find((l) => l.includes('{ id := "clean.' + key + '",'))
      ok(null != entry, 'lean: the option table has no clean.' + key)
      const found = entry.match(/dflt := some ("(?:[^"\\]|\\.)*")/)
      return null == found ? spec.clean[key] : JSON.parse(JSON.parse(found[1]))
    }
    strictEqual(dflt('mask'), '#', 'lean: the project\'s clean.mask default is not the schema\'s')
    strictEqual(dflt('min'), 2, 'lean: the project\'s clean.min default is not the schema\'s')
    strictEqual(dflt('hint'), 0, 'lean: sdkgen\'s clean.hint default is not the schema\'s')
    ok(Array.isArray(dflt('keys')) && dflt('keys').includes('token'),
      'lean: sdkgen\'s clean.keys default is not the schema\'s')
  })


  // Each target writes its own error section through sdkgen's ReadmeErrors
  // hook, where sdkgen alone would write neutral prose and no code. lean has
  // no direct(), so its section names none.
  test('each README writes its error section in its own language', async () => {
    const out = await docs('crud')
    const section = (target) => String(out[target + '/README.md'])
      .split('\n## Error handling\n')[1].split('\n## ')[0]
    for (const target of TARGETS) {
      ok(new RegExp('^```' + target + '$', 'm').test(section(target)),
        target + ': the error section has no ' + target + ' example')
      ok(!section(target).includes('The low-level `direct` method does not fail'),
        target + ': the error section is sdkgen\'s neutral prose')
    }
    ok(!/\bdirect\b/.test(section('lean')), 'lean: the error section names direct()')
  })


  // No page appends an s to an entity name: a list result's variable takes
  // a fixed suffix, and prose puts the plural on a fixed noun.
  test('no page appends an s to an entity name', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, LIST_ONLY.replace(/comet/g, 'status').replace(/Comet/g, 'Status')),
      root: docsRoot(),
    })
    const found = []
    for (const [path, text] of Object.entries(files)) {
      if (!path.endsWith('.md')) continue
      for (const line of String(text).split('\n')) {
        if (/statuss/i.test(line)) found.push(path + ': ' + line.trim())
      }
    }
    ok(String(files['dart/README.md']).includes('statusList'), 'dart: no list example to read')
    deepStrictEqual(found, [], 'lines that append an s to an entity name')
  })


  // A Dart map key is an expression, so an unquoted one names a variable.
  test('the dart examples quote their map keys', async () => {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, CHILD), root: docsRoot(),
    })
    const bare = []
    for (const path of ['README.md', 'dart/README.md', 'dart/REFERENCE.md']) {
      for (const code of codeBlocks(String(files[path]), 'dart')) {
        for (const line of code.split('\n')) {
          if (!/^\s*\/\//.test(line) && /\{\s*[A-Za-z_]\w*\s*:/.test(line)) bare.push(path + ': ' + line.trim())
        }
      }
    }
    ok(codeBlocks(String(files['dart/README.md']), 'dart')
      .some((code) => /\.list\(\{'planet_id': /.test(code)), 'dart: no list example with a parameter')
    deepStrictEqual(bare, [], 'dart map literals with a bare key')
  })


  test('no page says an entity operation returns a record', async () => {
    const said = []
    for (const shape of Object.keys(DOC_MODELS)) {
      const out = await docs(shape)
      for (const target of Object.keys(ACCESSOR)) {
        const pages = [
          ['README.md', codeBlocks(out['README.md'], target).join('\n')],
          [target + '/README.md', out[target + '/README.md']],
          [target + '/REFERENCE.md', out[target + '/REFERENCE.md']],
        ]
        for (const [path, text] of pages) {
          const flat = String(text).replace(/`/g, '').replace(/\s+/g, ' ')
          for (const re of RECORD_PHRASES) {
            const m = re.exec(flat)
            if (null != m) {
              said.push(shape + ' ' + path + ' ' + target + ': ' +
                flat.substr(Math.max(0, m.index - 40), 100))
            }
          }
        }
      }
    }
    deepStrictEqual([...new Set(said)], [], 'pages that say an operation returns a record')
  })
})


// A bundled feature installs itself active, so a project switches one off in
// its own copy of the feature's model; an overlay of `active: false` would
// not unify with the copy's `active: true`.
function switchOff(consumer, name) {
  const file = Path.join(consumer.sdk, 'model', 'feature', name + '.aontu')
  const src = Fs.readFileSync(file, 'utf8')
  ok(/^ {2}active: true$/m.test(src), name + ': the installed feature model does not declare itself active')
  Fs.writeFileSync(file, src.replace(/^ {2}active: true$/m, '  active: false'))
}


// THE DART SECRETS SEAM, and the two hazards only dart has.
//
// This test moved here from sdkgen's `generate.test.ts` with the dart target
// — a target's coverage travels with the target. It gets its own staged
// consumer because it is the only test in this file that needs the secrets
// FEATURE installed, and installing it into the shared one would change
// what every other test sees generated.
//
// An ACTIVE secrets model must emit the `show` imports and the
// FEATURE_PLUGINS entries into lib/Config.dart, and the INACTIVE groups'
// vendored files must stay out of the tree (Main_dart's pluginExcludes),
// while the shared httpjson helper (in no group) ships regardless.
//
// FIRST DART HAZARD: the whole sekreto CORE lives at `sekreto/src/*.dart`,
// upstream's layout. Main_dart's Copy excluded `/src\//` unanchored — for the
// `tm/dart/src/feature/<name>/` copy-target dirs — and that pattern matched
// the vendored core too, so the entire secrets library was dropped from the
// package while the plugins beside it survived. `dart analyze` reported it as
// undefined symbols in httpjson.dart, naming nothing that would lead you to
// the Copy.
//
// SECOND DART HAZARD: test/main.dart is a HAND-LISTED suite entry — dart has
// no `go test ./...` or pytest discovery — so the secrets suite must be
// registered there or it ships and never runs, with the lane green.
describe('sdkgen-langpack: dart secrets', () => {

  let consumer
  let active
  let plain

  before(async () => {
    consumer = stageConsumer({ recordLog: false })
    await consumer.addPackage(PKG)
    // The feature model is sdkgen's, not this pack's: `def: dart` lives in
    // the SHARED `model/feature/secrets.aontu` beside every other language's,
    // which is why this pack's manifest requires an sdkgen that carries it.
    await consumer.add('feature', consumer.bundledRef('feature', 'secrets'))
    compile(consumer)

    active = (await generateInto(consumer, {
      model: consumerModel(consumer.sdk,
        'main: kit: feature: secrets: { active: true ' +
        'plugin: { vault: active: true aws: active: true } }'),
    })).files

    switchOff(consumer, 'secrets')
    plain = (await generateInto(consumer, {
      model: consumerModel(consumer.sdk),
    })).files
  })

  after(() => {
    if (null != consumer) consumer.cleanup()
  })


  // Suffix match, so an assertion names the path a reader would recognise
  // rather than the generated tree's `dart/` prefix.
  function findFile(files, suffix) {
    const hit = Object.keys(files).find((p) => p.endsWith(suffix))
    return null == hit ? null : String(files[hit])
  }


  test('active secrets emits plugin defs and trims inactive groups', () => {
    const config = findFile(active, 'lib/Config.dart')
    ok(null != config, 'dart: no lib/Config.dart generated')

    // The NAMED imports and the definitions list — the two emissions that
    // can silently no-op while everything else stays green.
    ok(/import 'feature\/secrets\/sekreto\/plugins\/hashicorp\.dart' show hashicorp;/
      .test(config),
      'dart: active vault group did not emit the hashicorp plugin import')
    // ONE file, TWO definitions: aws.dart carries awssecrets and awsparams,
    // so the imports are grouped by path or the library is imported twice.
    ok(/import 'feature\/secrets\/sekreto\/plugins\/aws\.dart' show awsparams, awssecrets;/
      .test(config),
      'dart: the two aws definitions did not share one import')
    ok(/'secrets': \[awsparams, awssecrets, boru, hashicorp\],/.test(config),
      'dart: FEATURE_PLUGINS is missing the active definitions:\n' +
      (config.match(/FEATURE_PLUGINS = <String, List<dynamic>>\{[^}]*\}/) ||
        ['(no FEATURE_PLUGINS)'])[0])
  })


  test('the vendored sekreto core survives the Copy exclude', () => {
    // Without this the tree still carries the plugins and Config still names
    // them, so every assertion above passes on a package that does not
    // compile.
    for (const core of ['sekreto/src/sekreto.dart', 'sekreto/src/providers.dart',
      'sekreto/src/support.dart', 'sekreto/src/spec.dart']) {
      ok(null != findFile(active, 'lib/feature/secrets/' + core),
        'dart: the vendored sekreto core file ' + core + ' was excluded from ' +
        'the package — check Main_dart\'s `^src/` Copy exclude is ANCHORED')
    }
    // And the copy-target dirs that exclude is FOR are still gone.
    ok(null == findFile(active, 'dart/src/feature/secrets/.gitkeep'),
      'dart: the feature-add copy-target dir leaked into the package')
  })


  test('inactive plugin groups are trimmed, shared helpers are not', () => {
    ok(null == findFile(active, 'sekreto/plugins/gcpsecrets.dart'),
      'dart: the inactive cloud group still ships gcpsecrets')
    ok(null == findFile(active, 'sekreto/plugins/secretspec.dart'),
      'dart: the inactive secretspec group still ships its CLI plugin')
    ok(null != findFile(active, 'sekreto/plugins/hashicorp.dart'),
      'dart: the ACTIVE vault group lost hashicorp')
    ok(null != findFile(active, 'sekreto/plugins/httpjson.dart'),
      'dart: the shared httpjson helper must ship with the feature core')
    // crypto.dart is THIS PORT'S SHA-256/HMAC and sigv4.dart is its only
    // caller, so it belongs to the aws group and to no other. Trimming it
    // away from an active aws group is nine `dart analyze` errors.
    ok(null != findFile(active, 'sekreto/plugins/sigv4.dart'),
      'dart: the ACTIVE aws group lost sigv4')
    ok(null != findFile(active, 'sekreto/plugins/crypto.dart'),
      'dart: the ACTIVE aws group lost crypto, which sigv4 compiles against')
  })


  test('the secrets suite is registered in the hand-listed test entry', () => {
    const main = findFile(active, 'test/main.dart')
    ok(null != main, 'dart: no test/main.dart generated')
    ok(/import 'feature\/secrets\/secrets_test\.dart' as secrets_test;/.test(main),
      'dart: the secrets suite is not imported by test/main.dart')
    ok(/secrets_test\.tests\(\);/.test(main),
      'dart: the secrets suite is imported but never RUN')
  })


  // The inactive-model baseline: no secrets machinery anywhere the feature
  // did not put it.
  //
  // The SOURCE trim is not asserted here: this harness copies the whole
  // staged tm/ tree, while a real project's `target add` drops an undeclared
  // feature before generate ever runs.
  test('an inactive secrets model emits no secrets machinery', () => {
    const config = findFile(plain, 'lib/Config.dart')
    ok(null != config, 'dart: no lib/Config.dart generated')
    ok(!/sekreto\/plugins/.test(config),
      'dart: an inactive model still emitted plugin imports')
    ok(!/import 'feature\/secrets\/SecretsFeature\.dart';/.test(config),
      'dart: an inactive model still imported the secrets feature')
    ok(/FEATURE_PLUGINS = <String, List<dynamic>>\{\s*\r?\n\};/.test(config),
      'dart: an inactive model must emit an EMPTY FEATURE_PLUGINS map')

    const main = findFile(plain, 'test/main.dart')
    ok(null != main, 'dart: no test/main.dart generated')
    ok(!/secrets_test/.test(main),
      'dart: an inactive model still registers the secrets suite, which is ' +
      'an import of a file `target add` removed')

    const sdk = findFile(plain, 'lib/DemoSDK.dart')
    ok(null != sdk, 'dart: no SDK entry generated')
    ok(!/dynamic secrets\(\)/.test(sdk),
      'dart: an inactive model still emitted the secrets() accessor')
  })


  function cabalOf(files) {
    const path = Object.keys(files).find((p) => /^haskell\/[^/]+\.cabal$/.test(p))
    ok(null != path, 'haskell: no cabal manifest generated')
    return String(files[path])
  }


  // What a module the manifest names imports from the package, unnamed: a build
  // finds it in the checkout, and an installed package lacks it.
  function cabalUnnamed(files, text) {
    const named = [...cabalField(text, 'exposed-modules'), ...cabalField(text, 'other-modules')]
    const sources = new Map(cabalField(text, 'hs-source-dirs').flatMap((dir) => Object.keys(files)
      .filter((p) => Path.posix.dirname(p) === 'haskell/' + dir && p.endsWith('.hs'))
      .map((p) => [Path.posix.basename(p, '.hs'), String(files[p])])))
    const wanted = named.flatMap((mod) => [...String(sources.get(mod))
      .matchAll(/^import\s+(?:qualified\s+)?([A-Z][\w.]*)/gm)].map((m) => m[1]))
    return [...new Set(wanted)].filter((mod) => sources.has(mod) && !named.includes(mod))
  }


  // The package names a cabal manifest's build-depends declares.
  function cabalDepends(text) {
    const lines = text.slice(text.indexOf('    build-depends:')).split('\n')
    return lines.filter((l, i) => 0 === i || /^ {20}, /.test(l))
      .map((l) => l.replace(/^\s*(build-depends:)?\s*(, )?/, '').split(' ')[0])
  }


  // A cabal list field: its first value, and each continuation line under it.
  function cabalField(text, name) {
    const lines = text.split('\n')
    const at = lines.findIndex((l) => l.startsWith('    ' + name + ':'))
    if (at < 0) return []
    const out = [lines[at].slice(5 + name.length).trim()]
    for (let i = at + 1; i < lines.length && /^ {22}\S/.test(lines[i]); i++) {
      out.push(lines[i].trim())
    }
    return out
  }


  // A consumer with the bundled `secrets` feature installed and `extra`
  // (its activation) in force BEFORE `package add`, generated once. The
  // model is compiled twice on purpose: the add actions read `actx.model`
  // and nothing recompiles it mid-process, so the copy `setModel` installs
  // has to carry the activation the later generate compiles again.
  async function generateSecrets(extra, off, root) {
    const consumer = stageConsumer({ recordLog: true })
    try {
      await consumer.add('feature', 'secrets')
      if (off) switchOff(consumer, 'secrets')
      consumer.setModel(consumerModel(consumer.sdk, extra))
      await consumer.addPackage(PKG)
      consumer.compile()
      return await generateInto(consumer,
        { model: consumerModel(consumer.sdk, extra), ...(null == root ? {} : { root }) })
    }
    finally {
      consumer.cleanup()
    }
  }


  // LEAN CARRIES THE SECRETS FEATURE TOO — sdkgen's own generate guard for
  // it, moved here with the target.
  //
  // lean is the one target whose feature catalog is a STATIC module
  // (src/SdkFeatures.lean), so the container-bound secrets feature reaches
  // it through three comment-marker slots Main_lean fills only when the
  // feature is active. The vendored trees are Lake srcDir roots (no import
  // adaptation at all), and the plugin groups bind libcurl through two
  // sdkgen-owned C stubs under src/feature/secrets/ffi/ — linked (a
  // response file on the lakefile, LEAN_CC and the ffi rules in the
  // Makefile) ONLY when a group is on, so the built-ins-only and inactive
  // shapes keep the target's zero-dependency promise. Three models: vault
  // on, secrets on with no group, secrets declared and off.
  //
  // As for dart, the plugin `def: lean:` maps live in sdkgen's core
  // secrets.aontu, so the first assertion names that dependency.
  test('lean: active secrets emits plugin defs and trims inactive groups', async () => {
    const P = 'lean/src/feature/secrets/sekreto/plugins/SekretoPlugins/'

    // The dependency, checked on the model before anything is generated.
    {
      const probe = stageConsumer()
      try {
        await probe.add('feature', 'secrets')
        const vault = consumerModel(probe.sdk).main.kit.feature.secrets.plugin.vault
        ok(null != vault.def && null != vault.def.lean,
          'the installed @voxgig/sdkgen ships a core secrets model with no ' +
          'lean plugin definitions (`def: lean:`), so lean\'s secrets feature ' +
          'cannot emit any — it needs the sdkgen release that carries them')
      }
      finally {
        probe.cleanup()
      }
    }

    // VAULT ON.
    const { files: out, leaks } = await generateSecrets(
      'main: kit: feature: secrets: { active: true plugin: vault: active: true }')
    deepStrictEqual(leaks.filter((l) => l.startsWith('lean/')), [],
      'lean: a placeholder survived into the secrets output')

    // The definitions list — the emission that can silently no-op while
    // everything else stays green — and the imports it needs, one per
    // module, derived from the def paths.
    const feature = out['lean/src/feature/secrets/SecretsFeature.lean']
    ok(null != feature, 'lean: the secrets feature source was not generated')
    ok(/^import SekretoPlugins\.Boru$/m.test(feature) &&
      /^import SekretoPlugins\.Hashicorp$/m.test(feature),
      'lean: the vault plugin modules are not imported:\n' +
      (feature.match(/^import [\s\S]*?^open/m) || ['(no imports)'])[0])
    ok(/^  Sekreto\.boru, Sekreto\.hashicorp$/m.test(feature),
      'lean: featurePlugins is missing the vault definitions')
    ok(!/SekretoPlugins\.(Aws|Gcpsecrets|Azuresecrets|Doppler|Infisical|Onepassword|Secretspec|Sigv4|Crypto|Clock)/
      .test(feature),
      'lean: an INACTIVE group\'s module reached SecretsFeature.lean')
    ok(!/#Secrets|ProjectName|PROJECTENV/.test(feature),
      'lean: a marker or placeholder survived in SecretsFeature.lean')

    // THE TRIM, from the file list. Lake compiles an import closure, not a
    // directory, so a file the trim left behind compiles nowhere and only
    // this test can see it. Httpjson and Proc are the two ungrouped shared
    // helpers (Boru reaches both); the BARREL is never vendored.
    for (const kind of ['Hashicorp', 'Boru', 'Httpjson', 'Proc']) {
      ok(null != out[P + kind + '.lean'],
        'lean: the ACTIVE vault group (or a shared helper) lost ' + kind)
    }
    for (const kind of ['Aws', 'Sigv4', 'Crypto', 'Clock', 'Gcpsecrets', 'Azuresecrets',
      'Onepassword', 'Doppler', 'Infisical', 'Secretspec']) {
      ok(null == out[P + kind + '.lean'],
        'lean: an INACTIVE group still ships ' + kind)
    }
    ok(null == out['lean/src/feature/secrets/sekreto/plugins/SekretoPlugins.lean'],
      'lean: the full-set barrel SekretoPlugins.lean must never ship')
    for (const core of ['sekreto/Sekreto.lean', 'sekreto/Sekreto/Chain.lean',
      'plugin/Plugin.lean', 'plugin/Plugin/Host.lean',
      'ffi/sekreto_curl.c', 'ffi/sekreto_clock.c']) {
      ok(null != out['lean/src/feature/secrets/' + core],
        'lean: ' + core + ' did not reach the SDK')
    }

    // REGISTERED: the three marker slots in the static catalog, filled, and
    // no marker text left behind.
    const catalog = out['lean/src/SdkFeatures.lean']
    ok(null != catalog, 'lean: no src/SdkFeatures.lean generated')
    ok(/^import SecretsFeature$/m.test(catalog) &&
      /^  \| "secrets" => SecretsFeature\.secretsFeature$/m.test(catalog) &&
      /^    , "secrets"$/m.test(catalog),
      'lean: SdkFeatures.lean does not import, construct and list the secrets feature:\n' +
      catalog.split('\n').filter((l) => /secrets|Secrets/.test(l)).join('\n'))
    ok(!/#Secrets/.test(catalog), 'lean: a marker survived in SdkFeatures.lean')

    // The build: the four libs, the suite's executable, and the libcurl link
    // through the response file `make ffi` writes; the Makefile runs the
    // suite, sets LEAN_CC and carries the ffi rules.
    const lake = out['lean/lakefile.toml']
    ok(null != lake, 'lean: no lakefile.toml generated')
    for (const lib of ['Plugin', 'Sekreto', 'SekretoPlugins', 'SecretsFeature']) {
      ok(new RegExp('^name = "' + lib + '"$', 'm').test(lake),
        'lean: lakefile.toml declares no lean_lib ' + lib)
    }
    ok(/^name = "secrets"\nsrcDir = "test\/feature\/secrets"\nroot = "TSecrets"\nmoreLeancArgs = \["-O0"\]$/m.test(lake),
      'lean: lakefile.toml has no `secrets` executable rooted at TSecrets, compiled at -O0')
    ok(/^moreLinkArgs = \["@src\/feature\/secrets\/ffi\/link\.rsp"\]$/m.test(lake),
      'lean: the vault group is on but lakefile.toml does not link the ffi response file')
    const mk = out['lean/Makefile']
    ok(null != mk, 'lean: no Makefile generated')
    ok(/^\tlake exe secrets$/m.test(mk), 'lean: `make test` does not run `lake exe secrets`')
    ok(/^export LEAN_CC \?= cc$/m.test(mk) && /-lcurl -lssl -lcrypto/.test(mk) &&
      /^ffi: \$\(SECRETS_FFI\)$/m.test(mk),
      'lean: the Makefile lacks the ffi rules a plugin group needs')
    ok(!/#Secrets/.test(mk), 'lean: a marker survived in the Makefile')
    // Every executable links the response file, so every target that builds
    // or runs one makes it first.
    const runs = mk.split(/\n(?=\S)/).filter((r) => /^\tlake (exe|build)\b/m.test(r))
      .map((r) => r.match(/^([\w-]+):(.*)$/m))
    deepStrictEqual(runs.map((m) => m && m[1]).sort(), ['build', 'corpus', 'exe', 'lint', 'smoke', 'test'],
      'lean: the Makefile targets that build or run an executable are not the six expected')
    deepStrictEqual(runs.filter((m) => !/(^|\s)ffi(\s|$)/.test(m[2])).map((m) => m[1]), [],
      'lean: a Makefile target links an executable without first making the ffi its link reads')
    // So the READMEs build and run it through make, as Lake alone cannot link it.
    const { files: docs } = await generateSecrets(
      'main: kit: feature: secrets: { active: true plugin: vault: active: true }', false, docsRoot())
    for (const doc of ['lean/README.md', 'README.md']) {
      const text = String(docs[doc])
      ok(text.includes('make build') && text.includes('make exe EXE=corpus ARGS=omnismoke') &&
        !/\blake (build|exe)\b/.test(text),
        'lean: ' + doc + ' does not build and run the SDK through make:\n' +
        text.split('\n').filter((l) => /\b(lake|make) /.test(l)).join('\n'))
    }
    const suite = out['lean/test/feature/secrets/TSecrets.lean']
    ok(null != suite, 'lean: the gated secrets suite was not generated')
    ok(!/ProjectName|PROJECTENV/.test(suite), 'lean: a placeholder survived in TSecrets.lean')

    // Scaffolding for the neutral feature tooling never reaches an SDK.
    deepStrictEqual(Object.keys(out).filter((p) => /\.gitkeep$|src\/feature\/README\.md$/.test(p)), [],
      'lean: .gitkeep placeholders or the container README leaked into the SDK')

    // BUILT-INS ONLY: secrets on, no group. The feature and its suite ship,
    // the vendored cores ship, the shared helpers ship — and NOTHING binds
    // libcurl: no response file on the lakefile, no LEAN_CC, no ffi rules.
    const { files: bout } = await generateSecrets(
      'main: kit: feature: secrets: { active: true }')
    const bfeature = bout['lean/src/feature/secrets/SecretsFeature.lean']
    ok(null != bfeature && !/^import SekretoPlugins\./m.test(bfeature) &&
      /featurePlugins : List Plugin\.Definition := \[\n  \n  \]/.test(bfeature),
      'lean: built-ins only must import no plugin module and list no definition')
    ok(null != bout[P + 'Httpjson.lean'] && null == bout[P + 'Hashicorp.lean'],
      'lean: built-ins only keeps the shared helpers and trims every kind')
    const blake = bout['lean/lakefile.toml']
    ok(/^name = "SecretsFeature"$/m.test(blake) && !/moreLinkArgs|link\.rsp/.test(blake),
      'lean: built-ins only must ship the feature lib and must NOT link libcurl')
    const bmk = bout['lean/Makefile']
    // Anchored on RULE lines: the static Makefile's prose names LEAN_CC and
    // -lcurl while explaining why they are absent.
    ok(/^\tlake exe secrets$/m.test(bmk) &&
      !/^export LEAN_CC|^SECRETS_FFI_OBJS :=|^\$\(SECRETS_FFI_RSP\):/m.test(bmk) &&
      /^ffi: \$\(SECRETS_FFI\)$/m.test(bmk),
      'lean: built-ins only must run the suite and define no ffi rules (ffi stays a no-op)')
    const breadme = String(bout['lean/README.md'])
    ok(breadme.includes('lake build') && breadme.includes('lake exe corpus omnismoke') &&
      !breadme.includes('make exe'),
      'lean: built-ins only links no C stub, so its README builds with Lake alone')

    // DECLARED AND OFF. The container is trimmed (srcFeatureExcludes —
    // declared-but-inactive is the case it exists for; lean's target model
    // keeps `feature.trim: false`, so `target add` leaves every feature's
    // source in place and this generate-time exclude is the trim), the
    // markers are blank, and lakefile and Makefile carry nothing of it.
    const { files: off } = await generateSecrets('', true)
    deepStrictEqual(Object.keys(off).filter((p) => /src\/feature\/secrets\//.test(p)), [],
      'lean: an inactive model still ships the secrets container')
    const offclean = (files, label) => {
      const cat = files['lean/src/SdkFeatures.lean']
      ok(null != cat && !/SecretsFeature|"secrets"|#Secrets/.test(cat),
        'lean: ' + label + ' still registers the secrets feature in SdkFeatures.lean')
      const lk = files['lean/lakefile.toml']
      ok(null != lk && !/Sekreto|SecretsFeature|secrets|moreLinkArgs/.test(lk),
        'lean: ' + label + ' still declares secrets libs in lakefile.toml')
      const m = files['lean/Makefile']
      ok(null != m && !/^\tlake exe secrets$|^export LEAN_CC|#Secrets/m.test(m) &&
        /^ffi: \$\(SECRETS_FFI\)$/m.test(m),
        'lean: ' + label + ' still runs the secrets suite or carries ffi rules')
    }
    offclean(off, 'an inactive model')

    // And this suite's own shared consumer, which HAS the feature installed
    // and switched off in its copy of the model: the same three files must be
    // clean there too. (In sdkgen this was the whole-suite consumer, which
    // had no feature added at all; here the stronger case is the one that
    // has the sources on disk and still must emit none of them.)
    offclean(plain, 'a model without the feature')
  })


  // HASKELL CARRIES IT TOO. Its feature factory is generated (SdkConfig.hs),
  // so the registration is emitted; the plugin imports and definitions, the
  // suite and the C a selected group binds reach the build through marker
  // slots Main_haskell fills only when the feature is active. Every fetching
  // group links sekreto's tls.c against OpenSSL, minivault its own stub.
  test('haskell: active secrets emits plugin defs and trims inactive groups', async () => {
    const F = 'haskell/src/feature/secrets/'
    const P = F + 'sekreto/plugins/'

    {
      const probe = stageConsumer()
      try {
        await probe.add('feature', 'secrets')
        const vault = consumerModel(probe.sdk).main.kit.feature.secrets.plugin.vault
        ok(null != vault.def && null != vault.def.haskell,
          'the installed @voxgig/sdkgen ships a core secrets model with no ' +
          'haskell plugin definitions (`def: haskell:`), so haskell\'s secrets ' +
          'feature cannot emit any — it needs the sdkgen release that carries them')
      }
      finally {
        probe.cleanup()
      }
    }

    // VAULT AND MINIVAULT ON.
    const { files: out, leaks } = await generateSecrets(
      'main: kit: feature: secrets: { active: true ' +
      'plugin: { vault: active: true minivault: active: true } }')
    deepStrictEqual(leaks.filter((l) => l.startsWith('haskell/')), [],
      'haskell: a placeholder survived into the secrets output')

    const feature = out[F + 'SecretsFeature.hs']
    ok(null != feature, 'haskell: the secrets feature source was not generated')
    for (const mod of ['Boru', 'Hashicorp', 'Minivault']) {
      ok(new RegExp('^import qualified ' + mod + '$', 'm').test(feature),
        'haskell: the selected plugin module ' + mod + ' is not imported')
    }
    ok(/^    Boru\.boru, Hashicorp\.hashicorp, Minivault\.minivault$/m.test(feature),
      'haskell: featurePlugins is missing the selected definitions')
    ok(!/^import qualified (Aws|Gcpsecrets|Azuresecrets|Doppler|Infisical|Onepassword|Secretspec)$/m
      .test(feature),
      'haskell: an INACTIVE group\'s module reached SecretsFeature.hs')
    ok(!/#Secrets|ProjectName|PROJECTENV/.test(feature),
      'haskell: a marker or placeholder survived in SecretsFeature.hs')

    // THE TRIM, from the file list: ghc --make compiles an import closure,
    // so a file the trim left behind compiles nowhere and only this sees it.
    for (const kind of ['Hashicorp.hs', 'Boru.hs', 'Minivault.hs', 'minivault.c',
      'Http.hs', 'Httpjson.hs', 'Json.hs', 'Tls.hs', 'tls.c', 'Subproc.hs']) {
      ok(null != out[P + kind],
        'haskell: an ACTIVE group (or a shared helper) lost ' + kind)
    }
    for (const kind of ['Aws.hs', 'Sigv4.hs', 'Crypto.hs', 'Gcpsecrets.hs', 'Azuresecrets.hs',
      'Onepassword.hs', 'Doppler.hs', 'Infisical.hs', 'Secretspec.hs']) {
      ok(null == out[P + kind], 'haskell: an INACTIVE group still ships ' + kind)
    }
    ok(null == out[P + 'AllPlugins.hs'],
      'haskell: the full-set barrel AllPlugins.hs must never ship')
    for (const c of ['tls.c', 'minivault.c']) {
      ok(/^\/\/ VENDORED: @voxgig\/sekreto /.test(out[P + c]) && !/^-- /m.test(out[P + c]),
        'haskell: ' + c + ' must carry its provenance header as C comments')
    }
    for (const core of ['sekreto/src/Sekreto.hs', 'sekreto/src/Providers.hs', 'plugin/Host.hs']) {
      ok(null != out[F + core], 'haskell: ' + core + ' did not reach the SDK')
    }

    // REGISTERED in the generated factory, and run by the suite.
    const config = out['haskell/src/SdkConfig.hs']
    ok(null != config && /^import qualified SecretsFeature$/m.test(config) &&
      /^  "secrets" -> SecretsFeature\.secretsFeature$/m.test(config),
      'haskell: SdkConfig.hs does not import and construct the secrets feature')
    const runner = out['haskell/test/Runner.hs']
    ok(null != runner && /^import qualified TSecrets$/m.test(runner) &&
      /^  TSecrets\.tests c$/m.test(runner) && !/#Secrets/.test(runner),
      'haskell: test/Runner.hs does not run the secrets suite')
    const suite = out['haskell/test/feature/secrets/TSecrets.hs']
    ok(null != suite && !/ProjectName|PROJECTENV/.test(suite),
      'haskell: the secrets suite was not generated, or a placeholder survived in it')

    // The build: the feature's include paths, and the C the selected groups
    // bind, linked against OpenSSL.
    const mk = out['haskell/Makefile']
    ok(null != mk && /^HSPATH \+= -isrc\/feature\/secrets /m.test(mk) &&
      /-itest\/feature\/secrets$/m.test(mk) && !/#Secrets/.test(mk),
      'haskell: the Makefile lacks the secrets include paths')
    ok(/^HSLINK \+= src\/feature\/secrets\/sekreto\/plugins\/minivault\.c src\/feature\/secrets\/sekreto\/plugins\/tls\.c -optl-lssl -optl-lcrypto$/m.test(mk),
      'haskell: the Makefile does not link the selected groups\' C:\n' +
      mk.split('\n').filter((l) => /^HS/.test(l)).join('\n'))

    // The cabal manifest builds what the Makefile builds: the feature's
    // directories, the import closure of the selected modules, and the C.
    const cabal = cabalOf(out)
    deepStrictEqual(cabalField(cabal, 'hs-source-dirs'), ['src', 'src/feature/secrets',
      'src/feature/secrets/plugin', 'src/feature/secrets/sekreto/src',
      'src/feature/secrets/sekreto/plugins'],
    'haskell: the cabal manifest lacks the secrets source directories')
    const others = cabalField(cabal, 'other-modules')
    for (const mod of ['SecretsFeature', 'Sekreto', 'Providers', 'Host', 'Hashicorp', 'Boru',
      'Minivault', 'Httpjson', 'Tls', 'Subproc']) {
      ok(others.includes(mod), 'haskell: the cabal manifest does not build ' + mod)
    }
    for (const mod of ['Aws', 'Sigv4', 'Crypto', 'Secretspec', 'Gcpsecrets']) {
      ok(!others.includes(mod), 'haskell: the cabal manifest builds the unselected ' + mod)
    }
    deepStrictEqual(others.filter((mod) => !Object.keys(out).some((p) =>
      p.startsWith(F) && p.endsWith('/' + mod + '.hs'))), [],
    'haskell: the cabal manifest names a module the SDK does not ship')
    deepStrictEqual(cabalUnnamed(out, cabal), [], 'haskell: a module the cabal manifest does not name')
    deepStrictEqual([cabalField(cabal, 'c-sources'), cabalField(cabal, 'extra-libraries')],
      [[P + 'minivault.c', P + 'tls.c'].map((p) => p.replace(/^haskell\//, '')), ['ssl', 'crypto']],
      'haskell: the cabal manifest does not compile and link the selected groups\' C')
    deepStrictEqual(cabalDepends(cabal), ['base', 'containers', 'array', 'text', 'time',
      'bytestring', 'directory', 'filepath', 'process', 'unix'],
    'haskell: the cabal manifest does not depend on the packages the secrets modules import')

    deepStrictEqual(Object.keys(out).filter((p) => p.startsWith('haskell/') &&
      /\.gitkeep$|src\/feature\/README\.md$/.test(p)), [],
    'haskell: .gitkeep placeholders or the container README leaked into the SDK')

    // BUILT-INS ONLY: secrets on, no group. The feature, its suite and the
    // cores ship; nothing is imported or linked.
    const { files: bout } = await generateSecrets('main: kit: feature: secrets: { active: true }')
    const bfeature = bout[F + 'SecretsFeature.hs']
    ok(null != bfeature && !/^import qualified (Boru|Hashicorp|Minivault|Aws)$/m.test(bfeature) &&
      /^featurePlugins =\n  \[\n\n  \]$/m.test(bfeature),
      'haskell: built-ins only must import no plugin module and list no definition')
    ok(null != bout[P + 'Httpjson.hs'] && null == bout[P + 'Hashicorp.hs'],
      'haskell: built-ins only keeps the shared helpers and trims every kind')
    ok(null == bout[P + 'tls.c'] && null == bout[P + 'minivault.c'],
      'haskell: built-ins only must ship no C, since none is compiled')
    const bmk = bout['haskell/Makefile']
    ok(/^HSPATH \+= /m.test(bmk) && !/^HSLINK \+=/m.test(bmk),
      'haskell: built-ins only must take the include paths and link no C')
    const bcabal = cabalOf(bout)
    const bothers = cabalField(bcabal, 'other-modules')
    ok(bothers.includes('SecretsFeature') && bothers.includes('Sekreto') &&
      !bothers.includes('Tls') && !bothers.includes('Hashicorp') &&
      0 === cabalField(bcabal, 'c-sources').length,
    'haskell: built-ins only must build the feature and its cores, and no plugin or C')
    deepStrictEqual(cabalUnnamed(bout, bcabal), [], 'haskell: built-ins only leaves a module unnamed')

    // DECLARED AND OFF, and installed but off: nothing of the feature ships.
    const { files: off } = await generateSecrets('', true)
    const offclean = (files, label) => {
      deepStrictEqual(Object.keys(files).filter((p) =>
        /^haskell\/(src|test)\/feature\/secrets\//.test(p)), [],
      'haskell: ' + label + ' still ships the secrets container')
      const cfg = files['haskell/src/SdkConfig.hs']
      ok(null != cfg && !/SecretsFeature|"secrets"/.test(cfg),
        'haskell: ' + label + ' still registers the secrets feature in SdkConfig.hs')
      const m = files['haskell/Makefile']
      ok(null != m && !/^HSPATH \+=|^HSLINK \+=|#Secrets/m.test(m),
        'haskell: ' + label + ' still builds the secrets feature')
      const r = files['haskell/test/Runner.hs']
      ok(null != r && !/TSecrets|#Secrets/.test(r),
        'haskell: ' + label + ' still runs the secrets suite')
      const c = cabalOf(files)
      ok(!/secrets|other-modules|c-sources/.test(c),
        'haskell: ' + label + ' still names the secrets feature in the cabal manifest')
      deepStrictEqual(cabalDepends(c), ['base', 'containers', 'array', 'text', 'time'],
        'haskell: ' + label + ' still depends on a package only the secrets modules need')
    }
    offclean(off, 'an inactive model')
    offclean(plain, 'a model without the feature')
  })
})


// A generated source comment states its rule, and names no document a project
// may not have and no list of features a project may not carry.
describe('generated source comments', () => {
  test('no fragment, template or component cites the agent guide or lists the wrapping features', () => {
    const files = []
    const walk = (dir) => {
      for (const e of Fs.readdirSync(dir, { withFileTypes: true })) {
        const p = Path.join(dir, e.name)
        if (e.isDirectory()) walk(p)
        else files.push(p)
      }
    }
    walk(Path.join(PKG, '.sdk', 'tm'))
    walk(Path.join(PKG, '.sdk', 'src', 'cmp'))
    const found = []
    for (const file of files) {
      const src = Fs.readFileSync(file, 'utf8')
      if (src.includes('VENDORED:')) continue
      if (/AGENTS\.md|retry\/cache\/netsim|\(retry, timeout, ratelimit|no retry,\s+(?:--\s+|\/\/\s+)?ratelimit/.test(src)) {
        found.push(Path.relative(PKG, file))
      }
    }
    deepStrictEqual(found, [], 'sources that cite the agent guide or list the wrapping features')
  })
})


// Where the credential travels, read from the config's scheme at run time.
describe('credential placement in the templates', () => {
  const TM = Path.join(PKG, '.sdk', 'tm')

  test('dart: Basic is a header scheme, and the credential goes where its scheme places it', () => {
    const src = Fs.readFileSync(Path.join(TM, 'dart/lib/utility/PrepareAuthUtility.dart'), 'utf8')
    ok(src.includes("if ('basic' == vs.getprop(scheme, 'kind') && 'header' == where) {"),
      'dart: the Basic branch is not gated on the header placement')
    ok(src.includes('vs.setprop(spec.query, name, value)') &&
      src.includes("[...sentCookies(spec.headers, [name]), name + '=' + value]"),
    'dart: prepareAuth places no credential in the query or a cookie')
    ok(!/HEADER_auth|'authorization'/.test(src), 'dart: prepareAuth names the authorization header itself')

    const suite = Fs.readFileSync(Path.join(TM, 'dart/test/pipeline_test.dart'), 'utf8')
    ok(suite.includes("test('a key in the query goes under its name, in no header'"),
      'dart: the pipeline suite does not run its scheme under query placement')
  })

  test('lean: a templated base needs its variables, and Basic joins the user and the password in a header', () => {
    const util = Fs.readFileSync(Path.join(TM, 'lean/src/SdkUtility.lean'), 'utf8')
    ok(util.includes('def resolveOptions (config options : Value) (mode : String := "live") : SIO Resolved := do') &&
      util.includes("else if testmode then url := url.replace ph (\"test-\" ++ name)"),
    'lean: no server-variable rule in SdkUtility')
    ok(util.includes('if (← gpS scheme "kind") != "basic" || at\' != "header" then return some cred'),
      'lean: prepareAuth has no Basic branch gated on the header placement')
    const runtime = Fs.readFileSync(Path.join(TM, 'lean/src/SdkRuntime.lean'), 'utf8')
    ok(runtime.includes('SdkUtility.resolveOptions config options mode'),
      'lean: a client is constructed without resolving its options')

    const suite = Fs.readFileSync(Path.join(TM, 'lean/test/TPipeline.lean'), 'utf8')
    for (const name of ['resolveOptions: a live client refuses a server variable with no value',
      'prepareAuth: a query scheme sends the key under its name and no header']) {
      ok(suite.includes('"' + name + '"'), 'lean: the pipeline suite does not check ' + name)
    }
  })

  test('haskell: Basic joins the user and the password in a header, and the credential goes where its scheme places it', () => {
    const src = Fs.readFileSync(Path.join(TM, 'haskell/src/SdkRuntime.hs'), 'utf8')
    ok(src.includes('if "basic" /= kind || "header" /= at then pure (given cred)') &&
      src.includes('b64 = base64Encode (user ++ ":" ++ vstring pass)'),
    'haskell: prepareAuth has no Basic branch gated on the header placement')

    const suite = Fs.readFileSync(Path.join(TM, 'haskell/test/TPipeline.hs'), 'utf8')
    for (const name of ['prepare_auth.basic_sends_the_user_with_a_blank_password',
      'prepare_auth.query_placement_named_key_no_header',
      'prepare_auth.cookie_placement_keeps_other_cookies']) {
      ok(suite.includes('"' + name + '"'), 'haskell: the pipeline suite does not run ' + name)
    }
  })
})


// lean's clean defaults are the generated option table's, so they follow the
// model's clean records with no copy to hold in step.
describe('the clean defaults in the templates', () => {
  test('lean redacts by the defaults sdkgen\'s clean records declare', () => {
    const util = Fs.readFileSync(Path.join(PKG, '.sdk', 'tm', 'lean/src/SdkUtility.lean'), 'utf8')
    const defaults = util.slice(util.indexOf('def cleanDefaults '), util.indexOf('def normkey '))
    ok(defaults.includes('let e := SdkOption.entry ("clean." ++ key)') &&
      defaults.includes('SdkOption.dfltOf e'),
    'lean: the clean defaults are not read from the option table:\n' + defaults)
    ok(!/\("(?:keys|values|mask|hint|min)", \.(?:str "|num \d)/.test(util),
      'lean: a clean default is a copy held in the template')
  })
})


// The request-shaping utilities route a header, cookie or query argument the
// way sdkgen's bundled targets do (voxgig/sdkgen#327, #331, #28 here), checked
// on the templates as sdkgen's pathquery.test.ts checks its own.
describe('argument routing in the templates', () => {
  const TM = Path.join(PKG, '.sdk', 'tm')

  const ROUTING = {
    dart: {
      headers: ['dart/lib/utility/PrepareHeadersUtility.dart', 'dynamic prepareHeaders('],
      query: ['dart/lib/utility/PrepareQueryUtility.dart', 'dynamic prepareQuery('],
      body: ['dart/lib/utility/TransformRequestUtility.dart', 'dynamic transformRequest('],
    },
    haskell: {
      headers: ['haskell/src/SdkRuntime.hs', 'prepareHeadersUtil :: '],
      query: ['haskell/src/SdkRuntime.hs', 'prepareQueryUtil :: '],
      body: ['haskell/src/SdkRuntime.hs', 'transformRequestUtil :: '],
    },
    lean: {
      headers: ['lean/src/SdkUtility.lean', 'def prepareHeaders '],
      query: ['lean/src/SdkUtility.lean', 'def prepareQuery '],
      body: ['lean/src/SdkUtility.lean', 'def transformRequest '],
    },
  }

  // The definition's body, as far as the next few definitions.
  function body(lang, part) {
    const [rel, def] = ROUTING[lang][part]
    const src = Fs.readFileSync(Path.join(TM, rel), 'utf8')
    const at = src.indexOf(def)
    ok(-1 !== at, lang + ': no ' + part + ' definition in ' + rel)
    return src.slice(at, at + 3000)
  }

  const calls = (kind) => new RegExp('callArgs\\W{1,4}ctx\\W{1,4}[\'"]' + kind + '[\'"]')

  for (const lang of Object.keys(ROUTING)) {
    test(lang + ': prepareHeaders sends the header and cookie arguments and the media headers', () => {
      const src = body(lang, 'headers')
      ok(calls('header').test(src), lang + ': prepareHeaders reads no header arguments')
      ok(calls('cookie').test(src), lang + ': prepareHeaders reads no cookie arguments')
      ok(/cookiePair/.test(src) && /sentCookies/.test(src),
        lang + ': prepareHeaders does not pair the cookies or read the cookie header')
      ok(/mediaHeaders/.test(src), lang + ': prepareHeaders sets no media headers')
    })

    test(lang + ': prepareQuery keeps path, header and cookie arguments out, and sends a query argument under its orig', () => {
      const src = body(lang, 'query')
      for (const kind of ['params', 'header', 'cookie', 'query']) {
        ok(new RegExp('[\'"]' + kind + '[\'"]').test(src), lang + ': prepareQuery never reads args.' + kind)
      }
      ok(/\borig\b/.test(src), lang + ': prepareQuery never maps a query argument to its orig')
      ok(calls('query').test(src), lang + ': prepareQuery reads only the match')
    })

    test(lang + ': transformRequest builds the body without the routed arguments', () => {
      ok(/routedArgNames/.test(body(lang, 'body')), lang + ': transformRequest keeps the routed arguments')
    })
  }
})


describe('the test mock in the templates', () => {
  const TM = Path.join(PKG, '.sdk', 'tm')

  // Where each mock wraps a listed record under the key its transform reads.
  const WRAP = {
    dart: ['dart/lib/feature/test/TestFeature.dart', '<String, dynamic>{itemkey: item}'],
    fsharp: ['fsharp/feature/TestFeature.fs', 'Seq.map (fun record -> box (mapOf [ key, record ]))'],
    haskell: ['haskell/src/SdkFeatures.hs', 'jo [(k, i)]'],
    lean: ['lean/src/SdkRuntime.lean', 'newMap #[(key, item)]'],
  }

  for (const [lang, [rel, form]] of Object.entries(WRAP)) {
    test(lang + ': the test mock wraps each listed record under its key', () => {
      const src = Fs.readFileSync(Path.join(TM, rel), 'utf8')
      ok(src.includes(form), lang + ': the test mock answers wrapped list items bare (' + rel + ')')
    })
  }

  // Where each mock splits a `body.<path>` transform, so a GraphQL op's
  // `body.data.<field>` is answered in full.
  const SPLIT = {
    dart: ['dart/lib/feature/test/TestFeature.dart', "m.group(1)!.split('.').reversed"],
    fsharp: ['fsharp/feature/TestFeature.fs', "List.foldBack (fun name inner -> box (mapOf [ name, inner ])) " +
      "(List.ofArray (path.Split '.'))"],
    haskell: ['haskell/src/SdkFeatures.hs', "reverse (splitOnChar '.' inner)"],
    lean: ['lean/src/SdkRuntime.lean', '(inner.splitOn ".").foldrM'],
  }

  for (const [lang, [rel, form]] of Object.entries(SPLIT)) {
    test(lang + ': the test mock rebuilds every segment of a response path', () => {
      const src = Fs.readFileSync(Path.join(TM, rel), 'utf8')
      ok(src.includes(form), lang + ': the test mock no longer splits the response path on "." (' + rel + ')')
    })
  }

  test('every target the pack provides has its mock guarded', () => {
    deepStrictEqual(Object.keys(WRAP).sort(), [...TARGETS].sort())
    deepStrictEqual(Object.keys(SPLIT).sort(), [...TARGETS].sort())
  })
})


// Each struct corpus runner fails at run time on a validate group the corpus
// holds and its table leaves out; the three tables must also agree.
describe('the struct corpus runners in the templates', () => {
  const TM = Path.join(PKG, '.sdk', 'tm')

  const groups = (file, start, end, re) => {
    const src = Fs.readFileSync(Path.join(TM, file), 'utf8')
    const from = src.indexOf(start)
    ok(-1 < from, file + ': no validate group table')
    const body = src.slice(from, src.indexOf(end, from))
    return [...body.matchAll(re)].map((m) => m[1] + ':' + m[2].toLowerCase()).sort()
  }

  test('dart, haskell and lean run the same validate groups with the same null flags', () => {
    const dart = groups('dart/test/struct_test.dart', 'const _validateGroups = {', '};',
      /'(\w+)': (true|false)/g)
    const haskell = groups('haskell/test/StructCorpus.hs', 'validateGroups =', ']',
      /\("(\w+)", (True|False)\)/g)
    const lean = groups('lean/test/StructCorpus.lean', 'def validateGroups', ']',
      /\("(\w+)", (true|false)\)/g)
    ok(0 < dart.length, 'dart: the validate group table is empty')
    deepStrictEqual(haskell, dart, 'haskell and dart run different validate groups')
    deepStrictEqual(lean, dart, 'lean and dart run different validate groups')
  })
})


// Lean elaborates and compiles a definition as a unit, and the cost of a long
// `do` block grows faster than its length, so test cases live in definitions
// of their own that main calls.
test('no definition in the lean test templates is longer than 150 lines', () => {
  const LIMIT = 150
  const START = /^(?:@\[[^\]]*\]\s*)?(?:(?:private|protected|partial|unsafe)\s+)*(?:def|theorem|abbrev|instance|structure|inductive)\s+(\S+)/
  const BREAK = /^(?:\/-|--|namespace\b|end\b|open\b|section\b|set_option\b|import\b|#)/
  const root = Path.join(PKG, '.sdk', 'tm', 'lean', 'test')
  const files = Fs.readdirSync(root, { recursive: true })
    .filter((f) => f.endsWith('.lean') && !f.split(Path.sep).includes('vendor'))
  ok(files.includes('TFeature.lean'), 'lean: no test templates found under ' + root)
  const long = []
  for (const file of files) {
    const lines = Fs.readFileSync(Path.join(root, file), 'utf8').split('\n')
    let cur = null
    const close = (i) => {
      if (null == cur) return
      let end = i
      while (end > cur.at && '' === lines[end - 1].trim()) end--
      if (LIMIT < end - cur.at) long.push(Path.basename(file) + ' ' + cur.name)
      cur = null
    }
    lines.forEach((line, i) => {
      const m = line.match(START)
      if (m) { close(i); cur = { at: i, name: m[1] } }
      else if (BREAK.test(line)) close(i)
    })
    close(lines.length)
  }
  deepStrictEqual(long, [], 'lean: a test template definition is longer than ' + LIMIT + ' lines')
})
