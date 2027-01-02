// Fake toolchains and suites: the selection of a toolchain per SDK root is the
// subject here, not lean itself.

const { test, describe, before, after } = require('node:test')
const { ok, strictEqual, deepStrictEqual, match, rejects } = require('node:assert')

const Fs = require('node:fs')
const Os = require('node:os')
const Path = require('node:path')

const {
  run, install, toolchain, compare, leanRelease, generate, libcurl, FEATURES, MODELS, RECORD, SUITES,
  UNRAW_REASON,
} = require('./sdks')

const SET_MODELS = ['two-required', 'two-served', 'signing', 'signing-required', 'client', 'refresh', 'bound']
const SHAPE_MODELS = ['argued', 'acts', 'keyed']
const FILE_MODELS = ['codec', 'session']
const SIGNER_MODELS = ['signer', 'signer-required']


// No lake reports this, so a suite run with it never passes.
const FAILS = 'no release'

let tmp
let toolchains
let decoy

before(() => {
  tmp = Fs.mkdtempSync(Path.join(Os.tmpdir(), 'sdks-'))
  toolchains = Path.join(tmp, 'toolchains')
  for (const v of ['4.32.1', '4.33.0']) {
    fakeToolchain(Path.join(toolchains, leanRelease(v), 'bin'), v)
  }

  // On PATH ahead of everything: the lean a selection that ignored the pin
  // would run under.
  decoy = Path.join(tmp, 'decoy')
  fakeToolchain(decoy, '4.31.0')
  // `dart run` plays the suite of the SDK it is run in, or its example.
  Fs.writeFileSync(Path.join(decoy, 'dart'), '#!/bin/sh\n' +
    'case "$1 $2" in "run example/"*) exec sh program.sh;; "run "*) exec sh suite.sh;; esac\n' +
    'echo "Dart SDK version: 0.0.0 (fake)"\n', { mode: 0o755 })
  // `dotnet fsi` plays an example, and `make test` the suite.
  Fs.writeFileSync(Path.join(decoy, 'dotnet'), '#!/bin/sh\n' +
    '[ "$1" = fsi ] && exec sh program.sh\necho "0.0.0 (fake)"\n', { mode: 0o755 })
  fakeExe(Path.join(decoy, 'ghc'), 'fake ghc 0.0.0')
})

after(() => Fs.rmSync(tmp, { recursive: true, force: true }))


function fakeExe(file, line) {
  Fs.mkdirSync(Path.dirname(file), { recursive: true })
  Fs.writeFileSync(file, '#!/bin/sh\necho "' + line + '"\n', { mode: 0o755 })
}

// A C compiler that answers only the question the lean Makefile asks it.
function fakeCc(file, answer) {
  Fs.writeFileSync(file, '#!/bin/sh\nfor a; do last="$a"; done\n' +
    '[ "$last" = "-print-file-name=libcurl.so" ] && echo "' + answer + '"\n', { mode: 0o755 })
  return file
}

// A lean and a lake that only say which release they are.
function fakeToolchain(bin, version) {
  fakeExe(Path.join(bin, 'lean'), 'Lean (version ' + version + ', fake)')
  fakeExe(Path.join(bin, 'lake'), 'lake ' + version)
}

// An SDK root whose suite prints the lake it ran under, then a tally that
// passes, or passes only under the lake of `passUnder`.
// What lean's memory suite prints, in the shape sdks.js requires.
const MEMORY_LINES = [
  'memory: A: features #[retry, cache], 108 operations (12 failed, cache hits 13.000000, ' +
    'retries 42.000000): nodes +276, held by results 120, by the error on the options 156, ' +
    'by the client 0, by the arguments 0; funcs +0, modify +0, injections +0',
  'memory: A control without the scope: 108 operations: nodes +5076, held 276; funcs +1848, injections +132',
  "memory: B: 108 operations, each in a scope of the caller's: nodes 7388, funcs 2101, modify 0, " +
    'injections 151 -> nodes 7388, funcs 2101, modify 0, injections 151',
  'memory: C: with no feature, 108 operations grow the heap by 420, all held by results, errors and arguments (420)',
  ...['log', 'rbac', 'paging', 'cost', 'debug', 'audit', 'telemetry', 'netsim', 'retry'].map((name) =>
    'memory: C ' + name + ': N=108, +108 slots (exactly 108), funcs +0, injections +0'),
]

// What dart's feature suite prints of what a deadline ends.
const DEADLINE_LINES = [
  'timeout: 8 wait(s) ended at the deadline, 0 late report(s) or request(s)',
  'cost: 10 timed out request(s) charged 10 attempt(s) to their operation, 0 to _.direct',
]

// What F#'s suite prints of deadlines, of the corpus and of its pages' examples.
const FSHARP_LINES = [
  ...DEADLINE_LINES,
  'timeout: 10 abandoned attempt(s), 0 write(s) seen by the caller',
  ...['cache', 'cost', 'debug', 'metrics', 'netsim', 'paging', 'ratelimit', 'retry', 'streaming', 'telemetry',
    'timeout'].map((name) => 'feature.' + name + ': ran 3 of 4 case(s) against 2 operation(s)'),
  'examples: the root README.md: ran 3 of 3, 1 of them with a request of its own, and built 1 client(s)',
  'examples: fsharp/README.md: ran 25 of 25, 2 of them with a request of its own, and built 4 client(s)',
  'examples: fsharp/REFERENCE.md: ran 33 of 34, 0 of them with a request of its own, and built 2 client(s), ' +
    'and compiled 1 of an upload session',
]

// What a primary corpus prints for the two sections a run requires.
const PRIMARY_LINE = 'primary.makePoint: ran 22 of 22 case(s)'
const CLEAN_LINE = 'primary.clean: ran 4 of 4 case(s)'
const PRIMARY_LINES = [PRIMARY_LINE, CLEAN_LINE]

// What every suite's construction and secrets tests print once they pass.
const CONTRACT_LINES = [
  'construction: refused 6 value(s) given where a map is expected',
  'secrets: auth off with an unnamed exchange: 2 client(s) built',
]

// What the suites print of the changes in sdkgen 5.7.0 to 5.9.0, by target.
const COVERED_LINES = {
  dart: [
    'paging: 60 case(s) walked',
    'features: a client held 31 setting(s) of the model',
    'event stream: let go past 64 byte(s), at chunk 3 of 2000',
    'methods: HEAD, OPTIONS, PURGE went out as given, and TRACE was refused',
    'answers: 6 whole and 22 cut short, 0 misread',
    'numbers: 4 sent back in 16 place(s)',
    'plain: read 18 value(s)',
    'linked: 28 call(s) refused',
  ],
  fsharp: [
    'paging: 68 case(s) walked',
    'features: a client held 66 setting(s) of the model',
    'event stream: let go past 64 byte(s), at chunk 8 of 2000',
    'methods: HEAD, OPTIONS, PURGE went out as given, and TRACE was refused',
    'answers: 10 whole and 22 cut short, 0 misread',
    'numbers: 4 sent back in 20 place(s)',
    'plain: read 46 value(s)',
    'linked: 28 call(s) refused',
  ],
  haskell: [
    'paging: 60 case(s) walked',
    'features: a client held 31 setting(s) of the model',
    'methods: HEAD, OPTIONS, PURGE went out as given, and TRACE was refused',
    'numbers: 4 sent back in 32 place(s)',
  ],
  lean: [
    'paging: 60 case(s) walked',
    'features: a client held 31 setting(s) of the model',
    'event stream: let go past 64 byte(s), at chunk 7 of 2000',
    'numbers: 4 sent back in 32 place(s)',
  ],
}

function fakeSdk(name, pin, passUnder, memory = [...MEMORY_LINES, ...PRIMARY_LINES]) {
  const out = Path.join(tmp, name)
  for (const target of ['dart', 'fsharp', 'haskell', 'lean']) {
    Fs.mkdirSync(Path.join(out, target), { recursive: true })
  }
  const lean = Path.join(out, 'lean')
  Fs.writeFileSync(Path.join(lean, 'lean-toolchain'), pin + '\n')
  Fs.writeFileSync(Path.join(lean, 'suite.sh'), 'lake --version\n' +
    [...CONTRACT_LINES, ...COVERED_LINES.lean, ...memory].map((line) => "echo '" + line.replace(/'/g, "'\\''") + "'\n").join('') +
    (null == passUnder ?
    'echo "PASS 1  FAIL 0"\n' :
    'if [ "$(lake --version)" = "lake ' + passUnder + '" ]; then echo "PASS 1  FAIL 0"; ' +
    'else echo "PASS 0  FAIL 1"; fi\n'))
  Fs.writeFileSync(Path.join(lean, 'Makefile'), 'test:\n\t@sh suite.sh\n')
  return out
}

// An SDK root whose <target> suite prints the given lines, after what sdks.js
// requires of that target alone and the construction and secrets lines, then a
// tally that passes.
function suiteSdk(name, target, lines, contract = CONTRACT_LINES, alloc = ['SDK    ALLOC 20 MB a test'],
  own = 'fsharp' === target ? FSHARP_LINES : DEADLINE_LINES, covered = COVERED_LINES[target]) {
  const out = Path.join(tmp, name + '-' + target)
  const dir = Path.join(out, target)
  Fs.mkdirSync(dir, { recursive: true })
  Fs.writeFileSync(Path.join(dir, 'lean-toolchain'), 'leanprover/lean4:v4.32.1\n')
  Fs.writeFileSync(Path.join(dir, 'suite.sh'),
    [...('lean' === target ? MEMORY_LINES : []), ...('haskell' === target ? alloc : []),
      ...(['dart', 'fsharp'].includes(target) ? own : []), ...contract, ...covered, ...lines, 'PASS 3  FAIL 0']
      .map((line) => "echo '" + line.replace(/'/g, "'\\''") + "'\n").join(''))
  Fs.writeFileSync(Path.join(dir, 'Makefile'), 'test:\n\t@sh suite.sh\n')
  return out
}

async function refuse() {
  throw new Error('no network')
}

function env(extra) {
  const e = {
    ...process.env,
    PATH: decoy + Path.delimiter + process.env.PATH,
    LEAN_TOOLCHAINS: toolchains,
    ...extra,
  }
  for (const k of Object.keys(e)) if (null == e[k]) delete e[k]
  return e
}


describe('sdks.js runs a lean SDK under the release it pins', () => {

  test('each SDK root selects the release its own lean-toolchain names', async () => {
    const a = fakeSdk('a', 'leanprover/lean4:v4.32.1')
    const b = fakeSdk('b', 'leanprover/lean4:v4.33.0')

    const ra = await run('lean', a, env())
    const rb = await run('lean', b, env())

    strictEqual(ra.bin, Path.join(toolchains, leanRelease('4.32.1'), 'bin'))
    strictEqual(rb.bin, Path.join(toolchains, leanRelease('4.33.0'), 'bin'))

    match(ra.output, /^lake 4\.32\.1$/m, 'a ran under another lake')
    match(rb.output, /^lake 4\.33\.0$/m, 'b ran under another lake')
    ok(!ra.output.includes('4.31.0') && !rb.output.includes('4.31.0'),
      'the lake on PATH ran, not the pinned one')

    strictEqual(ra.note, null)
    match(ra.toolchain, /^Lean \(version 4\.32\.1, fake\) from .*, as lean-toolchain pins$/)
    match(rb.toolchain, /^Lean \(version 4\.33\.0, fake\) from .*, as lean-toolchain pins$/)
    deepStrictEqual(ra.tallies, [{ line: 'PASS 1  FAIL 0', pass: 1, fail: 0 }])
  })


  test('the lean on PATH serves when it is the pinned release', async () => {
    const a = fakeSdk('a-path', 'leanprover/lean4:v4.31.0')

    const r = await run('lean', a, env({ LEAN_TOOLCHAINS: null }))

    strictEqual(r.bin, null)
    match(r.output, /^lake 4\.31\.0$/m)
    match(r.toolchain, /^Lean \(version 4\.31\.0, fake\) from PATH, as lean-toolchain pins$/)
  })


  test('a lean that is not the pinned release is refused, naming both', async () => {
    const c = fakeSdk('c', 'leanprover/lean4:v4.34.0')

    await rejects(run('lean', c, env()),
      /pins leanprover\/lean4:v4\.34\.0 but the lean on PATH reports "Lean \(version 4\.31\.0, fake\)"/)

    const empty = Path.join(tmp, 'empty')
    Fs.mkdirSync(empty, { recursive: true })
    await rejects(run('lean', c, env({ LEAN_TOOLCHAINS: null, PATH: empty })),
      /lean: `lean` could not run from PATH/)
  })


  test('a release candidate pin is its own release', async () => {
    const rc = fakeSdk('rc', 'leanprover/lean4:v4.33.0-rc1')
    const final = fakeSdk('final', 'leanprover/lean4:v4.33.0')
    const rcFirst = (v) => env({
      PATH: Path.join(tmp, 'rc-' + v) + Path.delimiter + decoy + Path.delimiter + process.env.PATH,
      LEAN_TOOLCHAINS: null,
    })
    fakeToolchain(Path.join(tmp, 'rc-4.33.0-rc1'), '4.33.0-rc1')

    match((await run('lean', rc, rcFirst('4.33.0-rc1'))).toolchain, /^Lean \(version 4\.33\.0-rc1, fake\) from PATH/)
    await rejects(run('lean', final, rcFirst('4.33.0-rc1')), /pins leanprover\/lean4:v4\.33\.0 but the lean on PATH reports "Lean \(version 4\.33\.0-rc1, fake\)"/)
  })


  test('a lean-toolchain that names no release is refused', async () => {
    const d = fakeSdk('d', 'stable')

    await rejects(run('lean', d, env()), /unexpected toolchain "stable"/)
  })


  test('install fetches only a release that is absent', async () => {
    const fetched = []
    const download = async (version, release, dir) => {
      fetched.push([version, release, dir])
      fakeToolchain(Path.join(dir, release, 'bin'), version)
    }

    const a = fakeSdk('a-install', 'leanprover/lean4:v4.32.1')
    strictEqual(await install('lean', a, env(), download),
      Path.join(toolchains, leanRelease('4.32.1'), 'bin'))
    deepStrictEqual(fetched, [])

    const e = fakeSdk('e', 'leanprover/lean4:v4.35.0')
    strictEqual(await install('lean', e, env(), download),
      Path.join(toolchains, leanRelease('4.35.0'), 'bin'))
    deepStrictEqual(fetched, [['4.35.0', leanRelease('4.35.0'), toolchains]])

    const r = await run('lean', e, env())
    match(r.output, /^lake 4\.35\.0$/m)

    await rejects(install('lean', e, env({ LEAN_TOOLCHAINS: null }), download),
      /set LEAN_TOOLCHAINS/)
  })


  test('dart, F# and haskell pin nothing, so install has nothing to fetch', async () => {
    const f = fakeSdk('f', 'leanprover/lean4:v4.32.1')

    strictEqual(await install('dart', f, env()), null)
    strictEqual(await install('fsharp', f, env()), null)
    strictEqual(await install('haskell', f, env()), null)

    strictEqual((await toolchain('dart', f, env())).describe,
      'Dart SDK version: 0.0.0 (fake) from PATH')
    strictEqual((await toolchain('fsharp', f, env())).describe, '0.0.0 (fake) from PATH')
    strictEqual((await toolchain('haskell', f, env())).describe,
      'fake ghc 0.0.0 from PATH')
  })


  test('the base branch SDK runs under its own pin, not the change\'s', async () => {
    const pr = Path.join(toolchains, leanRelease('4.33.0'), 'bin')
    const head = fakeSdk('head', 'leanprover/lean4:v4.33.0', FAILS)
    const base = fakeSdk('base', 'leanprover/lean4:v4.32.1', '4.32.1')
    const prFirst = env({ PATH: pr + Path.delimiter + decoy + Path.delimiter + process.env.PATH })

    await rejects(run('lean', head, prFirst), /a suite ran nothing or failed/)

    const v = await compare('lean', head, base, 'main', prFirst, refuse)

    strictEqual(v.level, 'error', v.message)
    match(v.message, /^the lean SDK passes on main under Lean \(version 4\.32\.1, fake\) from .*lean-4\.32\.1-[^ ]*, as lean-toolchain pins, so this change breaks it under Lean \(version 4\.33\.0, fake\) from .*lean-4\.33\.0-/)
  })


  test('a base branch SDK failing under its own pin fails as well, naming both', async () => {
    const head = fakeSdk('head-2', 'leanprover/lean4:v4.33.0', FAILS)
    const base = fakeSdk('base-2', 'leanprover/lean4:v4.32.1', FAILS)

    const v = await compare('lean', head, base, 'main', env(), refuse)

    strictEqual(v.level, 'warning', v.message)
    match(v.message, /^the lean SDK fails on main as well, under Lean \(version 4\.32\.1, fake\) from .*; this change ran under Lean \(version 4\.33\.0, fake\) from /)
  })


  test('the base branch pin is installed for its own run', async () => {
    const fetched = []
    const download = async (version, release, dir) => {
      fetched.push(version)
      fakeToolchain(Path.join(dir, release, 'bin'), version)
    }
    const head = fakeSdk('head-3', 'leanprover/lean4:v4.32.1', FAILS)
    const base = fakeSdk('base-3', 'leanprover/lean4:v4.36.0', '4.36.0')

    const v = await compare('lean', head, base, 'main', env(), download)

    deepStrictEqual(fetched, ['4.36.0'])
    strictEqual(v.level, 'error', v.message)
    match(v.message, /passes on main under Lean \(version 4\.36\.0, fake\)/)
    match(v.message, /breaks it under Lean \(version 4\.32\.1, fake\)/)
  })


  test('a base branch pin that does not install gives no verdict', async () => {
    const head = fakeSdk('head-4', 'leanprover/lean4:v4.32.1', FAILS)
    const base = fakeSdk('base-4', 'leanprover/lean4:v4.37.0', '4.37.0')

    const v = await compare('lean', head, base, 'main', env(), refuse)

    strictEqual(v.level, 'warning', v.message)
    match(v.message, /^no verdict: the toolchain the lean SDK on main pins did not install \(no network\); this change ran under Lean \(version 4\.32\.1, fake\)/)
  })


  test('a base branch that has no such target gives no verdict', async () => {
    const head = suiteSdk('new-head', 'fsharp', [])
    const base = suiteSdk('new-base', 'haskell', PRIMARY_LINES)

    const v = await compare('fsharp', head, base, 'main', env(), refuse)

    strictEqual(v.level, 'warning', v.message)
    strictEqual(v.message, 'no verdict: main has no fsharp SDK; this change ran under 0.0.0 (fake) from PATH')
  })


  test('an unknown target is refused', async () => {
    await rejects(run('ocaml', tmp, env()), /unknown target: ocaml/)
    await rejects(install('ocaml', tmp, env()), /unknown target: ocaml/)
    await rejects(toolchain('ocaml', tmp, env()), /unknown target: ocaml/)
  })
})


describe('sdks.js builds lean\'s secrets plugin groups only where libcurl is', () => {

  test('libcurl is where the C compiler names it, and nowhere when it names no file', () => {
    const found = fakeCc(Path.join(tmp, 'cc-found'), '/usr/lib/x86_64-linux-gnu/libcurl.so')
    const none = fakeCc(Path.join(tmp, 'cc-none'), 'libcurl.so')

    strictEqual(libcurl(env({ CC: found })), '/usr/lib/x86_64-linux-gnu/libcurl.so')
    strictEqual(libcurl(env({ CC: found + ' -m64' })), '/usr/lib/x86_64-linux-gnu/libcurl.so')
    strictEqual(libcurl(env({ CC: none })), null)
    strictEqual(libcurl(env({ CC: Path.join(tmp, 'no-such-cc') })), null)
  })


  test('SDKS_LIBCURL=required refuses to generate without libcurl, before writing anything', async () => {
    const none = fakeCc(Path.join(tmp, 'cc-none-2'), 'libcurl.so')
    const out = Path.join(tmp, 'never')

    await rejects(generate(out, env({ CC: none, SDKS_LIBCURL: 'required', CREATE_SDKGEN: tmp })),
      /^Error: lean: SDKS_LIBCURL=required, but there are no libcurl development files here/)
    ok(!Fs.existsSync(out), 'a refused generate wrote ' + out)
  })


  test('run reports a target generated without its plugin groups, and why', async () => {
    const a = fakeSdk('a-without', 'leanprover/lean4:v4.32.1')
    Fs.mkdirSync(Path.join(a, '.sdk'), { recursive: true })
    Fs.writeFileSync(Path.join(a, RECORD), JSON.stringify({ without: { lean: 'no libcurl here' } }))

    const r = await run('lean', a, env())

    strictEqual(r.note, 'lean: built without its secrets plugin groups, so their vendored ' +
      'sources were not compiled: no libcurl here')
    deepStrictEqual(r.tallies, [{ line: 'PASS 1  FAIL 0', pass: 1, fail: 0 }])

    Fs.writeFileSync(Path.join(a, RECORD), JSON.stringify({ without: {} }))
    strictEqual((await run('lean', a, env())).note, null)
  })
})


describe('sdks.js requires the lines lean\'s memory suite prints', () => {

  test('a lean run that prints every memory line passes', async () => {
    strictEqual((await run('lean', fakeSdk('memory-all', 'leanprover/lean4:v4.32.1'), env())).note, null)
  })

  test('a lean run missing a part fails, naming the line it wanted', async () => {
    for (const drop of [0, 1, 2, 3, 11]) {
      const out = fakeSdk('memory-short-' + drop, 'leanprover/lean4:v4.32.1', undefined,
        MEMORY_LINES.filter((_, i) => i !== drop))
      await rejects(run('lean', out, env()), /^Error: lean: the suite printed no line matching \^memory: /)
    }
  })

  test('part B fails where the sizes after differ from the warmed-up ones', async () => {
    const out = fakeSdk('memory-b-grew', 'leanprover/lean4:v4.32.1', undefined,
      MEMORY_LINES.map((line) => line.replace('-> nodes 7388', '-> nodes 7389')))
    await rejects(run('lean', out, env()), /no line matching \^memory: B:/)
  })

  test('part A fails where the client keeps a node', async () => {
    const out = fakeSdk('memory-a-kept', 'leanprover/lean4:v4.32.1', undefined,
      MEMORY_LINES.map((line) => line.replace('by the client 0', 'by the client 1')))
    await rejects(run('lean', out, env()), /no line matching \^memory: A: /)
  })

  test('a base branch run is held to none of them', async () => {
    strictEqual((await run('lean', fakeSdk('memory-base', 'leanprover/lean4:v4.32.1', undefined, []),
      env(), false)).note, null)
  })

  test('a record naming fewer features asks only for the lines of those it names', async () => {
    const recorded = (name, features, lines) => {
      const out = fakeSdk(name, 'leanprover/lean4:v4.32.1', undefined, [...lines, ...PRIMARY_LINES])
      Fs.mkdirSync(Path.join(out, '.sdk'), { recursive: true })
      Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ features }))
      return out
    }
    const few = ['debug', 'paging', 'retry']
    const unrecorded = (line) => !/^memory: C (log|rbac|cost|audit|telemetry|netsim):/.test(line)
    const nocache = MEMORY_LINES.map((line) => line.replace('cache hits 13.000000', 'cache hits 0.000000'))

    strictEqual((await run('lean', recorded('memory-few', few, nocache.filter(unrecorded)),
      env())).note, null)
    await rejects(run('lean', recorded('memory-few-hit', few, MEMORY_LINES.filter(unrecorded)), env()),
      /no line matching \^memory: A: /)
    await rejects(run('lean', recorded('memory-all-short', FEATURES, MEMORY_LINES.filter(unrecorded)),
      env()), /no line matching \^memory: C log: /)
  })
})


describe('sdks.js requires the lines a keyless construction test and a clean sweep print', () => {

  function keylessSdk(name, keyless, printed, swept) {
    const out = fakeSdk(name, 'leanprover/lean4:v4.32.1')
    Fs.mkdirSync(Path.dirname(Path.join(out, RECORD)), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD),
      JSON.stringify({ model: 'open', keyless, swept, without: {} }))
    Fs.appendFileSync(Path.join(out, 'lean', 'suite.sh'),
      printed.map((line) => 'echo "' + line + '"\n').join(''))
    return out
  }

  test('a run missing a line its record names fails, naming the line', async () => {
    const out = keylessSdk('keyless-short', ['keyless: one', 'keyless: two'], ['keyless: one'])
    await rejects(run('lean', out, env()),
      /lean: the keyless construction test did not print "keyless: two"$/)
  })

  test('a run printing every line passes, and a base branch run is held to none', async () => {
    const all = keylessSdk('keyless-all', ['keyless: one', 'keyless: two'],
      ['keyless: two', 'keyless: one'])
    strictEqual((await run('lean', all, env())).note, null)

    const none = keylessSdk('keyless-none', ['keyless: one'], [])
    strictEqual((await run('lean', none, env(), false)).note, null)
  })

  test('a run missing a clean sweep line its record names fails, naming the sweep', async () => {
    const swept = ['content', 'response']
    const leaked = keylessSdk('swept-leaked', [], [
      'clean: content swept 9 surface(s), 2 leak(s)',
      'clean: response swept 12 surface(s), 0 leak(s)',
    ], swept)
    await rejects(run('lean', leaked, env()),
      /lean: the clean sweep did not print "clean: content swept N surface\(s\), 0 leak\(s\)"$/)

    const skipped = keylessSdk('swept-skipped', [], [
      'clean: content swept 9 surface(s), 0 leak(s)',
      'clean: response swept 0 surface(s), 0 leak(s)',
    ], swept)
    await rejects(run('lean', skipped, env()), /did not print "clean: response swept N/)

    const both = keylessSdk('swept-both', [], [
      'clean: response swept 12 surface(s), 0 leak(s)',
      'clean: content swept 9 surface(s), 0 leak(s)',
    ], swept)
    strictEqual((await run('lean', both, env())).note, null)

    const base = keylessSdk('swept-base', [], [], swept)
    strictEqual((await run('lean', base, env(), false)).note, null)
  })

  test('only the models that require the credential refuse a keyless client', () => {
    deepStrictEqual(Object.keys(MODELS),
      ['open', 'required', 'public', 'pair', 'basic', 'query', 'cookie', 'moved', 'few', 'bare', 'graphql',
        ...SET_MODELS, ...SHAPE_MODELS, ...FILE_MODELS, ...SIGNER_MODELS])
    ok(!MODELS.open.auth.includes('required'))
    ok(MODELS.moved.auth.startsWith(MODELS.open.auth))
    ok(!MODELS.moved.keyless.some((line) => line.startsWith('keyless: refused')))
    ok(!MODELS.basic.auth.includes('required'))
    strictEqual(MODELS.public.auth, '')
    match(MODELS.required.auth, /\brequired: true\b/)
    match(MODELS.pair.auth, /\bbasic: true\b.*\brequired: true\b/)
    ok(MODELS.open.keyless.includes('keyless: sent 1 request, no credential'))
    ok(MODELS.required.keyless.includes('keyless: refused without apikey'))
    ok(MODELS.pair.keyless.includes('keyless: refused without username, password'))
    ok(!MODELS.open.keyless.some((line) => line.includes('refused')))
    ok(MODELS.public.keyless.includes('keyless: sent 1 request, no credential'))
    ok(!MODELS.public.keyless.some((line) => /refused|^keyed/.test(line)))
    ok(!MODELS.basic.keyless.some((line) => line.includes('refused')))
    for (const name of ['query', 'cookie']) {
      ok(!MODELS[name].auth.includes('required'), name)
      ok(!MODELS[name].keyless.some((line) => line.startsWith('keyless: refused')), name)
    }
  })

  test('a model that requires an option names the clients its construction test judged', () => {
    const asks = Object.keys(MODELS).filter((name) => (MODELS[name].option || '').includes('required: true'))
    deepStrictEqual(asks, ['cookie', 'moved'])
    for (const name of Object.keys(MODELS)) {
      strictEqual(MODELS[name].keyless.some((line) => line.startsWith('required: refused ')),
        asks.includes(name), name)
    }
  })

  test('a model names where its secrets suite re-places a refreshed token', () => {
    const placed = (name) => /\bin: '(query|cookie)'/.exec(MODELS[name].auth)?.[1] ?? 'header'
    deepStrictEqual(['query', 'cookie'].map(placed), ['query', 'cookie'])
    for (const name of Object.keys(MODELS).filter((n) => !MODELS[n].sets && 'bare' !== n)) {
      const line = 'secrets: re-placed 1 refreshed token(s) in the ' + placed(name) +
        ' as prepareAuth places one'
      strictEqual(MODELS[name].keyless.includes(line), '' !== MODELS[name].auth, name)
    }
  })

  test('a model names the 401 its construction test reads, where it declares a credential', () => {
    for (const name of ['open', 'required', 'pair', 'basic', 'query']) {
      ok(MODELS[name].keyless.includes('keyless: 401 with auth off says so'), name)
    }
    ok(MODELS.open.keyless.includes('keyless: 401 names token'))
    ok(MODELS.basic.keyless.includes('keyless: 401 with password set names username'))
    ok(MODELS.public.keyless.includes('keyless: 401 names no option'))
    ok(!MODELS.public.keyless.some((line) => line.startsWith('secrets:')))
    ok(MODELS.query.keyless.includes('keyless: 401 names apikey'))
    ok(MODELS.cookie.keyless.includes('keyless: 401 names no option'))
  })

  test('few is open with fewer features, among them none of proxy, cost and audit, and starts secrets', () => {
    strictEqual(MODELS.few.auth, MODELS.open.auth +
      'main: kit: feature: secrets: config: options: active: true\n')
    deepStrictEqual(Object.keys(MODELS).filter((name) => 'secrets' === MODELS[name].started), ['few'])
    deepStrictEqual(MODELS.few.keyless, MODELS.open.keyless.filter((line) =>
      !/^(keyless: (sent|401)|renamed:)/.test(line)))
    ok(MODELS.few.features.every((name) => FEATURES.includes(name)))
    ok(MODELS.few.features.length < FEATURES.length)
    for (const name of ['proxy', 'cost', 'audit', 'cache']) ok(!MODELS.few.features.includes(name), name)
    ok(MODELS.few.features.includes('secrets'))
    for (const name of Object.keys(MODELS).filter((n) => !['few', 'bare', ...SET_MODELS].includes(n))) {
      strictEqual(MODELS[name].features, undefined, name)
    }
  })

  test('bare is open with no feature beside test', () => {
    strictEqual(MODELS.bare.auth, MODELS.open.auth)
    deepStrictEqual(MODELS.bare.features, [])
    deepStrictEqual(MODELS.bare.keyless, MODELS.open.keyless.filter((line) => !line.startsWith('secrets: ')))
  })

  test('moved moves the switch of a feature that has a required option, and of one that has none', () => {
    const { auth, option } = MODELS.moved
    for (const [name, asks] of [['retry', true], ['audit', false]]) {
      match(auth, new RegExp("'feature\\." + name + "\\.active': \\{ path: '(?!feature\\.)"), name)
      strictEqual(option.includes("'feature." + name + '.'), asks, name)
    }
  })

  test('a model that starts secrets must skip its keyless cases for it, and run none', async () => {
    const why = 'keyless: skipped, the secrets feature resolves the credential'
    const skips = ['skip: construction > keyless (' + why + ')', 'SKIP construction.keyless_401: ' + why]
    const started = (name, printed) => {
      const out = keylessSdk('started-' + name, [], printed)
      const file = Path.join(out, RECORD)
      Fs.writeFileSync(file, JSON.stringify({ ...JSON.parse(Fs.readFileSync(file, 'utf8')), started: 'secrets' }))
      return out
    }

    strictEqual((await run('lean', started('both', skips), env())).note, null)
    await rejects(run('lean', started('one', skips.slice(0, 1)), env()),
      /lean: 1 keyless case\(s\) skipped saying "keyless: skipped, the secrets feature .*", where at least 2 must$/)
    for (const line of ['keyless: sent 1 request, no credential', 'keyless: refused without token',
      'keyless: 401 names token']) {
      const out = started('ran-' + line.split(' ')[1], [...skips, line])
      await rejects(run('lean', out, env()), {
        message: 'lean: a keyless case ran though its clients start the secrets feature: ' +
          JSON.stringify(line),
      })
      strictEqual((await run('lean', out, env(), false)).note, null)
    }
  })

  test('a model that counts what the client\'s options set needs the count of the call\'s, all kept', async () => {
    const client = "secrets: the client's query sent on 10 request(s), replaced on 8"
    const kept = (n, of, place = 'query') =>
      "secrets: the call's own " + place + ' kept on ' + n + ' of ' + of + ' request(s)'

    strictEqual((await run('lean', keylessSdk('own-all', [client], [client, kept(8, 8)]), env())).note, null)
    for (const [name, printed] of [
      ['own-lost', [client, kept(7, 8)]], ['own-none', [client, kept(0, 0)]], ['own-silent', [client]],
      ['own-elsewhere', [client, kept(8, 8, 'header')]],
    ]) {
      await rejects(run('lean', keylessSdk(name, [client], printed), env()),
        /lean: the suite printed no line matching \^secrets: the call's own query kept on /)
    }
    strictEqual((await run('lean', keylessSdk('own-uncounted', [], [kept(0, 0)]), env())).note, null)
  })

  test('a model names where its credential goes in each line that counts the caller\'s own', () => {
    const place = (auth) => '' === auth ? 'credential' : /\bin: '(query|cookie)'/.exec(auth)?.[1] ?? 'header'
    for (const name of Object.keys(MODELS).filter((n) => !MODELS[n].sets)) {
      const named = MODELS[name].keyless.flatMap((line) =>
        /(?:with the caller's own|the caller's|the client's) (\w+)/.exec(line)?.[1] ?? [])
      ok(0 < named.length, name)
      deepStrictEqual([...new Set(named)], [place(MODELS[name].auth)], name)
    }
  })

  test('the set models are sdkgen\'s, each generating the secrets feature alone', () => {
    deepStrictEqual(Object.keys(MODELS).filter((n) => MODELS[n].sets), [...SET_MODELS, ...SIGNER_MODELS])
    for (const name of SET_MODELS) {
      deepStrictEqual(MODELS[name].features, ['secrets'], name)
      match(MODELS[name].auth, /^main: kit: config: auth: (active: true|\{\n {2}active: true)$/m, name)
      ok(MODELS[name].keyless.length > 0, name)
    }
    deepStrictEqual(SET_MODELS.filter((n) => MODELS[n].unraw), ['signing', 'signing-required'])
    for (const name of ['two-required', 'signing-required']) {
      match(MODELS[name].auth, /^main: kit: config: auth: required: true$/m, name)
    }
    for (const name of ['two-served', 'signing', 'client', 'refresh', 'bound']) {
      ok(!MODELS[name].auth.includes('required'), name)
    }
    ok(MODELS['two-served'].auth.startsWith(MODELS['two-required'].auth.replace(/^.*required: true\n/m, '')))
    ok(MODELS['signing-required'].auth.startsWith(MODELS.signing.auth))
    match(MODELS.client.auth, /grant: 'client_credentials'/)
    match(MODELS.refresh.auth, /grant: 'refresh_token'/)
    match(MODELS.bound.auth, /bind: \{ plain: .*one: \{ key: 'key\.one' \}, two: \{ key: 'key_one' \}/)
    ok(MODELS['two-required'].keyless.includes('keyless: refused without token'))
  })

  test('the signer models are the signing ones with every feature, and count its set', () => {
    for (const name of SIGNER_MODELS) {
      const signing = MODELS[name.replace('signer', 'signing')]
      strictEqual(MODELS[name].auth, signing.auth, name)
      strictEqual(MODELS[name].features, undefined, name)
      ok(MODELS[name].unraw, name)
      ok(MODELS[name].keyless.some((line) => line.startsWith('secrets: signed 3 request(s)')), name)
      ok(!signing.keyless.some((line) => line.startsWith('secrets: signed')), name)
    }
    ok(FEATURES.includes('hmac'))
  })

  test('generate refuses a model it does not know, before writing anything', async () => {
    const out = Path.join(tmp, 'unknown-model')
    await rejects(generate(out, env(), 'closed'),
      /unknown model: closed \(the models are open, required, public, pair, basic, query, cookie, moved, few, bare, graphql, two-required, two-served, signing, signing-required, client, refresh, bound, argued, acts, keyed, codec, session, signer, signer-required\)/)
    ok(!Fs.existsSync(out))
  })
})


describe('sdks.js reads the line each primary corpus section prints', () => {
  const URL_LINE = 'primary.makeUrl: ran 6 of 6 case(s)'

  for (const target of ['dart', 'fsharp', 'haskell', 'lean']) {

    test(target + ' passes where each section ran every case it declares', async () => {
      const out = suiteSdk('corpus-ran', target, [URL_LINE, ...PRIMARY_LINES])
      strictEqual((await run(target, out, env())).tallies.length, 1)
    })

    test(target + ' fails where a section ran other than the cases it declares', async () => {
      for (const [name, line] of [
        ['corpus-short', 'primary.makePoint: ran 20 of 22 case(s)'],
        ['corpus-none', 'primary.makePoint: ran 0 of 0 case(s)'],
        ['corpus-other', 'primary.makeUrl: ran 5 of 6 case(s)'],
      ]) {
        const other = line.includes('makeUrl') ? PRIMARY_LINE : URL_LINE
        await rejects(run(target, suiteSdk(name, target, [other, line]), env()), {
          message: target + ': a primary corpus section ran other than the cases it declares: ' +
            JSON.stringify(line),
        })
      }
    })

    test(target + ' fails without the makePoint and clean lines, unless it is a base branch\'s', async () => {
      const line = (name) => '"primary.' + name + ': ran N of M case(s)"'
      for (const [name, lines, missing] of [
        ['corpus-silent', [], line('makePoint') + ' or ' + line('clean')],
        ['corpus-skipped', [URL_LINE, CLEAN_LINE], line('makePoint')],
        ['corpus-unclean', [URL_LINE, PRIMARY_LINE], line('clean')],
      ]) {
        const out = suiteSdk(name, target, lines)
        await rejects(run(target, out, env()), {
          message: target + ': the suite printed no ' + missing + ' line',
        })
        strictEqual((await run(target, out, env(), false)).tallies.length, 1)
      }
    })
  }
})


describe('sdks.js holds a set model\'s suites to the skips sdkgen\'s set lanes allow', () => {
  const PREPARE_LINE = 'primary.prepareAuth: ran 4 of 4 case(s)'
  const SET_SKIPPED = {
    dart: 'skip: secrets sets > several schemes (every set of this SDK holds one scheme)',
    fsharp: 'skip: secrets: sets: Basic alone (no set of this SDK sends HTTP Basic alone)',
    haskell: 'skip: secrets sets: Basic alone (no set of this SDK sends HTTP Basic alone)',
    lean: 'skip: secrets sets: signs alone (no set of this SDK signs alone with the hmac feature generated)',
  }
  const UNRAW_SKIPPED = {
    dart: 'skip: PrimaryUtility > auth-basic (' + UNRAW_REASON + ')',
    fsharp: 'skip: primary utility: prepareAuth (' + UNRAW_REASON + ')',
    haskell: 'skip: prepareAuth (' + UNRAW_REASON + ')',
    lean: 'skip: prepareAuth (' + UNRAW_REASON + ')',
  }

  function setSdk(name, target, rec, lines) {
    const out = suiteSdk(name, target, [...PRIMARY_LINES, ...lines])
    Fs.mkdirSync(Path.dirname(Path.join(out, RECORD)), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ keyless: [], without: {}, ...rec }))
    return out
  }

  for (const target of ['dart', 'fsharp', 'haskell', 'lean']) {

    test(target + ' passes a set model whose secrets tests skip only for a set the SDK lacks', async () => {
      const out = setSdk('set-ok', target, { sets: true }, [PREPARE_LINE, SET_SKIPPED[target]])
      strictEqual((await run(target, out, env())).note, null)
    })

    test(target + ' fails a set model whose secrets tests skip for any other reason, naming the line',
      async () => {
        const line = 'skip: secrets with auth on (this SDK places no key)'
        const out = setSdk('set-skip', target, { sets: true }, [PREPARE_LINE, SET_SKIPPED[target], line])
        await rejects(run(target, out, env()), {
          message: target + ': secrets tests were skipped with auth on: ' + JSON.stringify(line),
        })
        strictEqual((await run(target, setSdk('unset-skip', target, {}, [line]), env())).note, null)
      })

    test(target + ' requires the prepareAuth section of a set model, or its UNRAW skip where unraw',
      async () => {
        await rejects(run(target, setSdk('set-noprep', target, { sets: true }, []), env()), {
          message: target + ': the suite printed no "primary.prepareAuth: ran N of M case(s)" line',
        })
        await rejects(run(target, setSdk('set-unraw-ran', target, { sets: true },
          [PREPARE_LINE, UNRAW_SKIPPED[target]]), env()), {
          message: target + ': the primary corpus skipped prepareAuth saying "' + UNRAW_REASON + '"',
        })

        const unraw = setSdk('set-unraw', target, { sets: true, unraw: true }, [UNRAW_SKIPPED[target]])
        strictEqual((await run(target, unraw, env())).note, null)
        await rejects(run(target, setSdk('set-unraw-none', target, { sets: true, unraw: true },
          [PREPARE_LINE]), env()), {
          message: target + ': the primary corpus did not skip prepareAuth saying "' + UNRAW_REASON + '"',
        })
        const other = 'skip: prepareAuth (this SDK\'s config declares no auth, so it places no credential)'
        await rejects(run(target, setSdk('set-unraw-other', target, { sets: true, unraw: true }, [other]),
          env()), /the primary corpus did not skip prepareAuth/)
      })
  }

  test('lean\'s own query-or-cookie case may skip under a header scheme, and only lean\'s', async () => {
    const line = "skip: secrets in the query or a cookie (this SDK's scheme places its credential in the header)"
    strictEqual((await run('lean', setSdk('set-lean-place', 'lean', { sets: true }, [PREPARE_LINE, line]),
      env())).note, null)
    await rejects(run('haskell', setSdk('set-hs-place', 'haskell', { sets: true }, [PREPARE_LINE, line]),
      env()), /secrets tests were skipped with auth on/)
  })
})


describe('sdks.js requires the lines the map refusal and an unnamed exchange print', () => {
  const [MAP_LINE, UNNAMED_LINE] = CONTRACT_LINES

  for (const target of ['dart', 'fsharp', 'haskell', 'lean']) {

    test(target + ' passes where both print, and a base branch run is held to neither', async () => {
      strictEqual((await run(target, suiteSdk('contract-all', target, PRIMARY_LINES), env()))
        .tallies.length, 1)
      strictEqual((await run(target, suiteSdk('contract-base', target, PRIMARY_LINES, []), env(),
        false)).tallies.length, 1)
    })

    test(target + ' fails where either is missing, or counts other than its test does', async () => {
      for (const [name, contract, wanted] of [
        ['contract-no-map', [UNNAMED_LINE], 'construction: refused'],
        ['contract-none-refused', [MAP_LINE.replace('6', '0'), UNNAMED_LINE], 'construction: refused'],
        ['contract-no-unnamed', [MAP_LINE], 'secrets: auth off with an unnamed exchange'],
        ['contract-one-built', [MAP_LINE, UNNAMED_LINE.replace('2', '1')],
          'secrets: auth off with an unnamed exchange'],
      ]) {
        await rejects(run(target, suiteSdk(name, target, PRIMARY_LINES, contract), env()),
          new RegExp('^Error: ' + target + ': the suite printed no line matching \\^' + wanted))
      }
    })
  }

  test('a record without the secrets feature asks for the map refusal alone', async () => {
    const out = suiteSdk('contract-nosecrets', 'haskell', PRIMARY_LINES, [MAP_LINE])
    Fs.mkdirSync(Path.join(out, '.sdk'), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ features: ['retry'] }))
    strictEqual((await run('haskell', out, env())).tallies.length, 1)

    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ features: ['retry', 'secrets'] }))
    await rejects(run('haskell', out, env()),
      /no line matching \^secrets: auth off with an unnamed exchange/)
  })
})


describe('sdks.js requires the lines of what sdkgen 5.7.0 and 5.8.0 changed', () => {

  for (const target of ['dart', 'fsharp', 'haskell', 'lean']) {
    test(target + ' fails without any one of them, unless it is a base branch\'s', async () => {
      const all = COVERED_LINES[target]
      for (const [i, line] of all.entries()) {
        const out = suiteSdk('covered-' + i, target, PRIMARY_LINES, undefined, undefined, undefined,
          all.filter((other) => line !== other))
        await rejects(run(target, out, env()),
          new RegExp('^Error: ' + target + ': the suite printed no line matching \\^' + line.slice(0, 8)))
        strictEqual((await run(target, out, env(), false)).tallies.length, 1)
      }
    })
  }

  test('a record without paging asks for no table', async () => {
    const lines = COVERED_LINES.dart.filter((line) => !line.startsWith('paging'))
    const out = suiteSdk('covered-nopaging', 'dart', PRIMARY_LINES, undefined, undefined, undefined, lines)
    Fs.mkdirSync(Path.join(out, '.sdk'), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ features: ['secrets'] }))
    strictEqual((await run('dart', out, env())).tallies.length, 1)
  })

  test('a record of no feature asks for no setting of one', async () => {
    const lines = COVERED_LINES.haskell.filter((line) => !/^(paging|features)/.test(line))
    const out = suiteSdk('covered-nofeature', 'haskell', PRIMARY_LINES, undefined, undefined, undefined, lines)
    Fs.mkdirSync(Path.join(out, '.sdk'), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ features: [] }))
    strictEqual((await run('haskell', out, env())).tallies.length, 1)
  })
})


describe('sdks.js requires the lines the secrets suites print of refreshed tokens', () => {
  const ROTATED = 'secrets: rotated refresh tokens: sent next 2 of 2, with cache off 2 of 2, ' +
    "a changed store's 1 of 1, another kind's kept 2 of 2"
  const REFRESH_LINES = {
    dart: [
      'secrets: a request refused on the token it carried took the one refreshed since: 1 exchange(s)',
      'secrets: a refusal at 24 step(s) around the end of a refresh took its token',
    ],
    haskell: [
      'refresh: 8 of 8 first requests shared 1 failed refresh(s)',
      'refusal: 8 of 8 refused requests shared 1 refresh(s)',
      'placement: 8 of 8 requests made while a token was refreshed shared 1 refresh(s)',
      "renewal: 8 of 8 requests past their token's life shared 1 refresh(s)",
      'masking: 320 of 320 values that 8 threads registered at once are masked',
    ],
    lean: [],
  }
  REFRESH_LINES.fsharp = [REFRESH_LINES.dart[0], ...REFRESH_LINES.haskell]

  function refreshSdk(name, target, lines, keyless = [ROTATED]) {
    const out = suiteSdk('refreshed-' + name, target, [...PRIMARY_LINES, ...lines])
    Fs.mkdirSync(Path.join(out, '.sdk'), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ keyless }))
    return out
  }

  for (const target of ['dart', 'fsharp', 'haskell', 'lean']) {
    const all = [ROTATED, ...REFRESH_LINES[target]]

    test(target + ' passes where all of them print, and fails without any one', async () => {
      strictEqual((await run(target, refreshSdk('all', target, all), env())).tallies.length, 1)
      for (const [i, line] of all.entries()) {
        const out = refreshSdk('short-' + i, target, all.filter((other) => line !== other))
        await rejects(run(target, out, env()), new RegExp('^Error: ' + target + ': the ' +
          (ROTATED === line ? 'keyless construction test did not print "secrets: rotated' :
            'suite printed no line matching \\^' + line.split(/ \d/)[0])))
        strictEqual((await run(target, out, env(), false)).tallies.length, 1)
      }
    })

    if (0 === REFRESH_LINES[target].length) continue

    test(target + ' fails where a line counts more refreshes than one, no step, or a value unmasked', async () => {
      for (const [i, line] of REFRESH_LINES[target].entries()) {
        const more = line.replace(/\b1( exchange| failed refresh| refresh)/, '3$1').replace(' 24 ', ' 0 ')
          .replace('320 of 320', '319 of 320')
        ok(more !== line, line)
        const out = refreshSdk('more-' + i, target, all.map((other) => line === other ? more : other))
        await rejects(run(target, out, env()), /the suite printed no line matching /)
      }
    })
  }

  test('a model that refreshes no token asks for none of them', async () => {
    for (const name of Object.keys(MODELS)) {
      strictEqual(MODELS[name].keyless.includes(ROTATED), !['public', 'bare'].includes(name), name)
    }
    strictEqual((await run('haskell', refreshSdk('none', 'haskell', [], []), env())).tallies.length, 1)
  })
})


describe('sdks.js stops a suite that never ends', () => {

  test('one that goes silent fails, naming the last line it printed', async () => {
    const out = suiteSdk('hung', 'haskell', PRIMARY_LINES)
    Fs.appendFileSync(Path.join(out, 'haskell', 'suite.sh'), 'exec sleep 60\n')
    const started = Date.now()
    await rejects(run('haskell', out, env({ SDKS_QUIET_MS: '500' })),
      /^Error: `make test` printed nothing for 0\.5 s and was stopped; the last line it printed: "PASS 3  FAIL 0"$/)
    ok(Date.now() - started < 30000, 'the runner waited for the suite')
  })

  test('one that prints as it goes may take longer than that in all', async () => {
    const out = suiteSdk('slow', 'haskell', PRIMARY_LINES)
    const suite = Path.join(out, 'haskell', 'suite.sh')
    Fs.writeFileSync(suite, 'for i in 1 2 3 4 5; do echo "$i"; sleep 0.3; done\n' + Fs.readFileSync(suite, 'utf8'))
    strictEqual((await run('haskell', out, env({ SDKS_QUIET_MS: '1200' }))).tallies.length, 1)
  })
})


describe('sdks.js requires the lines dart prints of what a deadline ends', () => {
  const [WAITS, COST] = DEADLINE_LINES

  function deadlineSdk(name, lines, features) {
    const out = suiteSdk('deadline-' + name, 'dart', PRIMARY_LINES, CONTRACT_LINES, [], lines)
    Fs.mkdirSync(Path.join(out, '.sdk'), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ features }))
    return out
  }

  test('a run fails where a wait reported late, or an attempt went to _.direct', async () => {
    for (const [name, lines, wanted] of [
      ['late', [WAITS.replace('0 late', '1 late'), COST], 'timeout: 8 wait'],
      ['short', [WAITS.replace('8', '7'), COST], 'timeout: 8 wait'],
      ['unfiled', [WAITS, COST.replace('10 attempt(s)', '5 attempt(s)')], 'cost: 10 timed out'],
    ]) {
      const out = deadlineSdk(name, lines, FEATURES)
      await rejects(run('dart', out, env()),
        new RegExp('^Error: dart: the suite printed no line matching \\^' + wanted))
      strictEqual((await run('dart', out, env(), false)).tallies.length, 1)
    }
  })

  test('its record names the features whose lines a run needs', async () => {
    strictEqual((await run('dart', deadlineSdk('none', [], ['secrets']), env())).tallies.length, 1)
    strictEqual((await run('dart', deadlineSdk('few', [WAITS.replace('8', '3')], MODELS.few.features),
      env())).tallies.length, 1)
    await rejects(run('dart', deadlineSdk('few-all', [WAITS, COST], MODELS.few.features), env()),
      /no line matching \^timeout: 3 wait/)
  })
})


describe('sdks.js requires the lines F#\'s suite prints', () => {

  function fsharpSdk(name, lines, rec) {
    const out = suiteSdk('own-' + name, 'fsharp', PRIMARY_LINES, CONTRACT_LINES, [], lines)
    Fs.mkdirSync(Path.join(out, '.sdk'), { recursive: true })
    Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify(rec))
    return out
  }

  test('a run fails without any one of them, or where a section or a page ran fewer', async () => {
    strictEqual((await run('fsharp', fsharpSdk('all', FSHARP_LINES, {}), env())).tallies.length, 1)
    for (const [i, line] of FSHARP_LINES.entries()) {
      const wanted = new RegExp('^Error: fsharp: the suite printed no line matching \\^' + line.split(/[:.]/)[0])
      const less = line.replace(/\bran \d+ of/, 'ran 0 of')
      for (const [name, lines] of [
        ['none', FSHARP_LINES.filter((other) => line !== other)],
        ...(less === line ? [] : [['less', FSHARP_LINES.map((other) => line === other ? less : other)]]),
      ]) {
        const out = fsharpSdk(name + '-' + i, lines, {})
        if ('less' === name && line.includes('REFERENCE')) continue
        await rejects(run('fsharp', out, env()), wanted)
        strictEqual((await run('fsharp', out, env(), false)).tallies.length, 1)
      }
    }
  })

  test('a section that no operation of the API drives is the record\'s to name', async () => {
    const lines = FSHARP_LINES.filter((line) => !line.startsWith('feature.cache'))
    strictEqual((await run('fsharp', fsharpSdk('inert', lines, { inert: ['cache'] }), env())).tallies.length, 1)
    await rejects(run('fsharp', fsharpSdk('not-inert', lines, { inert: ['paging'] }), env()),
      /no line matching \^feature\\\.cache/)
  })

  test('a record with files asks for each part of the binary suite that it names', async () => {
    const blocks = ['', 'store']
    const ran = ['binary: ran 106 case(s), 0 failed', 'binary: store ran 24 case(s), 0 failed']
    const at = (name, lines) => fsharpSdk('files-' + name, [...FSHARP_LINES, ...lines], { blocks })
    strictEqual((await run('fsharp', at('all', ran), env())).tallies.length, 1)
    for (const [name, lines] of [['one', ran.slice(0, 1)], ['none', [ran[0].replace('106', '0'), ran[1]]],
      ['failed', [ran[0], ran[1].replace('0 failed', '1 failed')]]]) {
      await rejects(run('fsharp', at(name, lines), env()), /no line matching \^binary: /)
    }
    deepStrictEqual(Object.keys(MODELS).filter((name) => MODELS[name].blocks), FILE_MODELS)
    deepStrictEqual(MODELS.session.blocks, ['session'])
  })
})


describe('sdks.js builds and runs the offline examples of the READMEs', () => {
  const EXAMPLE = {
    dart: "final client = DemoSDK.test({});\nprint((await client.Planet().load({'id': 'test01'})).data());\n",
    fsharp: 'let client = DemoSDK.TestSDK [ ("entity", seeds) ]\n' +
      'printfn "%O" (client.Planet().Load [ ("id", "test01") ])\n',
    haskell: 'main :: IO ()\nmain = Sdk.testSdk0 >>= \\sdk -> Sdk.eLoad ent arg ctrl\n',
    lean: 'def main : IO Unit := do\n  let sdk ← Sdk.testSdk0 seed\n  let planet ← Planet.load sdk arg ctrl\n',
  }
  const PAGES = { dart: ['README.md', 'dart/README.md'], fsharp: ['README.md', 'fsharp/README.md'],
    haskell: ['README.md', 'haskell/README.md'], lean: ['lean/README.md'] }

  // An SDK whose pages show the example, and whose stand-in for the toolchain
  // builds a program that prints `printed`, then exits with `code`.
  function exampleSdk(name, target, printed, code = 0, pages = PAGES[target]) {
    const out = suiteSdk('example-' + name, target, PRIMARY_LINES)
    const write = (path, text) => {
      Fs.mkdirSync(Path.dirname(Path.join(out, path)), { recursive: true })
      Fs.writeFileSync(Path.join(out, path), text)
    }

    for (const page of PAGES[target]) {
      write(page, '# Demo\n\n' + (pages.includes(page) ? '```' + target + '\n' + EXAMPLE[target] + '```\n' : ''))
    }
    write(RECORD, JSON.stringify({ examples: [{ dir: '.', prints: 'id: test01' }] }))
    write(target + '/pubspec.yaml', 'name: demo_sdk\n')
    write(target + '/lakefile.toml', 'name = "demo"\n')
    write(target + '/test/main.lean', '')
    write(target + '/program.sh', 'echo "' + printed + '"\nexit ' + code + '\n')
    write(target + '/ghc.sh', 'while [ "$1" != -o ]; do shift; done\n' +
      "printf '#!/bin/sh\\nexec sh program.sh\\n' > \"$2\"\nchmod +x \"$2\"\n")
    write(target + '/Makefile', '.PHONY: test exe\nBUILDDIR := .hsbuild\nGHC := sh ghc.sh\n' +
      'test:\n\t@sh suite.sh\nexe:\n\t@grep -q "root = \\"Readme" lakefile.toml && sh program.sh\n')
    return out
  }

  for (const target of ['dart', 'fsharp', 'haskell', 'lean']) {

    test(target + ' passes where each prints its record, however often it runs', async () => {
      const out = exampleSdk('ran', target, '{id:test01}')
      for (const _ of [1, 2]) {
        match((await run(target, out, env())).output, /PASS 3 {2}FAIL 0/)
      }
      for (const [name, record] of [['spaced', '{id: test01, title: x}'], ['json', '{\\"id\\": \\"test01\\"}']]) {
        strictEqual((await run(target, exampleSdk(name, target, record), env())).note, null)
      }
    })

    test(target + ' fails where one prints no record, fails, or is not there', async () => {
      const page = PAGES[target][0]
      await rejects(run(target, exampleSdk('none', target, '{}'), env()),
        new RegExp('^Error: ' + target + ': the offline example of ' + page + ' did not print "id: test01"'))
      await rejects(run(target, exampleSdk('failed', target, '{id:test01}', 3), env()),
        new RegExp('^Error: ' + target + ': the offline example of ' + page + ' exited with [1-9]'))
      const bare = exampleSdk('bare', target, '{id:test01}', 0, PAGES[target].slice(1))
      await rejects(run(target, bare, env()), { message: target + ': no offline example in ' + page })
      strictEqual((await run(target, bare, env(), false)).note, null)
    })
  }

  test('one model shows an example of each call, a record numbered by its id among them', () => {
    deepStrictEqual(Object.keys(MODELS).filter((name) => MODELS[name].shown), ['required'])
    const { shown, entity } = MODELS.required
    deepStrictEqual([...new Set(shown.map(([, op]) => op))].sort(),
      ['create', 'list', 'load', 'patch', 'update'])
    ok(shown.some(([name, op, prints]) => 'comet' === name && 'load' === op && 'id: 1' === prints))
    match(entity, /entity: comet: \{[\s\S]*n: "id", r: true, t: "`\$INTEGER`"/)
  })
})


describe('sdks.js bounds what a haskell test allocates', () => {

  test('a run passes at the bound and fails over it, or with no figure', async () => {
    const at = (name, alloc) => suiteSdk('alloc-' + name, 'haskell', PRIMARY_LINES, CONTRACT_LINES, alloc)
    const max = SUITES.haskell.alloc
    ok(0 < max)

    strictEqual((await run('haskell', at('held', ['SDK    ALLOC ' + max + ' MB a test']), env())).tallies.length, 1)

    const over = at('over', ['SDK    ALLOC ' + (max + 1) + ' MB a test'])
    await rejects(run('haskell', over, env()), {
      message: 'haskell: a test allocates ' + (max + 1) + ' MB on average, over the ' + max + ' MB it may',
    })
    strictEqual((await run('haskell', over, env(), false)).tallies.length, 1)

    await rejects(run('haskell', at('silent', []), env()), {
      message: 'haskell: the suite printed no "SDK ALLOC N MB a test" line',
    })
  })

  test('a model that starts a feature has a bound of its own', async () => {
    const at = (name, mb) => {
      const out = suiteSdk('alloc-started-' + name, 'haskell', PRIMARY_LINES,
        CONTRACT_LINES, ['SDK    ALLOC ' + mb + ' MB a test'])
      Fs.mkdirSync(Path.dirname(Path.join(out, RECORD)), { recursive: true })
      Fs.writeFileSync(Path.join(out, RECORD), JSON.stringify({ started: 'rbac' }))
      return out
    }
    const max = SUITES.haskell.startedAlloc
    ok(SUITES.haskell.alloc < max)

    strictEqual((await run('haskell', at('held', max), env())).tallies.length, 1)
    await rejects(run('haskell', at('over', max + 1), env()), {
      message: 'haskell: a test allocates ' + (max + 1) + ' MB on average, over the ' + max + ' MB it may',
    })
  })
})
