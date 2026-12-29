// The behaviour of 0.18 taken back in a generated SDK, a point at a time, so
// that the suites it ships show that they fail without the change.

const Fs = require('fs')
const Path = require('path')


// What each model of the matrix generates in its place: the model, and the
// points taken back in it, each in the targets that have it.
const RUNS = {
  open: { base: 'open', points: ['routed'] },
  required: { base: 'bare', points: [] },
  public: { base: 'moved', points: ['server-variable'] },
  query: { base: 'open', points: ['file-call'] },
  cookie: { base: 'open', points: ['mark'] },
  moved: { base: 'moved', points: ['switch'] },
  few: { base: 'open', points: ['raw-body'] },
  'two-required': { base: 'open', points: ['own-body', 'missed'] },
  'two-served': { base: 'open', points: ['exchange', 'fraction', 'entity-update'] },
  signing: { base: 'pair', points: [] },
  'signing-required': { base: 'basic', points: [] },
  client: { base: 'open', points: ['config'] },
  refresh: { base: 'few', points: [] },
  bound: { base: 'open', points: ['long-stream'] },
}


const OLD = {
  dart: {
    routed: [
      ['if (null == point ||\n        null != vs.getprop(', 'if (null != point ||\n        null != vs.getprop('],
    ],
    'server-variable': [
      ["if ([null, ''].contains(entry.value))", "if (['none'].contains(entry.value))"],
    ],
    'file-call': [
      ['for (final name in exist is List ? exist : const []) {',
        'for (final name in exist is List && exist.isEmpty ? exist : const []) {'],
    ],
    mark: [
      ["text.startsWith('\\uFEFF') ? text.substring(1) : text;", 'text;'],
    ],
    switch: [
      ["!_starts('$name', dflt, [opts, cfgopts])", "!_starts('$name', dflt, const [])"],
    ],
    'raw-body': [
      ["if (RAW_BODY != entry.key) '${entry.key}': entry.value",
        "if (RAW_BODY != entry.key || true) '${entry.key}': entry.value"],
    ],
    'own-body': [
      [": vs.clone(snapshot['data']);", ": snapshot['data'];"],
    ],
    'long-stream': [
      ['final takes = !events || null == most\n', 'final takes = !events || null == most || 0 <= most\n'],
    ],
  },

  haskell: {
    routed: [
      ['if not (ismap point && isNullish action) then pure found else do',
        'if not (ismap point && isNullish action) || True then pure found else do'],
    ],
    'server-variable': [
      ['names <- case variables of VMap _ -> keysof variables; _ -> pure []',
        'names <- case variables of VMap _ -> take 0 <$> keysof variables; _ -> pure []'],
    ],
    'file-call': [
      ['exist <- case existV of VList _ -> listItems existV; _ -> pure []',
        'exist <- case existV of VList _ -> take 0 <$> listItems existV; _ -> pure []'],
    ],
    mark: [
      ['ref <- newIORef (fromMaybe input (T.stripPrefix "\\xFEFF" input))',
        'ref <- newIORef (fromMaybe input (T.stripPrefix "\\xFEFF\\xFEFF" input))'],
    ],
    switch: [
      ['if isNullish given then starts name dflt layers', 'if isNullish given then starts name dflt (drop 99 layers)'],
    ],
    'raw-body': [
      ['VMap _ -> withoutKeys ["$body"] rd', 'VMap _ -> withoutKeys ["$none"] rd'],
    ],
    'own-body': [
      ['(Just values, _) -> clone values', '(Just values, _) -> pure values'],
    ],
    exchange: [
      ['exchangeTimeout = 30000', 'exchangeTimeout = 30'],
    ],
    fraction: [
      ['else showFFloat Nothing n ""', 'else if n > 1e99 then showFFloat Nothing n "" else show n'],
    ],
    'long-stream': [
      ['when (long || not (null past)) $ do', 'when (most < 0 && (long || not (null past))) $ do'],
    ],
  },

  lean: {
    routed: [
      ['let named := if !(isNv action) then #[]', 'let named := if !(isNv action) || true then #[]'],
    ],
    'server-variable': [
      ['if (← blank (slot.push name)) then', 'if (← blank (slot.push name)) && name == "" then'],
    ],
    'file-call': [
      ['if !(m.any (·.1 == n)) then d := d.push (n, .str "p1")',
        'if !(m.any (·.1 == n)) && n == "" then d := d.push (n, .str "p1")'],
    ],
    mark: [
      ['if s.startsWith "\\uFEFF" then 3 else 0', 'if s.startsWith "\\uFEFF\\uFEFF" then 3 else 0'],
    ],
    switch: [
      ['if isNullish given then starts name dflt layers', 'if isNullish given then starts name dflt #[]'],
    ],
    'raw-body': [
      ['SdkUtility.dp sent "$body"', 'SdkUtility.dp sent "$none"'],
    ],
    missed: [
      ['    | some (_, ent) => return some (← clone ent)\n    | none => return none\n',
        '    | some (_, ent) => return some (← clone ent)\n    | none => return some .noval\n'],
    ],
    exchange: [
      ['def EXCHANGE_TIMEOUT : Float := 30000.0', 'def EXCHANGE_TIMEOUT : Float := 30.0'],
    ],
    config: [
      ['json == configJson && (← nodeLives config) then', 'json == configJson && ((← nodeLives config) || true) then'],
    ],
    'long-stream': [
      ['let most ← if events then some <$>', 'let most ← if events && false then some <$>'],
    ],
  },
}

// The points that are a generated test's own.
const TESTS = ['server-variable', 'file-call']

// What a component writes is taken back in its source.
const COMPONENTS = {
  'entity-update': {
    'dart/TestEntity_dart.ts': [
      ['  Content(parentMatch(step, updvar, entity, hasEntIdU ? srcdatavar : undefined))\n', ''],
    ],
  },
}

// A body that never ends leaves dart nothing to wait for, and it exits without
// a tally: this names the test.
const LIMIT = ['await Future.sync(() => c.body(t));',
  'await Future.sync(() => c.body(t)).timeout(const Duration(seconds: 60));']


function swap(text, [from, to], where) {
  const parts = text.split(from)
  if (2 !== parts.length) {
    throw new Error(where + ': found ' + (parts.length - 1) + ' times: ' + from)
  }
  return parts.join(to)
}


// The file of the generated library, or of its tests, that holds the text once.
function takeBack(files, points) {
  for (const [target, olds] of Object.entries(OLD)) {
    for (const point of points) {
      for (const edit of olds[point] || []) {
        const held = Object.keys(files).filter((rel) => rel.startsWith(target + '/') &&
          TESTS.includes(point) === rel.startsWith(target + '/test/') && String(files[rel]).includes(edit[0]))
        if (1 !== held.length) {
          throw new Error(target + ' ' + point + ': in ' + held.length + ' files: ' + edit[0])
        }
        files[held[0]] = swap(String(files[held[0]]), edit, held[0])
        console.log('taken back in ' + held[0] + ' (' + point + '): ' + edit[1].trim())
      }
    }
  }
}


function limitTests(files) {
  const file = 'dart/test/harness.dart'
  files[file] = swap(String(files[file]), LIMIT, file)
}


function takeBackNames(sdk, points) {
  for (const point of points) {
    for (const [rel, edits] of Object.entries(COMPONENTS[point] || {})) {
      const file = Path.join(sdk, 'src', 'cmp', rel)
      const text = edits.reduce((all, edit) => swap(all, edit, rel), Fs.readFileSync(file, 'utf8'))
      Fs.writeFileSync(file, text)
      console.log('taken back in ' + rel + ' (' + point + ')')
    }
  }
}


module.exports = { RUNS, OLD, takeBack, takeBackNames, limitTests }
