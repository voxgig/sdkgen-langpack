// The behaviour of 0.18 taken back in a generated SDK, a point at a time, so
// that the suites it ships show that they fail without the change.

const Fs = require('fs')
const Path = require('path')


// What each model of the matrix generates in its place: the model, and the
// points taken back in it.
const RUNS = {
  open: { base: 'open', points: ['paging'] },
  required: { base: 'bare', points: [] },
  public: { base: 'public', points: ['names'] },
  query: { base: 'open', points: ['test-mode', 'object-link'] },
  cookie: { base: 'open', points: ['bounds'] },
  moved: { base: 'moved', points: ['switch'] },
  few: { base: 'open', points: ['timeout'] },
  'two-required': { base: 'open', points: ['answer'] },
  'two-served': { base: 'open', points: ['refusals', 'cache-key', 'price'] },
  signing: { base: 'pair', points: [] },
  'signing-required': { base: 'basic', points: [] },
  client: { base: 'open', points: ['events'] },
  refresh: { base: 'open', points: ['write'] },
  bound: { base: 'open', points: ['failed-json', 'long-stream', 'cut', 'config'] },
}


const OLD = {
  dart: {
    paging: [
      ['if (stated ?? (given || (!empty && _counts(ctx, paging)))) {',
        'if (stated ?? (given || (!empty && null == ctx && _counts(ctx, paging)))) {'],
      ['_firstOf(given, (part) => !_same(ctx, part, paging[part])) ??',
        '_firstOf(given, (part) => null != paging[part]) ??'],
      ['(_byCursor(point, cursorParam, pageParam)', '(null == ctx && _byCursor(point, cursorParam, pageParam)'],
    ],
    'object-link': [
      ["for (final key in const ['href', 'url', 'uri']) {", 'for (final key in const <String>[]) {'],
    ],
    'test-mode': [
      ["if (RegExp(r'^[0-9]+$').hasMatch(text)) {", 'if (null == val) {'],
      ['if (null == point ||\n        null != vs.getprop(', 'if (null != point ||\n        null != vs.getprop('],
    ],
    bounds: [
      ['while (records.isNotEmpty && max < records.length) {', 'while (records.isNotEmpty && max < 0) {'],
      ["(max <= _store.length || _sizeMax() < _size + entry['size'])", '(max <= _store.length)'],
    ],
    timeout: [
      ['.then(readAhead).then(', '.then('],
    ],
    answer: [
      [": !noBody(res['status'], res['headers'])));", ': false));'],
      ["text.startsWith('\\uFEFF') ? text.substring(1) : text;", 'text;'],
    ],
    refusals: [
      ['return !REFUSED.contains(errcode(res));', 'return REFUSED.isNotEmpty;'],
    ],
    'cache-key': [
      ["final percall = ctx.out['percall'] ?? const [];", "final percall = ctx.out['none'] ?? const [];"],
    ],
    price: [
      ['threw || _foreign(res, url) ? null : res', 'threw || (null == res && _foreign(res, url)) ? null : res'],
    ],
    events: [
      ['status is num &&\n    status < 400 &&', 'status is num &&\n    status < 0 &&'],
    ],
    write: [
      ["final bare = null == spec.body && !['GET', 'HEAD'].contains(spec.method);",
        "final bare = null == spec.body && 'DELETE' == spec.method;"],
      ['while (records.isNotEmpty && max < records.length) {', 'while (max < records.length) {'],
    ],
    'failed-json': [
      ['return failed ??\n', 'return (err is Map ? failed : null) ??\n'],
    ],
    'long-stream': [
      ['final takes = !events || null == most\n', 'final takes = !events || null == most || 0 <= most\n'],
    ],
    cut: [
      ['if (sent.isEmpty || 0x1F != sent[0]) {', 'if (sent.isEmpty || 0x1F != sent[0] || 0 <= length) {'],
    ],
    switch: [
      ["!_starts('$name', dflt, [opts, cfgopts])", "!_starts('$name', dflt, const [])"],
    ],
  },

  haskell: {
    paging: [
      ['counts <- if offered || noRecords then pure False', 'counts <- if offered || noRecords || True then pure False'],
      ['fresh <- filterM (\\part -> getp paging part >>= fmap not . pagingSame opts ctx part) held',
        'fresh <- filterM (\\part -> (not . isNullish) <$> getp paging part) held'],
      ['(firstGiven (held ++ (if byCursor then [] else [start, VNum 1])))',
        '(firstGiven (held ++ (if byCursor && False then [] else [start, VNum 1])))'],
    ],
    'object-link': [
      ['texts <- mapM (getp v) ["href", "url", "uri"]', 'texts <- mapM (getp v) []'],
    ],
    'test-mode': [
      ['| not (null text) && all isDigit text = (: [])', '| null text && all isDigit text = (: [])'],
      ['if not (ismap point && isNullish action) then pure found else do',
        'if not (ismap point && isNullish action) || True then pure found else do'],
    ],
    bounds: [
      ['when (length its > mx) $ case lst of', 'when (length its > mx && mx < 1) $ case lst of'],
      ['| most <= length rest + 1 || bytes < fromIntegral (size + ceSize entry) =', '| most <= length rest + 1 || bytes < 0 ='],
    ],
    timeout: [
      ['whole <- if isJust err then pure res else readAhead res',
        'whole <- if isJust err || True then pure res else readAhead res'],
      ['setp fd2 "timeout" (VNum ms)', 'setp fd2 "timeout" (VNum (ms / 1000))'],
    ],
    answer: [
      ['      not <$> (noBody status =<< getp res "headers")', '      (&& False) . not <$> (noBody status =<< getp res "headers")'],
      ['ref <- newIORef (fromMaybe input (T.stripPrefix "\\xFEFF" input))',
        'ref <- newIORef (fromMaybe input (T.stripPrefix "\\xFEFF\\xFEFF" input))'],
    ],
    refusals: [
      ['refused err = (`elem` [ "fetch_getonly_block"', 'refused err = (`elem` drop 99 [ "fetch_getonly_block"'],
    ],
    'cache-key': [
      ['k `notElem` anew, not (isNullish v)]', 'k `notElem` drop 99 anew, not (isNullish v)]'],
    ],
    price: [
      ['priceOf ctx (if linkForeign answered url then VNoval else res)',
        'priceOf ctx (if linkForeign answered answered then VNoval else res)'],
    ],
    events: [
      ['pure (status < 400 && status `notElem` [204, 304]', 'pure (status < 0 && status `notElem` [204, 304]'],
    ],
    write: [
      ['when (isNullish body && method `notElem` ["GET", "HEAD"]) $ do', 'when (isNullish body && method == "DELETE") $ do'],
    ],
    'failed-json': [
      ['else if broken then pure failed else readError status headers raised',
        'else if broken && null named then pure failed else readError status headers raised'],
    ],
    'long-stream': [
      ['when (long || not (null past)) $ do', 'when (most < 0 && (long || not (null past))) $ do'],
    ],
    cut: [],
    switch: [
      ['if isNullish given then starts name dflt layers', 'if isNullish given then starts name dflt (drop 99 layers)'],
    ],
  },

  lean: {
    paging: [
      ['let counted ← if offered || noRecords then pure false', 'let counted ← if offered || noRecords || true then pure false'],
      ['    pure (!same)\n', '    pure (!same || true)\n'],
      ['let start ← if (← pagingByCursor point cursorParam pageParam) then',
        'let start ← if (← pagingByCursor point cursorParam pageParam) && false then'],
    ],
    'object-link': [
      ['for key in #["href", "url", "uri"] do', 'for key in (#[] : Array String) do'],
    ],
    'test-mode': [
      ['held == want || (text != "" && idText held == text)', 'held == want || (text == "" && idText held == text)'],
      ['let named := if !(isNv action) then #[]', 'let named := if !(isNv action) || true then #[]'],
    ],
    bounds: [
      ['setListItems i (all.extract (all.size - max) all.size)', 'setListItems i (if max == 0 then #[] else all)'],
      ['(most + gone ≤ kept.size || bytes < (total : Int))', '(most + gone ≤ kept.size || bytes + (total : Int) < 0)'],
    ],
    timeout: [
      ['sp f "timeout" (.num ms)', 'sp f "timeout" (.num (ms / 1000.0))'],
      ['| .num n => n / 1000.0 | _ => 0.0', '| .num n => n | _ => 0.0'],
    ],
    answer: [
      ['if s.startsWith "\\uFEFF" then 3 else 0', 'if s.startsWith "\\uFEFF\\uFEFF" then 3 else 0'],
    ],
    refusals: [
      ['pure !(REFUSED.contains (← gpS e "code"))', 'pure (!(REFUSED.contains (← gpS e "code")) || true)'],
    ],
    'cache-key': [
      ['if !(isNullish v) && !anew.contains k then', 'if !(isNullish v) && (!anew.contains k || true) then'],
    ],
    price: [
      ['let foreign := linkForeign (← gpS res "url") u', 'let foreign := linkForeign (← gpS res "url") (← gpS res "url")'],
    ],
    events: [
      ['status < 400.0 && status != 204.0', 'status < 0.0 && status != 204.0'],
    ],
    write: [
      ['!(#["GET", "HEAD"].contains (← gpS specV "method")) then', '(← gpS specV "method") == "DELETE" then'],
      ['method.toUpper == "HEAD" && bodyLines.isEmpty then "head"', 'method.toUpper == "HEAD" && bodyLines.isEmpty && false then "head"'],
    ],
    'failed-json': [],
    'long-stream': [
      ['let most ← if events then some <$>', 'let most ← if events && false then some <$>'],
    ],
    cut: [],
    config: [
      ['json == configJson && (← nodeLives config) then', 'json == configJson && ((← nodeLives config) || true) then'],
    ],
    switch: [
      ['if isNullish given then starts name dflt layers', 'if isNullish given then starts name dflt #[]'],
    ],
  },
}

// A body that never ends leaves dart nothing to wait for, and it exits without
// a tally: this names the test.
const LIMIT = ['await Future.sync(() => c.body(t));',
  'await Future.sync(() => c.body(t)).timeout(const Duration(seconds: 60));']

// Names are a component's to give, so these are taken back in its source.
const NAMES = {
  'dart/Language_dart.ts': [
    ["return CLIENT_NAMES.has(Name) ? Name + '_' : Name", 'return CLIENT_NAMES.has(Name) ? Name : Name'],
    ['(name) => taken.has(name)', "(name) => taken.has(name) && '' === name"],
  ],
  'lean/utility_lean.ts': [
    ["LEAN_SORTS.includes(own) ? own + '_' : own", 'LEAN_SORTS.includes(own) ? own : own'],
  ],
}


function swap(text, [from, to], where) {
  const parts = text.split(from)
  if (2 !== parts.length) {
    throw new Error(where + ': found ' + (parts.length - 1) + ' times: ' + from)
  }
  return parts.join(to)
}


// The files of the generated library that hold the text once, tests aside.
function takeBack(files, points) {
  for (const [target, olds] of Object.entries(OLD)) {
    for (const point of points) {
      for (const edit of olds[point] || []) {
        const held = Object.keys(files).filter((rel) => rel.startsWith(target + '/') &&
          !rel.startsWith(target + '/test/') && String(files[rel]).includes(edit[0]))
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
  if (!points.includes('names')) return
  for (const [rel, edits] of Object.entries(NAMES)) {
    const file = Path.join(sdk, 'src', 'cmp', rel)
    const text = edits.reduce((all, edit) => swap(all, edit, rel), Fs.readFileSync(file, 'utf8'))
    Fs.writeFileSync(file, text)
    console.log('taken back in ' + rel + ': ' + edits.map(([, to]) => to).join(' | '))
  }
}


module.exports = { RUNS, OLD, NAMES, takeBack, takeBackNames, limitTests }
