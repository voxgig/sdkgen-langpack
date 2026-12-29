// The behaviour of 0.19 taken back in a generated SDK, a point at a time, so
// that the suites it ships show that they fail without the change.

// What each model of the matrix generates in its place: the model, and the
// points taken back in it, each in the targets that have it.
const RUNS = {
  open: { base: 'open', points: ['listed'] },
  required: { base: 'bare', points: [] },
  public: { base: 'open', points: ['header-text'] },
  query: { base: 'open', points: ['cache-key', 'json-text'] },
  cookie: { base: 'open', points: ['plain', 'header-pairs'] },
  moved: { base: 'moved', points: ['raw-args'] },
  few: { base: 'open', points: ['formless', 'list-body', 'set-copy'] },
  'two-required': { base: 'open', points: ['retry-encode', 'one-path'] },
  'two-served': { base: 'open', points: ['events', 'id-forms', 'request-copy'] },
  signing: { base: 'pair', points: [] },
  'signing-required': { base: 'basic', points: [] },
  client: { base: 'open', points: ['stored-match', 'raw-events'] },
  refresh: { base: 'open', points: ['named-options', 'get-copy'] },
  bound: { base: 'open', points: ['explain-copy', 'numbers', 'sent-form', 'paging-same'] },
}


const OLD = {
  dart: {
    listed: [
      ['final sent = simpleItems(item[1]);', "final sent = null == item[1] ? const [] : ['${item[1]}'];"],
    ],
    'header-text': [
      ['String headerText(String name, dynamic val) => simpleItems(val)',
        "String headerText(String name, dynamic val) => simpleItems('$val')"],
    ],
    'cache-key': [
      ['headerText(k.toString(), v)]', "headerText(k.toString(), '$v')]"],
    ],
    'json-text': [
      ['return json || (val is! String && hasForm(val)) ?', 'return val is! String && (json || hasForm(val)) ?'],
    ],
    plain: [
      ['dynamic plain(dynamic val) => _plainIn(val, Map<Object, dynamic>.identity());',
        'dynamic plain(dynamic val) => null == val ? _plainIn(val, Map<Object, dynamic>.identity()) : val;'],
    ],
    'raw-args': [
      ['final names = null == held ? null : nameMap(held);',
        'final names = held is Map ? nameMap(held) : <String, dynamic>{};'],
    ],
    formless: [
      ['if (loop || !hasForm(val)) {', 'if (loop) {'],
    ],
    'retry-encode': [
      ["'request_aborted', 'request_body_encode'\n", "'request_aborted'\n"],
    ],
    'one-path': [
      ['form is String ? _formPath', "form is String && '' == form ? _formPath"],
    ],
    events: [
      ['  } on FormatException {\n    if (text is! String) {', '  } catch (_e) {\n    if (text is! String) {'],
      ['if (!events || err is! FormatException)', 'if (!events)'],
    ],
    'stored-match': [
      ['val = plain(vs.getprop(match, key));', 'val = vs.getprop(match, key);'],
    ],
    'named-options': [
      ["_NAMED = ['headers', 'params', 'server.variable'];", '_NAMED = [];'],
    ],
    'explain-copy': [
      ["record['result'] = result.detached();", "record['result'] = result;"],
    ],
    numbers: [
      ['final text = vs.stringify(val);\n  return val is double',
        'final text = vs.stringify(val is int ? val.toDouble() : val);\n  return val is double'],
    ],
    'sent-form': [
      ['return _sent[raw] ??= jsonBody(raw);', 'return null == raw ? _sent[raw] ??= jsonBody(raw) : null;'],
    ],
  },

  haskell: {
    listed: [
      ['(mapM escurlS =<< simpleItems =<< getp params k)', '((: []) <$> (escurlS =<< vstring <$> getp params k))'],
    ],
    'header-text': [
      ['setp out key . Str =<< headerValue key val', 'setp out key val'],
      ['case call of VMap _ -> headerTexts call; _ -> pure VNoval', 'case call of VMap _ -> pure call; _ -> pure VNoval'],
    ],
    'cache-key': [
      ['(,) (lower k) <$> headerValue k v', 'pure (lower k, vstring v)'],
    ],
    'list-body': [
      ['_ | isnode body || scalar && kind == "json" ->', '_ | (case body of { VMap _ -> not scalar || null kind; _ -> False }) ->'],
    ],
    'one-path': [
      ["| not (null rest), last rest == '`'", "| False, last rest == '`'"],
    ],
    events: [
      ['Left raised | not (isJsonError raised) ->', 'Left raised | False, not (isJsonError raised) ->'],
    ],
    'raw-events': [
      ['either isJsonError (const True) out', 'either (const True) (const True) out'],
    ],
    'id-forms': [
      ['= (: [v | VNum _ <- [v]]) <$>', '= (: []) <$>'],
    ],
    'set-copy': [
      ['eDataSet = \\d -> writeIORef dataR =<< clone d', 'eDataSet = \\d -> writeIORef dataR d'],
    ],
    'get-copy': [
      ['eDataGet = clone =<< readIORef dataR', 'eDataGet = readIORef dataR'],
    ],
    'explain-copy': [
      ['VMap _ | not active -> setp explain "result" =<< clone result', 'VMap _ | not active -> setp explain "result" result'],
    ],
    numbers: [
      ['wireText val = case val of VNum _ -> pure (vstring val); _ -> stringify val', 'wireText val = stringify val'],
    ],
    'paging-same': [
      ['(==) <$> wireText was <*> wireText v', 'pure (vstring was == vstring v)'],
    ],
  },

  lean: {
    listed: [
      ['let sent ← (← simpleItems v).mapM escurlS', 'let sent ← #[← jsString v].mapM escurlS'],
    ],
    'header-text': [
      ['sp out key (.str (← headerValue key val))', 'sp out key val'],
    ],
    'header-pairs': [
      ['if !(isNullish v) then headers := headers.push (k, ← SdkUtility.headerValue k v)',
        'match v with\n      | .str s => headers := headers.push (k, s)\n      | .num n => headers := headers.push (k, numToString n)\n      | _ => pure ()'],
    ],
    'cache-key': [
      ['pairs := pairs.push (lower k, ← SdkUtility.headerValue k v)', 'pairs := pairs.push (lower k, ← jsString v)'],
    ],
    'one-path': [
      ['then some path else none', 'then none else none'],
    ],
    'request-copy': [
      ['| some path => clone (← getpath input (.str path))', '| some path => getpath input (.str path)'],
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


// The file of the generated library that holds the text once, tests aside.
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


module.exports = { RUNS, OLD, takeBack, limitTests }
