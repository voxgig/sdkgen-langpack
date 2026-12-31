// Shared utility functions for unit tests.
//
// Provides the sdk-test-control.json loader (per-SDK skip control), the
// env-override helper for live-mode configuration, and test data path
// resolution. Port of the donor ts test/utility.ts.

import 'dart:convert';
import 'dart:io';

import 'harness.dart' show T;

import '../lib/ProjectNameSDK.dart' show BaseFeature, ProjectNameSDK, config;
import '../lib/Schema.dart' show OPTSPEC;
import '../lib/utility/OptionUtility.dart' show OPTION;
import '../lib/utility/voxgig_struct.dart' as vs;

// Resolve a path relative to the package root (CWD) or the test dir.
String resolveTestPath(String rel) {
  if (File(rel).existsSync()) {
    return rel;
  }
  try {
    final scriptDir = File(Platform.script.toFilePath()).parent.path;
    final alt = scriptDir + '/../' + rel;
    if (File(alt).existsSync()) {
      return alt;
    }
    final alt2 = scriptDir + '/' + rel;
    if (File(alt2).existsSync()) {
      return alt2;
    }
  } catch (_e) {
    // Fall through to the raw path.
  }
  return rel;
}

// Overrides configuration values with environment variables if available.
Map<String, dynamic> envOverride(Map<String, dynamic> m) {
  final env = Platform.environment;

  if ('TRUE' == env['PROJECTENV_TEST_LIVE'] ||
      'TRUE' == env['PROJECTENV_TEST_OVERRIDE']) {
    for (final k in m.keys.toList()) {
      var envval = env[k];
      if (null != envval) {
        envval = envval.trim();
        m[k] = envval.startsWith('{') ? jsonDecode(envval) : envval;
      }
    }
  }

  m['PROJECTENV_TEST_EXPLAIN'] =
      env['PROJECTENV_TEST_EXPLAIN'] ?? m['PROJECTENV_TEST_EXPLAIN'];

  return m;
}

// Loads sdk-test-control.json (cached). Returns an empty-skip object if
// the file is missing or unparsable so tests never crash on a bad config.
Map<String, dynamic>? _testControlCache;

Map<String, dynamic> loadTestControl() {
  if (null != _testControlCache) {
    return _testControlCache!;
  }
  try {
    final path = resolveTestPath('test/sdk-test-control.json');
    _testControlCache = Map<String, dynamic>.from(
        jsonDecode(File(path).readAsStringSync()));
  } catch (_e) {
    _testControlCache = {
      'version': 1,
      'test': {
        'skip': {
          'live': {'direct': [], 'entityOp': []},
          'unit': {'direct': [], 'entityOp': []},
        }
      }
    };
  }
  return _testControlCache!;
}

// Returns the skip decision for a given test name from sdk-test-control.json.
// `kind` is 'direct' (matches by `test` field) or 'entityOp' (matches by
// `entity` + `op`). `mode` is 'live' or 'unit'.
Map<String, dynamic> isControlSkipped(String kind, String name, String mode) {
  final ctrl = loadTestControl();
  dynamic list = [];
  final t = ctrl['test'];
  if (t is Map) {
    final skip = t['skip'];
    if (skip is Map) {
      final m = skip[mode];
      if (m is Map) {
        list = m[kind] ?? [];
      }
    }
  }
  for (final e in (list as List)) {
    if (e is! Map) {
      continue;
    }
    if ('direct' == kind && e['test'] == name) {
      return {'skip': true, 'reason': e['reason']};
    }
    if ('entityOp' == kind) {
      final key = (e['entity'] ?? '').toString() + '.' + (e['op'] ?? '').toString();
      if (key == name) {
        return {'skip': true, 'reason': e['reason']};
      }
    }
  }
  return {'skip': false};
}

// Skips the current test if sdk-test-control.json lists it. Returns true
// when skipped (caller should `return` immediately).
bool maybeSkipControl(T t, String kind, String name, bool live) {
  final decision = isControlSkipped(kind, name, live ? 'live' : 'unit');
  if (true == decision['skip']) {
    t.skip((decision['reason'] ?? 'skipped via sdk-test-control.json').toString());
    return true;
  }
  return false;
}

// Skips the current live test when required idmap keys aren't supplied.
// Generated tests call this when they would otherwise pass null values
// into a path/query param and 4xx the request.
bool skipIfMissingIds(T t, Map setup, List<String> requiredKeys) {
  if (true != setup['live']) {
    return false;
  }
  final idmap = setup['idmap'];
  final missing = requiredKeys
      .where((k) => !(idmap is Map) || null == idmap[k])
      .toList();
  if (missing.isNotEmpty) {
    t.skip('live test needs ' +
        missing.join(', ') +
        ' via *_ENTID env var (synthetic IDs only)');
    return true;
  }
  return false;
}

// Per-test live pacing delay (ms). Read from sdk-test-control.json
// `test.live.delayMs`; defaults to 500ms if absent or invalid.
// Extra SDK options every LIVE client is constructed with, read from
// sdk-test-control.json `test.client.options`.
//
// The generated live client knows two things: the base URL (from the spec)
// and the credential (from the environment). Everything else about how a
// particular API wants to be talked to - which features to switch on, and
// with what settings - is a property of THAT API, known to the project and
// to nothing in the toolchain.
//
// Merged UNDER the generated fields, so the suite's own base/apikey/server
// values win: this ADDS to the live client, it does not redirect it.
//
// Reserved fields are stripped HERE rather than at each merge site: the
// generated map only names a field when the model calls for one, so a
// 'base' in this block would face no competing value and would silently
// redirect the whole suite - credential included - to another host.
const List<String> liveReserved = [
  'base', 'path', 'server', 'apikey', 'token', 'username', 'password', 'key',
  'prefix', 'suffix', 'secret'
];

Map<String, dynamic> liveClientOptions() {
  final ctrl = loadTestControl();
  final t = ctrl['test'];
  if (t is! Map) return <String, dynamic>{};
  final c = t['client'];
  if (c is! Map) return <String, dynamic>{};
  final opts = c['options'];
  if (opts is! Map) return <String, dynamic>{};

  final out = <String, dynamic>{};
  opts.forEach((k, v) {
    if (!liveReserved.contains(k)) {
      out['$k'] = v;
    }
  });
  return out;
}


int liveDelayMs() {
  final ctrl = loadTestControl();
  final t = ctrl['test'];
  final v = t is Map ? (t['live'] is Map ? t['live']['delayMs'] : null) : null;
  return (v is num && v >= 0) ? v.toInt() : 500;
}

// Live pacing helper. Generated tests await this after live calls; it
// sleeps liveDelayMs() only when the SDK's *_TEST_LIVE env var is set.
Future<void> liveDelay(String liveEnvVar) async {
  if ('TRUE' == Platform.environment[liveEnvVar]) {
    await Future.delayed(Duration(milliseconds: liveDelayMs()));
  }
}

// Each option the model sets elsewhere than the generator: from where, to where.
// Untyped, since an entity's data class may take the entry class's name.
final _MOVED = OPTION.values.where((entry) => null != entry.home).toList();

int _deepest(List<String> a, List<String> b) =>
    b[0].split('.').length - a[0].split('.').length;

final List<List<String>> _TO_PATH = [
  for (final entry in _MOVED) [entry.home!, entry.path!]
]..sort(_deepest);

final List<List<String>> _TO_HOME = [
  for (final entry in _MOVED) [entry.path!, entry.home!]
]..sort(_deepest);

// Options a test writes at the generator's paths, at this SDK's model paths,
// with each one this SDK requires that the test leaves out.
dynamic atPath(dynamic opts) => filled(asGiven(opts));

// The same with nothing added: for a test whose subject is an option left out.
dynamic asGiven(dynamic opts) => _moved(opts, _TO_PATH);

// The same in test mode, which asks for none: for a config of the test's own,
// which has no server a name filled in would be of.
dynamic mocked(dynamic opts) => _changed(asGiven(opts) ?? <String, dynamic>{},
    (out) => place(out, pathOf('test.active'), true));

// Options this SDK hands back, where the generator sets them.
dynamic atHome(dynamic opts) => _moved(opts, _TO_HOME);

// The option ids the first set binds, a key or user slot before a secret.
const List<String> _SLOTS = ['key', 'token', 'user', 'id', 'pass', 'secret'];

final List<String> _BOUND = config.sets.isNotEmpty
    ? setIds(config.sets[0])
    : slotIds(config.schemes.isEmpty ? null : config.schemes[0]);

// Each option by its id, and each active one by each path it was set at. A
// former path several options list names the one the first scheme binds, else
// the first.
final Map<String, String> _BYNAME = () {
  final out = <String, String>{for (final id in OPTION.keys) id: id};
  int claims(String id) => _BOUND.contains(id) ? 0 : 1;
  final ids = OPTION.keys.toList()
    ..sort((a, b) => claims(a) != claims(b)
        ? claims(a) - claims(b)
        : OPTION[a]!.slot - OPTION[b]!.slot);
  for (final id in ids) {
    final entry = OPTION[id]!;
    for (final was in entry.active ? entry.was : const <String>[]) {
      if (true != OPTION[out[was]]?.active) {
        out[was] = id;
      }
    }
  }
  return out;
}();

// Where this SDK sets an option a test names by its id or by a path it was
// set at, and back. A name no option has, beneath one that has, follows it.
String pathOf(String name) {
  String? head;
  for (final n in _BYNAME.keys) {
    if ((name == n || name.startsWith(n + '.')) &&
        (null == head || head.length < n.length)) {
      head = n;
    }
  }
  return null == head
      ? _renamed(name, _TO_PATH)
      : OPTION[_BYNAME[head]]!.path! + name.substring(head.length);
}

String homeOf(String path) => _renamed(path, _TO_HOME);

// The earlier names a message can quote: camel-cased or dotted, never a word.
final List<String> _QUOTED = _BYNAME.keys
    .where((name) => name != _BYNAME[name] && RegExp(r'[A-Z.]').hasMatch(name))
    .toList()
  ..sort((a, b) => b.length - a.length);

// A feature's option by the key its source reads, where no id or former path
// names it.
final Map<String, String> _BYKEY = {
  for (final id in OPTION.keys)
    if (OPTION[id]!.active &&
        null != OPTION[id]!.feature &&
        null != OPTION[id]!.key &&
        null ==
            _BYNAME['feature.${OPTION[id]!.feature}.${OPTION[id]!.key}'])
      'feature.${OPTION[id]!.feature}.${OPTION[id]!.key}': id
};

String _kind(dynamic val) => null == val
    ? 'null'
    : val is List
        ? 'list'
        : val is Map
            ? 'map'
            : val is String
                ? 'string'
                : val is num
                    ? 'number'
                    : val is bool
                        ? 'boolean'
                        : 'other';

// A corpus value in a former form, given to `into` in today's; true where it
// was one. A map holding keys no option has replaced a scalar: a number sets
// each leaf; a string sets a list of its comma-separated parts, or a number;
// null switches it off.
bool _former(
    String name, dynamic value, void Function(String, dynamic) into) {
  final kind = _kind(value);
  if ('map' == kind &&
      !(value as Map).keys.any((key) => !_BYNAME.keys.any(
          (n) => n == '$name.$key' || n.startsWith('$name.$key.')))) {
    return false;
  }
  final at = {name, pathOf(name)};
  final id = OPTION.keys.where((id) {
    final earlier = OPTION[id]!.earlier;
    return null != earlier && at.contains(earlier.at) && kind == earlier.from;
  }).firstOrNull;
  if (null == id) {
    return false;
  }
  final entry = OPTION[id]!;
  if ('option_moved' == entry.earlier!.code) {
    into(id, value);
  } else if ('null' == kind) {
    into(name + '.active', false);
  } else if (id != name) {
    for (final other in OPTION.keys) {
      if (OPTION[other]!.active && other.startsWith(name + '.')) {
        into(other, value);
      }
    }
  } else {
    into(
        id,
        entry.dflt is List
            ? value
                .toString()
                .split(',')
                .map((part) => part.trim())
                .where((part) => '' != part)
                .toList()
            : num.tryParse(value.toString()) ?? double.nan);
  }
  return true;
}

// The options a corpus case writes, where this SDK sets them: by id or former
// path, in today's form, less any it does not take, a retired one among them.
// A feature's options in the list form of `feature` stay in its entry.
Map<String, dynamic> translated(dynamic opts) {
  final out = <String, dynamic>{};
  void visit(Map node, String prefix, void Function(String, dynamic) into) {
    for (final key in node.keys.toList()) {
      final name = '' == prefix ? '$key' : '$prefix.$key';
      final value = node[key];
      if (_former(name, value, into)) {
        continue;
      }
      if (value is Map &&
          value.isNotEmpty &&
          _BYNAME.keys.any((n) => n.startsWith(name + '.'))) {
        visit(value, name, into);
      } else if (false != OPTION[_BYNAME[name]]?.active) {
        into(name, value);
      }
    }
  }

  String at(String name) => pathOf(_BYKEY[name] ?? name);
  final feature =
      opts is Map && opts['feature'] is List ? opts['feature'] as List : null;
  final given = opts is Map
      ? {
          for (final key in opts.keys)
            if (null == feature || 'feature' != key) '$key': opts[key]
        }
      : <String, dynamic>{};
  visit(given, '', (name, value) => place(out, at(name), value));
  if (null != feature) {
    final block = pathOf('feature') + '.';
    Map<String, dynamic> entryOf(Map item) {
      final name = item['name'] as String;
      final entry = <String, dynamic>{'name': name};
      final own = block + name + '.';
      visit({
        for (final key in item.keys)
          if ('name' != key) '$key': item[key]
      }, 'feature.' + name, (key, value) {
        final path = at(key);
        if (path.startsWith(own)) {
          place(entry, path.substring(own.length), value);
        } else {
          place(out, path, value);
        }
      });
      return entry;
    }

    place(
        out,
        pathOf('feature'),
        [
          for (final item in feature)
            item is Map && item['name'] is String ? entryOf(item) : item
        ],
        true);
  }
  return out;
}

// A message naming an option by a former name, renamed as this SDK sets it.
String renamedText(String text) {
  var out = text;
  for (final name in _QUOTED) {
    out = out.replaceAll(
        RegExp(r'(?<![\w.$])' + RegExp.escape(name) + r'(?![\w$])'),
        OPTION[_BYNAME[name]]!.path!);
  }
  return out;
}

// The value at a dotted path, or null where nothing is there.
dynamic walk(dynamic node, String path) {
  final at = _walk(node, path);
  return identical(_ABSENT, at) ? null : at;
}

dynamic _walk(dynamic node, String path) {
  dynamic at = node;
  for (final key in path.split('.')) {
    if (at is! Map || !at.containsKey(key)) {
      return _ABSENT;
    }
    at = at[key];
  }
  return at;
}

// The set a client of these options (at their paths) uses, and the scheme of
// a set of one. A set is chosen by the values its schemes' slots hold too.
dynamic setOf([dynamic opts]) {
  final scope = <String, dynamic>{};
  final slots = [
    for (final set in config.sets)
      for (final s in (vs.getprop(set, 'scheme') as List? ?? const []))
        ...((vs.getprop(s, 'slot') as Map?)?.values ?? const [])
  ];
  for (final id in <String>{
    'auth.active',
    'auth.scheme',
    'server.name',
    'base',
    ...slots.whereType<String>()
  }) {
    final val = _walk(opts, pathOf(id));
    if (!identical(_ABSENT, val)) {
      place(scope, pathOf(id), val);
    }
  }
  dynamic held;
  try {
    held = ProjectNameSDK.test({}, scope).options();
  } catch (_) {
    // Options no client takes use no set; building the client says why.
    return null;
  }
  final name = walk(held, pathOf('auth.scheme'));
  return config.sets.where((s) => s is Map && name == s['name']).firstOrNull;
}

dynamic schemeOf([dynamic opts]) {
  final schemes = vs.getprop(setOf(opts), 'scheme');
  return schemes is List && 1 == schemes.length
      ? config.schemes
          .where((s) => s is Map && vs.getprop(schemes[0], 'name') == s['name'])
          .firstOrNull
      : null;
}

// Whether a client of these options would sign.
bool signs([dynamic opts]) {
  final schemes = vs.getprop(setOf(opts), 'scheme');
  return schemes is List &&
      schemes.any((s) => 'hmac' == vs.getprop(s, 'kind'));
}

// Options whose client the project refuses for want of the hmac feature,
// which this SDK lacks, pinned to a set placing a credential; null where none.
dynamic unsigned(dynamic opts) {
  final credential = vs.getprop(setOf(opts), 'credential');
  return !config.hasFeature('hmac') &&
          signs(opts) &&
          credential is List &&
          credential.isNotEmpty
      ? keyed(opts)
      : opts;
}

// The kinds of scheme that place a credential, and those that send it as given.
const List<String> PLACING = ['apikey', 'bearer', 'basic'];
const List<String> RAW = ['apikey', 'bearer'];

// A set's options, scheme by scheme; of a scheme that refreshes its token,
// the token.
List<String> setIds(dynamic set) {
  final ids = <String>[];
  final schemes = vs.getprop(set, 'scheme');
  for (final scheme in schemes is List ? schemes : const []) {
    final each = ['client', 'refresh'].contains(vs.getprop(scheme, 'kind'))
        ? [vs.getpath(scheme, 'slot.token')]
        : slotIds(scheme);
    for (final id in each) {
      if (id is String && !ids.contains(id)) {
        ids.add(id);
      }
    }
  }
  return ids;
}

// A test of where the credential goes needs a scheme of one of `kinds`, sent
// alone: options whose client would use another set, or that give the
// credential at another such scheme's options, are pinned to the first such
// scheme placing it where the primary does, each credential at the option of
// its slot; null where none.
dynamic keyed([dynamic opts, List<String> kinds = PLACING]) {
  opts ??= <String, dynamic>{};
  final schemes = config.schemes;
  final set = setOf(opts);
  final chosen = schemeOf(opts);
  if (null == set) {
    return opts;
  }
  bool held(List<String> ids) =>
      ids.any((id) => !identical(_ABSENT, _walk(opts, OPTION[id]!.path!)));
  final own = null == chosen ? setIds(set) : slotIds(chosen);
  final given = held(own)
      ? null
      : [
          for (final s in config.sets) ...(vs.getprop(s, 'scheme') as List)
        ]
          .where((s) => kinds.contains(vs.getprop(s, 'kind')) && held(slotIds(s)))
          .firstOrNull;
  if (null != chosen && kinds.contains(chosen['kind']) && null == given) {
    return opts;
  }
  final alone = [
    for (final s in config.sets)
      if (1 == (vs.getprop(s, 'scheme') as List).length)
        vs.getprop((vs.getprop(s, 'scheme') as List)[0], 'name')
  ];
  String where(dynamic s) => (vs.getpath(s, 'auth.in') ?? 'header').toString();
  final scheme = schemes
      .where((s) =>
          alone.contains(s['name']) &&
          kinds.contains(s['kind']) &&
          where(s) == where(schemes[0]))
      .firstOrNull;
  if (null == scheme) {
    return null;
  }
  final out = _copy(opts) as Map<String, dynamic>;
  final from = null == given ? own : slotIds(given);
  final to = slotIds(scheme);
  final values = [for (final id in from) _take(out, OPTION[id]!.path!.split('.'))];
  place(out, pathOf('auth.scheme'), scheme['name']);
  for (var i = 0; i < values.length; i++) {
    if (!identical(_ABSENT, values[i]) && i < to.length) {
      place(out, OPTION[to[i]]!.path!, values[i]);
    }
  }
  return out;
}

// Why a test of where the credential goes skips: no scheme places one alone where
// the client signs or sends several, or each encodes the key a raw case sends as given.
const String UNKEYED = 'a client of these options signs or sends several '
    'credentials, and this SDK declares no scheme placing one alone where its '
    'primary does';
const String UNRAW = 'this SDK declares no scheme sending a key as given where '
    'its primary places one';

// A scheme's options by slot, the credential's slot first.
List<String> slotIds(dynamic scheme) {
  final slot = scheme is Map ? scheme['slot'] : null;
  if (slot is! Map) {
    return <String>[];
  }
  final keys = slot.keys.map((key) => key.toString()).toList()
    ..sort((a, b) => _SLOTS.indexOf(a) - _SLOTS.indexOf(b));
  return [
    for (final key in keys)
      if (slot[key] is String) slot[key] as String
  ];
}

// The options giving a scheme (the first by default) `value` and `second` by slot.
Map<String, dynamic> credential(dynamic value, [dynamic second, dynamic scheme]) {
  final opts = <String, dynamic>{};
  final ids = null == scheme ? _BOUND : slotIds(scheme);
  for (var i = 0; i < ids.length; i++) {
    final val = 0 == i
        ? value
        : 1 == i
            ? second
            : null;
    if (null != val) {
      place(opts, settingPath(ids[i]), val);
    }
  }
  return opts;
}

// Where a test sets an option: where the generator sets it, else its path.
String settingPath(String id) => OPTION[id]?.home ?? OPTION[id]?.path ?? id;

// A value at a dotted path, merged with a map already there unless it replaces it.
void place(Map node, String path, dynamic value, [bool replace = false]) {
  final keys = path.split('.');
  var at = node;
  for (final key in keys.sublist(0, keys.length - 1)) {
    if (at[key] is! Map) {
      at[key] = <String, dynamic>{};
    }
    at = at[key];
  }
  final here = at[keys.last];
  at[keys.last] = !replace && here is Map && value is Map
      ? <String, dynamic>{...here, ...value}
      : value;
}

// The values a request carries under a header name, however it is spelled.
List<String> valuesOf(dynamic headers, String name) => [
      if (headers is Map)
        for (final entry in headers.entries)
          if (null != entry.value &&
              name.toLowerCase() == '${entry.key}'.toLowerCase())
            '${entry.value}'
    ];

// A header name in lower case, and with its first letter upper case.
List<String> spellings(String name) {
  final lower = name.toLowerCase();
  return [lower, lower[0].toUpperCase() + lower.substring(1)];
}

String _renamed(String path, List<List<String>> moves) {
  List<String>? move;
  for (final one in moves) {
    if ((path == one[0] || path.startsWith(one[0] + '.')) &&
        (null == move || move[0].length < one[0].length)) {
      move = one;
    }
  }
  return null == move ? path : move[1] + path.substring(move[0].length);
}

// The variables without a default in the address of this SDK's own server,
// which a live client that names no base has to give.
final List<String> _OPENVARS = <String>[
  for (final entry in (vs.getpath(config.options, pathOf('server.variable'))
          as Map? ??
      const {})
      .entries)
    if ([null, ''].contains(entry.value))
      pathOf('server.variable') + '.${entry.key}'
];

// A live client's options at their paths. One still unset, since the options
// switch off the map that holds it as `auth: null` does, puts the client in
// test mode, which no requirement binds.
dynamic live(dynamic opts) {
  final placed = atPath(opts ?? <String, dynamic>{});
  return _OPENVARS.isEmpty && !OPTION.values.any((entry) => entry.required)
      ? placed
      : _changed(placed, (out) {
          for (final path in _OPENVARS) {
            if (_vacant(out, path)) {
              _put(out, path.split('.'), 'v1');
            }
          }
          if (unsetOptions(out).isNotEmpty) {
            _put(out, OPTION['test.active']!.path!.split('.'), true);
          }
        });
}

// Deepest first, each value leaves the maps it emptied and merges into a map
// already at its new path.
dynamic _moved(dynamic opts, List<List<String>> moves) => moves.isEmpty
    ? opts
    : _changed(opts, (out) {
        for (final move in moves) {
          final val = _take(out, move[0].split('.'));
          if (!identical(_ABSENT, val)) {
            _put(out, move[1].split('.'), val);
          }
        }
      });

// The options the model requires, each with the value a test that leaves it
// out gives: the table's example, else one of its type.
final Map<String, dynamic> _ASKED = <String, dynamic>{
  for (final asked in OPTION.entries)
    if (asked.value.required)
      asked.key: asked.value.example ?? _typed(asked.value.path!),
}..removeWhere((id, value) => null == value);

// A plain value of the type the option spec gives a path, or null. A type that
// may be left out stands third in a list.
dynamic _typed(String path) {
  dynamic type = OPTSPEC;
  for (final key in path.split('.')) {
    final slot = vs.getprop(type, key);
    final optional = slot is List && 2 < slot.length && r'`$NOF`' == slot[0];
    type = optional ? slot[2] : slot;
  }
  if (type is num || [r'`$NUMBER`', r'`$INTEGER`'].contains(type)) {
    return 1;
  }
  if (type is bool || r'`$BOOLEAN`' == type) {
    return false;
  }
  if (type is Map || r'`$MAP`' == type) {
    return <String, dynamic>{};
  }
  if (type is List || r'`$LIST`' == type) {
    return <dynamic>[];
  }
  final text = type is String && (r'`$STRING`' == type || !type.startsWith(r'`$'));
  return text ? 'required' : null;
}

// Options at their paths, with the value of each required one a live client
// lacks, but for the paths in `left`: a feature's only where they, or the
// model, turn the feature on, and for the scheme the set their own credential
// chooses.
dynamic filled(dynamic opts, [List<String> left = const <String>[]]) {
  if (_ASKED.isEmpty) {
    return opts;
  }
  return _changed(opts ?? <String, dynamic>{}, (out) {
    if (true == walk(out, pathOf('test.active')) ||
        true == walk(out, pathOf('feature.test.active'))) {
      return;
    }
    for (final asked in _ASKED.entries) {
      final entry = OPTION[asked.key]!;
      if (left.contains(entry.path) ||
          !_vacant(out, entry.path!) ||
          (null != entry.feature && !turnedOn(out, entry.feature!))) {
        continue;
      }
      final name =
          'auth.scheme' == asked.key ? vs.getprop(setOf(out), 'name') : null;
      _put(out, entry.path!.split('.'),
          vs.clone(name is String && '' != name ? name : asked.value));
    }
  });
}

// The paths of the required options that these, and the config, leave unset.
List<String> unsetOptions(dynamic opts) => [
      for (final entry in OPTION.values)
        if (entry.required &&
            [null, ''].contains(vs.getpath(opts, entry.path)) &&
            [null, ''].contains(vs.getpath(config.options, entry.path)) &&
            (null == entry.feature || turnedOn(opts, entry.feature!)))
          entry.path!
    ];

// Whether a value put at a path would replace none.
bool _vacant(dynamic opts, String path) {
  dynamic node = opts;
  for (final key in path.split('.')) {
    if (node is! Map) {
      return false;
    }
    if (!node.containsKey(key)) {
      return true;
    }
    node = node[key];
  }
  return false;
}

// The options of a client that sets none, read once.
final dynamic _STARTED = ProjectNameSDK.test().options();

// Whether options at their paths, or the model, turn a feature on.
bool turnedOn(dynamic opts, String name) {
  final path = pathOf('feature.' + name + '.active');
  return true == (walk(opts, path) ?? walk(_STARTED, path));
}

// A copy of options, changed while a feature list is the map it names.
dynamic _changed(dynamic opts, void Function(Map<String, dynamic>) change) {
  if (opts is! Map) {
    return opts;
  }
  final out = _copy(opts) as Map<String, dynamic>;
  final list = out['feature'] is List ? out['feature'] as List : null;
  bool named(dynamic item) => item is Map && item['name'] is String;
  if (null != list) {
    out['feature'] = <String, dynamic>{
      for (final item in list.where(named))
        item['name'] as String: _copy(Map.of(item as Map)..remove('name')),
    };
  }
  change(out);
  if (null != list) {
    final fmap = out['feature'] is Map ? out['feature'] as Map : {};
    out['feature'] = [
      ...list.map((item) => named(item)
          ? <String, dynamic>{'name': item['name'], ...?fmap[item['name']]}
          : item),
      ...fmap.keys
          .where((name) => !list.any((item) => named(item) && name == item['name']))
          .map((name) => <String, dynamic>{'name': name, ...fmap[name]}),
    ];
  }
  return out;
}

const Object _ABSENT = Object();

dynamic _copy(dynamic val) => val is Map
    ? <String, dynamic>{
        for (final key in val.keys) key.toString(): _copy(val[key])
      }
    : val;

dynamic _take(Map node, List<String> keys) {
  final chain = <Map>[node];
  for (final key in keys.sublist(0, keys.length - 1)) {
    final next = chain.last[key];
    if (next is! Map) {
      return _ABSENT;
    }
    chain.add(next);
  }
  if (!chain.last.containsKey(keys.last)) {
    return _ABSENT;
  }
  final val = chain.last.remove(keys.last);
  for (var i = chain.length - 1; 0 < i && chain[i].isEmpty; i--) {
    chain[i - 1].remove(keys[i - 1]);
  }
  return val;
}

void _put(Map node, List<String> keys, dynamic val) {
  for (final key in keys.sublist(0, keys.length - 1)) {
    if (node[key] is! Map) {
      node[key] = <String, dynamic>{};
    }
    node = node[key];
  }
  final last = keys.last;
  node[last] = node[last] is Map && val is Map
      ? <String, dynamic>{...val, ...node[last]}
      : val;
}

// A client with features of a test's own, given as `extend`. Where this SDK
// retires that option, each active one joins the client after construction,
// at the end of its features, as the constructor would have added it.
ProjectNameSDK extendedClient(dynamic opts) {
  final placed = live(opts);
  if (null == OPTION['extend']?.retired ||
      placed is! Map ||
      placed['extend'] is! List) {
    return ProjectNameSDK(placed);
  }
  final List extend = placed.remove('extend');
  final client = ProjectNameSDK(placed);
  for (final f in extend) {
    if (true == f?.active) {
      client.utility().featureAdd(client.rootctx, f);
    }
  }
  return client;
}

// Counts the pipeline hooks an operation fires, and with `refuse` refuses the
// call at PrePoint, as rbac and cost do.
class HookProbe extends BaseFeature {
  final bool refuse;
  final Map<String, int> counts = {};

  HookProbe([this.refuse = false]) {
    name = 'hookprobe';
  }

  int count(String hook) => counts[hook] ?? 0;

  @override
  dynamic invokeHook(String hook, dynamic ctx) {
    counts[hook] = count(hook) + 1;
    if (refuse && 'PrePoint' == hook) {
      ctx.out['point'] = ctx.error('probe_refused', 'refused by the probe');
    }
    return null;
  }
}
