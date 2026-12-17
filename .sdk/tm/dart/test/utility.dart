// Shared utility functions for unit tests.
//
// Provides the sdk-test-control.json loader (per-SDK skip control), the
// env-override helper for live-mode configuration, and test data path
// resolution. Port of the donor ts test/utility.ts.

import 'dart:convert';
import 'dart:io';

import 'harness.dart' show T;

import '../lib/ProjectNameSDK.dart';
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
  'base', 'prefix', 'suffix', 'server', 'apikey', 'secret'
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

// Options a test writes at the generator's paths, at this SDK's model paths.
dynamic atPath(dynamic opts) => _moved(opts, _TO_PATH);

// Options this SDK hands back, where the generator sets them.
dynamic atHome(dynamic opts) => _moved(opts, _TO_HOME);

// Where this SDK's model sets what the generator sets at a path, and back.
String pathOf(String home) => _renamed(home, _TO_PATH);

String homeOf(String path) => _renamed(path, _TO_HOME);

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

// A live client's options at their paths. Where the model requires an option
// they leave unset, the client is in test mode, which exempts it, as the
// shared corpus runner builds its clients.
dynamic live(dynamic opts) {
  final placed = atPath(opts ?? <String, dynamic>{});
  final unset = OPTION.values.any((entry) =>
      entry.required && [null, ''].contains(vs.getpath(placed, entry.path)));
  if (unset && placed is Map) {
    _put(placed, OPTION['test.active']!.path!.split('.'), true);
  }
  return placed;
}

// Deepest first, each value leaves the maps it emptied and merges into a map
// already at its new path. A feature list is moved as the map it names.
dynamic _moved(dynamic opts, List<List<String>> moves) {
  if (moves.isEmpty || opts is! Map) {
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
  for (final move in moves) {
    final val = _take(out, move[0].split('.'));
    if (!identical(_ABSENT, val)) {
      _put(out, move[1].split('.'), val);
    }
  }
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
