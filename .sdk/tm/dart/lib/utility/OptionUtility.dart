import '../OptionEntry.dart';
import '../Schema.dart';

import 'voxgig_struct.dart' as vs;

export '../OptionEntry.dart' show OptionEntry, OptionEarlier;
export '../Schema.dart' show OPTION;

// Each option in slot order, then what make-options derives, in the slots after.
final List<OptionEntry> _ENTRIES = OPTION.values.toList()
  ..sort((a, b) => a.slot - b.slot);

final int _SIZE = _ENTRIES.length;

final Map<String, OptionEntry> DERIVED = <String, OptionEntry>{
  'featureorder': OptionEntry(slot: _SIZE),
  'testmode': OptionEntry(slot: _SIZE + 1),
  'set': OptionEntry(slot: _SIZE + 2),
  'allowmethod': OptionEntry(
      slot: _SIZE + 3,
      derive: (options) => allowSet(_given(options, OPTION['allow.method']))),
  'allowop': OptionEntry(
      slot: _SIZE + 4,
      derive: (options) => allowSet(_given(options, OPTION['allow.op']))),
};

// The slot carrying a kind's credential: Basic's `user`, a signing key's `id`.
const Map<String, String> CREDENTIAL_SLOT = <String, String>{
  'apikey': 'key',
  'bearer': 'token',
  'basic': 'user',
  'hmac': 'id',
  'client': 'token',
  'refresh': 'token',
};

// Each feature's options by the key its source reads.
final Map<String, Map<String, OptionEntry>> _FEATURE = () {
  final out = <String, Map<String, OptionEntry>>{};
  for (final entry in _ENTRIES) {
    if (null != entry.feature && null != entry.key) {
      (out[entry.feature!] ??= <String, OptionEntry>{})[entry.key!] = entry;
    }
  }
  return out;
}();

// The active options by the path a caller sets them at.
final Map<String, OptionEntry> _AT = {
  for (final entry in _ENTRIES)
    if (entry.active) entry.path!: entry,
};

// Where a caller sets an option, by its id.
String optionPath(String id) => OPTION[id]?.path ?? id;

// An option's value, from the table the client's context carries.
dynamic option(dynamic ctx, OptionEntry? entry) {
  if (null == entry) {
    return null;
  }
  final table = _field(ctx, 'optable', (c) => c.optable);
  return table is List ? table[entry.slot] : _untabled(ctx, entry);
}

// A context built by hand has no table: its options map is read as
// make-options would read it, else its client's table, else its client's options.
dynamic _untabled(dynamic ctx, OptionEntry entry) {
  final client = _field(ctx, 'client', (c) => c.client);
  var options = _field(ctx, 'options', (c) => c.options);
  if (null == options) {
    final rootctx = _field(client, 'rootctx', (c) => c.rootctx);
    final table = _field(rootctx, 'optable', (c) => c.optable);
    if (table is List) {
      return table[entry.slot];
    }
    options = _clientOptions(client);
  }
  return null != entry.derive
      ? entry.derive!(options)
      : !entry.active
          ? entry.dflt
          : _given(options, entry);
}

// The value at an option's path, else the default make-options fills there.
dynamic _given(dynamic options, OptionEntry? entry) {
  if (null == entry?.path) {
    return null;
  }
  final val = vs.getpath(options, entry!.path);
  return null == val && entry.active ? vs.clone(entry.dflt) : val;
}

// A hand-built client or context may lack the field: it reads as absent.
dynamic _field(dynamic obj, String name, dynamic Function(dynamic) read) {
  if (obj is Map) {
    return obj[name];
  }
  try {
    return null == obj ? null : read(obj);
  } catch (_e) {
    return null;
  }
}

dynamic _clientOptions(dynamic client) {
  try {
    return null == client ? null : client.options();
  } catch (_e) {
    return null;
  }
}

dynamic configOption(dynamic ctx, OptionEntry? entry) => null == entry
    ? null
    : vs.getpath(
        vs.getprop(_field(ctx, 'config', (c) => c.config), 'options'),
        entry.path);

// The option a caller sets at a path, as the config's `needs` names it.
dynamic optionAt(dynamic ctx, String path) => option(ctx, _AT[path]);

// A feature's option by the key its source reads. The feature need not be in
// this SDK: one supplied by `extend` has only its place in the feature map.
dynamic featureOption(dynamic ctx, String name, String key) {
  final entry = _FEATURE[name]?[key];
  if (null != entry) {
    return option(ctx, entry);
  }
  final fopts = vs.getprop(option(ctx, OPTION['feature']), name);
  return fopts is Map ? fopts[key] : null;
}

String featurePath(String name, String key) =>
    _FEATURE[name]?[key]?.path ??
    optionPath('feature') + '.' + name + '.' + key;

// One predicate for the constructor's credential check and the mark a call
// carries: whether the secrets or station feature supplies the credential.
bool secretsActive(dynamic ctx) =>
    true == featureOption(ctx, 'secrets', 'active') ||
    true == featureOption(ctx, 'station', 'active');

// A feature's options by the keys its source reads, a dotted key as a member.
Map<String, dynamic> featureOptions(dynamic ctx, String name) {
  final set = vs.getprop(option(ctx, OPTION['feature']), name);
  dynamic out = set is Map ? set : <String, dynamic>{};
  final own = _FEATURE[name];
  if (null != own) {
    final prefix = optionPath('feature') + '.' + name + '.';
    // Every path a key replaces goes before any key is placed: a key may be another's path.
    for (final key in own.keys) {
      final path = own[key]!.path!;
      if (path.startsWith(prefix) && path != prefix + key) {
        out = _without(out, path.substring(prefix.length).split('.'));
      }
    }
    for (final key in own.keys) {
      final val = option(ctx, own[key]);
      if (null != val) {
        out = _within(out, key.split('.'), val);
      }
    }
  }
  return _stringKeyed(out);
}

Map<String, dynamic> _stringKeyed(dynamic map) => <String, dynamic>{
      if (map is Map)
        for (final key in map.keys) key.toString(): map[key]
    };

// A copy of a map without the value at a path, and without a map that held only it.
dynamic _without(dynamic map, List<String> keys) {
  final key = keys.first;
  if (map is! Map || !map.containsKey(key)) {
    return map;
  }
  final out = _stringKeyed(map);
  if (1 == keys.length) {
    out.remove(key);
    return out;
  }
  final inner = _without(map[key], keys.sublist(1));
  if (inner is Map && inner.isEmpty) {
    out.remove(key);
  } else {
    out[key] = inner;
  }
  return out;
}

// A copy of a map with a value at a path, making the maps on the way.
Map<String, dynamic> _within(dynamic map, List<String> keys, dynamic val) {
  final out = _stringKeyed(map);
  final key = keys.first;
  out[key] = 1 == keys.length ? val : _within(out[key], keys.sublist(1), val);
  return out;
}

// Each option read once at its path, or its default where it is off, then the derived values.
List<dynamic> makeOptionTable(dynamic opts, Map<String, dynamic> derived) {
  final table = <dynamic>[];
  for (final entry in _ENTRIES) {
    table.add(
        entry.active ? vs.getpath(opts, entry.path) : vs.clone(entry.dflt));
  }
  table.addAll([
    derived['featureorder'],
    derived['testmode'],
    derived['set'],
    derived['allowmethod'],
    derived['allowop'],
  ]);
  return table;
}

// The refusal for the deepest path a caller set in a former form or path, at
// all where retired, or as a credential no scheme reads, and of paths as
// deep, the first in the table. A path an active option took over is refused
// as moved.
({String code, String at, String text})? refusedOption(dynamic opts) {
  ({String code, String at, String text})? refused;
  bool deeper(String at) => null == refused || _depth(refused.at) < _depth(at);
  bool present(String at) => !identical(_ABSENT, _walk(opts, at));
  for (final entry in _ENTRIES) {
    final earlier = entry.earlier;
    if (null != earlier &&
        deeper(earlier.at) &&
        _former(_walk(opts, earlier.at), earlier.at, earlier.from)) {
      refused = (code: earlier.code, at: earlier.at, text: earlier.text);
    }
    for (final at in entry.active ? entry.was : const <String>[]) {
      if (deeper(at) && present(at)) {
        refused = (
          code: 'option_moved',
          at: at,
          text: 'has moved: set ' + _movedTo(at) + ' instead'
        );
      }
    }
    if (null != entry.retired && deeper(entry.path!) && present(entry.path!)) {
      refused = (
        code: 'option_retired',
        at: entry.path!,
        text: 'is retired: ' + entry.retired!
      );
    }
    for (final at in null == entry.unused
        ? const <String>[]
        : [entry.path!, ...entry.was]) {
      if (deeper(at) && present(at) && '' == _movedTo(at)) {
        refused = (
          code: 'option_unused',
          at: at,
          text: 'is not used: ' + entry.unused!
        );
      }
    }
  }
  return refused;
}

int _depth(String path) => path.split('.').length;

const Object _ABSENT = Object();

// The value at a path, null included; _ABSENT where nothing is there.
dynamic _walk(dynamic map, String path) {
  dynamic node = map;
  for (final key in path.split('.')) {
    if (node is! Map || !node.containsKey(key)) {
      return _ABSENT;
    }
    node = node[key];
  }
  return node;
}

// A value of the kind an option's former form took. A map where the options
// now sit beneath the same path is the former form only with a key of its own.
bool _former(dynamic val, String at, String from) {
  if (kindOf(val) != from) {
    return false;
  }
  if ('map' != from) {
    return true;
  }
  final keys = _ENTRIES
      .where((entry) => entry.active && entry.path!.startsWith(at + '.'))
      .map((entry) => entry.path!.substring(at.length + 1).split('.')[0])
      .toList();
  return keys.isEmpty ||
      (val as Map).keys.any((key) => !keys.contains(key.toString()));
}

// Where an option set at a former path is set now: each option that names it.
String _movedTo(String at) => (_ENTRIES
        .where((entry) => entry.active && entry.was.contains(at))
        .map((entry) => entry.path!)
        .toList()
      ..sort())
    .join(' or ');

// A value's kind as the table's former forms name it.
String kindOf(dynamic val) => null == val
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

// Whether a map holds a key at a path, whatever its value.
bool isSet(dynamic map, String path) => !identical(_ABSENT, _walk(map, path));

// The client's set of schemes, none where auth is off; `declaredSet` either way.
dynamic authSet(dynamic ctx) =>
    false == option(ctx, OPTION['auth.active']) ? null : declaredSet(ctx);

dynamic declaredSet(dynamic ctx) {
  final chosen = option(ctx, DERIVED['set']);
  if (null != chosen) {
    return chosen;
  }
  final sets = vs.getprop(_field(ctx, 'config', (c) => c.config), 'sets');
  return sets is List && sets.isNotEmpty ? sets[0] : null;
}

// A credential's value: what the secrets feature resolved, else the option's.
dynamic heldOption(dynamic ctx, String? id) {
  if (null == id) {
    return null;
  }
  final held = _held(_field(ctx, 'client', (c) => c.client), id);
  return held is String && '' != held ? held : option(ctx, OPTION[id]);
}

// The feature is found by name: a field it planted on the client would be
// private to its own library.
dynamic _held(dynamic client, String id) {
  try {
    for (final f in client.features) {
      if ('secrets' == f.name) {
        return f.credential(id);
      }
    }
  } catch (_e) {}
  return null;
}

// Unused here, kept for a project's own code: the set's first scheme, a slot's option.
dynamic authScheme(dynamic ctx) =>
    false == option(ctx, OPTION['auth.active']) ? null : declaredScheme(ctx);

dynamic declaredScheme(dynamic ctx) {
  final schemes = vs.getprop(declaredSet(ctx), 'scheme');
  final first = schemes is List && schemes.isNotEmpty ? schemes[0] : null;
  final declared = vs.getprop(_field(ctx, 'config', (c) => c.config), 'schemes');
  return (declared is List
          ? declared.firstWhere(
              (s) => null != first && vs.getprop(first, 'name') == vs.getprop(s, 'name'),
              orElse: () => null)
          : null) ??
      first;
}

// The id of the option a slot of a scheme reads; the credential's slot by default.
String? slotId(dynamic scheme, [String? slot]) {
  final id = vs.getprop(vs.getprop(scheme, 'slot'),
      slot ?? CREDENTIAL_SLOT[vs.getprop(scheme, 'kind')]);
  return id is String ? id : null;
}

dynamic slotOption(dynamic ctx, dynamic scheme, [String? slot]) {
  final id = slotId(scheme, slot);
  return null == id ? null : option(ctx, OPTION[id]);
}

// The names an allow option lists, upper-cased.
Set<String> allowSet(dynamic list) => list is! List
    ? <String>{}
    : list
        .whereType<String>()
        .map((name) => name.trim().toUpperCase())
        .where((name) => '' != name)
        .toSet();

bool allows(dynamic set, dynamic item) =>
    item is String && set is Set && set.contains(item.toUpperCase());

// An allow option's value as a refusal quotes it: its names, comma-separated.
String allowText(dynamic list) =>
    list is List ? list.map((name) => '$name').join(',') : '${list ?? ''}';
