import '../OptionEntry.dart';
import '../Schema.dart';

import 'voxgig_struct.dart' as vs;

export '../OptionEntry.dart' show OptionEntry;
export '../Schema.dart' show OPTION;

// Each option in slot order, then what make-options derives, in the slots after.
final List<OptionEntry> _ENTRIES = OPTION.values.toList()
  ..sort((a, b) => a.slot - b.slot);

final int _SIZE = _ENTRIES.length;

final Map<String, OptionEntry> DERIVED = <String, OptionEntry>{
  'featureorder': OptionEntry(slot: _SIZE),
  'testmode': OptionEntry(slot: _SIZE + 1),
  'scheme': OptionEntry(slot: _SIZE + 2),
  'allowmethod': OptionEntry(
      slot: _SIZE + 3,
      derive: (options) =>
          allowSet(vs.getpath(options, optionPath('allow.method')))),
  'allowop': OptionEntry(
      slot: _SIZE + 4,
      derive: (options) =>
          allowSet(vs.getpath(options, optionPath('allow.op')))),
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
          : null == entry.path
              ? null
              : vs.getpath(options, entry.path);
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

// One predicate for the constructor's credential check and the mark a call carries.
bool secretsActive(dynamic ctx) =>
    true == featureOption(ctx, 'secrets', 'active');

// A feature's options in the shape its own model declares, wherever a project sets them.
Map<String, dynamic> featureOptions(dynamic ctx, String name) {
  final out = <String, dynamic>{};
  final given = vs.getprop(option(ctx, OPTION['feature']), name);
  if (given is Map) {
    given.forEach((k, v) => out[k.toString()] = v);
  }
  final own = _FEATURE[name];
  if (null != own) {
    final prefix = optionPath('feature') + '.' + name + '.';
    // Every moved key goes before any is restored, since options may swap paths.
    for (final key in own.keys) {
      final path = own[key]!.path!;
      if (path.startsWith(prefix) && path != prefix + key) {
        out.remove(path.substring(prefix.length).split('.')[0]);
      }
    }
    for (final key in own.keys) {
      final val = option(ctx, own[key]);
      if (null != val) {
        out[key] = val;
      }
    }
  }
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
    derived['scheme'],
    derived['allowmethod'],
    derived['allowop'],
  ]);
  return table;
}

// Where a caller set a moved or retired option: the first, by id. A null
// set there counts, as `auth: null` does.
({OptionEntry entry, String at, bool moved})? refusedOption(dynamic opts) {
  for (final entry in _ENTRIES) {
    for (final at in entry.was) {
      if (isSet(opts, at)) {
        return (entry: entry, at: at, moved: true);
      }
    }
    if (null != entry.retired && isSet(opts, entry.path!)) {
      return (entry: entry, at: entry.path!, moved: false);
    }
  }
  return null;
}

// Whether a map holds a key at a path, whatever its value.
bool isSet(dynamic map, String path) {
  final keys = path.split('.');
  var node = map;
  for (final key in keys.sublist(0, keys.length - 1)) {
    node = node is Map ? node[key] : null;
  }
  return node is Map && node.containsKey(keys.last);
}

// The names a comma-separated allow option lists, upper-cased.
Set<String> allowSet(dynamic list) => list is! String
    ? <String>{}
    : list
        .split(',')
        .map((name) => name.trim().toUpperCase())
        .where((name) => '' != name)
        .toSet();

bool allows(dynamic set, dynamic item) =>
    item is String && set is Set && set.contains(item.toUpperCase());
