import '../ProjectNameError.dart';
import '../Schema.dart';

import 'voxgig_struct.dart' as vs;

import 'CleanUtility.dart';
import 'ErrUtility.dart';
import 'FetcherUtility.dart';
import 'OptionUtility.dart' hide secretsActive;
import 'OptionUtility.dart' as option_utility show secretsActive;
import 'PlainUtility.dart' show nameMap, sentForm;
import 'PrepareHeadersUtility.dart' show dropHeaders;

// The auth options a scheme sets, by the key after `auth.` in each option's id.
const List<String> _SCHEME_AUTH = ['prefix', 'name'];

// The options that hold names with their values.
const List<String> _NAMED = ['headers', 'params', 'server.variable'];

// A credential is one by its record, wherever the model moves it.
final List<OptionEntry> _SECRETS =
    OPTION.values.where((entry) => entry.active && entry.secret).toList();

// The options whose type the spec cannot default: lists and integers.
final List<OptionEntry> _TYPED =
    OPTION.values.where((entry) => entry.active && null != entry.dflt).toList();

dynamic makeOptions(dynamic ctx) {
  final utility = ctx.utility;
  final options = ctx.options;
  final given = options is Map ? options : const <String, dynamic>{};

  dynamic config = ctx.config ?? {};
  dynamic cfgopts = vs.getprop(config, 'options') ?? {};
  final sdkname = (vs.getpath(config, 'main.name') ?? 'SDK').toString();

  dynamic opts = vs.clone(given);
  for (final id in _NAMED) {
    final names = sentForm(nameMap(_read(given, id)));
    if (null != names) {
      _place(opts, optionPath(id), vs.clone(names));
    }
  }

  // Registered BEFORE validation, so refusing a mistyped credential is clean too.
  final cleanopts = <String, dynamic>{...CLEAN_DEFAULTS};
  for (final layer in [cfgopts, opts]) {
    for (final key in CLEAN_SETTINGS) {
      final val = _read(layer, 'clean.' + key);
      if (null != val && kindOf(val) == kindOf(CLEAN_DEFAULTS[key])) {
        cleanopts[key] = val;
      }
    }
  }
  final cleancfg = makeCleanConfig(cleanopts);
  final cleanctx = {'cleancfg': cleancfg};
  _addSensitiveOptions(cleanctx, opts);
  for (final raw in [
    ...cleanValues(_read(cfgopts, 'clean.values')),
    ...cleanValues(_read(opts, 'clean.values')),
  ]) {
    cleanAdd(cleanctx, raw);
  }

  ProjectNameError refusal(String code, String msg) =>
      ProjectNameError(code, clean(cleanctx, msg), ctx);

  // Feature add-order. `options.feature` may be given as an ordered List of
  // { name, active, ...opts } entries (the List position IS the order in
  // which features are added), or as a { name: {opts} } map. Normalize a
  // List to a map (so merge/validate are unchanged) and remember the
  // explicit order; a map defaults to test-first so the `test` mock
  // transport is installed as the base of the transport wrapper chain.
  final featureorder = <String>[];
  final rawFeature = vs.getprop(opts, 'feature');
  if (rawFeature is List) {
    final fmap = <String, dynamic>{};
    for (final entry in rawFeature) {
      if (entry is Map && null != vs.getprop(entry, 'name')) {
        final fname = vs.getprop(entry, 'name').toString();
        final fopts = <String, dynamic>{};
        entry.forEach((k, v) {
          if ('name' != k) {
            fopts[k.toString()] = v;
          }
        });
        fmap[fname] = fopts;
        featureorder.add(fname);
      }
    }
    opts['feature'] = fmap;
  }
  _addSecrets(cleanctx, opts);

  // Refused before validation: an option in a former form, at a former path,
  // retired, or a credential no scheme reads, saying why.
  final refused = refusedOption(opts);
  if (null != refused) {
    throw refusal(
        refused.code, sdkname + ': the ' + refused.at + ' option ' + refused.text);
  }

  // Either switch puts the client in test mode; the mock transport is on
  // unless the caller switched the feature off itself.
  if (true == _read(opts, 'test.active') &&
      null != vs.getpath(config, 'feature.test') &&
      !isSet(opts, featurePath('test', 'active'))) {
    _place(opts, featurePath('test', 'active'), true);
  }

  // The chosen set's auth options and exchange sit beneath the caller's, as
  // the primary's do. A set of several schemes places each where the API
  // declares it.
  final chosen = _authSet(refusal, config, given, opts, cfgopts, sdkname);
  final set = chosen?.set;
  if (null != set) {
    final schemes = _list(vs.getprop(set, 'scheme'));
    final lone = 1 == schemes.length ? schemes[0] : null;
    final placed = null != lone
        ? null
        : _SCHEME_AUTH
            .where((key) => !_unset(_read(given, 'auth.' + key)))
            .firstOrNull;
    if (null != placed) {
      throw refusal(
          'set_placement',
          sdkname +
              ": the auth set '" +
              '${vs.getprop(set, 'name')}' +
              "' places each of its schemes where the API declares it, so it "
                  'takes no ' +
              optionPath('auth.' + placed) +
              ' option');
    }
    final secretname = vs.getpath(opts, featurePath('secrets', 'name'));
    if (null == lone &&
        null != vs.getpath(config, 'feature.secrets') &&
        secretname is String &&
        '' != secretname) {
      throw refusal(
          'secrets_name',
          sdkname +
              ": the auth set '" +
              '${vs.getprop(set, 'name')}' +
              "' asks the secrets feature for each of its credentials by its "
                  "option's id, so it takes no " +
              featurePath('secrets', 'name') +
              ' option');
    }
    final loneauth = vs.getprop(lone, 'auth');
    if (null == lone || loneauth is Map) {
      cfgopts = _schemeAuth(cfgopts, loneauth is Map ? loneauth : const {});
    }
    final exchanged = _setExchange(config, cfgopts, set);
    config = exchanged[0];
    cfgopts = exchanged[1];
  }

  final fdefaults =
      _featureDefaults(vs.getprop(config, 'feature'), opts, cfgopts);
  if (!identical(fdefaults, vs.getprop(opts, 'feature'))) {
    opts['feature'] = fdefaults;
  }

  // Custom utility overrides.
  final customUtils = _read(opts, 'utility') ?? {};
  for (final item in vs.items(customUtils)) {
    utility.setUtility(item[0], item[1]);
  }

  // Dart specific: the (function-valued) system.fetch is put back after
  // validate, defaulting to the dart:io transport.
  final sysFetch = _read(given, 'system.fetch') ?? httpFetch;

  // Cloned: the module-level Config must not carry one client's options into the next.
  final beneath = vs.clone(cfgopts);
  // A header of the caller's replaces the default of its name in any case.
  final headers = _read(opts, 'headers');
  if (headers is Map) {
    dropHeaders(_read(beneath, 'headers'),
        [for (final name in headers.keys) '$name'.toLowerCase()]);
  }
  opts = _overlay(beneath, opts);
  for (final entry in _TYPED) {
    if (!isSet(opts, entry.path!)) {
      _place(opts, entry.path!, vs.clone(entry.dflt));
    }
  }
  _addSecrets(cleanctx, opts);

  try {
    opts = vs.validate(opts, _givenOptspec(OPTSPEC, opts));
  } catch (err) {
    throw refusal('options_invalid', errmsg(err));
  }

  _place(opts, optionPath('system.fetch'), sysFetch);

  final authoff = false == _read(opts, 'auth.active');

  final testmode = true == _read(opts, 'test.active') ||
      true == vs.getpath(opts, featurePath('test', 'active'));

  // A feature's option is asked for only where that feature is on.
  OptionEntry? unset;
  for (final entry in testmode ? const <OptionEntry>[] : OPTION.values) {
    final val = vs.getpath(opts, entry.path);
    if (entry.required &&
        (null == val || '' == val) &&
        (null == entry.feature || _featureActive(opts, entry.feature!))) {
      unset = entry;
      break;
    }
  }
  if (null != unset) {
    throw refusal(
        'option_required', sdkname + ': the ' + unset.path! + ' option is required');
  }

  // A server named by the caller gives the base URL, unless the caller gave
  // one, and its variables' defaults, beneath the caller's.
  final named = _read(given, 'server.name');
  final givenbase = _read(given, 'base');
  var variables = _read(opts, 'server.variable');
  if (named is String) {
    final servers = _list(vs.getprop(config, 'servers'));
    final found = servers.firstWhere(
        (s) => named == vs.getprop(s, 'name'),
        orElse: () => null);
    if (null == found) {
      throw refusal(
          'server_unknown',
          sdkname +
              ": no server is named '" +
              named +
              "': the API declares " +
              (servers.isEmpty
                  ? 'none'
                  : servers.map((s) => '${vs.getprop(s, 'name')}').join(', ')));
    }
    if (givenbase is! String || '' == givenbase) {
      _place(opts, optionPath('base'), vs.getprop(found, 'url'));
    }
    variables = _overlay(vs.clone(vs.getprop(found, 'variables') ?? {}),
        sentForm(nameMap(_read(given, 'server.variable'))));
    _place(opts, optionPath('server.variable'), variables);
  }

  final base = _read(opts, 'base');
  if (base is String && base.contains('{')) {
    final vars = variables is Map ? variables : const {};
    _place(
        opts,
        optionPath('base'),
        base.replaceAllMapped(RegExp(r'\{([A-Za-z0-9_]+)\}'), (m) {
          final name = m.group(1) as String;
          final raw = vars[name];
          final val = raw is String ? raw : '';
          if ('' == val) {
            if (testmode) {
              return 'test-' + name;
            }
            throw refusal(
                'server_var_required',
                "$sdkname: the server variable '$name' is required: "
                        "the API base URL is '$base' — pass " +
                    _passed(optionPath('server.variable'), "{ $name: '...' }") +
                    ' in the SDK options');
          }
          return val;
        }));
  }

  // An active feature is one this SDK generates or an extend instance carries.
  final cfgfeature = vs.getprop(config, 'feature');
  final generated = <String>[
    if (cfgfeature is Map) ...cfgfeature.keys.map((k) => k.toString())
  ]..sort();
  final extend = _read(opts, 'extend');
  final extended = <String>[
    if (extend is List)
      for (final f in extend) _featureName(f)
  ];
  final fmap = vs.getprop(opts, 'feature');
  final unknown = (fmap is Map
          ? (fmap.keys.map((k) => k.toString()).toList()..sort())
          : <String>[])
      .where((fname) =>
          true == vs.getprop(fmap[fname], 'active') &&
          !generated.contains(fname) &&
          !extended.contains(fname))
      .firstOrNull;
  if (null != unknown) {
    throw refusal(
        'feature_unknown',
        sdkname +
            ": no feature is named '" +
            unknown +
            "': the SDK generates " +
            (generated.isEmpty ? 'none' : generated.join(', ')));
  }

  // Where the project requires its credential, a client is refused without
  // the chosen set's, unless auth is off, the client is in test mode, or the
  // secrets or station feature supplies it later. With none chosen, every set
  // is named.
  final required = _list(vs.getprop(config, 'sets'))
      .where((s) => _list(vs.getprop(s, 'credential')).isNotEmpty)
      .toList();
  final credential = (null != set
          ? _list(vs.getprop(set, 'credential')).map((id) => optionPath('$id'))
          : _list(vs.getprop(config, 'credential')).map((path) => '$path'))
      .toList();
  final missing = credential.where((path) {
    final val = vs.getpath(opts, path);
    return val is! String || '' == val;
  }).toList();
  if (missing.isNotEmpty && !authoff && !testmode && !secretsActive(opts)) {
    throw refusal(
        'auth_required',
        sdkname +
            ': the API requires a credential: ' +
            ('first' == chosen?.by && 1 < required.length
                ? 'set ' +
                    required
                        .map((s) => _list(vs.getprop(s, 'credential'))
                            .map((id) => '`' + optionPath('$id') + '`')
                            .join(' and '))
                        .join(', or ')
                : 'set the ' +
                    missing.join(' and ') +
                    ' option' +
                    (1 < missing.length ? 's' : '')) +
            ', or, for a client that calls only endpoints needing no credential, '
                'set ' +
            optionPath('auth.active') +
            ' to false');
  }

  if (null != set && !authoff) {
    _place(opts, optionPath('auth.scheme'), vs.getprop(set, 'name'));
    final signs = _list(vs.getprop(set, 'scheme'))
        .where((s) => 'hmac' == vs.getprop(s, 'kind'))
        .firstOrNull;
    if (_list(vs.getprop(set, 'credential')).isNotEmpty &&
        null != signs &&
        !testmode &&
        true != vs.getpath(opts, featurePath('hmac', 'active'))) {
      throw refusal(
          'hmac_inactive',
          sdkname +
              ": the auth scheme '" +
              '${vs.getprop(signs, 'name')}' +
              "' signs every request, and the hmac feature that signs " +
              (generated.contains('hmac')
                  ? 'is not active: set ' + featurePath('hmac', 'active') + ', or'
                  : 'is not in this SDK:') +
              ' choose another scheme with ' +
              optionPath('auth.scheme'));
    }
  }

  // Resolve the feature add-order: an explicit List order (above) wins, and
  // the names it leaves out follow it test-first, then sorted, so the
  // outcome is deterministic and `test` is the base transport of a map.
  {
    final featureMap = vs.getprop(opts, 'feature') ?? {};
    final listed = <String>[
      for (final it in vs.items(featureMap)) it[0].toString()
    ];
    // A feature this SDK generates is placed too where its switch sits outside the map.
    for (final n in generated) {
      if (!listed.contains(n) &&
          true == vs.getpath(opts, featurePath(n, 'active'))) {
        listed.add(n);
      }
    }
    final names = listed.where((n) => !featureorder.contains(n)).toList();
    names.sort();
    if (names.remove('test')) {
      names.insert(0, 'test');
    }
    // Station sits just outside the base transport (inside retry, cache and
    // netsim), or its wire-truth events would be recorded outside them.
    if (names.remove('station')) {
      names.insert(names.indexOf('test') + 1, 'station');
    }
    featureorder.addAll(names);
  }

  // Beside the options, not in them: options() hands them to callers.
  ctx.cleancfg = cleancfg;

  // Again over the merged result: the config's own defaults can carry one.
  _addSensitiveOptions(cleanctx, opts);

  // Last, once the options are final: each is read here, once, by its path.
  ctx.optable = makeOptionTable(opts, {
    'featureorder': featureorder,
    'testmode': testmode,
    'set': null == set || authoff ? null : vs.clone(set),
    'allowmethod': allowSet(_read(opts, 'allow.method')),
    'allowop': allowSet(_read(opts, 'allow.op')),
  });

  return opts;
}

// What a client chose: its set, and whether by name, by its values, or as the first.
typedef _Chosen = ({dynamic set, String by});

// The set the caller names, else the server in use's, else the first whose
// every credential has a value, else the first.
_Chosen? _authSet(ProjectNameError Function(String, String) refusal,
    dynamic config, dynamic given, dynamic opts, dynamic cfgopts, String sdkname) {
  final sets = _list(vs.getprop(config, 'sets'));
  if (false == _read(given, 'auth.active') || sets.isEmpty) {
    return null;
  }

  final servers = _list(vs.getprop(config, 'servers'));
  final named = _read(given, 'server.name');
  final givenbase = _read(given, 'base');
  final server = named is String
      ? servers.firstWhere((s) => named == vs.getprop(s, 'name'),
          orElse: () => null)
      : givenbase is! String || '' == givenbase
          ? servers.firstOrNull
          : null;
  final asked = _read(given, 'auth.scheme');
  final name = asked is String && '' != asked
      ? asked
      : vs.getprop(server, 'set') ?? vs.getprop(server, 'scheme');
  if (name is String && '' != name) {
    return (set: _namedSet(refusal, sets, name, sdkname), by: 'name');
  }

  bool value(dynamic id) {
    if (id is! String) {
      return false;
    }
    final val = vs.getpath(opts, optionPath(id)) ?? vs.getpath(cfgopts, optionPath(id));
    return val is String && '' != val;
  }

  final met = sets.firstWhere(
      (set) => _list(vs.getprop(set, 'scheme')).every((s) => _schemeMet(s, value)),
      orElse: () => null);
  return null != met ? (set: met, by: 'met') : (set: sets[0], by: 'first');
}

// A scheme has what it sends with: every slot's credential, or for a kind
// that refreshes its token, the token or what refreshes it.
bool _schemeMet(dynamic scheme, bool Function(dynamic) value) {
  final slot = vs.getprop(scheme, 'slot');
  final kind = vs.getprop(scheme, 'kind');
  dynamic at(String key) => vs.getprop(slot, key);
  return 'client' == kind
      ? value(at('token')) || (value(at('id')) && value(at('secret')))
      : 'refresh' == kind
          ? value(at('token')) || value(at('refresh'))
          : (slot is Map ? slot.values : const []).every(value);
}

// A set by its name, its schemes' names joined by + in any order, else the
// set a declared scheme, or a kind only one scheme has, is sent alone in.
dynamic _namedSet(ProjectNameError Function(String, String) refusal,
    List<dynamic> sets, String name, String sdkname) {
  String key(String n) => (n.split('+')..sort()).join('+');
  final found = sets.firstWhere(
      (set) => key(name) == key('${vs.getprop(set, 'name') ?? ''}'),
      orElse: () => null);
  if (null != found) {
    return found;
  }

  final schemes = [for (final set in sets) ..._list(vs.getprop(set, 'scheme'))];
  final kinded = <String>[];
  for (final s in schemes) {
    final sname = '${vs.getprop(s, 'name') ?? ''}';
    if (name == vs.getprop(s, 'kind') && !kinded.contains(sname)) {
      kinded.add(sname);
    }
  }
  final scheme = schemes.any((s) => name == vs.getprop(s, 'name'))
      ? name
      : 1 == kinded.length
          ? kinded[0]
          : null;
  List<String> holding(List<String> names) => sets
      .where((set) => _list(vs.getprop(set, 'scheme'))
          .any((s) => names.contains(vs.getprop(s, 'name'))))
      .map((set) => '${vs.getprop(set, 'name')}')
      .toList();

  if (null != scheme) {
    final alone = sets.firstWhere((set) {
      final held = _list(vs.getprop(set, 'scheme'));
      return 1 == held.length && scheme == vs.getprop(held[0], 'name');
    }, orElse: () => null);
    if (null != alone) {
      return alone;
    }
    final sending = holding([scheme]);
    throw refusal(
        'scheme_unknown',
        sdkname +
            ": no set sends the auth scheme '" +
            scheme +
            "' alone: name " +
            (1 == sending.length ? 'the set ' : 'one of the sets ') +
            sending.map((n) => "'" + n + "'").join(', '));
  }

  if (1 < kinded.length) {
    throw refusal(
        'scheme_ambiguous',
        sdkname +
            ': the API declares ' +
            '${kinded.length}' +
            " '" +
            name +
            "' schemes: name one of " +
            holding(kinded).join(', '));
  }

  final names = sets
      .map((set) => '${vs.getprop(set, 'name') ?? ''}')
      .where((n) => '' != n)
      .toList();
  throw refusal(
      'scheme_unknown',
      sdkname +
          ": no auth scheme is named '" +
          name +
          "': the API declares " +
          (names.isEmpty ? 'none' : names.join(', ')));
}

// The chosen set's exchange in the feature's options, where the model's hold
// the primary's. A key bound to an option of its own goes to that option.
List<dynamic> _setExchange(dynamic config, dynamic cfgopts, dynamic set) {
  final scheme = _list(vs.getprop(set, 'scheme'))
      .where((s) => vs.getprop(s, 'exchange') is Map)
      .firstOrNull;
  final exchange = vs.getprop(scheme, 'exchange');
  final secrets = vs.getpath(config, 'feature.secrets');
  final fopts = vs.getprop(secrets, 'options');
  if (exchange is! Map || fopts is! Map) {
    return [config, cfgopts];
  }
  final block = featurePath('secrets', 'exchange');
  final own = <String, dynamic>{};
  var placed = cfgopts;
  for (final key in exchange.keys) {
    final bound = 'scope' == '$key' ? vs.getpath(scheme, 'slot.scope') : null;
    final at = bound is String
        ? optionPath(bound)
        : featurePath('secrets', 'exchange.' + '$key');
    if (block + '.' + '$key' == at) {
      own['$key'] = vs.clone(exchange[key]);
    } else {
      if (identical(placed, cfgopts)) {
        placed = vs.clone(cfgopts);
      }
      _place(placed, at, vs.clone(exchange[key]));
    }
  }
  final options = <String, dynamic>{
    for (final e in fopts.entries) '${e.key}': e.value,
    'exchange': _overlay(vs.clone(fopts['exchange'] ?? <String, dynamic>{}), own),
  };
  final feature = vs.getprop(config, 'feature') as Map;
  return [
    <String, dynamic>{
      for (final e in (config as Map).entries) '${e.key}': e.value,
      'feature': <String, dynamic>{
        for (final e in feature.entries) '${e.key}': e.value,
        'secrets': <String, dynamic>{
          for (final e in (secrets as Map).entries) '${e.key}': e.value,
          'options': options,
        },
      },
    },
    placed,
  ];
}

// A copy of the config's options with the primary's auth options replaced by
// the scheme's, each at its option's path.
dynamic _schemeAuth(dynamic cfgopts, Map auth) {
  final out = vs.clone(cfgopts);
  for (final key in _SCHEME_AUTH) {
    if (null == auth[key]) {
      _unplace(out, optionPath('auth.' + key));
    } else {
      _place(out, optionPath('auth.' + key), auth[key]);
    }
  }
  return out;
}

// The over values on base, which it changes: maps merge at every depth, and
// anything else, a list among them, replaces what is beneath it.
dynamic _overlay(dynamic base, dynamic over) {
  if (base is! Map || over is! Map) {
    return null == over ? base : over;
  }
  for (final key in over.keys) {
    base[key] = _overlay(base[key], over[key]);
  }
  return base;
}

List<dynamic> _list(dynamic val) => val is List ? val : const <dynamic>[];

bool _unset(dynamic val) => null == val || '' == val;

String _featureName(dynamic feature) {
  try {
    return '${feature?.name}';
  } catch (_e) {
    return '${vs.getprop(feature, 'name')}';
  }
}

// The secrets and station features supply the credential at the transport,
// after the construction check and the auth step.
bool secretsActive(dynamic options) =>
    option_utility.secretsActive({'options': options});

// Read as the constructor reads it when it turns a feature on.
bool _featureActive(dynamic options, String name) =>
    true == featureOption({'options': options}, name, 'active');

// An option's value at its path in a map, by its id.
dynamic _read(dynamic map, String id) => vs.getpath(map, optionPath(id));

void _addSecrets(dynamic cleanctx, dynamic opts) {
  for (final entry in _SECRETS) {
    cleanAddSensitive(cleanctx, vs.getpath(opts, entry.path), true);
  }
}

// A value as a caller passes it at a path, in the words every target uses:
// `{ a: { b: value } }`.
String _passed(String path, String value) => path
    .split('.')
    .reversed
    .fold(value, (inner, key) => '{ ' + key + ': ' + inner + ' }');

// Sets a value at a path, making the maps absent on the way. A value on the
// way that is not a map is left for validation to refuse.
void _place(dynamic map, String path, dynamic value) {
  final keys = path.split('.');
  var node = map;
  for (final key in keys.sublist(0, keys.length - 1)) {
    if (null == node[key]) {
      node[key] = <String, dynamic>{};
    } else if (node[key] is! Map) {
      return;
    }
    node = node[key];
  }
  node[keys.last] = value;
}

void _unplace(dynamic map, String path) {
  final keys = path.split('.');
  var node = map;
  for (final key in keys.sublist(0, keys.length - 1)) {
    node = node is Map ? node[key] : null;
  }
  if (node is Map) {
    node.remove(keys.last);
  }
}

// Whether a feature starts: its switch may sit outside the feature map.
bool _starts(String name, Map dflt, List<dynamic> layers) {
  final path = featurePath(name, 'active');
  return true ==
      (layers
              .map((layer) => vs.getpath(layer, path))
              .firstWhere((val) => null != val, orElse: () => null) ??
          dflt['active']);
}

// The model's options for a feature sit beneath the caller's.
dynamic _featureDefaults(dynamic cfgfeature, dynamic opts, dynamic cfgopts) {
  final feature = vs.getprop(opts, 'feature');
  if (null != feature && feature is! Map) {
    return feature;
  }
  final out = <String, dynamic>{};
  if (feature is Map) {
    feature.forEach((k, v) => out[k.toString()] = v);
  }
  if (cfgfeature is Map) {
    for (final name in cfgfeature.keys) {
      final dflt = vs.getprop(cfgfeature[name], 'options');
      final given = out[name.toString()];
      if (dflt is! Map ||
          (null == given && !_starts('$name', dflt, [opts, cfgopts])) ||
          (null != given && given is! Map)) {
        continue;
      }
      out[name.toString()] = _overlay(vs.clone(dflt), given);
    }
  }
  return null == feature && out.isEmpty ? feature : out;
}

// The spec less the optional entries the options leave out, one per set:
// validating their alternatives is the bulk of a client's construction.
final Map<String, dynamic> _GIVEN_OPTSPEC = <String, dynamic>{};

dynamic _givenOptspec(dynamic optspec, dynamic opts) {
  final top = _unusedOptional(optspec, opts);
  final named =
      _unusedOptional(vs.getprop(optspec, 'feature'), vs.getprop(opts, 'feature'));
  if (top.isEmpty && named.isEmpty) {
    return optspec;
  }
  final key = top.join(',') + '|' + named.join(',');
  return _GIVEN_OPTSPEC[key] ??= () {
    final spec = vs.clone(optspec);
    for (final name in top) {
      vs.delprop(spec, name);
    }
    for (final name in named) {
      vs.delprop(vs.getprop(spec, 'feature'), name);
    }
    return spec;
  }();
}

// An absent value gives no keys. A map spec left with no named key validates
// as open, unless its `$CHILD` names every given key anyway.
List<String> _unusedOptional(dynamic spec, dynamic given) {
  given ??= <String, dynamic>{};
  if (spec is! Map || given is! Map) {
    return const <String>[];
  }
  final names = vs.keysof(given);
  final keys = vs.keysof(spec);
  final drop = keys
      .where((key) =>
          !key.contains(r'$') &&
          !names.contains(key) &&
          _optionalEntry(spec[key]))
      .toList();
  final named = keys.any((key) => !key.contains(r'$') && !drop.contains(key));
  return named || spec.containsKey(r'`$CHILD`') ? drop : const <String>[];
}

// [`$NOF`, {min: 1}, ..., `$NIL`]: an absent value passes it and stays absent.
bool _optionalEntry(dynamic spec) {
  if (spec is! List || spec.length < 3) {
    return false;
  }
  final count = spec[1];
  return r'`$NOF`' == spec[0] &&
      r'`$NIL`' == spec.last &&
      count is Map &&
      1 == count.length &&
      1 == count['min'];
}

// The clean settings are never secrets, wherever the model places them.
final List<String> _CLEANPATHS = [
  'clean',
  ...CLEAN_SETTINGS.map((key) => optionPath('clean.' + key)),
];

// Registration skips rbac's rules, keyed by entity and op names, the test
// feature's entity data, and the clean settings wherever the model places them.
// The keys directly under `feature` name features, not fields: `secrets` is no secret.
void _addSensitiveOptions(dynamic ctx, dynamic options) {
  cleanAddSensitive(ctx, _without(options, [..._CLEANPATHS, 'feature']));
  final feature = vs.getprop(options, 'feature');
  dynamic plain(dynamic fopts, dynamic name) =>
      _without(fopts, ['entity', if ('rbac' == name) 'rules']);
  if (feature is Map) {
    feature.forEach((name, fopts) => cleanAddSensitive(ctx, plain(fopts, name)));
  } else if (feature is List) {
    for (final fopts in feature) {
      cleanAddSensitive(ctx, plain(fopts, vs.getprop(fopts, 'name')));
    }
  } else {
    cleanAddSensitive(ctx, feature);
  }
}

// A shallow copy without the named paths; the values are shared, not cloned.
dynamic _without(dynamic map, List<String> paths) {
  if (map is! Map) {
    return map;
  }
  final out = <dynamic, dynamic>{};
  map.forEach((k, v) {
    final under = paths
        .where((path) => path.startsWith(k.toString() + '.'))
        .map((path) => path.substring(k.toString().length + 1))
        .toList();
    if (!paths.contains(k)) {
      out[k] = under.isEmpty ? v : _without(v, under);
    }
  });
  return out;
}
