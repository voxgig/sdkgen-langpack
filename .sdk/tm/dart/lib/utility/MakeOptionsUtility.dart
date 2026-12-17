import '../ProjectNameError.dart';
import '../Schema.dart';

import 'voxgig_struct.dart' as vs;

import 'CleanUtility.dart';
import 'ErrUtility.dart';
import 'FetcherUtility.dart';
import 'OptionUtility.dart' hide secretsActive;
import 'OptionUtility.dart' as option_utility show secretsActive;

// A credential is one by its record, wherever the model moves it.
final List<OptionEntry> _SECRETS =
    OPTION.values.where((entry) => entry.active && entry.secret).toList();

dynamic makeOptions(dynamic ctx) {
  final utility = ctx.utility;
  final options = ctx.options;

  final config = ctx.config ?? {};
  final cfgopts = vs.getprop(config, 'options') ?? {};
  final sdkname = (vs.getpath(config, 'main.name') ?? 'SDK').toString();

  // The secret registry exists BEFORE validation, fed from the raw input, so
  // the constructor's own rejection of a mistyped credential is clean too.
  final cleancfg = makeCleanConfig(vs.merge([
    {},
    vs.clone(CLEAN_OPTSPEC),
    vs.clone(cleanSettings(cfgopts)),
    vs.clone(cleanSettings(options)),
  ]));
  final cleanctx = {'cleancfg': cleancfg};
  _addSensitiveOptions(cleanctx, options);
  for (final raw in [
    ...splitvalues(_read(cfgopts, 'clean.values')),
    ...splitvalues(_read(options, 'clean.values')),
  ]) {
    cleanAdd(cleanctx, raw);
  }

  // Feature add-order. `options.feature` may be given as an ordered List of
  // { name, active, ...opts } entries (the List position IS the order in
  // which features are added), or as a { name: {opts} } map. Normalize a
  // List to a map (so merge/validate are unchanged) and remember the
  // explicit order; a map defaults to test-first so the `test` mock
  // transport is installed as the base of the transport wrapper chain.
  final featureorder = <String>[];
  dynamic mergeOptions = options ?? {};
  final rawFeature = vs.getprop(options, 'feature');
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
    mergeOptions = vs.clone(options);
    mergeOptions['feature'] = fmap;
  }
  _addSecrets(cleanctx, mergeOptions);

  // Refused before validation: a moved or retired option, naming where it is set now.
  final refused = refusedOption(mergeOptions);
  if (null != refused) {
    final entry = refused.entry;
    throw refused.moved
        ? ProjectNameError(
            'option_moved',
            clean(
                cleanctx,
                sdkname +
                    ': the ' +
                    refused.at +
                    ' option has moved: set ' +
                    entry.path! +
                    ' instead'),
            ctx)
        : ProjectNameError(
            'option_retired',
            clean(
                cleanctx,
                sdkname +
                    ': the ' +
                    refused.at +
                    ' option is retired' +
                    ('' == entry.retired ? '' : ': ' + entry.retired!)),
            ctx);
  }

  // The model's options for a feature sit beneath the caller's, key by key.
  final given = vs.getprop(mergeOptions, 'feature');
  final fdefaults = _featureDefaults(vs.getprop(config, 'feature'), given);
  if (!identical(fdefaults, given)) {
    mergeOptions = mergeOptions is Map ? vs.clone(mergeOptions) : {};
    mergeOptions['feature'] = fdefaults;
  }

  // The config carries the primary scheme alone, so there is no other for
  // `auth.scheme` to choose.

  // Custom utility overrides.
  final customUtils = _read(mergeOptions, 'utility') ?? {};
  for (final item in vs.items(customUtils)) {
    utility.setUtility(item[0], item[1]);
  }

  final optspec = makeOptspec();

  // Dart specific: preserve the (function-valued) system.fetch across
  // merge/validate, defaulting to the dart:io transport.
  final sysFetch = _read(options, 'system.fetch') ?? httpFetch;

  // `auth: null` is the documented way to disable auth outright, and
  // prepareAuth honours it before it ever reads the apikey. It cannot survive
  // validate: depending on the struct port a stored null is either REPLACED
  // by the optspec default — transmitting the credential the caller withheld
  // — or REJECTED outright. Withhold the key for validate, then put the null
  // back. Same fix as ts/js/go makeOptions.
  //
  // Suppliedness cannot be recovered after validate, hence here, and it must
  // tell an ABSENT auth from a present null, which a read of the value cannot.
  final authpath = optionPath('auth');
  final authSuppressed =
      isSet(options, authpath) && null == vs.getpath(options, authpath);

  // User option maps are cloned first — their (possibly narrow) literal
  // types must not constrain the merged structures. The config side is the
  // module-level Config's own maps, which merge writes back into: uncloned,
  // one client's headers reach every client constructed after it.
  dynamic opts = vs.merge([{}, vs.clone(cfgopts), vs.clone(mergeOptions)]);
  _addSecrets(cleanctx, opts);

  if (authSuppressed) {
    _unplace(opts, authpath);
  }

  try {
    _checkFeatureOptions(opts, vs.getprop(config, 'feature'));
    opts = vs.validate(opts, optspec);
  } catch (err) {
    // The rejection quotes the offending value. StructError's message is
    // final, so the cleaned one is rebuilt rather than edited.
    final msg = clean(cleanctx, errmsg(err));
    if (err is vs.StructError) {
      throw vs.StructError(msg);
    }
    throw ProjectNameError('options_invalid', msg, ctx);
  }

  _place(opts, optionPath('system.fetch'), sysFetch);

  // Restore the suppression the optspec default would otherwise erase.
  if (authSuppressed) {
    _place(opts, authpath, null);
  }

  final testmode = true == _read(opts, 'test.active') ||
      true == vs.getpath(opts, featurePath('test', 'active'));

  OptionEntry? unset;
  for (final entry in testmode ? const <OptionEntry>[] : OPTION.values) {
    final val = vs.getpath(opts, entry.path);
    if (entry.required && (null == val || '' == val)) {
      unset = entry;
      break;
    }
  }
  if (null != unset) {
    throw ProjectNameError(
        'option_required',
        clean(cleanctx, sdkname + ': the ' + unset.path! + ' option is required'),
        ctx);
  }

  // Resolve a templated base URL (e.g. https://{tenant_id}.hanko.io).
  // Every placeholder must resolve to a non-empty value: from the server
  // option (user), else the Config default. A placeholder that resolves to ''
  // is a construction ERROR in live mode — the URL cannot work — but in test
  // mode substitutes the deterministic value `test-<name>` so offline tests
  // need no configuration. The SDK constructor has no error return, so a
  // missing required variable THROWS: construction-time misconfiguration.
  final baseVal = _read(opts, 'base');
  if (baseVal is String && baseVal.contains('{')) {
    final server = _read(opts, 'server.name') ?? {};

    _place(
        opts,
        optionPath('base'),
        baseVal.replaceAllMapped(
          RegExp(r'\{([A-Za-z0-9_]+)\}'),
          (m) {
            final name = m.group(1) as String;
            final raw = vs.getprop(server, name);
            final val = raw is String ? raw : '';
            if ('' == val) {
              if (testmode) {
                return 'test-' + name;
              }
              throw ProjectNameError(
                'server_var_required',
                "$sdkname: the server variable '$name' is required: the API "
                        "base URL is '$baseVal' — pass " +
                    _passed(optionPath('server.name'), "{ '$name': '...' }") +
                    ' in the SDK options',
              );
            }
            return val;
          },
        ));
  }

  // Refused without the credential the scheme needs, unless auth is off,
  // the client is in test mode, or the secrets feature supplies it later.
  final credential = vs.getprop(config, 'credential');
  final missing = (credential is List ? credential : const [])
      .map((path) => path.toString())
      .where((path) {
    final val = vs.getpath(opts, path);
    return val is! String || '' == val;
  }).toList();
  if (missing.isNotEmpty &&
      !authSuppressed &&
      !testmode &&
      !secretsActive(opts)) {
    final msg = sdkname +
        ': the API requires a credential: set the ' +
        missing.join(' and ') +
        ' option' +
        (1 < missing.length ? 's' : '') +
        ', or, for a client that calls only endpoints needing no credential, '
            "pass '" +
        authpath +
        "': null";
    throw ProjectNameError('auth_required', '${clean(cleanctx, msg)}', ctx);
  }

  // A signing scheme is the hmac feature's, which this target does not carry.

  // Resolve the feature add-order: an explicit List order (above) wins, and
  // the names it leaves out follow it test-first, then sorted, so the
  // outcome is deterministic and `test` is the base transport of a map.
  {
    final featureMap = vs.getprop(opts, 'feature') ?? {};
    final listed = <String>[
      for (final it in vs.items(featureMap)) it[0].toString()
    ];
    // A feature this SDK generates is placed too where its switch sits outside the map.
    final generated = vs.getprop(config, 'feature');
    if (generated is Map) {
      for (final n in generated.keys.map((k) => k.toString())) {
        if (!listed.contains(n) &&
            true == vs.getpath(opts, featurePath(n, 'active'))) {
          listed.add(n);
        }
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
    'scheme': null,
    'allowmethod': allowSet(_read(opts, 'allow.method')),
    'allowop': allowSet(_read(opts, 'allow.op')),
  });

  return opts;
}

// The secrets feature supplies the credential at the transport, after the
// construction check and the auth step.
bool secretsActive(dynamic options) =>
    option_utility.secretsActive({'options': options});

// An option's value at its path in a map, by its id.
dynamic _read(dynamic map, String id) => vs.getpath(map, optionPath(id));

void _addSecrets(dynamic cleanctx, dynamic opts) {
  for (final entry in _SECRETS) {
    cleanAddSensitive(cleanctx, vs.getpath(opts, entry.path), true);
  }
}

// A value as a caller passes it at a path: `{ 'a': { 'b': value } }`.
String _passed(String path, String value) => path
    .split('.')
    .reversed
    .fold(value, (inner, key) => "{ '" + key + "': " + inner + ' }');

// Sets a value at a path, making the maps on the way.
void _place(dynamic map, String path, dynamic value) {
  final keys = path.split('.');
  var node = map;
  for (final key in keys.sublist(0, keys.length - 1)) {
    if (node[key] is! Map) {
      node[key] = <String, dynamic>{};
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

// A key the caller sets replaces the model's default whole, so a list is
// never merged.
dynamic _featureDefaults(dynamic cfgfeature, dynamic feature) {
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
          (null == given && true != dflt['active']) ||
          (null != given && given is! Map)) {
        continue;
      }
      final merged = <String, dynamic>{};
      (vs.clone(dflt) as Map).forEach((k, v) => merged[k.toString()] = v);
      if (given is Map) {
        given.forEach((k, v) => merged[k.toString()] = v);
      }
      out[name.toString()] = merged;
    }
  }
  return null == feature && out.isEmpty ? feature : out;
}

// The generated option spec leaves the feature options open, so the keys a
// feature declares are checked here, and the values its `optspec` types; a
// feature whose model says `strict: false`, and a name the SDK has no class
// for, stay open. A key the model moves is declared where it moved to.
void _checkFeatureOptions(dynamic opts, dynamic cfgfeature) {
  final feature = vs.getprop(opts, 'feature');
  if (feature is! Map || cfgfeature is! Map) {
    return;
  }
  for (final name in feature.keys) {
    final fdef = cfgfeature[name];
    final fopts = feature[name];
    if (fdef is! Map || false == fdef['strict'] || fopts is! Map) {
      continue;
    }
    final prefix = optionPath('feature') + '.' + name.toString() + '.';
    final at = <String, List<String>?>{};
    for (final entry in OPTION.values) {
      if (name == entry.feature && entry.active) {
        at[entry.key!] = entry.path!.startsWith(prefix)
            ? entry.path!.substring(prefix.length).split('.')
            : null;
      }
    }
    List<String>? keysOf(String key) => at.containsKey(key) ? at[key] : [key];

    final declared = <String>{'active'};
    for (final part in ['options', 'optspec']) {
      final decl = fdef[part];
      if (decl is Map) {
        declared.addAll(decl.keys.map((k) => k.toString()));
      }
    }
    declared.addAll(at.values.whereType<List<String>>().map((keys) => keys[0]));
    final stray = fopts.keys
        .map((k) => k.toString())
        .where((k) => !declared.contains(k))
        .toList();
    if (stray.isNotEmpty) {
      throw ProjectNameError(
          'options_invalid',
          'Unexpected keys at field feature.' +
              name.toString() +
              ': ' +
              stray.join(', '));
    }
    final optspec = fdef['optspec'];
    if (optspec is Map && optspec.isNotEmpty) {
      final typed = <String, dynamic>{_OPEN: true};
      final nested = <String, Map<String, dynamic>>{};
      optspec.forEach((k, v) {
        final keys = keysOf(k.toString());
        if (null == keys) {
          return;
        }
        if (1 == keys.length) {
          typed[keys[0]] = _optional(v);
        } else {
          _placeAt(nested.putIfAbsent(keys[0], () => {_OPEN: true}),
              keys.sublist(1), _optional(v));
        }
      });
      nested.forEach((key, spec) => typed[key] = _optional(spec));
      vs.validate({
        'feature': {name.toString(): fopts}
      }, {
        _OPEN: true,
        'feature': {_OPEN: true, name.toString(): _optional(typed)},
      });
    }
  }
}

const _OPEN = '`\$OPEN`';

// A moved option is typed at its leaf. The maps above it stay open, since the
// feature's options there that have no type are not checked here.
void _placeAt(Map<String, dynamic> node, List<String> keys, dynamic spec) {
  var at = node;
  for (final key in keys.sublist(0, keys.length - 1)) {
    at = at.putIfAbsent(key, () => <String, dynamic>{_OPEN: true})
        as Map<String, dynamic>;
  }
  at[keys.last] = spec;
}

// Absent or null passes, as the generated option spec widens every slot.
List<dynamic> _optional(dynamic spec) => [
      '`\$NOF`',
      {'min': 1},
      spec,
      '`\$NIL`'
    ];

// The clean settings are never secrets, wherever the model places them.
final List<String> _CLEANPATHS = [
  'clean',
  ...CLEAN_SETTINGS.map((key) => optionPath('clean.' + key)),
];

// The keys directly under `feature` name features, not fields: `secrets` is
// a feature, and its settings are not secrets for sitting under its name.
// Entity blocks hold per-entity settings and seeded records, never a credential.
void _addSensitiveOptions(dynamic ctx, dynamic options) {
  final rest = _without(options, [..._CLEANPATHS, 'feature', 'entity']);
  final test = vs.getprop(options, 'test');
  if (rest is Map && test is Map) {
    rest['test'] = _without(test, ['entity']);
  }
  cleanAddSensitive(ctx, rest);
  final feature = vs.getprop(options, 'feature');
  if (feature is Map) {
    for (final fopts in feature.values) {
      cleanAddSensitive(ctx, _without(fopts, ['entity']));
    }
  } else if (feature is List) {
    for (final fopts in feature) {
      cleanAddSensitive(ctx, _without(fopts, ['entity']));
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
