// How construction treats a client's options, as this SDK's config describes
// them: a client built outside test mode with none of its credential, or only
// part of it where the project requires it, is refused; otherwise it is
// created, and its one request carries what it was given. An option at a key
// it has left, in a form it had, retired, or a credential no scheme reads is
// refused before anything else, naming the deepest such key.

import 'dart:convert';

import 'harness.dart';
import 'utility.dart'
    show
        PLACING,
        asGiven,
        atHome,
        atPath,
        credential,
        filled,
        live,
        pathOf,
        place,
        setIds,
        settingPath,
        slotIds,
        spellings,
        unsetOptions,
        valuesOf,
        walk;

import '../lib/ProjectNameSDK.dart'
    show BaseFeature, ProjectNameError, ProjectNameSDK, config;
import '../lib/utility/ErrUtility.dart';
import '../lib/utility/OptionUtility.dart' show OPTION, featurePath;
import '../lib/utility/voxgig_struct.dart' as vs;

// A base of its own, so the client takes the first scheme, not a server's.
const _BASE = 'https://keyless.example.test';

// The first scheme of this SDK, and the options it reads its credential from.
final dynamic _FIRST = config.schemes.isEmpty ? null : config.schemes[0];
final List<String> _BOUND = slotIds(_FIRST).take(2).toList();

// The sets of schemes a client chooses between, and the first set's schemes.
final List<dynamic> _SETS = config.sets;
final dynamic _FIRSTSET = _SETS.isEmpty ? null : _SETS[0];
final List<dynamic> _FIRSTSCHEMES = null == _FIRSTSET
    ? (null == _FIRST ? const [] : [_FIRST])
    : _FIRSTSET['scheme'] as List;
final bool _FIRSTSIGNS =
    _FIRSTSCHEMES.any((s) => 'hmac' == vs.getprop(s, 'kind'));

// The config's options where the generator sets them.
final dynamic _CONFIGURED = atHome(config.options) ?? <String, dynamic>{};

// Whether the config itself sets a credential the first scheme reads.
final bool _KEYED = slotIds(_FIRST).take(1).any((id) {
  final val = vs.getpath(_CONFIGURED, id);
  return val is String && '' != val;
});

// Options switching auth off, at the path this SDK sets it.
Map<String, dynamic> _off([Map<String, dynamic> options = const {}]) {
  final out = <String, dynamic>{...options};
  place(out, pathOf('auth.active'), false);
  return out;
}

// The first of the servers the tests declare, by the name this SDK's own has
// where it requires one.
final dynamic _NAMED = OPTION['server.name']?.example ?? 'production';

// A config of its own: a credential required, two servers, one templated.
final Map<String, dynamic> _CONFIG = {
  'main': {'name': 'Probe'},
  'feature': {'secrets': <String, dynamic>{}, 'test': <String, dynamic>{}},
  'options': atPath({
    'base': 'https://{region}.api.example.test',
    'server': {
      'variable': {'region': 'eu'}
    },
  }),
  'servers': [
    {
      'name': _NAMED,
      'url': 'https://{region}.api.example.test',
      'variables': {'region': 'eu'}
    },
    {'name': 'sandbox', 'url': 'https://sandbox.example.test'},
  ],
  'credential': [for (final id in _BOUND) OPTION[id]!.path!],
};

// The same with station generated beside secrets.
final Map<String, dynamic> _STATIONED = {
  ..._CONFIG,
  'feature': {
    for (final name in ['secrets', 'station', 'test']) name: <String, dynamic>{}
  },
};

// What make-options returns for these options, given as a caller sets them.
dynamic _made(dynamic options, [Map<String, dynamic>? cfg]) {
  final client = ProjectNameSDK.test();
  final utility = client.utility();
  final ctx = utility.makeContext({
    'client': client,
    'utility': utility,
    'options': options,
    'config': vs.clone(cfg ?? _CONFIG),
  });
  return utility.makeOptions(ctx);
}

// The same for options a test writes where the generator sets them. A base or
// a scheme filled in here would replace the config's.
dynamic _construct(Map<String, dynamic> options) => atHome(_made(
    filled(asGiven(options), [pathOf('base'), pathOf('auth.scheme')])));

Object? _thrown(void Function() build) {
  try {
    build();
  } catch (err) {
    return err;
  }
  return null;
}

void _refused(Map<String, dynamic> options, String code,
    [List<String> words = const []]) {
  final err = _thrown(() => _construct(options));
  ok(
      null != err,
      'construction was not refused: ' +
          jsonEncode(options, toEncodable: (val) => '$val'));
  ok(err is ProjectNameError, 'not the SDK\'s own error: $err');
  equal(errcode(err), code, errmsg(err));
  for (final word in words) {
    ok(errmsg(err).contains(word), word + ': ' + errmsg(err));
  }
}

// Options holding a value at each of these paths.
Map<String, dynamic> _holding(List<String> paths, dynamic value) {
  final opts = <String, dynamic>{};
  for (final path in paths) {
    place(opts, path, value);
  }
  return opts;
}

Map<String, dynamic> _placed(String path, dynamic value) =>
    _holding([path], value);

List<String> _names(dynamic list) =>
    list is List ? list.map((n) => n.toString()).toList() : <String>[];

String _idPath(String id) => OPTION[id]?.path ?? id;

// The options the first set is refused without, and those that set it.
List<String> _required() => null == _FIRSTSET
    ? _names(vs.getprop(_FIRST, 'credential') ?? config.credential)
    : _names(_FIRSTSET['credential']).map(_idPath).toList();

List<String> _needs() => null == _FIRSTSET
    ? _names(vs.getprop(_FIRST, 'needs') ?? config.needs)
    : _names(_FIRSTSET['option']).map(_idPath).toList();

// The first set's first placement, else the config's.
dynamic _auth() =>
    vs.getprop(_FIRSTSCHEMES.firstOrNull, 'auth') ?? _CONFIGURED['auth'] ?? {};

// The active feature that resolves the credential, in these options.
String? _resolver(dynamic options) => ['secrets', 'station']
    .where((name) =>
        true == vs.getpath(options, pathOf('feature.' + name + '.active')))
    .firstOrNull;

// Why a config that starts such a feature leaves the keyless tests nothing to
// prove.
String? _resolved() {
  final name = _resolver(
      ProjectNameSDK(_withRequired(_off({'base': _BASE}))).options());
  return null == name
      ? null
      : 'keyless: skipped, the ' + name + ' feature resolves the credential';
}

// Options at their paths, with each option the model requires given, so that
// only the credential can refuse them.
dynamic _withRequired(Map<String, dynamic> options) {
  final placed = atPath(options);
  for (final path in unsetOptions(placed)) {
    vs.setpath(placed, path, 'k1');
  }
  return placed;
}

// A request's headers as they are, each spelling of a name an entry of its own.
Map<String, dynamic> _headers(dynamic fetchdef) {
  final headers = vs.getprop(fetchdef, 'headers');
  return Map<String, dynamic>.from(headers is Map ? headers : const {});
}

Map<String, dynamic> _response(int status, String statusText) => {
      'status': status,
      'statusText': statusText,
      'headers': {'content-type': 'application/json'},
      'body': '{}',
      'json': () => <String, dynamic>{},
    };

Map<String, dynamic> _options(List<Map<String, dynamic>> sent,
    [Map<String, dynamic> extra = const {}]) {
  dynamic fetch(dynamic url, dynamic fetchdef) {
    final headers = <String, String>{};
    final given = fetchdef is Map ? fetchdef['headers'] : null;
    if (given is Map) {
      given.forEach((name, value) {
        if (null != value) {
          headers[name.toString().toLowerCase()] = value.toString();
        }
      });
    }
    sent.add({'url': url.toString(), 'headers': headers});
    return _response(200, 'OK');
  }

  return {
    'base': _BASE,
    'system': {'fetch': fetch},
    ...extra,
  };
}

Object? _refusal(Map<String, dynamic> options) =>
    _thrown(() => ProjectNameSDK(_withRequired(options)));

Future<Map<String, dynamic>> _oneRequest(
    Map<String, dynamic> options, List<Map<String, dynamic>> sent) async {
  final res = await ProjectNameSDK(_withRequired(options))
      .direct({'path': '/keyless', 'method': 'GET'});
  ok(true == res['ok'], 'the request failed: ' + errmsg(res['err']));
  equal(sent.length, 1, 'one request');
  return sent[0];
}

String _where(dynamic auth) =>
    (auth is Map ? auth['in'] ?? 'header' : 'header').toString().toLowerCase();

String _given(dynamic auth) =>
    (auth is Map ? auth['name'] ?? '' : '').toString();

void _carriesNone(Map<String, dynamic> req, dynamic auth) {
  final seen = req.toString();
  final Map<String, String> headers = req['headers'];
  final where = _where(auth);
  final given = _given(auth);
  for (final header in [
    'authorization',
    'cookie',
    'header' == where ? given.toLowerCase() : ''
  ]) {
    equal(headers[header], null, header + ' was sent: ' + seen);
  }
  ok(
      !headers.values.any((v) =>
          RegExp(r'^(basic|bearer)\b', caseSensitive: false).hasMatch(v)),
      'a credential header was sent: ' + seen);
  if ('query' == where && '' != given) {
    ok(!Uri.parse(req['url']).queryParameters.containsKey(given),
        'the credential parameter was sent: ' + seen);
  }
}

// Where the scheme puts the credential, and what went there.
String _carried(Map<String, dynamic> req, dynamic auth) {
  final where = _where(auth);
  final given = _given(auth);
  if ('query' == where) {
    final val = Uri.parse(req['url']).queryParameters[given];
    return null == val ? '' : given + '=' + val + ' in the query';
  }
  final Map<String, String> headers = req['headers'];
  final name = 'cookie' == where
      ? 'cookie'
      : ('' == given ? 'authorization' : given.toLowerCase());
  final val = headers[name];
  return null == val ? '' : name + ': ' + val;
}

// The cases a constructor refuses before it validates anything, each as the
// options, the code, the key it names and the words after it.
typedef _Case = ({Map<String, dynamic> options, String code, String at, String text});

List<_Case> _movedCases() {
  final taken = <String, List<String>>{};
  for (final entry in OPTION.values) {
    for (final was in entry.active ? entry.was : const <String>[]) {
      (taken[was] ??= <String>[]).add(entry.path!);
    }
  }
  return (taken.keys.toList()..sort())
      .map((was) => (
            options: _placed(was, 'sample'),
            code: 'option_moved',
            at: was,
            text: 'has moved: set ' + (taken[was]!..sort()).join(' or ') + ' instead'
          ))
      .toList();
}

// The form a value had, as the option's record writes it.
dynamic _literal(String text) {
  if ('null' == text) {
    return null;
  }
  if (RegExp(r'^-?\d+$').hasMatch(text)) {
    return int.parse(text);
  }
  return text.startsWith("'") || text.startsWith('"')
      ? text.substring(1, text.length - 1)
      : text;
}

const Map<String, dynamic> _SAMPLES = {
  'string': 'prod',
  'map': {'region': 'eu'}
};

List<_Case> _earlierCases() {
  final cases = <_Case>[];
  for (final entry in OPTION.values) {
    final earlier = entry.earlier;
    if (!entry.active || null == earlier) {
      continue;
    }
    final value = 'option_retyped' == earlier.code
        ? _literal(earlier.text.split(' in place of ').last)
        : _SAMPLES[earlier.from];
    cases.add((
      options: _placed(earlier.at, value),
      code: earlier.code,
      at: earlier.at,
      text: earlier.text
    ));
  }
  return cases;
}

List<_Case> _retiredCases() => [
      for (final entry in OPTION.values)
        if (null != entry.retired)
          (
            options: _placed(entry.path!, true),
            code: 'option_retired',
            at: entry.path!,
            text: 'is retired: ' + entry.retired!
          )
    ];

// A credential no scheme reads, at its path or at a former path that only
// such options list, the first of them in the table giving the reason.
List<_Case> _unusedCases() {
  final listed = <String>{
    for (final entry in OPTION.values)
      if (entry.active) ...entry.was
  };
  final cases = <String, _Case>{};
  final entries = OPTION.values.toList()..sort((a, b) => a.slot - b.slot);
  for (final entry in entries) {
    if (null == entry.unused) {
      continue;
    }
    for (final at in [entry.path!, ...entry.was]) {
      if (!listed.contains(at) && !cases.containsKey(at)) {
        cases[at] = (
          options: _placed(at, 'sample'),
          code: 'option_unused',
          at: at,
          text: 'is not used: ' + entry.unused!
        );
      }
    }
  }
  return cases.values.toList();
}

({String code, String message}) _refusedAs(Map<String, dynamic> options,
    [Map<String, dynamic>? cfg]) {
  final err = _thrown(() => _made(options, cfg));
  return (code: errcode(err), message: errmsg(err));
}

void _check(List<_Case> cases) {
  final failed = <String>[];
  for (final c in cases) {
    final got = _refusedAs(c.options);
    final words = ': the ' + c.at + ' option ' + c.text;
    if (c.code != got.code || !got.message.endsWith(words)) {
      failed.add(jsonEncode(c.options) +
          ': wanted ' +
          c.code +
          ' ending ' +
          words +
          ', got ' +
          got.code +
          ': ' +
          got.message);
    }
  }
  deepEqual(<String>[], failed, failed.join('\n'));
}

// What one request of a client of these options carried: its URL and headers.
Future<Map<String, dynamic>> _sent(Map<String, dynamic> options) async {
  final sent = <Map<String, dynamic>>[];
  final client = ProjectNameSDK(atPath(_options(sent, options)));
  final res = await client.direct({'path': '/probe', 'method': 'GET'});
  ok(true == res['ok'], 'the request failed: ' + errmsg(res['err']));
  return sent[0];
}

// The options a client of this SDK's own config makes, where the generator
// sets each. A base of its own leaves the set to the caller and the values.
dynamic _chose(Map<String, dynamic> options) {
  final client = ProjectNameSDK.test();
  final utility = client.utility();
  final ctx = utility.makeContext({
    'client': client,
    'utility': utility,
    'options': atPath({'base': _BASE, ...options}),
    'config': config.toMap(),
  });
  return atHome(utility.makeOptions(ctx));
}

void _refusedBy(Map<String, dynamic> options, String code,
    [List<String> words = const []]) {
  final err = _thrown(() => _chose(options));
  ok(
      null != err,
      'construction was not refused: ' +
          jsonEncode(options, toEncodable: (val) => '$val'));
  equal(errcode(err), code, errmsg(err));
  for (final word in words) {
    ok(errmsg(err).contains(word), word + ': ' + errmsg(err));
  }
}

List<dynamic> _schemesOf(dynamic set) => set['scheme'] as List;

bool _signs(dynamic set) =>
    _schemesOf(set).any((s) => 'hmac' == vs.getprop(s, 'kind'));

// A value for each option a set's schemes read, and the signer on where the
// set signs and this SDK carries it.
Map<String, dynamic> _keysOf(dynamic set) {
  final keys = _holding(setIds(set).map(_idPath).toList(), 'v1');
  if (_signs(set) && null != config.feature['hmac']) {
    place(keys, pathOf('feature.hmac.active'), true);
  }
  return keys;
}

// The options with the secrets and station features off, where this SDK carries
// them: a model that switches one on exempts every client from the refusal.
Map<String, dynamic> _quietly(Map<String, dynamic> options) {
  for (final name in ['secrets', 'station']) {
    if (null != config.feature[name]) {
      place(options, pathOf('feature.' + name + '.active'), false);
    }
  }
  return options;
}

// Whether a client of a set can be built outside test mode.
bool _buildable(dynamic set) =>
    !_signs(set) ||
    null != config.feature['hmac'] ||
    (set['credential'] as List).isEmpty;

List<String> _credentialPaths(dynamic set) =>
    (set['credential'] as List).map((id) => _idPath('$id')).toList();

// What an unauthorized answer says where the first set lacks these options, and
// the feature that would place a credential for one of its schemes.
String _unset(List<String> names) {
  final last = names.length - 1;
  final many = 0 < last;
  final listed = many
      ? names.sublist(0, last).join(', ') + ' and ' + names[last]
      : names.join('');
  final feature = _FIRSTSCHEMES
      .where((x) => slotIds(x).any((id) => names.contains(_idPath(id))))
      .map((x) => vs.getprop(x, 'feature'))
      .where((name) => null != name)
      .firstOrNull;
  return ': the $listed ${many ? 'options are' : 'option is'} not set' +
      (null == feature
          ? ''
          : '${many ? ', and' : ' and'} the $feature feature is not active');
}

String _whereOf(dynamic scheme) => _where(vs.getprop(scheme, 'auth'));

// The config omits the name where it is the default.
String _nameOf(dynamic scheme) =>
    '${vs.getpath(scheme, 'auth.name') ?? 'Authorization'}';

dynamic _schemeAt(String where, String name) => {
      'auth': {'in': where, 'name': name}
    };

// Whether both schemes send under one name in one place.
bool _alike(dynamic one, dynamic two) {
  String fold(dynamic scheme) => 'header' == _whereOf(scheme)
      ? _nameOf(scheme).toLowerCase()
      : _nameOf(scheme);
  return _whereOf(one) == _whereOf(two) && fold(one) == fold(two);
}

// The schemes that place a credential, where a signer signs.
List<dynamic> _placers(List<dynamic> schemes) =>
    schemes.where((s) => 'hmac' != vs.getprop(s, 'kind')).toList();

// The schemes of a set whose credential goes out: of those alike, the last.
List<dynamic> _sending(dynamic set) {
  final schemes = _schemesOf(set);
  return [
    for (var i = 0; i < schemes.length; i++)
      if (!schemes.skip(1 + i).any((y) => _alike(schemes[i], y))) schemes[i]
  ];
}

// The schemes of a set that no other scheme of it is alike to.
List<dynamic> _unshared(dynamic set) => _schemesOf(set)
    .where((x) =>
        !_schemesOf(set).any((y) => !identical(x, y) && _alike(x, y)))
    .toList();

// Whether each scheme of a set places its credential by itself.
bool _places(dynamic set) =>
    _schemesOf(set).every((x) => PLACING.contains(vs.getprop(x, 'kind')));

// What a scheme sends for a value: under its prefix in a header.
String _formed(dynamic scheme, String value) {
  final prefix = vs.getpath(scheme, 'auth.prefix') ?? '';
  return 'header' == _whereOf(scheme) && '' != prefix ? '$prefix $value' : value;
}

// The options that set a value under a scheme's name for every call: a header
// or a cookie, in each spelling of the header, or a parameter's default.
List<Map<String, dynamic>> _ways(dynamic scheme, String value) {
  final where = _whereOf(scheme);
  final name = _nameOf(scheme);
  return [
    if ('query' == where)
      {
        'params': {name: value}
      }
    else
      for (final header in spellings('cookie' == where ? 'cookie' : name))
        {
          'headers': {
            header: 'cookie' == where ? 'theme=dark; $name=$value' : value
          }
        },
  ];
}

// What a transport was given: the URL, and the headers as they are spelled.
typedef _Wire = ({String url, Map<String, dynamic> headers});

// What one request carries under a scheme's name, where that scheme places it.
List<String> _carries(_Wire wire, dynamic scheme) {
  final where = _whereOf(scheme);
  final name = _nameOf(scheme);
  if ('header' == where) {
    return valuesOf(wire.headers, name);
  }
  final at = wire.url.indexOf('?');
  final pairs = 'cookie' == where
      ? valuesOf(wire.headers, 'cookie').join(';').split(';')
      : (at < 0 ? '' : wire.url.substring(at + 1).split('#')[0]).split('&');
  return [
    for (final pair in pairs.map((pair) => pair.trim().split('=')))
      if (name == Uri.decodeComponent(pair[0]))
        Uri.decodeComponent(pair.sublist(1).join('=')),
  ];
}

// A request the server refuses as unauthorized, for a client of these options:
// what it sent, and the message. Its operation declares the scheme's name as
// an argument, which the match gives or not.
Future<({ProjectNameSDK client, _Wire wire, String said})> _answer401(
    Map<String, dynamic> options,
    [dynamic scheme,
    Map<String, dynamic> match = const {}]) async {
  late _Wire wire;
  dynamic fetch(dynamic url, dynamic fetchdef) {
    wire = (url: '$url', headers: _headers(fetchdef));
    return _response(401, 'Unauthorized');
  }

  final client = ProjectNameSDK(_withRequired({
    'base': _BASE,
    'system': {'fetch': fetch},
    ...options
  }));
  final utility = client.utility();
  final point = {
    'parts': [],
    'args': {
      'params': [],
      if (null != scheme)
        _whereOf(scheme): [
          {
            'name': _nameOf(scheme),
            'orig': _nameOf(scheme),
            'kind': _whereOf(scheme)
          }
        ],
    },
    'params': [],
    'alias': {},
    'transform': {},
  };
  final ctx = utility.makeContext({
    'opname': 'list',
    'point': point,
    'reqmatch': {...match}
  }, client.rootctx);
  for (final step in [
    utility.makeSpec,
    utility.makeRequest,
    utility.makeResponse
  ]) {
    final out = await Future.value(step(ctx));
    if (iserr(out)) {
      throw out;
    }
  }
  equal(errcode(ctx.result.err), 'request_status', errmsg(ctx.result.err));
  equal(ctx.result.status, 401, errmsg(ctx.result.err));
  return (client: client, wire: wire, said: errmsg(ctx.result.err));
}

// What one direct call of a client of these options sent.
Future<({ProjectNameSDK client, _Wire wire})> _directly(
    Map<String, dynamic> options,
    [Map<String, dynamic> args = const {}]) async {
  final seen = <_Wire>[];
  dynamic fetch(dynamic url, dynamic fetchdef) {
    seen.add((url: '$url', headers: _headers(fetchdef)));
    return _response(200, 'OK');
  }

  final client = ProjectNameSDK(_withRequired({
    ...options,
    'base': _BASE,
    'system': {'fetch': fetch},
  }));
  final res =
      await client.direct({'path': '/probe', 'method': 'GET', ...args});
  ok(true == res['ok'], 'the request failed: ' + errmsg(res['err']));
  equal(seen.length, 1, 'one request');
  return (client: client, wire: seen[0]);
}

// A value that went out as a credential is one the cleaned copies mask.
bool _registered(ProjectNameSDK client, String value) =>
    !jsonEncode(client.utility().clean(client.rootctx, {'probe': value}))
        .contains(value);

class _Carrier {
  final String name;
  _Carrier(this.name);
}

void tests() {
  describe('construction', () {
    test('refuses a client with no credential', (t) async {
      if (_BOUND.isEmpty) {
        t.skip('this SDK declares no scheme, so no credential is required');
        return;
      }
      final List<String> credential = _CONFIG['credential'];
      _refused({}, 'auth_required', [
        'set the ' + credential.join(' and ') + ' option',
        'set ' + pathOf('auth.active') + ' to false'
      ]);
      if (1 < _BOUND.length) {
        final last = 'the ' + credential.last + ' option';
        final partial =
            _holding(credential.sublist(0, credential.length - 1), 'k1');
        _refused(partial, 'auth_required', [last]);
        final blank =
            _holding(credential.sublist(0, credential.length - 1), 'k1');
        place(blank, credential.last, '');
        _refused(blank, 'auth_required', [last]);
      }
      _refused({
        'feature': {
          'secrets': {'active': false}
        }
      }, 'auth_required');
    });

    test('exemptions', (t) async {
      for (final options in <Map<String, dynamic>>[
        credential('k1', 's1'),
        _off(),
        {
          'test': {'active': true}
        },
        {
          'feature': {
            'test': {'active': true}
          }
        },
        {
          'feature': {
            'secrets': {'active': true}
          }
        },
      ]) {
        _construct(options);
      }
    });

    // Station places the credential at the transport, as secrets does:
    // generated, or carried by an extend instance, which is how station adopts
    // a client.
    test('an active station exempts it', (t) async {
      if (_BOUND.isEmpty) {
        t.skip('this SDK declares no scheme, so no credential is required');
        return;
      }
      Map<String, dynamic> station(bool active) => {
            'feature': {
              'station': {'active': active}
            }
          };
      _made(atPath(station(true)), _STATIONED);
      equal(
          'auth_required',
          errcode(_thrown(() => _made(atPath(station(false)), _STATIONED))));
      _refused(station(false), 'auth_required');
      _refused(station(true), 'feature_unknown',
          ["no feature is named 'station'"]);
      if (null == OPTION['extend']?.retired) {
        _construct({
          ...station(true),
          'extend': [_Carrier('station')],
        });
      }
      equal('station', _resolver(atPath(station(true))));
      equal(null, _resolver(atPath(station(false))));
    });

    test('names a server', (t) async {
      for (final one in [
        [
          {
            'server': {'name': 'sandbox'}
          },
          'https://sandbox.example.test'
        ],
        [
          {
            'server': {'name': _NAMED}
          },
          'https://eu.api.example.test'
        ],
        [
          {
            'server': {'name': 'sandbox'},
            'base': 'http://localhost:9000'
          },
          'http://localhost:9000'
        ],
        [<String, dynamic>{}, 'https://eu.api.example.test'],
        [
          {
            'server': {
              'variable': {'region': 'us'}
            }
          },
          'https://us.api.example.test'
        ],
      ]) {
        equal(one[1], _construct(_off(one[0] as Map<String, dynamic>))['base'],
            jsonEncode(one[0]));
      }
      _refused(
          _off({
            'server': {'name': 'prod'}
          }),
          'server_unknown',
          ["'prod'", '$_NAMED, sandbox']);
      _refused(
          _off({
            'server': {'name': 'prod'},
            'test': {'active': true}
          }),
          'server_unknown');
    });

    test('refuses an unfillable server variable', (t) async {
      _refused(
          _off({
            'server': {
              'variable': {'region': ''}
            }
          }),
          'server_var_required', [
        "the server variable 'region' is required",
        'https://{region}.api.example.test',
        "pass { server: { variable: { region: '...' } } } in the SDK options",
      ]);
      equal(
          'https://test-region.api.example.test',
          _construct({
            'server': {
              'variable': {'region': ''}
            },
            'test': {'active': true}
          })['base']);
    });

    test('refuses an invalid option', (t) async {
      _refused(
          _off({
            'base': {'zz': 'ZZVALUE1'}
          }),
          'options_invalid',
          ['base', 'ZZVALUE1']);
      // The value is a credential where the SDK takes one, else a value to clean.
      final keys = credential('ZZSECRET1', 's1');
      final err = _thrown(() => _construct({
            ...(keys.isEmpty
                ? {
                    'clean': {
                      'values': ['ZZSECRET1']
                    }
                  }
                : keys),
            'base': {'zz': 'ZZSECRET1'},
          }));
      equal(errcode(err), 'options_invalid', errmsg(err));
      ok(!errmsg(err).contains('ZZSECRET1') && !'$err'.contains('ZZSECRET1'),
          errmsg(err));
    });

    test('refuses a feature the SDK does not generate', (t) async {
      const on = {'active': true};
      _refused(
          _off({
            'feature': {'nosuch': on}
          }),
          'feature_unknown',
          ["no feature is named 'nosuch'", 'the SDK generates secrets, test']);
      _refused(
          _off({
            'feature': [
              {...on, 'name': 'nosuch'}
            ]
          }),
          'feature_unknown',
          ["'nosuch'"]);
      _refused({
        'feature': {'nosuch': on, 'secrets': on}
      }, 'feature_unknown', [
        "'nosuch'"
      ]);
      _refused(
          _off({
            'clean': {
              'values': ['nosuch']
            },
            'feature': {'nosuch': on}
          }),
          'feature_unknown',
          ["no feature is named '[redacted]'"]);
      _construct(_off({
        'feature': {
          'nosuch': {'active': false}
        }
      }));
      _construct(_off({
        'feature': {'nosuch': <String, dynamic>{}}
      }));
      final carried = _off({
        'feature': {'nosuch': on},
        'extend': [_Carrier('nosuch')],
      });
      if (null == OPTION['extend']?.retired) {
        _construct(carried);
      } else {
        _refused(carried, 'option_retired', ['the extend option is retired']);
      }
    });

    test('keyless', (t) async {
      final required = _required();
      final placing = (null == _FIRSTSET ? [{'auth': _auth()}] : _FIRSTSCHEMES)
          .where((s) => 'hmac' != vs.getprop(s, 'kind'))
          .toList();
      if (_FIRSTSIGNS) {
        t.skip('keyless: skipped, the first scheme signs, which the hmac '
            'feature does');
        return;
      }
      final why = _resolved();
      if (null != why) {
        t.skip(why);
        return;
      }
      if (_KEYED) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }

      final sent = <Map<String, dynamic>>[];
      final options = _options(sent);

      if (required.isNotEmpty) {
        final thrown = _refusal(options);
        ok(null != thrown, 'a client with no credential was created');
        equal(errcode(thrown), 'auth_required', errmsg(thrown));
        for (final name in required) {
          ok(errmsg(thrown).contains(name), name + ': ' + errmsg(thrown));
        }
        ok(
            errmsg(thrown)
                .contains('set ' + pathOf('auth.active') + ' to false'),
            errmsg(thrown));
        equal(sent.length, 0);
        print('keyless: refused without ' + required.join(', '));
        return;
      }

      final req = await _oneRequest(options, sent);
      for (final scheme in placing) {
        _carriesNone(req, vs.getprop(scheme, 'auth') ?? {});
      }
      print('keyless: sent 1 request, no credential');
    });

    test('keyless with auth off', (t) async {
      if (_KEYED) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }
      final sent = <Map<String, dynamic>>[];
      final req = await _oneRequest(
          _options(sent, {
            'auth': {'active': false}
          }),
          sent);
      _carriesNone(req, _auth());
      print('keyless: with auth off, sent 1 request, no credential');
    });

    test('credential partly set', (t) async {
      final required = _required();
      if (_KEYED || required.length < 2) {
        t.skip('keyless: skipped, the scheme requires fewer than two options');
        return;
      }
      final why = _resolved();
      if (null != why) {
        t.skip(why);
        return;
      }
      for (final missing in required) {
        final sent = <Map<String, dynamic>>[];
        final given = required.where((name) => name != missing).toList();
        // Named, so that the refusal names only this set's options.
        final held = _holding(given, 'k1');
        if (null != _FIRSTSET && '' != _FIRSTSET['name']) {
          place(held, pathOf('auth.scheme'), _FIRSTSET['name']);
        }
        final thrown = _refusal(_options(sent, held));
        ok(null != thrown, 'a client without ' + missing + ' was created');
        equal(errcode(thrown), 'auth_required', errmsg(thrown));
        ok(errmsg(thrown).contains('set the ' + missing + ' option,'),
            errmsg(thrown));
        equal(sent.length, 0);
        print('keyless: refused without ' +
            missing +
            ', given ' +
            given.join(', '));
      }
    });

    test('credential set', (t) async {
      final auth = _auth();
      if (_KEYED || _BOUND.isEmpty) {
        t.skip("keyed: skipped, this SDK's config sets a credential or no "
            'scheme reads one');
        return;
      }
      if (_FIRSTSIGNS) {
        t.skip('keyed: skipped, the first scheme signs, which the hmac '
            'feature does');
        return;
      }
      final required = _required();
      final names =
          required.isEmpty ? [OPTION[_BOUND[0]]!.path!] : required;
      final second = 1 < _BOUND.length ? OPTION[_BOUND[1]]!.path : null;
      final sent = <Map<String, dynamic>>[];
      final placed = _withRequired(_options(sent));
      for (final name in names) {
        place(placed, name, second == name ? 's1' : 'k1');
      }
      final res = await ProjectNameSDK(placed)
          .direct({'path': '/keyless', 'method': 'GET'});
      ok(true == res['ok'], 'the request failed: ' + errmsg(res['err']));
      equal(sent.length, 1, 'one request');
      final carried = _carried(sent[0], auth);
      ok('' != carried, 'no credential was sent: ' + sent[0].toString());
      print('keyed: ' +
          names.join(', ') +
          ' set, sent 1 request with ' +
          carried);
    });

    // The keyless client's request answered 401, through the steps an
    // operation takes from its point to its response: the error names the
    // options the scheme takes that the client has not set, and only those.
    // With auth switched off it says that, and with a credential it reads as
    // it always has.
    test('keyless 401', (t) async {
      final required = _required();
      final needs = _needs();
      if (_FIRSTSIGNS) {
        t.skip('keyless: skipped, the first scheme signs, which the hmac '
            'feature does');
        return;
      }
      final why = _resolved();
      if (null != why) {
        t.skip(why);
        return;
      }
      if (_KEYED) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }

      Future<String> answer(Map<String, dynamic> options) async =>
          (await _answer401(options)).said;

      const bare = 'request: 401: Unauthorized';
      if (required.isEmpty) {
        equal(await answer({}), needs.isEmpty ? bare : bare + _unset(needs));
        print('keyless: 401 names ' +
            (needs.isEmpty ? 'no option' : needs.join(' and ')));
        if (1 < needs.length) {
          final set = needs.sublist(1);
          equal(await answer(_holding(set, 'k1')),
              bare + _unset(needs.sublist(0, 1)));
          print('keyless: 401 with ' +
              set.join(' and ') +
              ' set names ' +
              needs[0]);
        }
      }
      if (needs.isNotEmpty) {
        equal(await answer(_off()),
            bare + ': auth is switched off for this client');
        print('keyless: 401 with auth off says so');
      }
      final keys = needs.isNotEmpty ? _holding(needs, 'k1') : credential('k1');
      final keyed = await answer(keys);
      equal(keyed, bare);
      print('keyless: 401 with a credential reads ' + keyed);
      // Station places the credential after the auth step, which leaves no mark.
      if (null == OPTION['extend']?.retired && !config.hasFeature('station')) {
        final said = await answer({
          'feature': {
            'station': {'active': true}
          },
          'extend': [BaseFeature()..name = 'station'],
        });
        equal(said, bare);
        print('keyless: 401 with station active reads bare');
      }
      if (required.isNotEmpty) {
        return;
      }

      // What the caller sets under the scheme's name goes out where the client
      // places no credential and gives way to the one it places, once either
      // way, and the refusal names no option. A set of several schemes has no
      // one name.
      final scheme = _FIRSTSCHEMES.firstOrNull ?? {'auth': _auth()};
      if (1 < _FIRSTSCHEMES.length ||
          (null == vs.getpath(scheme, 'auth.name') && needs.isEmpty)) {
        print("keyless: 401 with the caller's own credential: none, "
            'the first set has no one name');
        return;
      }
      var sent = 0;
      var replaced = 0;
      var read = 0;
      for (final way in _ways(scheme, 'OWN01')) {
        for (final options in [<String, dynamic>{}, _off(), keys]) {
          final (client: _, :wire, :said) =
              await _answer401({...way, ...options}, scheme);
          final values = _carries(wire, scheme);
          final which = '$way with $options: $values';
          if (identical(keys, options)) {
            ok(1 == values.length && !values[0].contains('OWN01'), which);
            replaced++;
          } else {
            deepEqual(['OWN01'], values, which);
            sent++;
          }
          equal(said, bare, '$which: $said');
          read++;
        }
      }
      print("keyless: 401 with the caller's own ${_whereOf(scheme)}: "
          'sent $sent, replaced $replaced, bare $read');
    });

    test('refuses an option at a key it has left', (t) async {
      final cases = [
        ..._movedCases(),
        ..._earlierCases().where((c) => 'option_moved' == c.code)
      ];
      ok(cases.isNotEmpty, "this SDK's table moves no option");
      _check(cases);
      final twice = cases.where((c) => c.text.contains(' or ')).length;
      print('moved: refused ${cases.length} key(s), $twice naming more than '
          'one option');
    });

    test('refuses a value of the type an option had', (t) async {
      final cases =
          _earlierCases().where((c) => 'option_retyped' == c.code).toList();
      ok(cases.isNotEmpty, "this SDK's table retypes no option");
      final forms =
          cases.map((c) => kindOfValue(vs.getpath(c.options, c.at))).toSet();
      ok(forms.containsAll(['string', 'null']), forms.toString());
      _check(cases);
      print('retyped: refused ${cases.length} value(s)');
    });

    test('refuses a retired option', (t) async {
      final cases = _retiredCases();
      ok(cases.isNotEmpty, "this SDK's table retires no option");
      _check(cases);
      print('retired: refused ${cases.length} option(s)');
    });

    test('refuses a credential no scheme reads', (t) async {
      final cases = _unusedCases();
      // A path an active option lists is refused as moved, though an unused
      // option sits at it.
      final moved = {for (final c in _movedCases()) c.at: c};
      final taken = [
        for (final entry in OPTION.values)
          if (null != entry.unused && moved.containsKey(entry.path))
            moved[entry.path]!
      ];
      if (cases.isEmpty && taken.isEmpty) {
        t.skip('this SDK reads every credential its table holds');
        return;
      }
      _check([...cases, ...taken]);
      print('unused: refused ${cases.length} key(s), ${taken.length} an '
          'active option took over');
    });

    // Given several keys it refuses, the constructor names the deepest, and
    // of keys as deep, the first in the option table.
    test('refuses the deepest key first', (t) async {
      final moved = {for (final c in _movedCases()) c.at: c};
      final retired = {for (final c in _retiredCases()) c.at: c};
      ok(
          moved.containsKey('prefix') &&
              moved.containsKey('suffix') &&
              retired.containsKey('auth.basic'),
          [...moved.keys, ...retired.keys].toString());
      var got = _refusedAs({
        'prefix': 'x',
        'auth': {'basic': true}
      });
      ok(
          'option_retired' == got.code &&
              got.message.endsWith(
                  ': the auth.basic option ' + retired['auth.basic']!.text),
          got.message);
      final slot = <String, int>{};
      for (final entry in OPTION.values) {
        if (null != entry.retired) {
          slot[entry.path!] = entry.slot;
        }
        for (final was in entry.active ? entry.was : const <String>[]) {
          slot[was] = entry.slot;
        }
      }
      // A shallow key early in the table and a deeper one after it: the first
      // in the table alone would name the shallow one.
      final cases = [..._movedCases(), ..._retiredCases()]
        ..sort((a, b) => slot[a.at]! - slot[b.at]!);
      final shallow = cases.firstWhere((c) => !c.at.contains('.'));
      final deep = cases
          .where((c) =>
              c.at.contains('.') &&
              slot[c.at]! > slot[shallow.at]! &&
              c.at.split('.')[0] != shallow.at)
          .firstOrNull;
      ok(null != deep, cases.map((c) => c.at).toString());
      got = _refusedAs({...shallow.options, ...deep!.options});
      ok(
          deep.code == got.code &&
              got.message.endsWith(': the ' + deep.at + ' option ' + deep.text),
          got.message);
      final first = slot['prefix']! < slot['suffix']! ? 'prefix' : 'suffix';
      got = _refusedAs({'suffix': 'y', 'prefix': 'x'});
      ok(
          'option_moved' == got.code &&
              got.message
                  .endsWith(': the ' + first + ' option ' + moved[first]!.text),
          got.message);
    });

    // A client outside test mode has to set a required option, and one of a
    // feature only while the feature is on, by the caller or by the model.
    test('a required option', (t) async {
      final required = OPTION.values.where((e) => e.required).toList();
      if (required.isEmpty) {
        t.skip('this SDK requires no option');
        return;
      }
      String at(String name) => pathOf('feature.' + name + '.active');
      Map<String, dynamic> given(List<String> on, [bool testmode = false]) {
        final Map<String, dynamic> opts = asGiven(_off({'base': _BASE}));
        for (final path in [
          ...on.map(at),
          if (testmode) OPTION['test.active']!.path!
        ]) {
          place(opts, path, true);
        }
        return opts;
      }

      // The config as a model that turns the feature on leaves it.
      Map<String, dynamic> switched(String name) {
        final Map<String, dynamic> cfg = vs.clone(config.toMap());
        final inside = pathOf('feature') + '.' + name + '.';
        final path = at(name);
        place(
            cfg,
            path.startsWith(inside)
                ? 'feature.' + name + '.options.' + path.substring(inside.length)
                : 'options.' + path,
            true);
        return cfg;
      }

      // A test client is refused for none, and shows which start with no value.
      bool unsetIn(dynamic opts, String? path) =>
          [null, ''].contains(vs.getpath(opts, path));
      final names = <String>{
        for (final e in required)
          if (null != e.feature && 'test' != e.feature) e.feature!
      }.toList();
      final held = _made(given(names, true), config.toMap());
      final unset = required.where((e) => unsetIn(held, e.path)).toList();
      final started = _made(given([], true), config.toMap());
      final own =
          names.where((name) => true == vs.getpath(started, at(name))).toList();

      var refused = 0;
      var created = 0;
      void judge(Map<String, dynamic> options, List<String> on,
          [Map<String, dynamic>? cfg]) {
        final want = unset
            .where((e) => null == e.feature || on.contains(e.feature))
            .firstOrNull;
        final got = _refusedAs(options, cfg ?? config.toMap());
        if (null == want) {
          equal(got.code, '', got.message);
          created++;
          return;
        }
        equal(got.code, 'option_required', got.message);
        ok(got.message.endsWith(': the ' + want.path! + ' option is required'),
            got.message);
        refused++;
      }

      judge(given([]), own);
      for (final name in names) {
        final others = own.where((n) => n != name).toList();
        final off = given([]);
        place(off, at(name), false);
        judge(given([name]), [...others, name]);
        judge(given([]), [...others, name], switched(name));
        judge(off, others);
        judge(off, others, switched(name));
        if (pathOf('feature') + '.' + name + '.active' == at(name)) {
          final listed = given([]);
          place(
              listed,
              pathOf('feature'),
              [
                {'name': name, 'active': true}
              ],
              true);
          judge(listed, [...others, name]);
        }
      }
      print('required: refused $refused client(s), created $created with its '
          'feature off');
    });

    test('test.active puts the client in test mode', (t) async {
      final out = _made(atPath({
        'test': {'active': true}
      }));
      equal(true, vs.getpath(out, OPTION['test.active']!.path));
      equal(true, vs.getpath(out, featurePath('test', 'active')),
          jsonEncode(vs.getprop(out, 'feature')));
      final client = ProjectNameSDK(atPath({
        'test': {'active': true}
      }));
      equal(true, vs.getpath(client.options(), featurePath('test', 'active')));
      equal('test', client.mode);
    });

    test('a list replaces its default whole', (t) async {
      final entry = OPTION['clean.keys']!;
      ok(entry.dflt is List && 1 < (entry.dflt as List).length,
          '${entry.dflt}');
      deepEqual(
          ['zzkey'],
          vs.getpath(
              _made(atPath(_off({
                'clean': {
                  'keys': ['zzkey']
                }
              }))),
              entry.path));
      deepEqual(entry.dflt, vs.getpath(_made(atPath(_off())), entry.path));
    });

    // A feature that starts has the settings the model gives it, whether its
    // switch alone is given or the model starts it, and wherever this SDK sets
    // the switch.
    test("a feature that starts has the model's settings", (t) async {
      var held = 0;
      for (final on in <String?>[null, ...config.feature.keys]) {
        final given = asGiven(<String, dynamic>{'base': _BASE});
        place(given, pathOf('auth.active'), false);
        if (null != on) {
          place(given, pathOf('feature.' + on + '.active'), true);
        }
        final options = filled(given);
        final out = _made(options, config.toMap());
        for (final name in config.feature.keys) {
          if (true != walk(out, pathOf('feature.' + name + '.active'))) {
            continue;
          }
          final settings = vs.getprop(config.feature[name], 'options');
          for (final key in settings is Map ? settings.keys : const []) {
            final path = pathOf('feature') + '.$name.$key';
            if ('active' != key && null == walk(options, path)) {
              deepEqual(settings[key], walk(out, path), path);
              held++;
            }
          }
        }
      }
      print('features: a client held $held setting(s) of the model');
    });

    // Each map an option with a default sits in: an empty one is filled, and a
    // value of another kind is refused, never replaced by the defaults. So is
    // one in place of the feature map that test mode switches the mock on in.
    test('refuses a value given where an option takes a map', (t) async {
      final typed =
          OPTION.values.where((e) => e.active && null != e.dflt).toList();
      final maps = <String>{
        for (final entry in typed)
          for (var i = 1; i < entry.path!.split('.').length; i++)
            entry.path!.split('.').take(i).join('.')
      }.toList()
        ..sort();
      ok(maps.isNotEmpty,
          "this SDK's table has no option with a default inside a map");

      for (final path in maps) {
        final given = _placed(path, <String, dynamic>{});
        place(given, pathOf('auth.active'), false);
        final out = _made(given);
        for (final entry in typed.where((e) => e.path!.startsWith(path + '.'))) {
          deepEqual(entry.dflt, vs.getpath(out, entry.path), entry.path);
        }
      }

      Map<String, dynamic> testmode(Map<String, dynamic> opts) {
        place(opts, OPTION['test.active']!.path!, true);
        return opts;
      }

      final cases = [
        for (final path in maps)
          for (final value in <Object>[123, 'x']) _placed(path, value),
        for (final path in [OPTION['feature']!.path!, pathOf('feature.test')])
          testmode(_placed(path, 5)),
      ];
      for (final opts in cases) {
        final err = _thrown(() => _made(opts));
        ok(null != err, 'not refused: ' + jsonEncode(opts));
        equal(errcode(err), 'options_invalid',
            jsonEncode(opts) + ': ' + errmsg(err));
      }
      print('construction: refused ${cases.length} value(s) given where a map '
          'is expected');
    });

    // Each scheme a set sends alone, placing a credential, reads it from the
    // options its kind binds, wherever this SDK sets them; auth off sends none.
    test('a credential goes through its scheme', (t) async {
      final schemes = [
        for (final set in _SETS)
          if (1 == (set['scheme'] as List).length) (set['scheme'] as List)[0]
      ].where((s) => ['apikey', 'bearer', 'basic'].contains(s['kind'])).toList();
      if (schemes.isEmpty) {
        t.skip('this SDK declares no scheme placing a credential that a set '
            'sends alone');
        return;
      }
      for (final scheme in schemes) {
        final keys = credential('ZZKEY01', 'ZZPASS01', scheme);
        ok(keys.isNotEmpty, '$scheme');
        final name = scheme['name'];
        final given = name is String && '' != name
            ? {
                ...keys,
                'auth': {'scheme': name}
              }
            : keys;
        final wire = await _sent(given);
        final seen = wire.toString();
        if ('basic' == scheme['kind']) {
          final pair = base64Encode(utf8.encode('ZZKEY01:ZZPASS01'));
          ok((wire['headers'] as Map).values.any((v) => '$v'.contains(pair)),
              seen);
        } else {
          ok(seen.contains('ZZKEY01'), seen);
        }
        final off = (await _sent(_off(keys))).toString();
        ok(!off.contains('ZZKEY01') && !off.contains('ZZPASS01'), off);
        print('credential: ${scheme['kind']} through ${keys.keys.join(', ')}, '
            'none with auth off');
      }
    });

    // The client reads its options once, from a map of its own: a write into
    // the options it holds, at any depth, or a new map assigned in their
    // place, changes no request.
    test('a write into the options changes no request', (t) async {
      final sent = <String>[];
      dynamic fetch(dynamic url, dynamic fetchdef) {
        final given = fetchdef is Map ? fetchdef['headers'] : null;
        final probes = (given is Map ? given.keys : const [])
            .map((name) => name.toString().toLowerCase())
            .where((name) => name.startsWith('x-probe-'))
            .toList()
          ..sort();
        sent.add((url.toString().startsWith(_BASE) ? 'base' : url.toString()) +
            ' ' +
            probes.join(','));
        return _response(200, 'OK');
      }

      final client = ProjectNameSDK(live(_off({
        'base': _BASE,
        'headers': {'x-probe-a': '1'},
        'system': {'fetch': fetch},
      })));
      Future<void> call() async {
        final res = await client.direct({'path': '/probe', 'method': 'GET'});
        ok(true == res['ok'], 'the request failed: ' + errmsg(res['err']));
      }

      await call();
      final headers = vs.getpath(client.rootctx.options, pathOf('headers'));
      (headers as Map)['x-probe-b'] = '2';
      await call();
      const written = 'https://written.example.test';
      vs.setpath(client.rootctx.options, pathOf('base'), written);
      await call();
      client.rootctx.options = atPath({
        'base': written,
        'headers': {'x-probe-c': '3'},
      });
      await call();
      final copy = client.options();
      vs.setpath(copy, pathOf('base'), written);
      await call();
      deepEqual(List.filled(5, 'base x-probe-a'), sent);
      final held = atHome(client.options());
      deepEqual(
          ['x-probe-a'],
          (held['headers'] as Map)
              .keys
              .where((name) => '$name'.startsWith('x-probe-'))
              .toList());
      equal(_BASE, held['base']);
    });

    // A call's own headers, in its control, reach that call alone: a name in
    // any case replaces the client's, null removes one, and a credential is
    // masked. Where the scheme places its credential in a header, a call's
    // own goes in its place.
    test("headers in a call's control reach that call alone", (t) async {
      final sent = <String>[];
      dynamic fetch(dynamic url, dynamic fetchdef) {
        final given = fetchdef is Map ? fetchdef['headers'] : null;
        final probes = <String>[];
        if (given is Map) {
          given.forEach((name, value) {
            final lower = name.toString().toLowerCase();
            if (lower.startsWith('x-probe-')) {
              probes.add(lower + '=' + value.toString());
            }
          });
        }
        sent.add((probes..sort()).join(' '));
        return _response(200, 'OK');
      }

      var client = ProjectNameSDK(live(_off({
        'base': _BASE,
        'headers': {'x-probe-a': '1', 'x-probe-b': '2'},
        'system': {'fetch': fetch},
      })));
      Future<void> call(Map<String, dynamic>? headers) async {
        final res = await client.direct({
          'path': '/probe',
          'method': 'GET',
          if (null != headers) 'ctrl': {'headers': headers},
        });
        ok(true == res['ok'],
            'the probe request failed: ' + errmsg(res['err']));
      }

      const token = 'call-token-k3v8';
      await call({'X-Probe-A': '9', 'x-probe-b': null, 'x-probe-c': '3'});
      await call(null);
      await call({'Authorization': 'Bearer ' + token});
      equal(sent.length, 3);
      equal(sent[0], 'x-probe-a=9 x-probe-c=3');
      equal(sent[1], 'x-probe-a=1 x-probe-b=2');
      final seen = client
          .utility()
          .clean(client.rootctx, 'sent Bearer ' + token)
          .toString();
      ok(!seen.contains(token),
          "a call's credential header is masked: " + seen);

      if ('header' != _where(_auth()) || _BOUND.isEmpty) {
        print('construction: no scheme sends a credential header, '
            "so a call's own goes unpinned");
        return;
      }
      if (1 < _FIRSTSCHEMES.length) {
        print('construction: the first set sends several schemes, '
            "so a call's own credential header goes unpinned");
        return;
      }
      if (null != _FIRSTSET && !_buildable(_FIRSTSET)) {
        print('construction: a client of the first set is refused without '
            "the hmac feature, so a call's own credential header goes unpinned");
        return;
      }
      final keyed = live({
        'base': _BASE,
        ...credential('client-key-q7', 'client-pass-q7'),
        'auth': {'name': 'x-probe-key'},
        'feature': {
          'secrets': {'active': false}
        },
        'system': {'fetch': fetch},
      });
      sent.clear();
      client = ProjectNameSDK(keyed);
      await call({'X-Probe-Key': 'call-key-w2'});
      deepEqual(['x-probe-key=call-key-w2'], sent);
    });

    // A set is named by its schemes' declared names joined by +, in any
    // order; a set of one scheme by that name, or by a kind no other scheme
    // has. A name no set sends alone, an unknown name and a shared kind are
    // refused, listing the sets.
    test('auth.scheme names a set', (t) async {
      final named =
          _SETS.where((s) => '' != s['name'] && _buildable(s)).toList();
      if (named.isEmpty) {
        t.skip('this SDK declares no named set');
        return;
      }
      final byname = <dynamic, dynamic>{};
      for (final set in _SETS) {
        for (final scheme in _schemesOf(set)) {
          byname.putIfAbsent(scheme['name'], () => scheme);
        }
      }
      final schemes = byname.values.toList();
      final kinds = schemes.map((s) => s['kind']).toList();
      var bykind = 0;
      for (final set in named) {
        final names = _schemesOf(set).map((s) => '${s['name']}').toList();
        for (final name in [set['name'], names.reversed.join('+')]) {
          equal(
              vs.getpath(
                  _chose({
                    ..._keysOf(set),
                    'auth': {'scheme': name}
                  }),
                  'auth.scheme'),
              set['name'],
              '$name');
        }
        final kind = _schemesOf(set)[0]['kind'];
        if (1 == names.length &&
            1 == kinds.where((k) => kind == k).length &&
            !schemes.any((s) => kind == s['name'])) {
          equal(
              vs.getpath(
                  _chose({
                    ..._keysOf(set),
                    'auth': {'scheme': kind}
                  }),
                  'auth.scheme'),
              set['name'],
              '$kind');
          bykind++;
        }
      }
      _refusedBy(
          {
            'auth': {'scheme': 'zznoset'}
          },
          'scheme_unknown',
          ["'zznoset'", _SETS.map((s) => s['name']).join(', ')]);
      final alone = {
        for (final set in _SETS)
          if (1 == _schemesOf(set).length) _schemesOf(set)[0]['name']
      };
      final inner =
          schemes.where((s) => !alone.contains(s['name'])).firstOrNull;
      if (null != inner) {
        _refusedBy(
            {
              'auth': {'scheme': inner['name']}
            },
            'scheme_unknown',
            [
              "'${inner['name']}'",
              '${_SETS.firstWhere((s) => _schemesOf(s).any((x) => inner['name'] == x['name']))['name']}'
            ]);
      }
      final shared = kinds
          .where((k) =>
              1 < kinds.where((x) => k == x).length &&
              !schemes.any((s) => k == s['name']))
          .firstOrNull;
      if (null != shared) {
        _refusedBy(
            {
              'auth': {'scheme': shared}
            },
            'scheme_ambiguous',
            ["'$shared'"]);
      }
      print('sets: named ${named.length} set(s), $bykind by kind, refused '
          '${1 + (null == inner ? 0 : 1) + (null == shared ? 0 : 1)} name(s)');
    });

    // With none named, the server in use names the set; else the first set
    // whose every option has a value; else the first, sent with what it has.
    test('with no set named, the first whose every option has a value',
        (t) async {
      final usable = _SETS.where(_buildable).toList();
      if (_SETS.length < 2 || usable.length < 2) {
        t.skip('this SDK declares one set');
        return;
      }
      var met = 0;
      for (final set in usable) {
        final given = setIds(set);
        final expected = _SETS
            .firstWhere((s) => setIds(s).every((id) => given.contains(id)));
        equal(vs.getpath(_chose(_keysOf(set)), 'auth.scheme'),
            expected['name'], '${set['name']}');
        if (identical(expected, set)) {
          met++;
        }
      }
      equal(
          vs.getpath(
              _chose({
                'test': {'active': true}
              }),
              'auth.scheme'),
          _FIRSTSET['name']);
      var byserver = 0;
      for (final server
          in config.servers.where((s) => null != vs.getprop(s, 'set'))) {
        final set =
            _SETS.where((s) => server['set'] == s['name']).firstOrNull;
        if (null == set || !_buildable(set)) {
          continue;
        }
        equal(
            vs.getpath(
                _chose({
                  ..._keysOf(set),
                  'server': {'name': server['name']}
                }),
                'auth.scheme'),
            set['name']);
        byserver++;
      }
      print('sets: chose $met of ${usable.length} set(s) by their values, '
          '$byserver by the server');
    });

    // Where the project requires its credential, a client no set of which it
    // can send is refused, naming every set that needs one, sets by or and
    // options by and; a set the caller names is refused without its own
    // options, by path.
    test('refuses a client that can send no set, naming each', (t) async {
      final required = _SETS
          .where((s) => (s['credential'] as List).isNotEmpty)
          .toList();
      if (required.isEmpty || (_FIRSTSET['credential'] as List).isEmpty) {
        t.skip("this SDK's project requires no credential of its first set");
        return;
      }
      final words = 1 < required.length
          ? 'set ' +
              required
                  .map((s) =>
                      _credentialPaths(s).map((p) => '`' + p + '`').join(' and '))
                  .join(', or ')
          : 'set the ' + _credentialPaths(_FIRSTSET).join(' and ') + ' option';
      _refusedBy(_quietly({}), 'auth_required',
          [words, 'set ' + pathOf('auth.active') + ' to false']);
      var named = 0;
      for (final set
          in required.where((s) => '' != s['name'] && _buildable(s))) {
        _refusedBy({
          ..._quietly({}),
          'auth': {'scheme': set['name']}
        }, 'auth_required', [
          'set the ' + _credentialPaths(set).join(' and ') + ' option'
        ]);
        _chose({
          ..._quietly(_keysOf(set)),
          'auth': {'scheme': set['name']}
        });
        named++;
      }
      print('sets: refused naming ${required.length} set(s), and $named '
          'named set(s) without their own options');
    });

    // auth.name and auth.prefix place the credential of a set of one scheme;
    // a set of several places each where the API declares it, and refuses
    // either.
    test('a set of several schemes takes no auth.name or auth.prefix',
        (t) async {
      final several = _SETS
          .where((s) => 1 < _schemesOf(s).length && _buildable(s))
          .toList();
      if (several.isEmpty) {
        t.skip('every set of this SDK holds one scheme');
        return;
      }
      for (final set in several) {
        for (final key in ['name', 'prefix']) {
          _refusedBy({
            ..._keysOf(set),
            'auth': {'scheme': set['name'], key: 'zz'}
          }, 'set_placement', [
            "'${set['name']}'",
            pathOf('auth.' + key)
          ]);
        }
      }
      print('sets: refused auth.name and auth.prefix for ${several.length} '
          'set(s) of several schemes');
    });

    // With no feature placing it, each scheme of a set of several sends its own
    // options where the API declares it, whether the set is named or chosen by
    // its values. Of schemes that share a place the last one's credential is
    // there.
    test(
        'a set of several schemes places each credential where its scheme '
        'declares it', (t) async {
      final several =
          _SETS.where((s) => 1 < _schemesOf(s).length && _places(s)).toList();
      if (several.isEmpty) {
        t.skip('this SDK declares no set of several schemes that each place a '
            'credential');
        return;
      }
      var count = 0;
      for (final set in several) {
        final schemes = _schemesOf(set);
        Map<String, dynamic> given({required bool named}) {
          final out = <String, dynamic>{};
          for (var i = 0; i < schemes.length; i++) {
            final ids = slotIds(schemes[i]);
            for (var n = 0; n < ids.length; n++) {
              place(out, settingPath(ids[n]), 'ZZSET$i$n');
            }
          }
          if (named) {
            place(out, settingPath('auth.scheme'), set['name']);
          }
          return out;
        }

        final chosen =
            vs.getpath(_chose(given(named: false)), 'auth.scheme');
        for (final named in [true, if (set['name'] == chosen) false]) {
          final (client: _, :wire) =
              await _directly(_quietly(given(named: named)));
          for (final scheme in _sending(set)) {
            final key = 'ZZSET${schemes.indexOf(scheme)}';
            final value = 'basic' == scheme['kind']
                ? base64Encode(utf8.encode('${key}0:${key}1'))
                : '${key}0';
            deepEqual([_formed(scheme, value)], _carries(wire, scheme),
                '${set['name']}: ${scheme['name']}: $wire');
            count++;
          }
        }
      }
      print('sets: placed $count credential(s) of ${several.length} set(s) of '
          'several schemes, each where its scheme declares it');
    });

    // auth.name moves the credential of a set of one scheme. What the caller
    // sets under either name goes out where the client places none, and is a
    // value to clean; both names give way to a credential the client places.
    test('what a caller sets under a renamed credential', (t) async {
      final declared = 1 == _FIRSTSCHEMES.length
          ? _placers(_FIRSTSCHEMES).firstOrNull
          : null;
      if (null == declared || _KEYED) {
        t.skip('the first set of this SDK places no one credential a client '
            'could rename');
        return;
      }
      final why = _resolved();
      if (null != why) {
        t.skip(why);
        return;
      }
      const renamed = 'X-App-Id';
      const auth = {'name': renamed};
      final without = <Map<String, dynamic>>[
        {
          'auth': {...auth, 'active': false}
        },
        if (_required().isEmpty) {'auth': auth},
      ];
      final where = _whereOf(declared);
      var sent = 0;
      var replaced = 0;
      for (final scheme in [declared, _schemeAt(where, renamed)]) {
        for (final way in _ways(scheme, 'RENAMED01')) {
          for (final options in without) {
            final (:client, :wire, said: _) =
                await _answer401({...way, ...options}, scheme);
            deepEqual(['RENAMED01'], _carries(wire, scheme),
                '$way with $options: $wire');
            ok(_registered(client, 'RENAMED01'), '$way went out unregistered');
            sent++;
          }
          final (client: _, :wire, said: _) = await _answer401({
            ...way,
            'auth': auth,
            ...credential('KEYED01', 'KEYED02')
          }, scheme);
          ok(!'${wire.url} ${wire.headers}'.contains('RENAMED01'),
              '$way went out beside the credential: $wire');
          equal(_carries(wire, _schemeAt(where, renamed)).length, 1,
              '$way: $wire');
          replaced++;
        }
      }
      print("renamed: the caller's $where went out $sent time(s) and gave way "
          '$replaced time(s)');
    });

    // A client's header replaces the default of the same name, so one goes out.
    test("a client's header replaces a default whatever its case", (t) async {
      final defaults = vs.getpath(_CONFIGURED, 'headers');
      final names = defaults is Map ? defaults.keys.toList() : const [];
      if (names.isEmpty) {
        t.skip('this SDK sends no header by default');
        return;
      }
      for (final name in names) {
        for (final own in spellings('$name')) {
          final (client: _, :wire) = await _directly(_off({
            'headers': {own: 'CLIENT01'}
          }));
          deepEqual(['CLIENT01'], valuesOf(wire.headers, own), '$own: $wire');
        }
      }
    });

    // What a call passes under a name, itself or as its operation's header or
    // cookie argument, goes out in place of the client's and of the credential,
    // and the call is not changed. A query argument gives way to a credential,
    // and is then no secret.
    test("what a call passes replaces the client's, whatever a header's case",
        (t) async {
      final declared = _placers(_FIRSTSCHEMES).firstOrNull;
      final keys = credential('KEYED01', 'KEYED02');
      final cases = <(dynamic, Map<String, dynamic>)>[
        (_schemeAt('header', 'x-probe-a'), _off()),
        if (null != declared) (declared, _off()),
        if (null != declared && 1 == _FIRSTSCHEMES.length) (declared, keys),
      ];
      var sent = 0;
      var replaced = 0;
      for (final (scheme, options) in cases) {
        final name = _nameOf(scheme);
        final calls = 'query' == _whereOf(scheme)
            ? <Map<String, dynamic>>[
                {
                  'query': {name: 'CALL01'}
                },
                {'path': '/probe?$name=CALL01'},
              ]
            : _ways(scheme, 'CALL01').reversed.toList();
        final clients = _ways(scheme, 'CLIENT01');
        for (var i = 0; i < calls.length; i++) {
          final given =
              _quietly({...options, ...clients[i % clients.length]});
          final passed = jsonEncode(calls[i]);
          final (:client, :wire) = await _directly(given, calls[i]);
          deepEqual(['CALL01'], _carries(wire, scheme), '$passed: $wire');
          equal(jsonEncode(calls[i]), passed, 'the call was changed');
          ok(!identical(declared, scheme) || _registered(client, 'CALL01'),
              '$passed went out unregistered');
          sent++;
          final argued = await _answer401(given, scheme, {name: 'CALL01'});
          final values = _carries(argued.wire, scheme);
          if (identical(keys, options) && 'query' == _whereOf(scheme)) {
            ok(1 == values.length && values[0].contains('KEYED01'), '$values');
            ok(!_registered(argued.client, 'CALL01'),
                'what gave way was registered');
            replaced++;
          } else {
            deepEqual(['CALL01'], values, '${argued.wire}');
            sent++;
          }
        }
      }
      print('call: what a call passed went out $sent time(s) and gave way '
          '$replaced time(s)');
    });

    // In a set of several, what the caller sets stands in for the one scheme it
    // names and goes out beside the credentials of the others. Under the first
    // set's name it gives way to another set, and goes out where that one sends
    // nothing.
    test('what a caller sets beside a set', (t) async {
      bool raw(dynamic set) =>
          (set['credential'] as List).isEmpty && _places(set);
      final several = _SETS
          .where((s) =>
              1 < _schemesOf(s).length && raw(s) && _unshared(s).isNotEmpty)
          .toList();
      final first = _placers(_FIRSTSCHEMES);
      final others = _SETS
          .skip(1)
          .where((s) =>
              raw(s) &&
              first.isNotEmpty &&
              !_schemesOf(s).any((x) => first.any((y) => _alike(x, y))))
          .toList();
      if (several.isEmpty && others.isEmpty) {
        t.skip('no set of this SDK leaves a name for the caller to set');
        return;
      }
      final why = _resolved();
      if (null != why) {
        t.skip(why);
        return;
      }
      Future<({ProjectNameSDK client, _Wire wire, String said})> send(
              dynamic set,
              dynamic scheme,
              Map<String, dynamic> way,
              Map<String, dynamic> keys) =>
          _answer401({
            ...keys,
            'auth': {'scheme': set['name']},
            ...way
          }, scheme);

      var beside = 0;
      for (final set in several) {
        for (final scheme in _unshared(set)) {
          final rest =
              _schemesOf(set).where((x) => !identical(scheme, x)).toList();
          final keys = <String, dynamic>{
            for (final other in rest) ...credential('SETKEY01', null, other)
          };
          for (final way in _ways(scheme, 'CALLER01')) {
            final (client: _, :wire, :said) = await send(set, scheme, way, keys);
            deepEqual(['CALLER01'], _carries(wire, scheme),
                '${set['name']}: $wire');
            for (final other in rest) {
              equal(1, _carries(wire, other).length, '${set['name']}: $wire');
            }
            equal('request: 401: Unauthorized', said, '${set['name']}: $way');
            beside++;
          }
        }
      }
      var dropped = 0;
      var kept = 0;
      for (final set in others) {
        for (final scheme in first) {
          for (final way in _ways(scheme, 'CALLER01')) {
            final keyed = await send(set, scheme, way, _keysOf(set));
            deepEqual(<String>[], _carries(keyed.wire, scheme),
                '${set['name']}: ${keyed.wire}');
            dropped++;
            final alone = await send(set, scheme, way, {});
            deepEqual(['CALLER01'], _carries(alone.wire, scheme),
                '${set['name']}: ${alone.wire}');
            kept++;
          }
        }
      }
      print("sets: the caller's credential went out beside $beside "
          'credential(s), gave way to $dropped other set(s), and went out for '
          '$kept that sent none');
    });

    // A set whose scheme needs a feature that is off, the signer or the
    // secrets feature that refreshes a token the caller does not hold,
    // constructs where the project does not require its credential, and an
    // unauthorized answer names it. What the caller sets under the scheme's
    // name goes out in its place.
    test('a 401 names the feature a set needs that is off', (t) async {
      final needing = _SETS
          .where((s) =>
              _schemesOf(s).any((x) => null != vs.getprop(x, 'feature')) &&
              '' != s['name'])
          .toList();
      if (needing.isEmpty) {
        t.skip('no set of this SDK needs a feature');
        return;
      }
      var named = 0;
      var refused = 0;
      var stood = 0;
      for (final set in needing) {
        final signs = _signs(set);
        final keys = signs
            ? _holding(setIds(set).map(_idPath).toList(), 'v1')
            : <String, dynamic>{};
        final off = <String, dynamic>{};
        for (final scheme in _schemesOf(set).where(
            (x) => null != config.feature[vs.getprop(x, 'feature')])) {
          place(off, pathOf('feature.${scheme['feature']}.active'), false);
        }
        final options = <String, dynamic>{
          ...keys,
          ...off,
          'auth': {'scheme': set['name']}
        };
        if ((set['credential'] as List).isNotEmpty) {
          _refusedBy(options, signs ? 'hmac_inactive' : 'auth_required');
          refused++;
          continue;
        }
        final (client: _, wire: _, :said) = await _answer401(options);
        for (final scheme in _schemesOf(set)
            .where((x) => null != vs.getprop(x, 'feature'))) {
          ok(said.contains('the ${scheme['feature']} feature is not active'),
              said);
        }
        named++;
        final signed = vs.getpath(_schemesOf(set)[0], 'hmac.header');
        final scheme =
            signs ? _schemeAt('header', '$signed') : _schemesOf(set)[0];
        if (1 < _schemesOf(set).length || (signs && null == signed)) {
          continue;
        }
        for (final way in _ways(scheme, 'CALLER01')) {
          final stand = await _answer401({...options, ...way}, scheme);
          equal('request: 401: Unauthorized', stand.said, '$way');
          deepEqual(
              ['CALLER01'], _carries(stand.wire, scheme), '${stand.wire}');
          stood++;
        }
      }
      print('features: $named set(s) constructed with a feature off and a '
          "401 named it, $refused refused, the caller's credential sent for "
          'one on $stood request(s)');
    });
  });
}

// A value's kind as the table's former forms name it.
String kindOfValue(dynamic val) => null == val
    ? 'null'
    : val is List
        ? 'list'
        : val is Map
            ? 'map'
            : val is String
                ? 'string'
                : val is num
                    ? 'number'
                    : 'boolean';
