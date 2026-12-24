// How construction treats a client's options, as this SDK's config describes
// them: a client built outside test mode with none of its credential, or only
// part of it where the project requires it, is refused; otherwise it is
// created, and its one request carries what it was given. An option at a key
// it has left, in a form it had, retired, or a credential no scheme reads is
// refused before anything else, naming the deepest such key.

import 'dart:convert';

import 'harness.dart';
import 'utility.dart'
    show atHome, atPath, credential, live, pathOf, place, slotIds;

import '../lib/ProjectNameSDK.dart';
import '../lib/utility/ErrUtility.dart';
import '../lib/utility/OptionUtility.dart' show OPTION, featurePath;
import '../lib/utility/voxgig_struct.dart' as vs;

// A base of its own, so the client takes the first scheme, not a server's.
const _BASE = 'https://keyless.example.test';

// The first scheme of this SDK, and the options it reads its credential from.
final dynamic _FIRST = config.schemes.isEmpty ? null : config.schemes[0];
final List<String> _BOUND = slotIds(_FIRST).take(2).toList();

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
      'name': 'production',
      'url': 'https://{region}.api.example.test',
      'variables': {'region': 'eu'}
    },
    {'name': 'sandbox', 'url': 'https://sandbox.example.test'},
  ],
  'credential': [for (final id in _BOUND) OPTION[id]!.path!],
};

// What make-options returns for these options, given as a caller sets them.
dynamic _made(dynamic options) {
  final client = ProjectNameSDK.test();
  final utility = client.utility();
  final ctx = utility.makeContext({
    'client': client,
    'utility': utility,
    'options': options,
    'config': vs.clone(_CONFIG),
  });
  return utility.makeOptions(ctx);
}

// The same for options a test writes where the generator sets them.
dynamic _construct(Map<String, dynamic> options) => atHome(_made(atPath(options)));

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

// The options the first scheme is refused without, and those that set it.
List<String> _required() =>
    _names(vs.getprop(_FIRST, 'credential') ?? config.credential);

List<String> _needs() => _names(vs.getprop(_FIRST, 'needs') ?? config.needs);

// The first scheme's placement, else the config's.
dynamic _auth() => vs.getprop(_FIRST, 'auth') ?? _CONFIGURED['auth'] ?? {};

bool _unset(dynamic val) => null == val || '' == val;

// Options at their paths, with each option the model requires and they and
// the config leave unset given, so that only the credential can refuse them.
dynamic _withRequired(Map<String, dynamic> options) {
  final placed = atPath(options);
  for (final entry in OPTION.values) {
    if (entry.required &&
        _unset(vs.getpath(placed, entry.path)) &&
        _unset(vs.getpath(config.options, entry.path))) {
      vs.setpath(placed, entry.path, 'k1');
    }
  }
  return placed;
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

({String code, String message}) _refusedAs(Map<String, dynamic> options) {
  final err = _thrown(() => _made(options));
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

class _Carrier {
  final String name = 'nosuch';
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
        _refused({...partial, ..._holding([credential.last], '')},
            'auth_required', [last]);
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
            'server': {'name': 'production'}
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
          ["'prod'", 'production, sandbox']);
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
        'extend': [_Carrier()],
      });
      if (null == OPTION['extend']?.retired) {
        _construct(carried);
      } else {
        _refused(carried, 'option_retired', ['the extend option is retired']);
      }
    });

    test('keyless', (t) async {
      final required = _required();
      if ('hmac' == vs.getprop(_FIRST, 'kind')) {
        t.skip('keyless: skipped, the first scheme signs, which the hmac '
            'feature does');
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

      _carriesNone(await _oneRequest(options, sent), _auth());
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
      for (final missing in required) {
        final sent = <Map<String, dynamic>>[];
        final given = required.where((name) => name != missing).toList();
        final thrown = _refusal(_options(sent, _holding(given, 'k1')));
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
      if ('hmac' == vs.getprop(_FIRST, 'kind')) {
        t.skip('keyless: skipped, the first scheme signs, which the hmac '
            'feature does');
        return;
      }
      if (_KEYED) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }

      // What the transport was given last, by lower-cased name.
      var given = <String, String>{};
      dynamic fetch(dynamic url, dynamic fetchdef) {
        given = {};
        final headers = fetchdef is Map ? fetchdef['headers'] : null;
        if (headers is Map) {
          headers.forEach((name, value) {
            if (null != value) {
              given[name.toString().toLowerCase()] = value.toString();
            }
          });
        }
        return _response(401, 'Unauthorized');
      }

      final point = {
        'parts': [],
        'args': {'params': []},
        'params': [],
        'alias': {},
        'transform': {},
      };

      // Options at the paths this SDK sets them, with the base and transport.
      Future<String> answer(Map<String, dynamic> options) async {
        final placed = _withRequired({
          'base': _BASE,
          'system': {'fetch': fetch},
        });
        options.forEach((key, value) => place(placed, key, value));
        final client = ProjectNameSDK(placed);
        final utility = client.utility();
        final ctx = utility.makeContext(
            {'opname': 'list', 'point': point}, client.rootctx);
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
        equal(errcode(ctx.result.err), 'request_status',
            errmsg(ctx.result.err));
        equal(ctx.result.status, 401);
        return errmsg(ctx.result.err);
      }

      const bare = 'request: 401: Unauthorized';
      String unset(List<String> names) =>
          ': the ' +
          names.join(' and ') +
          (1 < names.length ? ' options are' : ' option is') +
          ' not set';
      if (required.isEmpty) {
        equal(await answer({}), needs.isEmpty ? bare : bare + unset(needs));
        print('keyless: 401 names ' +
            (needs.isEmpty ? 'no option' : needs.join(' and ')));
        if (1 < needs.length) {
          final set = needs.sublist(1);
          equal(await answer(_holding(set, 'k1')),
              bare + unset(needs.sublist(0, 1)));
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
      final keyed = await answer(
          needs.isNotEmpty ? _holding(needs, 'k1') : atPath(credential('k1')));
      equal(keyed, bare);
      print('keyless: 401 with a credential reads ' + keyed);
      if (required.isNotEmpty) {
        return;
      }

      // The caller's own header under the scheme's name, its first letter
      // upper case: where it went out, the refusal names no option. The
      // config omits the name where it is the default.
      final auth = _auth();
      final lower = (auth is Map && null != auth['name']
              ? auth['name']
              : (needs.isNotEmpty ? 'authorization' : ''))
          .toString()
          .toLowerCase();
      if ('header' != _where(auth) || '' == lower) {
        print("keyless: 401 with the caller's own header: none, "
            'the scheme places no header');
        return;
      }
      final own = lower[0].toUpperCase() + lower.substring(1);
      var sent = 0;
      var read = 0;
      var removed = 0;
      for (final off in [<String, dynamic>{}, _off()]) {
        final said = await answer({
          pathOf('headers'): {own: 'OWN01'},
          ...off
        });
        if ('OWN01' == given[lower]) {
          sent++;
          equal(said, bare, own + ' went out, yet the refusal reads: ' + said);
          read++;
        } else {
          removed++;
          ok(needs.isEmpty || said.startsWith(bare + ': '), said);
        }
      }
      print("keyless: 401 with the caller's own header: sent " +
          sent.toString() +
          ', bare ' +
          read.toString() +
          (0 < removed ? ', removed ' + removed.toString() : ''));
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

    test('refuses an option the model requires', (t) async {
      final sdkname = (config.main['name'] ?? 'SDK').toString();
      final unset = OPTION.values
          .where((entry) =>
              entry.required &&
              _unset(vs.getpath(config.options, entry.path)))
          .toList();
      if (unset.isEmpty) {
        t.skip('this SDK requires no option its config leaves unset');
        return;
      }
      final err = _thrown(() => ProjectNameSDK(atPath(_off({'base': _BASE}))));
      equal(errcode(err), 'option_required', errmsg(err));
      equal(errmsg(err),
          sdkname + ': the ' + unset[0].path! + ' option is required');
      equal(null,
          _thrown(() => ProjectNameSDK(live(_off({'base': _BASE})))));
      ProjectNameSDK.test();
      print('required: refused ${unset.length} option(s) left unset');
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

    // Each scheme of this SDK reads its credential from the options its kind
    // binds, wherever this SDK sets them, and switching auth off sends none.
    test('a credential goes through its scheme', (t) async {
      final schemes = config.schemes
          .where((s) => ['apikey', 'bearer', 'basic'].contains(s['kind']))
          .toList();
      if (schemes.isEmpty) {
        t.skip('this SDK declares no scheme that places a credential');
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
