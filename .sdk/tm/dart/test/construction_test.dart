// How construction treats a client's credential, as this SDK's config
// describes it: a client built outside test mode with none of it, or only
// part of it where the project requires it, is refused; otherwise it is
// created, and its one request carries what it was given.

import 'harness.dart';
import 'utility.dart' show atHome, atPath, homeOf, live, pathOf;

import '../lib/ProjectNameSDK.dart';
import '../lib/utility/ErrUtility.dart';
import '../lib/utility/OptionUtility.dart' show OPTION;
import '../lib/utility/voxgig_struct.dart' as vs;

// A base of its own, so no server variable is needed.
const _BASE = 'https://keyless.example.test';

// The config's options where the generator sets them.
final dynamic _CONFIGURED = atHome(config.options) ?? <String, dynamic>{};

List<String> _names(dynamic list) =>
    list is List ? list.map((n) => n.toString()).toList() : <String>[];

String _value(String name) => 'secret' == name ? 's1' : 'k1';

// The config sets a credential, so no client of it is keyless.
bool _keyed() => ['apikey', 'secret'].any((name) {
      final val = _CONFIGURED[name];
      return val is String && '' != val;
    });

bool _unset(dynamic val) => null == val || '' == val;

// Whether a null the options set holds the path, as `auth: null` holds its keys.
bool _underNull(dynamic map, String path) {
  final keys = path.split('.');
  dynamic node = map;
  for (final key in keys.sublist(0, keys.length - 1)) {
    if (node is! Map) {
      return false;
    }
    if (node.containsKey(key) && null == node[key]) {
      return true;
    }
    node = node[key];
  }
  return false;
}

// Options at their paths, with each option the model requires and they and
// the config leave unset given, so that only the credential can refuse them.
// One a null holds cannot be given: that client is in test mode instead.
dynamic _placed(Map<String, dynamic> options) {
  final placed = atPath(options);
  for (final entry in OPTION.values) {
    if (entry.required &&
        _unset(vs.getpath(placed, entry.path)) &&
        _unset(vs.getpath(config.options, entry.path))) {
      if (_underNull(placed, entry.path!)) {
        return live(options);
      }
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

Object? _refused(dynamic placed) {
  try {
    ProjectNameSDK(placed);
  } catch (err) {
    return err;
  }
  return null;
}

Object? _refusal(Map<String, dynamic> options) => _refused(_placed(options));

Future<Map<String, dynamic>> _oneRequest(
    Map<String, dynamic> options, List<Map<String, dynamic>> sent) async {
  final res = await ProjectNameSDK(_placed(options))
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

void tests() {
  describe('construction', () {
    test('keyless', (t) async {
      final credential = _names(config.credential);
      if (_keyed()) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }

      final sent = <Map<String, dynamic>>[];
      final options = _options(sent);

      if (credential.isNotEmpty) {
        final thrown = _refusal(options);
        ok(null != thrown, 'a client with no credential was created');
        equal(errcode(thrown), 'auth_required', errmsg(thrown));
        for (final name in credential) {
          ok(errmsg(thrown).contains(name), name + ': ' + errmsg(thrown));
        }
        ok(errmsg(thrown).contains("'" + pathOf('auth') + "': null"),
            errmsg(thrown));
        equal(sent.length, 0);
        print('keyless: refused without ' + credential.join(', '));
        return;
      }

      _carriesNone(await _oneRequest(options, sent), _CONFIGURED['auth']);
      print('keyless: sent 1 request, no credential');
    });

    test('keyless with auth null', (t) async {
      if (_keyed()) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }
      final sent = <Map<String, dynamic>>[];
      final req = await _oneRequest(_options(sent, {'auth': null}), sent);
      _carriesNone(req, _CONFIGURED['auth']);
      print('keyless: with auth null, sent 1 request, no credential');
    });

    test('credential partly set', (t) async {
      final credential = _names(config.credential);
      if (_keyed() || credential.length < 2) {
        t.skip('keyless: skipped, the config names fewer than two options');
        return;
      }
      for (final missing in credential) {
        final sent = <Map<String, dynamic>>[];
        final given = credential.where((name) => name != missing).toList();
        final thrown = _refusal(_options(sent, {
          for (final name in given) homeOf(name): _value(homeOf(name))
        }));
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
      final auth = _CONFIGURED['auth'];
      if (_keyed() || auth is! Map) {
        t.skip("keyed: skipped, this SDK's config sets a credential or no auth");
        return;
      }
      final credential = _names(config.credential);
      final names = credential.isEmpty ? [pathOf('apikey')] : credential;
      final sent = <Map<String, dynamic>>[];
      final req = await _oneRequest(
          _options(sent, {
            for (final name in names) homeOf(name): _value(homeOf(name))
          }),
          sent);
      final carried = _carried(req, auth);
      ok('' != carried, 'no credential was sent: ' + req.toString());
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
      final credential = _names(config.credential);
      final needs = _names(config.needs);
      if (_keyed()) {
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

      Future<String> answer(Map<String, dynamic> options) async {
        final client = ProjectNameSDK(_placed({
          'base': _BASE,
          'system': {'fetch': fetch},
          ...options,
        }));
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
      if (credential.isEmpty) {
        equal(await answer({}), needs.isEmpty ? bare : bare + unset(needs));
        print('keyless: 401 names ' +
            (needs.isEmpty ? 'no option' : needs.join(' and ')));
        if (1 < needs.length) {
          final set = needs.sublist(1);
          equal(await answer({for (final name in set) homeOf(name): 'k1'}),
              bare + unset(needs.sublist(0, 1)));
          print('keyless: 401 with ' +
              set.join(' and ') +
              ' set names ' +
              needs[0]);
        }
      }
      if (needs.isNotEmpty) {
        equal(await answer({'auth': null}),
            bare + ': auth is switched off for this client');
        print('keyless: 401 with auth off says so');
      }
      final keyed = await answer({
        for (final name in (needs.isEmpty ? [pathOf('apikey')] : needs))
          homeOf(name): 'k1'
      });
      equal(keyed, bare);
      print('keyless: 401 with a credential reads ' + keyed);
      if (credential.isNotEmpty) {
        return;
      }

      // The caller's own header under the scheme's name, its first letter
      // upper case: where it went out, the refusal names no option.
      final auth = _CONFIGURED['auth'];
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
      for (final off in [
        <String, dynamic>{},
        <String, dynamic>{'auth': null}
      ]) {
        final said = await answer({
          'headers': {own: 'OWN01'},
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

    // Each option the model moved, retired or requires: set where it was, set
    // at all, or left unset, construction is refused, naming where it is set
    // now. A client in test mode is not refused for one left unset.
    test('refuses an option where it was', (t) async {
      final sdkname = (config.main['name'] ?? 'SDK').toString();
      Map<String, dynamic> off() => atPath({'base': _BASE, 'auth': null});
      var moved = 0;
      var retired = 0;
      var required = 0;
      for (final entry in OPTION.values) {
        for (final was in entry.was) {
          final given = off();
          vs.setpath(given, was, 'x');
          final thrown = _refused(given);
          ok(null != thrown, 'the ' + was + ' option was taken where it was');
          equal(errcode(thrown), 'option_moved', errmsg(thrown));
          // A path beneath another moved option is refused at the outer one.
          final outer = OPTION.values
              .expand((other) => other.was.map((at) => [at, other.path!]))
              .where((pair) =>
                  errmsg(thrown) ==
                  sdkname +
                      ': the ' +
                      pair[0] +
                      ' option has moved: set ' +
                      pair[1] +
                      ' instead')
              .map((pair) => pair[0])
              .toList();
          ok(
              outer.isNotEmpty &&
                  (was == outer[0] || was.startsWith(outer[0] + '.')),
              was + ': ' + errmsg(thrown));
          moved++;
        }
        if (null != entry.retired) {
          final given = off();
          vs.setpath(given, entry.path, 'x');
          final thrown = _refused(given);
          equal(errcode(thrown), 'option_retired', errmsg(thrown));
          equal(
              errmsg(thrown),
              sdkname +
                  ': the ' +
                  entry.path! +
                  ' option is retired' +
                  ('' == entry.retired ? '' : ': ' + entry.retired!));
          retired++;
        }
      }
      final unset = OPTION.values
          .where((entry) =>
              entry.required &&
              (_underNull(off(), entry.path!) ||
                  _unset(vs.getpath(config.options, entry.path))))
          .toList();
      if (unset.isNotEmpty) {
        final thrown = _refused(off());
        equal(errcode(thrown), 'option_required', errmsg(thrown));
        equal(errmsg(thrown),
            sdkname + ': the ' + unset[0].path! + ' option is required');
        equal(null, _refused(live({'base': _BASE, 'auth': null})));
        ProjectNameSDK.test();
        required = OPTION.values.where((entry) => entry.required).length;
      }
      print('options: refused ' +
          moved.toString() +
          ' moved, ' +
          retired.toString() +
          ' retired, ' +
          required.toString() +
          ' required');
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

      final client = ProjectNameSDK(live({
        'base': _BASE,
        'auth': null,
        'headers': {'x-probe-a': '1'},
        'system': {'fetch': fetch},
      }));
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
      deepEqual(List.filled(4, 'base x-probe-a'), sent);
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

      var client = ProjectNameSDK(live({
        'base': _BASE,
        'auth': null,
        'headers': {'x-probe-a': '1', 'x-probe-b': '2'},
        'system': {'fetch': fetch},
      }));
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

      final auth = _CONFIGURED['auth'];
      final key = OPTION['apikey'];
      if (auth is! Map ||
          'header' != _where(auth) ||
          null == key ||
          !key.active) {
        print('construction: no scheme sends a credential header, '
            "so a call's own goes unpinned");
        return;
      }
      final keyed = live({
        'base': _BASE,
        'apikey': 'client-key-q7',
        'auth': {'name': 'x-probe-key'},
        'feature': {
          'secrets': {'active': false}
        },
        'system': {'fetch': fetch},
      });
      for (final name in _names(config.credential)) {
        vs.setpath(keyed, name, 'client-key-q7');
      }
      sent.clear();
      client = ProjectNameSDK(keyed);
      await call({'X-Probe-Key': 'call-key-w2'});
      deepEqual(['x-probe-key=call-key-w2'], sent);
    });
  });
}
