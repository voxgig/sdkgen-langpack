// How construction treats a client's credential, as this SDK's config
// describes it: a client built outside test mode with none of it, or only
// part of it where the project requires it, is refused; otherwise it is
// created, and its one request carries what it was given.

import 'harness.dart';

import '../lib/ProjectNameSDK.dart';
import '../lib/utility/ErrUtility.dart';

// A base of its own, so no server variable is needed.
const _BASE = 'https://keyless.example.test';

List<String> _names(dynamic list) =>
    list is List ? list.map((n) => n.toString()).toList() : <String>[];

String _value(String name) => 'secret' == name ? 's1' : 'k1';

// The config sets a credential, so no client of it is keyless.
bool _keyed() => ['apikey', 'secret'].any((name) {
      final val = config.options[name];
      return val is String && '' != val;
    });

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

Object? _refusal(Map<String, dynamic> options) {
  try {
    ProjectNameSDK(options);
  } catch (err) {
    return err;
  }
  return null;
}

Future<Map<String, dynamic>> _oneRequest(
    Map<String, dynamic> options, List<Map<String, dynamic>> sent) async {
  final res = await ProjectNameSDK(options)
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
        ok(errmsg(thrown).contains("'auth': null"), errmsg(thrown));
        equal(sent.length, 0);
        print('keyless: refused without ' + credential.join(', '));
        return;
      }

      _carriesNone(await _oneRequest(options, sent), config.options['auth']);
      print('keyless: sent 1 request, no credential');
    });

    test('keyless with auth null', (t) async {
      if (_keyed()) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }
      final sent = <Map<String, dynamic>>[];
      final req = await _oneRequest(_options(sent, {'auth': null}), sent);
      _carriesNone(req, config.options['auth']);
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
        final thrown = _refusal(
            _options(sent, {for (final name in given) name: _value(name)}));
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
      final auth = config.options['auth'];
      if (_keyed() || auth is! Map) {
        t.skip("keyed: skipped, this SDK's config sets a credential or no auth");
        return;
      }
      final credential = _names(config.credential);
      final names = credential.isEmpty ? ['apikey'] : credential;
      final sent = <Map<String, dynamic>>[];
      final req = await _oneRequest(
          _options(sent, {for (final name in names) name: _value(name)}),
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
        final client = ProjectNameSDK({
          'base': _BASE,
          'system': {'fetch': fetch},
          ...options,
        });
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
          equal(await answer({for (final name in set) name: 'k1'}),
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
        for (final name in (needs.isEmpty ? ['apikey'] : needs)) name: 'k1'
      });
      equal(keyed, bare);
      print('keyless: 401 with a credential reads ' + keyed);
      if (credential.isNotEmpty) {
        return;
      }

      // The caller's own header under the scheme's name, its first letter
      // upper case: where it went out, the refusal names no option.
      final auth = config.options['auth'];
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
  });
}
