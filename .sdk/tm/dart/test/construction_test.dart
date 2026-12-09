// A client built with no credential, outside test mode, as this SDK's config
// describes it: created, with its one request carrying none, unless the
// project requires the credential, when construction is refused.

import 'harness.dart';

import '../lib/ProjectNameSDK.dart';
import '../lib/utility/ErrUtility.dart';

// A base of its own, so no server variable is needed.
const _BASE = 'https://keyless.example.test';

List<String> _names(dynamic list) =>
    list is List ? list.map((n) => n.toString()).toList() : <String>[];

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

void tests() {
  describe('construction', () {
    test('keyless', (t) async {
      final credential = _names(config.credential);
      final dynamic auth = config.options['auth'] ?? {};
      if (_keyed()) {
        t.skip("keyless: skipped, this SDK's config sets a credential");
        return;
      }

      final sent = <Map<String, dynamic>>[];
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

      final options = {
        'base': _BASE,
        'system': {'fetch': fetch},
      };

      if (credential.isNotEmpty) {
        Object? thrown;
        try {
          ProjectNameSDK(options);
        } catch (err) {
          thrown = err;
        }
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

      final res = await ProjectNameSDK(options)
          .direct({'path': '/keyless', 'method': 'GET'});
      ok(true == res['ok'], 'the request failed: ' + errmsg(res['err']));
      equal(sent.length, 1, 'one request');

      final seen = sent[0].toString();
      final Map<String, String> headers = sent[0]['headers'];
      final name = (auth['name'] ?? '').toString().toLowerCase();
      final where = (auth['in'] ?? 'header').toString();
      for (final header in [
        'authorization',
        'cookie',
        'header' == where ? name : ''
      ]) {
        equal(headers[header], null, header + ' was sent: ' + seen);
      }
      ok(
          !headers.values
              .any((v) => RegExp(r'^(basic|bearer)\b', caseSensitive: false)
                  .hasMatch(v)),
          'a credential header was sent: ' + seen);
      if ('query' == where && '' != name) {
        ok(
            !Uri.parse(sent[0]['url']).queryParameters.containsKey(auth['name']),
            'the credential parameter was sent: ' + seen);
      }
      print('keyless: sent 1 request, no credential');
    });

  });
}
