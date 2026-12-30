// Run in a child process by pipeline_test.dart with VOXGIG_GETONLY_GUARD set,
// which a test cannot set in its own environment: prints what the SDK's own
// transport answered, as one JSON line.

import 'dart:convert';

import '../lib/Config.dart';
import 'utility.dart' show UNKEYED, atHome, keyed, live;

import '../lib/ProjectNameSDK.dart' show ProjectNameSDK;

Future<void> main() async {
  dynamic code(dynamic res) =>
      res is Map && null != res['err'] ? (res['err'] as dynamic).code : null;
  dynamic message(dynamic res) =>
      res is Map && null != res['err'] ? (res['err'] as dynamic).message : null;

  final out = <String, dynamic>{};

  final sdk = ProjectNameSDK(live(
      <String, dynamic>{'base': 'http://127.0.0.1:9', 'auth': {'active': false}}));
  final post = await sdk.direct(<String, dynamic>{
    'path': '/planet/p1',
    'method': 'POST',
    'query': <String, dynamic>{'apikey': 'GUARDKEY01'},
  });
  out['post'] = {'code': code(post), 'message': message(post)};

  final get = await sdk.direct(<String, dynamic>{'path': '/planet/p1'});
  out['get'] = {'code': code(get)};

  // A refresh and a login happen only where the config declares auth: an
  // SDK that declares none places no credential, so it asks for none. Each
  // client is pinned to a set that places the token it refreshes.
  final unkeyed = null == keyed(<String, dynamic>{});
  if (unkeyed) {
    out['unkeyed'] = UNKEYED;
  }
  if (config.hasFeature('secrets') &&
      null != atHome(config.options)['auth'] &&
      !unkeyed) {
    final secrets = ProjectNameSDK(keyed(live(<String, dynamic>{
      'base': 'http://127.0.0.1:9',
      'feature': <String, dynamic>{
        'secrets': <String, dynamic>{
          'active': true,
          'name': 'refresh_token',
          'providers': [
            <String, dynamic>{
              'kind': 'memory',
              'values': <String, String>{'REFRESH_TOKEN': 'REFRESH01'},
            }
          ],
          'exchange': <String, dynamic>{'active': true},
        },
      },
    })));
    final refreshed = await secrets.direct(<String, dynamic>{'path': '/planet'});
    out['exchange'] = {'code': code(refreshed), 'message': message(refreshed)};

    final grant = ProjectNameSDK(keyed(live(<String, dynamic>{
      'base': 'http://127.0.0.1:9/api',
      'feature': <String, dynamic>{
        'secrets': <String, dynamic>{
          'active': true,
          'providers': [
            <String, dynamic>{
              'kind': 'memory',
              'values': <String, String>{
                'CLIENT_ID': 'CLIENT01',
                'CLIENT_SECRET': 'SECRET01',
              },
            }
          ],
          'exchange': <String, dynamic>{
            'active': true,
            'grant': 'client_credentials',
          },
        },
      },
    })));
    final granted = await grant.direct(<String, dynamic>{'path': '/planet'});
    out['grant'] = {'code': code(granted), 'message': message(granted)};

    // A vault provider's own login, a POST of sekreto's, where the model
    // carries the vault group.
    final kinds = FEATURE_PLUGINS['secrets'] ?? const <dynamic>[];
    if (kinds.any((d) => d is Map && 'hashicorp' == d['name'])) {
      final vault = ProjectNameSDK(keyed(live(<String, dynamic>{
        'base': 'http://127.0.0.1:9',
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'providers': [
              <String, dynamic>{
                'kind': 'hashicorp',
                'addr': 'http://127.0.0.1:9',
                'auth': <String, dynamic>{
                  'method': 'approle',
                  'roleid': 'ROLE01',
                  'secretid': 'SECRET01',
                },
              }
            ],
          },
        },
      })));
      final login = await vault.direct(<String, dynamic>{'path': '/planet'});
      out['vault'] = {'code': code(login), 'message': message(login)};
    }
  }

  print(jsonEncode(out));
}
