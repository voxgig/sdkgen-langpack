// Run in a child process by pipeline_test.dart with VOXGIG_GETONLY_GUARD set,
// which a test cannot set in its own environment: prints what the SDK's own
// transport answered, as one JSON line.

import 'dart:convert';

import '../lib/Config.dart';
import '../lib/ProjectNameSDK.dart';

Future<void> main() async {
  dynamic code(dynamic res) =>
      res is Map && null != res['err'] ? (res['err'] as dynamic).code : null;
  dynamic message(dynamic res) =>
      res is Map && null != res['err'] ? (res['err'] as dynamic).message : null;

  final out = <String, dynamic>{};

  final sdk = ProjectNameSDK(<String, dynamic>{'base': 'http://127.0.0.1:9'});
  final post = await sdk.direct(<String, dynamic>{
    'path': '/planet/p1',
    'method': 'POST',
    'query': <String, dynamic>{'apikey': 'GUARDKEY01'},
  });
  out['post'] = {'code': code(post), 'message': message(post)};

  final get = await sdk.direct(<String, dynamic>{'path': '/planet/p1'});
  out['get'] = {'code': code(get)};

  if (config.hasFeature('secrets')) {
    final secrets = ProjectNameSDK(<String, dynamic>{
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
    });
    final bought = await secrets.direct(<String, dynamic>{'path': '/planet'});
    out['exchange'] = {'code': code(bought), 'message': message(bought)};

    final grant = ProjectNameSDK(<String, dynamic>{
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
    });
    final granted = await grant.direct(<String, dynamic>{'path': '/planet'});
    out['grant'] = {'code': code(granted), 'message': message(granted)};
  }

  print(jsonEncode(out));
}
