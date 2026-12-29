// Run in a child process by pipeline_test.dart, under the proxy environment
// the test sets: for each argument, JSON of a base and the proxy options set, a
// GET from a client whose proxy feature reads the environment, as a line of JSON.

import 'dart:convert';

import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart' show ProjectNameSDK;

Future<void> main(List<String> args) async {
  for (final given in args.map(jsonDecode)) {
    final sdk = ProjectNameSDK(live(<String, dynamic>{
      'base': given['base'],
      'auth': {'active': false},
      'feature': {
        'proxy': {'active': true, 'env': true, ...?given['proxy']}
      },
    }));
    final res = await sdk.direct(<String, dynamic>{'path': '/env'});
    sdk.close();
    print(jsonEncode({'data': res['data'], 'proxy': sdk.track['proxy']}));
  }
}
