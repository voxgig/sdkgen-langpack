// Run in a child process by pipeline_test.dart, under the proxy environment
// the test sets: a GET to each base it names, from a client whose proxy
// feature reads the environment, each reported as a line of JSON.

import 'dart:convert';

import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart';

Future<void> main(List<String> args) async {
  for (final base in args) {
    final sdk = ProjectNameSDK(live(<String, dynamic>{
      'base': base,
      'auth': {'active': false},
      'feature': {
        'proxy': {'active': true, 'env': true}
      },
    }));
    final res = await sdk.direct(<String, dynamic>{'path': '/env'});
    sdk.close();
    print(jsonEncode({'data': res['data'], 'proxy': sdk.track['proxy']}));
  }
}
