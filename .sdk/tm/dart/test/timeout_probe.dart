// Run in a child process by pipeline_test.dart: one GET, under a 200 ms
// timeout, to a server the test names that never answers; then main returns
// with the client never closed, so the test can time how long the process
// lives on.

import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart' show ProjectNameSDK;

Future<void> main(List<String> args) async {
  final sdk = ProjectNameSDK(live(<String, dynamic>{
    'base': args[0],
    'auth': {'active': false},
    'feature': {
      'timeout': {'active': true, 'ms': 200}
    },
  }));
  final res = await sdk.direct(<String, dynamic>{'path': '/never'});
  print('done ${res['ok']} ${res['err']}');
}
