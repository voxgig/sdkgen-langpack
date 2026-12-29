// Run in a child process by pipeline_test.dart: two requests that cannot be
// written, then two that can, through one live client against the server the
// test names. Then main returns with the client never closed, so the test can
// time how long the process lives on.

import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart' show ProjectNameSDK;

Future<void> main(List<String> args) async {
  final sdk = ProjectNameSDK(live(<String, dynamic>{'base': args[0], 'auth': {'active': false}}));
  for (final unsent in <Map<String, dynamic>>[
    {'method': 'PUT', 'headers': {'content-type': 'text/plain; charset=us-ascii'}, 'body': '\u2603'},
    {'headers': {'x-note': '\u2603'}},
  ]) {
    final res = await sdk.direct(<String, dynamic>{'path': '/unsent', ...unsent});
    if (false != res['ok']) {
      throw StateError('/unsent: $res');
    }
  }
  for (final path in ['/one', '/two']) {
    final res = await sdk.direct(<String, dynamic>{'path': path});
    if (true != res['ok']) {
      throw StateError('$path: $res');
    }
  }
  print('done');
}
