// Run in a child process by pipeline_test.dart: two requests through one live
// client against the server the test names, then main returns with the
// client never closed, so the test can time how long the process lives on.

import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart';

Future<void> main(List<String> args) async {
  final sdk = ProjectNameSDK(live(<String, dynamic>{'base': args[0], 'auth': {'active': false}}));
  for (final path in ['/one', '/two']) {
    final res = await sdk.direct(<String, dynamic>{'path': path});
    if (true != res['ok']) {
      throw StateError('$path: $res');
    }
  }
  print('done');
}
