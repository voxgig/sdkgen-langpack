import 'harness.dart';

import '../lib/ProjectNameSDK.dart' show ProjectNameSDK;

void tests() {
  describe('exists', () {
    test('test-mode', (t) async {
      final testsdk = ProjectNameSDK.test();
      equal('test', testsdk.mode);
    });
  });
}
