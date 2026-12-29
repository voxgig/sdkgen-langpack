// The config every client in the process shares: the run leaves it as it
// was before the first test.

import 'dart:convert';

import 'harness.dart';

import '../lib/ProjectNameSDK.dart' show config;

String _snapshot() => jsonEncode(config.toMap());

String? _before;

// Called before any other suite registers.
void tests() {
  _before = _snapshot();
}

// Registered after every other suite, so it runs last.
void last() {
  describe('config', () {
    test('unchanged by the run', (t) {
      equal(_snapshot(), _before, 'the run wrote into the shared config');
    });
  });
}
