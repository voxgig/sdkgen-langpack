// ignore_for_file: unused_import, unused_local_variable, non_constant_identifier_names

import 'dart:convert';

import '../../harness.dart';
import '../../utility.dart';

import '../../../lib/ProjectNameSDK.dart' show ProjectNameSDK;

void tests() {
  describe('EntityNameDirect', () {
    test('direct-exists', (t) async {
      final sdk = ProjectNameSDK(live({
        'auth': {'active': false},
        'system': {
          'fetch': (dynamic url, dynamic init) async => <String, dynamic>{}
        }
      }));
      equal('live', sdk.mode);
    });

    // <[SLOT:direct]>
  });
}

// <[SLOT:directSetup]>
