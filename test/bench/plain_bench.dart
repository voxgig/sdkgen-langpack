// Times a body of 100,000 records, raw and through an operation, and calls
// whose values hold each other.

import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart' show ProjectNameEntityBase, ProjectNameSDK;
import '../lib/utility/voxgig_struct.dart' as vs;

const _count = 100000;
const _rounds = 9;

List<dynamic> _records(String kind, int count) => <dynamic>[
      for (var i = 0; i < count; i++)
        <String, dynamic>{
          'id': 'id$i',
          'name': 'name of $i',
          'at': 'dated' == kind
              ? DateTime.utc(2026).add(Duration(minutes: i))
              : '2026-01-02T03:04:05Z',
          if ('nested' == kind)
            'place': <String, dynamic>{'lat': i / 7, 'town': 'town $i'},
          if ('nested' == kind) 'tags': <dynamic>['a$i', 'b', i],
        }
    ];

Map<String, dynamic> _linked(int count) {
  final all = [for (var i = 0; i < count; i++) <String, dynamic>{'n': i}];
  for (final one in all) {
    one['near'] = [...all];
  }
  return all[0];
}

Future<void> main(List<String> args) async {
  var size = 0;
  final client = ProjectNameSDK(live(<String, dynamic>{
    'base': 'http://api.test',
    'auth': {'active': false},
  }));
  client.utility().fetcher = (dynamic _ctx, dynamic url, dynamic fetchdef) async {
    final body = fetchdef['body'];
    size = body is String ? body.length : 0;
    return <String, dynamic>{
      'status': 200,
      'statusText': 'OK',
      'headers': <String, dynamic>{},
      'body': '{}',
      'json': () => <String, dynamic>{},
    };
  };
  client.rootctx.config = <String, dynamic>{
    ...client.rootctx.config as Map,
    'entity': {
      'zzmoon': {
        'op': {
          for (final op in ['create', 'load'])
            op: {
              'points': [
                <String, dynamic>{
                  'method': 'load' == op ? 'GET' : 'POST',
                  'orig': '/moon',
                  'parts': ['moon'],
                  'args': <String, dynamic>{},
                  'transform': {'req': r'`reqdata`', 'res': r'`body`'},
                }
              ]
            }
        }
      }
    },
  };
  final entity = ProjectNameEntityBase(client, null)..name = 'zzmoon';

  Future<dynamic> raw(dynamic body) =>
      client.direct({'path': '/moon', 'method': 'POST', 'body': body});
  Future<dynamic> create(dynamic data) =>
      entity.stream('create', {'reqdata': data}).toList();

  for (final kind in ['flat', 'nested', 'dated']) {
    final small = <String, dynamic>{'items': _records(kind, 2000)};
    final large = <String, dynamic>{'items': _records(kind, _count)};
    for (final (name, call) in <(String, Future<dynamic> Function(dynamic))>[
      ('raw', raw),
      ('create', create),
      ('struct alone', (body) async => size = vs.jsonify(body, {'indent': 0}).length),
    ]) {
      for (var i = 0; i < 20; i++) {
        await call(small);
      }
      final times = <int>[];
      for (var i = 0; i < _rounds; i++) {
        final watch = Stopwatch()..start();
        await call(large);
        times.add(watch.elapsedMicroseconds);
      }
      times.sort();
      print('$kind $name: ${times[_rounds ~/ 2] ~/ 1000} ms,'
          ' at best ${times[0] ~/ 1000} ms, $size chars');
    }
  }

  if (args.contains('linked')) {
    for (final count in [6, 9, 12, 40]) {
      final said = <String>[];
      for (final (name, call) in <(String, Future<dynamic> Function())>[
        ('create', () => create(_linked(count))),
        ('raw', () => raw(_linked(count))),
        ('load', () => entity.stream('load', {'reqmatch': _linked(count)}).toList()),
      ]) {
        final watch = Stopwatch()..start();
        try {
          await call();
        } catch (_err) {
          // The refusal is timed too.
        }
        said.add('$name ${watch.elapsedMicroseconds} us');
      }
      print('linked $count: ${said.join(', ')}');
    }
  }
}
