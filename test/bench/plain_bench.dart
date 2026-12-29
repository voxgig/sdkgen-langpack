// Times a body of 100,000 records, raw and through an operation, and calls
// whose values hold each other.

import 'dart:convert' show jsonEncode;

import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart' show ProjectNameEntityBase, ProjectNameSDK;

const _count = 100000;
const _rounds = 7;

enum _Level { low, high }

class _Moon {
  final String id;
  final String name;
  final DateTime at;
  final _Level level;

  _Moon(this.id, this.name, this.at, this.level);

  Map<String, dynamic> toJson() =>
      {'id': id, 'name': name, 'at': at, 'level': level};
}

dynamic _own(dynamic val) {
  if (val is DateTime) return val.toIso8601String();
  if (val is Enum) return val.name;
  if (val is Set) return val.toList();
  if (val is (Object?, Object?)) return [val.$1, val.$2];
  if (val is Map) {
    return {for (final e in val.entries) (e.key as Enum).name: e.value};
  }
  return val.toJson();
}

dynamic _record(String kind, int i) => 'typed' == kind
    ? _Moon('id$i', 'name of $i', DateTime.utc(2026).add(Duration(minutes: i)),
        _Level.values[i % 2])
    : 'sets' == kind
        ? <String, dynamic>{
            'id': 'id$i',
            'tags': <dynamic>{'a$i', 'b'},
            'at': (i / 7, 2.5),
          }
        : 'keyed' == kind
            ? <String, dynamic>{
                'id': 'id$i',
                'levels': <dynamic, dynamic>{_Level.low: i, _Level.high: 1},
              }
            : null;

List<dynamic> _records(String kind, int count) => <dynamic>[
      for (var i = 0; i < count; i++)
        _record(kind, i) ??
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

  for (final kind in ['flat', 'nested', 'dated', 'typed', 'sets', 'keyed']) {
    final small = <String, dynamic>{'items': _records(kind, 2000)};
    final large = <String, dynamic>{'items': _records(kind, _count)};
    for (final (name, call) in <(String, Future<dynamic> Function(dynamic))>[
      ('raw', raw),
      ('create', create),
      ('dart:convert', (body) async => size = jsonEncode(body, toEncodable: _own).length),
    ]) {
      var failed = '';
      final times = <int>[];
      try {
        for (var i = 0; i < 20; i++) {
          await call(small);
        }
        for (var i = 0; i < _rounds; i++) {
          final watch = Stopwatch()..start();
          await call(large);
          times.add(watch.elapsedMicroseconds);
        }
      } catch (err) {
        failed = ' FAILED: ${err.runtimeType}';
        times.addAll(List.filled(_rounds, 0));
      }
      times.sort();
      print('$kind $name: ${times[_rounds ~/ 2] ~/ 1000} ms,'
          ' at best ${times[0] ~/ 1000} ms, $size chars$failed');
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
