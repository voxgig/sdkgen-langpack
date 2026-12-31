// What a program passes, as the values JSON has: in a match and a body, in a
// raw request's arguments, and in the client's options.

import 'dart:io' show File;
import 'dart:typed_data';

import 'harness.dart';
import 'utility.dart' show live;

import '../lib/ProjectNameSDK.dart'
    show ProjectNameEntityBase, ProjectNameSDK, config, stdutil;
import '../lib/Operation.dart';
import '../lib/Spec.dart';
import '../lib/utility/ErrUtility.dart';
import '../lib/utility/OptionUtility.dart' show OPTION;
import '../lib/utility/PlainUtility.dart';

enum _Level { low, high }

class _Home {
  final String street;
  final DateTime since;
  _Home(this.street, this.since);
  Map<String, dynamic> toJson() => {'street': street, 'since': since};
}

class _Key {
  final String text;
  _Key(this.text);

  @override
  String toString() => text;
}

final _day = DateTime.utc(2026, 1, 2, 3, 4, 5);
const _dayText = '2026-01-02T03:04:05Z';

// The body a request goes out with, or the refusal's code and message.
dynamic _body(dynamic body, [Map<String, dynamic>? point]) {
  final ctx = stdutil.makeContext({});
  ctx.utility = stdutil;
  ctx.ctrl = <String, dynamic>{};
  ctx.op = Operation({'name': 'create', 'entity': 'x'});
  ctx.point = point;
  ctx.spec = Spec({
    'base': 'http://h',
    'path': 'a',
    'method': 'POST',
    'headers': {'content-type': 'application/json'},
    'body': body,
  });
  final sent = stdutil.makeFetchDef(ctx);
  return iserr(sent) ? '${errcode(sent)} ${errmsg(sent)}' : sent['body'];
}

// A client whose requests `sent` records: the method, the URL and one header.
ProjectNameSDK _client(List<dynamic> sent, [Map<String, dynamic>? options]) =>
    ProjectNameSDK(live(<String, dynamic>{
      'base': 'http://h',
      'auth': {'active': false},
      'system': {
        'fetch': (dynamic url, dynamic fetchdef) {
          sent.addAll([fetchdef['method'], url, fetchdef['headers']['x-a']]);
          return <String, dynamic>{
            'status': 200,
            'statusText': 'OK',
            'headers': <String, dynamic>{},
            'json': () => <String, dynamic>{},
          };
        }
      },
      'feature': {
        for (final name in ['retry', 'cache', 'timeout'])
          if (config.hasFeature(name)) name: {'active': false},
      },
      ...?options,
    }));

// What a direct call of these arguments sends, or its error's code.
Future<dynamic> _asked(dynamic args, [Map<String, dynamic>? options]) async {
  final sent = <dynamic>[];
  final res = await _client(sent, options).direct(args);
  return null == res['err'] ? sent : errcode(res['err']);
}

void tests() {
  describe('plain:a value of a program\'s own', () {
    test('is read as the one JSON has for it', (t) {
      final entity = ProjectNameEntityBase(ProjectNameSDK.test(), {})
        ..Name = 'Thing'
        ..dataVal = {'id': 'e1', 'at': _day};
      final cases = <(dynamic, dynamic)>[
        (_day, _dayText),
        (DateTime.utc(2026, 1, 2, 3, 4, 5, 60), '2026-01-02T03:04:05.060Z'),
        (DateTime.utc(2026, 1, 2, 3, 4, 5, 0, 7), '2026-01-02T03:04:05.000007Z'),
        (DateTime(2026, 1, 2, 3, 4, 5), '2026-01-02T03:04:05'),
        (_Level.high, 'high'),
        (Uri.parse('https://a.test/b?c=d'), 'https://a.test/b?c=d'),
        (BigInt.from(7), 7),
        (Duration(hours: 1, minutes: 5, milliseconds: 500), 'PT1H5M0.5S'),
        (Duration(seconds: -90), '-PT1M30S'),
        (Duration.zero, 'PT0S'),
        (#high, 'high'),
        (StringBuffer('text'), 'text'),
        ({_day}, [_dayText]),
        ([1, 2].map((n) => n * 2), [2, 4]),
        ((1, _Level.low), [1, 'low']),
        ({_Level.high: 1, 2: _day}, {'high': 1, '2': _dayText}),
        (_Home('s', _day), {'street': 's', 'since': _dayText}),
        (entity, {'id': 'e1', 'at': _dayText}),
      ];
      for (final (given, want) in cases) {
        deepEqual(want, plain(given), '$given');
        deepEqual({
          'deep': [want, null]
        }, plain({
          'deep': [given, null]
        }), 'within a list in a map: $given');
      }
      print('plain: read ${cases.length} value(s)');
    });

    test('is found however deep it sits', (t) {
      dynamic given = _day;
      dynamic want = _dayText;
      for (var depth = 1; depth < 12; depth++) {
        given = depth.isOdd ? <dynamic>[1, given] : <String, dynamic>{'in': given};
        want = depth.isOdd ? <dynamic>[1, want] : <String, dynamic>{'in': want};
        final read = plain(given);
        deepEqual(want, read, 'at $depth');
        ok(identical(read, plain(read)), 'at $depth');
      }
    });

    test('stays the same object where nothing in it changes', (t) {
      final bytes = Uint8List.fromList([1]);
      final given = <String, dynamic>{
        'a': 1,
        'b': [
          {'c': 2.5}
        ],
        'bytes': bytes,
        'stream': Stream<List<int>>.empty(),
        'file': File('none'),
        'function': print,
        'large': BigInt.parse('18446744073709551615'),
        'none': null,
      };
      ok(identical(given, plain(given)));
      final changed = plain({'bytes': bytes, 'at': _day});
      ok(identical(bytes, changed['bytes']));
      equal(_dayText, changed['at']);
    });

    test('is read so in a match and in data, the entity\'s own among them', (t) {
      final ctx = stdutil.makeContext({
        'reqdata': {'due': _day},
        'reqmatch': {'id': _Level.high},
        'match': {'level': _Level.low},
        'data': {'at': _day},
      });
      deepEqual({'due': _dayText}, ctx.reqdata);
      deepEqual({'id': 'high'}, ctx.reqmatch);
      equal('low', stdutil.param(ctx, 'level'));
      equal(_dayText, stdutil.param(ctx, 'at'));
    });
  });

  describe('plain:a body', () {
    const declared = <String, dynamic>{
      'body': {'kind': 'json'}
    };

    test('is JSON, and a text goes as it is unless the point declares JSON', (t) {
      for (final (given, want) in <(dynamic, String)>[
        ({'at': _day, 'nums': [1, 0.5]}, '{"at":"$_dayText","nums":[1,0.5]}'),
        ({5}, '[5]'),
        (_Home('s', _day), '{"street":"s","since":"$_dayText"}'),
        ({'n': BigInt.parse('18446744073709551615')}, '{"n":18446744073709551615}'),
        ({'n': 1e15}, '{"n":1000000000000000}'),
        (5, '5'),
        (false, 'false'),
        ('a=1', 'a=1'),
        (StringBuffer('a=1'), 'a=1'),
      ]) {
        equal(want, _body(given), '$given');
      }
      equal('"a=1"', _body('a=1', declared));
      equal('"high"', _body(_Level.high, declared));
    });

    test('with a value JSON has no form for is refused, naming the place', (t) {
      final loop = <String, dynamic>{'n': 1};
      loop['self'] = loop;
      for (final (given, want) in <(dynamic, String)>[
        ({'items': [{'v': Object()}]}, 'the value of "items.0.v" has no JSON form (Object)'),
        ({'file': File('none')}, 'the value of "file" has no JSON form ('),
        ({'n': double.nan}, 'the value of "n" has no JSON form (NaN)'),
        ({'later': Future.value(1)}, 'the value of "later" has no JSON form (_Future<int>)'),
        (
          {'a': [{'b': [{'c': [double.infinity]}]}]},
          'the value of "a.0.b.0.c.0" has no JSON form (Infinity)'
        ),
        (loop, 'the value of "self" has no JSON form (a circular reference)'),
      ]) {
        final said = '${_body(given)}';
        ok(
            said.startsWith('request_body_encode ') &&
                said.contains('request body: ' + want),
            said);
      }
    });

    test('that JSON has no form for as a whole is the transport\'s to send',
        (t) async {
      final body = File('none');
      ok(identical(body, _body(body)));
      ok('${_body(body, declared)}'.startsWith('request_body_encode '));
      final client = ProjectNameSDK(live(<String, dynamic>{
        'base': 'http://127.0.0.1:1',
        'auth': {'active': false},
      }));
      final res = await client.direct({'path': 'a', 'method': 'POST', 'body': body});
      equal('request_body_encode', errcode(res['err']), '${res['err']}');
    });
  });

  describe('plain:a raw request', () {
    test('takes its arguments in any form that holds names', (t) async {
      final wanted = await _asked({
        'path': 'x/{id}',
        'method': 'POST',
        'headers': {'x-a': 'one'},
        'query': {
          'q': [1, 2]
        },
        'params': {'id': 7},
      });
      ok('${wanted[1]}'.contains('x/7?q=1&q=2') && 'one' == wanted[2], '$wanted');
      for (final (headers, query, params) in <(dynamic, dynamic, dynamic)>[
        ([['x-a', 'one']], 'q=1&q=2', {('id', 7)}),
        ({'x-a': 'one'}.entries, [('q', 1), ('q', 2)], {'id': BigInt.from(7)}),
        ([('x-a', 'one')], '?q=1&q=2', {#id: '7'}),
      ]) {
        final args = {
          'path': 'x/{id}',
          'method': 'POST',
          'query': query,
          'params': params,
        };
        deepEqual(wanted, await _asked({...args, 'headers': headers}));
        deepEqual(
            wanted,
            await _asked({
              ...args,
              'ctrl': {'headers': headers}
            }));
      }
    });

    test('sends a large whole number in digits', (t) async {
      for (final (given, text) in <(dynamic, String)>[
        (9007199254740993, '9007199254740993'),
        (BigInt.parse('18446744073709551615'), '18446744073709551615'),
        (1e15, '1000000000000000'),
        (1e19, '10000000000000000000'),
      ]) {
        final sent = await _asked({
          'path': 'x/{id}',
          'headers': {'x-a': given},
          'query': {
            'q': [given, 1]
          },
          'params': {'id': given},
        });
        ok('${sent[1]}'.contains('x/$text?q=$text&q=1'), '$sent');
        equal(text, sent[2]);
      }
    });

    test('sends a list or a map inside another as its JSON text', (t) async {
      final sent = await _asked({
        'path': 'x/{id}',
        'headers': {
          'x-a': [
            {'b': 1},
            2
          ]
        },
        'query': {
          'q': {
            'a': {'b': 1}
          },
          'r': [
            [1, 2],
            _day
          ]
        },
        'params': {
          'id': {
            'a': [1]
          }
        },
      });
      final url = Uri.decodeComponent('${sent[1]}');
      ok(url.contains('x/a,[1]?a={"b":1}&r=[1,2]&r=$_dayText'), url);
      equal('{"b":1},2', sent[2]);
    });

    test('is refused for a value that has no text, by its place', (t) async {
      final loop = <String, dynamic>{};
      loop['self'] = loop;
      for (final (args, place) in <(Map<String, dynamic>, String)>[
        ({'params': {'id': print}}, 'id'),
        ({'query': {'q': {'a': Object()}}}, 'q.a'),
        ({'query': {'q': loop}}, 'q.self'),
        ({'headers': {'x-a': [1, File('none')]}}, 'x-a.1'),
        ({'ctrl': {'headers': {'x-a': loop}}}, 'x-a.self'),
      ]) {
        final sent = <dynamic>[];
        final client = _client(sent);
        final given = <String, dynamic>{
          'path': 'x/{id}',
          'params': {'id': 1},
          ...args
        };
        final res = await client.direct(given);
        equal(false, res['ok'], place);
        for (final err in [res['err'], await client.prepare(given)]) {
          final said = '${errcode(err)} ${errmsg(err)}';
          ok(
              said.startsWith('request_param_encode ') &&
                  said.contains('the value of "$place" has no text ('),
              said);
        }
        deepEqual([], sent, place);
      }
    });

    test('puts a query given as text after the one in the path', (t) async {
      final url = '${(await _asked({'path': 'x?z=0#end', 'query': 'q=1'}))[1]}';
      ok(url.contains('x?z=0&q=1') && url.endsWith('#end'), url);
    });

    test('reads a null argument as one not given', (t) async {
      final bare = await _asked({});
      equal('GET', bare[0], '$bare');
      deepEqual(bare, await _asked(null));
      deepEqual(
          bare,
          await _asked({
            for (final name in ['path', 'method', 'headers', 'query', 'params', 'body'])
              name: null
          }));
    });

    test('refuses an argument that holds no names', (t) async {
      for (final args in <dynamic>[
        'x',
        [1],
        {'headers': 'X-A: 1'},
        {'query': 5},
        {'params': ['id']},
        Future.value({'path': 'x'}),
        {'headers': Future.value({'x-a': 'one'})},
      ]) {
        equal('request_args_invalid', await _asked(args), '$args');
        equal('request_args_invalid',
            errcode(await _client(<dynamic>[]).prepare(args)), '$args');
      }
    });
  });

  describe('plain:the client\'s options', () {
    test('headers and params take the same forms', (t) async {
      if (!OPTION['headers']!.active || !OPTION['params']!.active) {
        t.skip('this SDK settles one of the options itself');
        return;
      }
      final args = {'path': 'x/{id}'};
      final wanted = await _asked(args, {
        'headers': {'x-a': 'one'},
        'params': {'id': 7},
      });
      ok('${wanted[1]}'.contains('x/7') && 'one' == wanted[2], '$wanted');
      deepEqual(
          wanted,
          await _asked(args, {
            'headers': [('x-a', 'one')],
            'params': {'id': BigInt.from(7)}.entries,
          }));
      final sent = await _asked(args, {
        'params': {'id': _Key('r1')}
      });
      ok('${sent[1]}'.contains('x/r1'), '$sent');
    });

    test('a server variable takes an enum', (t) async {
      if (!OPTION['server.variable']!.active) {
        t.skip('this SDK settles the option itself');
        return;
      }
      final sent = await _asked({'path': 'x'}, {
        'base': 'http://{region}.h',
        'server': {
          'variable': {'region': _Level.high}
        },
      });
      ok('${sent[1]}'.startsWith('http://high.h/'), '$sent');
    });
  });
}
