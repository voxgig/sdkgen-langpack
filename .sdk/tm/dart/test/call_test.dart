// Whole calls, on a config and over a transport of this file's own, so every
// SDK runs every case.

import 'dart:async';
import 'dart:convert';
import 'dart:io' show File;
import 'dart:isolate' show Isolate, ReceivePort, SendPort;
import 'dart:typed_data' show Uint8List;

import 'calls.dart' show Call, endpoints;
import 'harness.dart';
import 'utility.dart' show atPath, live;

import '../lib/ProjectNameSDK.dart'
    show BaseFeature, ProjectNameEntityBase, ProjectNameSDK, config;
import '../lib/Spec.dart';
import '../lib/utility/voxgig_struct.dart' as vs;

void _probeTwice(SendPort port) {
  final loop = <String, dynamic>{'title': 'late'};
  loop['a'] = loop;
  loop['b'] = loop;
  vs.merge([<String, dynamic>{'title': 'one'}, loop]);
  port.send('returned');
}

// A client whose config holds one entity with one operation, and whose
// transport keeps each request and answers an empty list, once it has thrown
// on the first `throws` of them. An answer carries the next of `links`.
class _Calls {
  final String action;
  final List<Map<String, dynamic>> sent = [];
  final List<Map> headers = [];
  final List<String> links = [];
  late final ProjectNameSDK client;
  late final ProjectNameEntityBase entity;

  _Calls(this.action, Map<String, dynamic> point,
      [Map<String, dynamic> options = const {}, int throws = 0]) {
    client = ProjectNameSDK(live(<String, dynamic>{
      'base': 'http://api.test',
      'auth': {'active': false},
      ...options,
    }));
    client.utility().fetcher = (dynamic _ctx, dynamic url, dynamic fetchdef) async {
      final body = fetchdef['body'];
      sent.add({
        'line': '${fetchdef['method']} $url',
        'body': body is String ? jsonDecode(body) : body,
        'type': [
          for (final header in (fetchdef['headers'] as Map).entries)
            if ('content-type' == '${header.key}'.toLowerCase()) header.value
        ],
      });
      headers.add({...fetchdef['headers'] as Map});
      if (sent.length <= throws) {
        throw StateError('no route to host');
      }
      return <String, dynamic>{
        'status': 200,
        'statusText': 'OK',
        'headers': <String, dynamic>{
          if (links.isNotEmpty) 'link': '<${links.removeAt(0)}>; rel="next"',
        },
        'body': '[]',
        'json': () => <dynamic>[],
      };
    };
    client.rootctx.config = <String, dynamic>{
      ...client.rootctx.config as Map,
      'entity': {
        'zzmoon': {
          'op': {
            action: {
              'points': [
                <String, dynamic>{
                  'method': 'GET',
                  'args': <String, dynamic>{},
                  'transform': {'req': r'`reqdata`', 'res': r'`body`'},
                  ...point,
                }
              ]
            }
          }
        }
      },
    };
    entity = ProjectNameEntityBase(client, null)..name = 'zzmoon';
  }

  // One call, and the request it sent.
  Future<Map<String, dynamic>> call(Map<String, dynamic> args,
      [Map<String, dynamic>? ctrl]) async {
    await entity.stream(action, args, {'ctrl': ctrl}).toList();
    return sent.last;
  }
}

// A volume in test mode. Each operation has a route that takes no shelf and one
// that takes it from the call or the entity, and the last volume names none.
class _Volume extends ProjectNameEntityBase {
  _Volume(dynamic client) : super(client, null) {
    name = 'zzvolume';
  }

  static _Volume seeded([Map<String, dynamic>? records]) => over({
        'entity': {
          'zzvolume': records ??
              {
                'v1': {'shelf_id': 'a'},
                'v2': {'shelf_id': 'b'},
                'v3': <String, dynamic>{},
              }
        }
      });

  // The same, over these test options.
  static _Volume over(Map<String, dynamic> testopts) {
    final client = ProjectNameSDK.test(testopts, atPath(<String, dynamic>{}));

    Map<String, dynamic> route(List<String> parts, [String? action]) {
      final names = [
        for (final part in parts)
          if (part.startsWith('{')) part.substring(1, part.length - 1)
      ];
      return {
        'method': 'GET',
        'orig': '/' + parts.join('/'),
        'parts': parts,
        'args': {
          'params': [
            for (final name in names) {'name': name, 'orig': name, 'reqd': true}
          ]
        },
        'select': {'exist': names, if (null != action) r'$action': action},
        'transform': {'req': r'`reqdata`', 'res': r'`body`'},
      };
    }

    final shelf = route(['shelf', '{shelf_id}', 'volume']);
    client.rootctx.config = <String, dynamic>{
      ...client.rootctx.config as Map,
      'entity': {
        'zzvolume': {
          'op': {
            'list': {
              'points': [
                route(['volume']),
                shelf,
                route(['shelf', '{shelf_id}', 'recent'], 'recent'),
              ]
            },
            'create': {
              'points': [
                route(['volume'])
              ]
            },
            for (final op in ['load', 'update', 'remove'])
              op: {
                'points': [
                  route(['volume', '{id}']),
                  shelf
                ]
              }
          }
        }
      },
    };
    return _Volume(client);
  }

  _Volume make() => _Volume(client);

  // The records one call answers.
  Future<List<dynamic>> records(String action, Map<String, dynamic> args) async {
    final found = await stream(action, {
      ['create', 'update'].contains(action) ? 'reqdata' : 'reqmatch': args
    }).toList();
    return [
      for (final item in found) item is ProjectNameEntityBase ? item.data() : item
    ];
  }

  // The ids of those records.
  Future<List<dynamic>> ids(String action, Map<String, dynamic> args) async =>
      [for (final record in await records(action, args)) record['id']];
}

// Throws at the hooks named, and keeps the last context it was handed.
class _Boom extends BaseFeature {
  final List<String> at;
  dynamic ctx;

  _Boom(this.at) {
    name = 'boom';
  }

  @override
  dynamic invokeHook(String hook, dynamic ctx) {
    this.ctx = ctx;
    if (at.contains(hook)) {
      throw StateError('boom at $hook');
    }
    return null;
  }
}

// Writes into the request it is about to send, and keeps the call's context.
class _Writes extends BaseFeature {
  dynamic ctx;

  _Writes() {
    name = 'writes';
  }

  @override
  dynamic PreRequest(dynamic ctx) {
    this.ctx = ctx;
    if (null != ctx.spec.body) {
      ctx.spec.body['name'] = 'hook';
      ctx.spec.body['list'][0]['n'] = 'hook';
    }
    return null;
  }
}

// Writes into the spec of the request it is about to send.
class _Sets extends BaseFeature {
  final void Function(dynamic spec) write;

  _Sets(this.write) {
    name = 'sets';
  }

  @override
  dynamic PreRequest(dynamic ctx) {
    write(ctx.spec);
    return null;
  }
}

// An id of a program's own type, which has a text of its own.
class _Key {
  final String text;
  _Key(this.text);

  @override
  String toString() => text;
}

// The code and the message a call fails with.
Future<String> _refusal(Future<dynamic> Function() call) async {
  dynamic raised;
  try {
    await call();
  } catch (err) {
    raised = err;
  }
  return null == raised ? 'nothing was refused' : '${raised.code} ${raised.message}';
}

// Streams its own items, whatever the result.
class _Streams extends BaseFeature {
  final List<dynamic> items;

  _Streams(this.items) {
    name = 'streams';
  }

  @override
  dynamic PreResult(dynamic ctx) {
    ctx.result.stream = () => Stream<dynamic>.fromIterable(items);
    return null;
  }
}

void tests() {
  describe('call:path-arguments', () {
    Map<String, dynamic> update(
            {bool named = true, dynamic req = r'`reqdata`'}) =>
        {
          'method': 'PUT',
          'orig': '/planet/{planetId}/moon/{moonId}',
          'parts': ['planet', '{planet_id}', 'moon', '{id}'],
          'params': ['planet_id', 'id'],
          'args': {
            'params': [
              {'name': 'planet_id', 'orig': 'planetId'},
              {'name': 'id', 'orig': 'moonId'}
            ],
            if (named)
              'path': [
                {'name': 'planet_id'},
                {'name': 'id'},
                {'name': 'moon_id'}
              ],
          },
          'transform': {'req': req, 'res': r'`body`'},
        };

    Map<String, dynamic> record() => {
          'planet_id': 'p1',
          'id': 'm1',
          'moon_id': 'm1',
          'title': 'T',
        };

    test('what the config names as a path argument goes in the URL alone', (t) async {
      final given = record();
      final req = await _Calls('update', update()).call({'reqdata': given});
      equal(req['line'], 'PUT http://api.test/planet/p1/moon/m1');
      deepEqual(req['body'], {'title': 'T'});
      deepEqual(given, record(), 'the record given');
    });

    test('a transform that wraps the record wraps it without them', (t) async {
      final calls = _Calls('update', update(req: {'moon': r'`reqdata`'}));
      final req = await calls.call({'reqdata': record()});
      equal(req['line'], 'PUT http://api.test/planet/p1/moon/m1');
      deepEqual(req['body'], {
        'moon': {'title': 'T'}
      });
    });

    test('a config that names none leaves the record whole', (t) async {
      final req = await _Calls('update', update(named: false)).call({'reqdata': record()});
      equal(req['line'], 'PUT http://api.test/planet/p1/moon/m1');
      deepEqual(req['body'], record());
    });
  });

  describe('call:graphql', () {
    test('an input object leaves out what another variable takes, which may be a dot',
        (t) async {
      for (final id in ['m1', '.']) {
        final req = await _Calls('update', <String, dynamic>{
          'kind': 'graphql',
          'method': 'POST',
          'orig': 'moonUpdate',
          'parts': <dynamic>[],
          'graphql': {
            'doc': 'q',
            'vars': [
              {'name': 'id', 'from': 'id'},
              {'name': 'input', 'from': ''},
            ],
          },
        }).call({
          'reqdata': {'id': id, 'title': 'T'}
        });
        deepEqual(req['body'], {
          'query': 'q',
          'variables': {
            'id': id,
            'input': {'title': 'T'}
          },
        });
      }
    });

    test('a failed raw request gives the code, by the kind its server names, and the status',
        (t) async {
      for (final (named, status, code, missing) in <(Map, int, String, bool)>[
        ({'type': 'NOT_FOUND'}, 200, 'request_notfound', true),
        ({'type': 'INSUFFICIENT_SCOPES'}, 200, 'request_auth', false),
        ({
          'extensions': {'code': 'THROTTLED'}
        }, 200, 'request_ratelimit', false),
        ({
          'extensions': {'type': 'invalid input', 'code': 'INPUT_ERROR'}
        }, 400, 'request_invalid', false),
        ({}, 200, 'request_graphql', false),
      ]) {
        final answer = jsonEncode({
          'data': null,
          'errors': [
            {...named, 'message': 'Refused'}
          ]
        });
        final client = ProjectNameSDK(live(<String, dynamic>{
          'base': 'http://api.test',
          'auth': {'active': false},
          'system': {
            'fetch': (dynamic _url, dynamic _def) => <String, dynamic>{
                  'status': status,
                  'statusText': 'OK',
                  'headers': <String, dynamic>{'content-type': 'application/json'},
                  'body': answer,
                  'json': () => jsonDecode(answer),
                }
          },
        }));
        final res = await client.graphql('query { a }');
        final err = res['err'];
        deepEqual([false, code, status, missing, 'ProjectNameSDK: graphql: Refused'],
            [res['ok'], err.code, err.status, err.notFound, err.message]);
      }
    });
  });

  describe('call:endpoint', () {
    // An endpoint of this SDK's own config names in `select.unless` what a
    // call gives for another one.
    test('a call goes to the endpoint that asks for more of what it gives', (t) async {
      final pairs = [
        for (final call
            in endpoints(const ['list', 'load', 'create', 'update', 'patch', 'remove']))
          for (final names in call.point['select']?['unless'] ?? const <dynamic>[])
            (call, names as List<dynamic>)
      ];
      if (pairs.isEmpty) {
        t.skip('no endpoint of this SDK gives way to another');
        return;
      }

      final sent = <String>[];
      dynamic reply;
      final client = ProjectNameSDK(live(<String, dynamic>{
        'base': 'http://api.test',
        'auth': {'active': false},
      }));
      client.utility().fetcher = (dynamic _ctx, dynamic url, dynamic fetchdef) async {
        sent.add('${fetchdef['method']} $url');
        return <String, dynamic>{
          'status': 200,
          'statusText': 'OK',
          'headers': <String, dynamic>{},
          'body': jsonEncode(reply),
          'json': () => reply,
        };
      };
      Future<String> request(Call call, List<dynamic> names) async {
        reply = 'list' == call.op ? <dynamic>[] : <String, dynamic>{};
        await call.run(client, {}, {for (final name in names) '$name': 'x01'});
        return sent.last;
      }

      bool reached(String line, dynamic point) => RegExp('^' +
              RegExp.escape('${point['method']} http://api.test') +
              '${point['orig']}'
                  .split(RegExp(r'\{[^}]*\}'))
                  .map(RegExp.escape)
                  .join('[^/?]+') +
              r'(\?|$)')
          .hasMatch(line);

      for (final (call, names) in pairs) {
        final own = await request(call, const <dynamic>[]);
        ok(reached(own, call.point), 'the endpoint ${call.point['orig']} got no $own');
        final more = await request(call, names);
        final others = endpoints([call.op]).where((other) =>
            other.entity == call.entity &&
            !reached(more, call.point) &&
            names.every((name) => (other.point['select']?['exist'] ?? const []).contains(name)));
        ok(others.any((other) => reached(more, other.point)),
            'a call that gives $names beside went to $more');
      }
      print('call: ${pairs.length} call(s) went to the endpoint that asks for more, '
          'and ${pairs.length} to their own without it');
    });
  });

  describe('call:dot-segment', () {
    final load = <String, dynamic>{
      'orig': '/moon/{id}',
      'parts': ['moon', '{id}'],
      'params': ['id'],
      'args': {
        'params': [
          {'name': 'id', 'orig': 'id'}
        ]
      },
    };

    test('a text outside ASCII goes out by the bytes of its UTF-8', (t) async {
      final req = await _Calls('load', load).call({
        'reqmatch': {'id': '\u00e9\u20ac\u{1f600}', 'near': '\u65e5\u672c'}
      });
      equal('GET http://api.test/moon/%C3%A9%E2%82%AC%F0%9F%98%80?near=%E6%97%A5%E6%9C%AC',
          req['line']);
    });

    test('a path parameter that is . or .. is refused before the transport', (t) async {
      final calls = _Calls('load', load);
      for (final id in ['.', '..']) {
        dynamic raised;
        try {
          await calls.call({
            'reqmatch': {'id': id}
          });
        } catch (err) {
          raised = err;
        }
        final res = await calls.client.direct({
          'path': '/moon/{id}',
          'params': {'id': id}
        });
        equal(false, res['ok'], id);
        for (final err in [raised, res['err']]) {
          equal('url_param_invalid', err?.code, id);
          ok('${err.message}'.endsWith('URL path parameter id cannot be "$id".'),
              '${err.message}');
        }
      }
      deepEqual([], calls.sent);
    });

    test('a value with more in it than a dot segment goes out as it is', (t) async {
      final calls = _Calls('load', load);
      for (final id in ['...', '..a', 'a.b']) {
        final req = await calls.call({
          'reqmatch': {'id': id}
        });
        equal('GET http://api.test/moon/$id', req['line']);
      }
    });

    test('a boolean goes out as true or false, and a fraction in digits', (t) async {
      final calls = _Calls('load', load);
      for (final on in [true, false]) {
        final req = await calls.call({
          'reqmatch': {
            'id': on,
            'archived': on,
            'flags': [true, false],
            'ratio': 0.05
          }
        });
        equal('GET http://api.test/moon/$on?archived=$on&flags=true&flags=false&ratio=0.05',
            req['line']);
      }
    });
  });

  describe('call:content-type', () {
    test('a DELETE without a body states none but the one its call passes', (t) async {
      final calls = _Calls('remove', {
        'method': 'DELETE',
        'orig': '/moon/{id}',
        'parts': ['moon', '{id}'],
        'params': ['id'],
        'args': {
          'params': [
            {'name': 'id', 'orig': 'id'}
          ]
        },
      }, {
        'headers': {'content-type': 'application/json'},
      });
      final raw = <String, dynamic>{
        'method': 'DELETE',
        'path': '/moon/{id}',
        'params': {'id': 'm1'},
      };
      await calls.call({
        'reqmatch': {'id': 'm1'}
      });
      await calls.client.direct(raw);
      await calls.client.direct({
        ...raw,
        'headers': {'Content-Type': 'text/plain'},
      });
      deepEqual([
        for (final type in [[], [], ['text/plain']])
          {'line': 'DELETE http://api.test/moon/m1', 'body': null, 'type': type}
      ], calls.sent);
    });
  });

  describe('call:trailing-slash', () {
    Map<String, dynamic> list(String orig) => {
          'orig': orig,
          'parts': ['planet', '{planet_id}', 'moon'],
          'params': ['planet_id'],
          'args': {
            'params': [
              {'name': 'planet_id', 'orig': 'planetId'}
            ]
          },
        };
    final slashed = list('/planet/{planetId}/moon/');

    Future<String> line(Map<String, dynamic> point,
        {Map<String, dynamic> options = const {}, Map<String, dynamic>? ctrl}) async {
      final given = {
        'reqmatch': {'planet_id': 'p1', 'q': 'x y'}
      };
      return (await _Calls('list', point, options).call(given, ctrl))['line'];
    }

    test('a route that ends in one keeps it, and no other route gets one', (t) async {
      equal(await line(slashed), 'GET http://api.test/planet/p1/moon/?q=x%20y');
      equal(await line(list('/planet/{planetId}/moon')),
          'GET http://api.test/planet/p1/moon?q=x%20y');
    });

    test('a suffix ends the path in its place', (t) async {
      equal(await line(slashed, options: {
            'path': {'suffix': 'v1'}
          }),
          'GET http://api.test/planet/p1/moon/v1?q=x%20y');
    });

    test('a path given to direct keeps its own', (t) async {
      final calls = _Calls('list', slashed);
      for (final path in ['/a/b/', '/a/b']) {
        await calls.client.direct({'path': path});
        equal(calls.sent.last['line'], 'GET http://api.test' + path);
      }
    });

    test('a followed link keeps the ending the server gave it', (t) async {
      if (!config.hasFeature('paging')) {
        t.skip('no paging feature');
        return;
      }
      for (final link in ['/c1/page?cursor=n2', '/c2/page/?cursor=n3']) {
        equal(
            await line(slashed, options: {
              'feature': {
                'paging': {'active': true}
              }
            }, ctrl: {
              'paging': {'next': link}
            }),
            'GET http://api.test' + link);
      }
    });
  });

  describe('call:test-mode', () {
    test('a call is compared with the route it takes', (t) async {
      final volume = _Volume.seeded();
      deepEqual(['v2', 'v3'], await volume.ids('list', {'shelf_id': 'b'}));
      deepEqual(['v3'], await volume.ids('load', {'shelf_id': 'c'}));
      deepEqual(['v2'], await volume.ids('update', {'shelf_id': 'b', 'title': 'new'}));
      await volume.ids('remove', {'shelf_id': 'b'});
      deepEqual(['v1', 'v3'], await volume.ids('list', {}));
    });

    test('probe', (t) async {
      Map<String, dynamic> loop() {
        final out = <String, dynamic>{'title': 'late'};
        out['self'] = out;
        return out;
      }

      String shown(Object? v, [int depth = 0]) => v is Map
          ? (3 < depth ? '...' : '{${[for (final e in v.entries) '${e.key}: ${shown(e.value, depth + 1)}'].join(', ')}}')
          : '$v';
      void tell(String name, Object? e, [Object? given]) => print('probe: dart $name: '
          '${null == e ? 'returned' : e is StackOverflowError ? 'stack overflow' : '${e.runtimeType} $e'}'
          '${null == given ? '' : ', which leaves the given value as ${shown(given)}'}');
      final acts = <String, dynamic Function(dynamic)>{
        'merge of a record with a value that holds itself': (v) =>
            vs.merge([<String, dynamic>{'title': 'one'}, v]),
        'clone of a value that holds itself': (v) => vs.clone(v),
      };
      for (final act in acts.entries) {
        final given = loop();
        Object? thrown;
        try {
          act.value(given);
        } catch (e) {
          thrown = e;
        }
        tell(act.key, thrown, given);
      }
      for (final name in ['update', 'create', 'load', 'list']) {
        final given = loop();
        Object? thrown;
        try {
          await _Volume.seeded({
            'v1': {'title': 'one'}
          }).records(name, {'id': 'v1', 'self': given});
        } catch (e) {
          thrown = e;
        }
        tell('$name in test mode', thrown, given);
      }
      final port = ReceivePort();
      final isolate = await Isolate.spawn(_probeTwice, port.sendPort);
      print('probe: dart merge of a value that holds itself under two names: '
          '${await port.first.timeout(Duration(seconds: 10), onTimeout: () => 'no end in ten seconds')}');
      isolate.kill(priority: Isolate.immediate);
      dynamic deep(int n) => 0 == n ? 'bottom' : <String, dynamic>{'in': deep(n - 1)};
      int depthOf(dynamic v) => v is Map ? 1 + depthOf(v['in']) : 0;
      final given = <String, dynamic>{'in': deep(39)};
      final merged = vs.merge([<String, dynamic>{'title': 'one'}, given]);
      print('probe: dart merge of a map 40 deep: the result is ${depthOf(merged)} deep, '
          'and the given map ${depthOf(given)} deep');
    });

    test('a null that an update gives clears its field', (t) async {
      final volume = _Volume.seeded({
        'v1': {'title': 'one', 'size': 2}
      });
      final cleared = [
        {'id': 'v1', 'title': null, 'size': 2}
      ];
      deepEqual(cleared, await volume.records('update', {'id': 'v1', 'title': null}));
      deepEqual(cleared, await volume.make().records('load', {'id': 'v1'}));
    });

    test('a parameter the entity holds counts as one the call gives', (t) async {
      final volume = _Volume.seeded();
      volume.match({'shelf_id': 'b'});
      deepEqual(['v2'], await volume.ids('load', {}));
    });

    test('an action\'s route rules no record out', (t) async {
      final volume = _Volume.seeded();
      deepEqual(['v1', 'v2', 'v3'],
          await volume.ids('list', {r'$action': 'recent', 'shelf_id': 'b'}));
    });

    test('a record created for an entity that nothing seeded is found again', (t) async {
      for (final seeds in <Map<String, dynamic>>[
        {},
        {'entity': <String, dynamic>{}},
        {
          'entity': {
            'zzshelf': {
              's1': {'title': 'one'}
            }
          }
        },
      ]) {
        final volume = _Volume.over(seeds);
        final made = await volume.ids('create', {'title': 'new'});
        deepEqual(made, await volume.make().ids('load', {'id': made[0]}));
        deepEqual(made, await volume.make().ids('list', {}));
        await volume.make().ids('remove', {'id': made[0]});
        deepEqual([], await volume.ids('list', {}));
      }
    });
  });

  describe('call:followed-link', () {
    // `lines` are the requests of a walk after its first, where the server
    // answers with `links` in turn. The list declares `range` in brackets.
    void walk(String name, String base, List<String> links, List<String> lines) =>
        test(name, (t) async {
          if (!config.hasFeature('paging')) {
            t.skip('no paging feature');
            return;
          }
          final calls = _Calls('list', {
            'orig': '/moon',
            'parts': ['moon'],
            'args': {
              'query': [
                {'name': 'range', 'orig': 'range', 'style': 'deepObject'}
              ],
            },
          }, {
            'base': base,
            'feature': {
              'paging': {'active': true}
            },
          });
          calls.links.addAll(links);
          // A stream copies its control, so the walk hands its record on.
          dynamic paging;
          for (final _ in ['', ...links]) {
            await calls.call({}, {'paging': paging});
            paging = calls.client.track['paging']['last'];
          }
          deepEqual([for (final req in calls.sent.skip(1)) req['line']], lines);
        });

    walk('is sent as the server wrote it', 'http://api.test', [
      '/v1//items?page=2',
      'more/?page=3',
    ], [
      'GET http://api.test/v1//items?page=2',
      'GET http://api.test/v1//more/?page=3',
    ]);

    walk('that starts with two slashes stays on the host', 'http://api.test',
        ['/.//other.test/items?page=2'], ['GET http://api.test//other.test/items?page=2']);

    walk('names no host where the base has none', '/api',
        ['/.//other.test/items?page=2'], ['GET /other.test/items?page=2']);

    walk('keeps each value of a name it repeats', 'http://api.test',
        ['/page?cursor=n5&tag=a&tag=b%20c&tag=d'],
        ['GET http://api.test/page?cursor=n5&tag=a&tag=b%20c&tag=d']);

    walk('repeats an argument as it stands there', 'http://api.test',
        ['/page?cursor=n6&range=a&range=b'],
        ['GET http://api.test/page?cursor=n6&range=a&range=b']);
  });

  describe('call:log-level', () {
    const stages = ['PrePoint', 'PreSpec', 'PreRequest', 'PreResponse', 'PreResult'];

    _Calls logging(Map<String, dynamic> log) => _Calls('list', {
          'orig': '/moon',
          'parts': ['moon'],
        }, {
          'feature': {
            'log': {'active': true, ...log}
          }
        });

    // The hooks the built-in logger prints a line for while `body` runs.
    Future<List<dynamic>> printed(Future<dynamic> Function() body) async {
      final hooks = <dynamic>[];
      await runZoned(body, zoneSpecification: ZoneSpecification(
          print: (self, parent, zone, line) =>
              hooks.add(RegExp(r'^\[info\] (\w+) \{').firstMatch(line)?.group(1) ?? line)));
      return hooks;
    }

    void leveled(String name, Future<void> Function() body) => test(name, (t) async {
          if (!config.hasFeature('log')) {
            t.skip('no log feature');
            return;
          }
          await body();
        });

    leveled('up to info, and for a name no level has, a line is printed per hook', () async {
      for (final log in [
        <String, dynamic>{},
        for (final level in ['trace', 'debug', 'info', 'verbose']) {'level': level}
      ]) {
        final hooks = await printed(() => logging(log).call({}));
        deepEqual(hooks.where(stages.contains).toList(), stages, '$log');
      }
    });

    leveled('above info nothing is printed', () async {
      for (final level in ['warn', 'error', 'fatal', 'silent']) {
        deepEqual(await printed(() => logging({'level': level}).call({})), [], level);
      }
    });

    leveled('a client keeps its level when another is made', () async {
      final hooks = await printed(() {
        final first = logging({'level': 'info'});
        logging({'level': 'silent'});
        return first.call({});
      });
      deepEqual(hooks.where(stages.contains).toList(), stages);
    });

    leveled('a logger the caller supplies takes every record', () async {
      final taken = <dynamic>[];
      final hooks = await printed(() => logging({
            'level': 'silent',
            'logger': (dynamic record) => taken.add(record['hook'])
          }).call({}));
      deepEqual(taken.where(stages.contains).toList(), stages);
      deepEqual(hooks, []);
    });

    leveled('setting and reading the match are printed', () async {
      final hooks = await printed(() async => logging({}).entity.match({'id': 'm1'}));
      deepEqual(hooks, ['PostConstruct', 'PostConstructEntity', 'SetMatch', 'GetMatch']);
    });
  });

  describe('call:thrown-error', () {
    // A list over a transport that throws on its first requests, under two
    // retries: its error, and how many requests the transport was handed.
    Future<List<dynamic>> list(int throws) async {
      final calls = _Calls('list', {
        'orig': '/moon',
        'parts': ['moon'],
      }, const {}, throws);
      config.makeFeature('retry').init(calls.client.rootctx,
          {'active': true, 'retries': 2, 'minDelay': 1});
      dynamic failed;
      try {
        await calls.call({});
      } catch (err) {
        failed = err;
      }
      return [failed?.message, calls.sent.length];
    }

    test('a transport that throws fails the operation by name, once retry gives up', (t) async {
      if (!config.hasFeature('retry')) {
        t.skip('no retry feature');
        return;
      }
      deepEqual(await list(3), ['ProjectNameSDK: list: no route to host', 3]);
      deepEqual(await list(2), [null, 3]);
    });
  });

  describe('call:no-throw', () {
    test('what a hook throws is raised, and under throw false left on ctrl.err', (t) async {
      for (final at in [
        ['PreSpec'],
        ['PreDone'],
        ['PreSpec', 'PreUnexpected']
      ]) {
        final calls = _Calls('list', {
          'orig': '/moon',
          'parts': ['moon'],
        });
        final boom = _Boom(at);
        calls.client.utility().featureAdd(calls.client.rootctx, boom);
        dynamic raised;
        try {
          await calls.entity.stream('list', {}).toList();
        } catch (err) {
          raised = err;
        }
        equal(raised?.message, 'boom at ${at.last}');
        final quiet = calls.entity.stream('list', {}, {
          'ctrl': {'throw': false}
        });
        deepEqual(await quiet.toList(), []);
        equal(boom.ctx.ctrl['err'].message, 'boom at ${at.last}');
      }
    });
  });

  describe('call:failed-stream', () {
    test('a failed result that a feature streams is read', (t) async {
      final calls = _Calls('list', {
        'orig': '/moon',
        'parts': ['moon'],
      });
      final utility = calls.client.utility();
      final inner = utility.fetcher;
      utility.fetcher = (dynamic ctx, dynamic url, dynamic fetchdef) async =>
          {...(await inner(ctx, url, fetchdef)) as Map, 'status': 500};
      utility.featureAdd(calls.client.rootctx, _Streams(['a', 'b']));
      deepEqual(await calls.entity.stream('list', {}).toList(), ['a', 'b']);
    });
  });

  describe('call:one-path', () {
    const text = '{"items":{"id":"item0","b":[1,{"x":null}],"a":2.5}}';

    test('a call reads its answer once, and its record is the answer\'s own',
        (t) async {
      for (final op in ['load', 'create', 'update', 'patch', 'remove']) {
        for (final active in [true, false]) {
          var reads = 0;
          final calls = _Calls(op, {
            'method': 'load' == op || 'remove' == op ? 'GET' : 'POST',
            'orig': '/moon',
            'parts': ['moon'],
            'transform': {'req': r'`reqdata`', 'res': r'`body.items`'},
          }, {
            'clean': {'active': active}
          });
          final utility = calls.client.utility();
          final inner = utility.fetcher;
          utility.fetcher = (dynamic ctx, dynamic url, dynamic fetchdef) async => {
                ...(await inner(ctx, url, fetchdef)) as Map,
                'body': text,
                'json': () {
                  reads++;
                  return jsonDecode(text);
                },
              };
          final hook = _Writes();
          utility.featureAdd(calls.client.rootctx, hook);

          final explain = <String, dynamic>{};
          final data = jsonDecode('{"name":"n","list":[{"n":1.5}],"none":null}');
          final out = await calls.entity.stream(op, {
            'load' == op || 'remove' == op ? 'reqmatch' : 'reqdata': data
          }, {
            'ctrl': {'explain': explain}
          }).toList();
          final say = '$op, clean ${active ? 'on' : 'off'}';

          equal(1, reads, '$say: the answer was read');
          ok(identical(out.single, hook.ctx.result.resdata), '$say: the record is a copy');
          ok(identical(out.single, hook.ctx.result.body['items']),
              '$say: the record is not the answer\'s own');
          deepEqual(jsonDecode(text)['items'], out.single, say);

          deepEqual(jsonDecode('{"name":"n","list":[{"n":1.5}],"none":null}'), data,
              '$say: the hook wrote into the data of the caller');
          if ('load' != op && 'remove' != op) {
            deepEqual({
              'name': 'hook',
              'list': [
                {'n': 'hook'}
              ],
              'none': null
            }, calls.sent.single['body'], say);
          }

          final told = explain['result'];
          final kept = told is Map ? told['resdata'] : told.resdata;
          out.single['b'][0] = 'written';
          equal(1, kept['b'][0], '$say: the explain record holds the entity\'s data');
        }
      }
    });
  });

  // Maps that each hold all of them, which a walk along every path never ends.
  describe('call:linked-data', () {
    Map<String, dynamic> linked(int count) {
      final all = [
        for (var i = 0; i < count; i++)
          <String, dynamic>{'at': DateTime.utc(2026)}
      ];
      for (final one in all) {
        one['near'] = [...all];
      }
      return all[0];
    }

    test('a call comes back at once, and refuses it', (t) async {
      final point = <String, dynamic>{
        'method': 'POST',
        'orig': '/moon',
        'parts': ['moon'],
      };
      final watch = Stopwatch()..start();
      var refused = 0;
      for (final count in [6, 9, 12, 40]) {
        for (final op in ['create', 'update', 'patch', 'direct']) {
          final calls = _Calls(op, point);
          dynamic raised;
          if ('direct' == op) {
            raised = (await calls.client.direct({
              'path': '/moon',
              'method': 'POST',
              'body': linked(count)
            }))['err'];
          } else {
            try {
              await calls.call({'reqdata': linked(count)});
            } catch (err) {
              raised = err;
            }
          }
          equal('request_body_encode', raised?.code, '$op of $count: $raised');
          ok(
              '${raised.message}'.contains(
                  'the value of "near.0" has no JSON form (a circular reference)'),
              '$op of $count: ${raised.message}');
          deepEqual([], calls.sent, '$op of $count');
          refused++;
        }
        final calls = _Calls('load', {...point, 'method': 'GET'});
        for (final (where, ask) in <(String, Future<dynamic> Function())>[
          ('a query', () => calls.call({'reqmatch': linked(count)})),
          (
            'a header',
            () => calls.call({}, {
                  'headers': {'x-a': linked(count)}
                })
          ),
          (
            'a raw query',
            () async => throw (await calls.client
                .direct({'path': '/moon', 'query': linked(count)}))['err']
          ),
        ]) {
          final said = await _refusal(ask);
          ok(
              said.startsWith('request_param_encode ') &&
                  said.contains('near.0" has no text (a circular reference)'),
              '$where of $count: $said');
          refused++;
        }
        deepEqual([], calls.sent, 'load of $count');
      }
      ok(watch.elapsed < Duration(seconds: 5), '${watch.elapsed}');
      print('linked: $refused call(s) refused');
    });
  });

  // What a path, a query, a header and a cookie send of a value.
  describe('call:argument-text', () {
    final day = DateTime.utc(2026, 1, 2, 3, 4, 5);
    const dayText = '2026-01-02T03:04:05Z';

    _Calls moon([Map<String, dynamic> style = const {}]) => _Calls('load', {
          'orig': '/moon/{id}',
          'parts': ['moon', '{id}'],
          'params': ['id'],
          'alias': {'id': 'moon_id'},
          'args': {
            'params': <dynamic>[
              {'name': 'id', 'orig': 'moonId'}
            ],
            'query': <dynamic>[
              {'name': 'filter', 'orig': 'f', ...style}
            ],
            'header': <dynamic>[
              {'name': 'trace', 'orig': 'X-Trace'}
            ],
            'cookie': <dynamic>[
              {'name': 'mark', 'orig': 'MARK'}
            ],
          },
        });

    test('a list or a map inside another goes out as its JSON text', (t) async {
      final calls = moon();
      for (final (given, simple, pairs) in <(dynamic, String, List<String>)>[
        ({'a': {'b': 1}, 'c': 2}, 'a,{"b":1},c,2', ['a={"b":1}', 'c=2']),
        ([{'a': 1}, 2], '{"a":1},2', ['{"a":1}', '2']),
        ([[1, 2], [3]], '[1,2],[3]', ['[1,2]', '[3]']),
        ({'a': [1, 2.5]}, 'a,[1,2.5]', ['a=[1,2.5]']),
        ([[], {}], '[],{}', ['[]', '{}']),
        (
          [{'t': 'a"b, c', 'n': null, 'at': day}],
          '{"t":"a\\"b, c","n":null,"at":"$dayText"}',
          ['{"t":"a\\"b, c","n":null,"at":"$dayText"}']
        ),
        ([_Key('r2'), 2], 'r2,2', ['r2', '2']),
        ({'a': _Key('r2')}, 'a,r2', ['a=r2']),
      ]) {
        String named(String name, String join) =>
            (given is Map ? pairs : pairs.map((one) => '$name=$one')).join(join);
        final req = await calls.call({
          'reqmatch': {'id': given, 'filter': given, 'trace': given, 'mark': given}
        });
        equal('GET http://api.test/moon/$simple?${named('f', '&')}',
            Uri.decodeComponent(req['line']));
        equal(simple, calls.headers.last['x-trace']);
        equal(named('MARK', '; '), Uri.decodeComponent(calls.headers.last['cookie']));
      }
      equal(
          'GET http://api.test/moon/a,%7B%22b%22%3A1%7D,c,2?a=%7B%22b%22%3A1%7D&c=2',
          calls.sent.first['line']);
    });

    test('so it does under each style, and a deepObject sends a flat list as its items',
        (t) async {
      for (final (style, given, want) in <(Map<String, dynamic>, dynamic, String)>[
        ({'explode': false}, {'a': [1], 'c': 1}, 'f=a,[1],c,1'),
        ({'explode': false}, [{'a': 1}, 2], 'f={"a":1},2'),
        ({'style': 'spaceDelimited'}, [[1], 2], 'f=[1] 2'),
        ({'style': 'pipeDelimited'}, [[1], 2], 'f=[1]|2'),
        ({'style': 'tabDelimited'}, [[1], 2], 'f=[1]\t2'),
        (
          {'style': 'deepObject'},
          {
            'empty': [],
            'gone': [null],
            'hp': [500, 1000],
            'key': [_Key('r 2'), day],
            'name': ['Brand', 'a, b'],
            'none': null,
            'on': [1, null, true],
          },
          'f[hp]=500,1000&f[key]=r 2,$dayText&f[name]=Brand,a, b&f[none]=&f[on]=1,true'
        ),
      ]) {
        final req = await moon(style).call({
          'reqmatch': {'id': 'm1', 'filter': given}
        });
        equal('GET http://api.test/moon/m1?$want', Uri.decodeComponent(req['line']),
            '$style');
      }
    });

    test('a list or a map of a deepObject goes out in brackets', (t) async {
      for (final (given, want) in <(dynamic, String)>[
        ('x y', 'f=x y'),
        ({'b': 1, 'c d': 'x y'}, 'f[b]=1&f[c d]=x y'),
        ({'b': {'d': {'e': true}, 'c': 2}}, 'f[b][d][e]=true&f[b][c]=2'),
        (['x y', 2, false], 'f[]=x y&f[]=2&f[]=false'),
        (Uint8List.fromList([1, 2]), 'f[]=1&f[]=2'),
        ([{'b': 'p', 'c': 2}, {'b': 'r'}], 'f[0][b]=p&f[0][c]=2&f[1][b]=r'),
        ([1, {'b': 2}, 'c'], 'f[0]=1&f[1][b]=2&f[2]=c'),
        ([[1, 2], [3]], 'f[0][]=1&f[0][]=2&f[1][]=3'),
        ({'b': [1, 'x y']}, 'f[b]=1,x y'),
        ({'b': {'c': [1, 2]}}, 'f[b][c][]=1&f[b][c][]=2'),
        (
          {'b': [{'c': 1, 'd': [2, 3]}, 4]},
          'f[b][0][c]=1&f[b][0][d][]=2&f[b][0][d][]=3&f[b][1]=4'
        ),
        ({'b': [[1], 2]}, 'f[b][0][]=1&f[b][1]=2'),
        ([null, 1], 'f[]=1'),
        ([null, {'b': 1, 'c': null}], 'f[1][b]=1'),
        ({'b': null, 'c': {'d': null}, 'e': [null]}, 'f[b]='),
        (<String, dynamic>{}, ''),
        ([], ''),
        ({'b': {}, 'c': [], 'd': [{}]}, ''),
        ({'b': '', 'c': ['']}, 'f[b]=&f[c]='),
        ({'b': day, 'c': [{'d': 9007199254740993}]}, 'f[b]=$dayText&f[c][0][d]=9007199254740993'),
        ({'b': _Key('5'), 'c': [_Key('6'), {'d': _Key('7')}]}, 'f[b]=5&f[c][0]=6&f[c][1][d]=7'),
      ]) {
        for (final explode in [null, false]) {
          final calls = moon({'style': 'deepObject', 'explode': explode});
          final req = await calls.call({
            'reqmatch': {'id': 'm1', 'filter': given}
          });
          equal('GET http://api.test/moon/m1' + ('' == want ? '' : '?$want'),
              Uri.decodeComponent(req['line']));
          ok(!RegExp(r'[\[\] ]').hasMatch(req['line'].substring(4)), req['line']);
        }
      }
    });

    test('a value without a text is refused by its place, and nothing is sent',
        (t) async {
      final loop = <String, dynamic>{};
      loop['self'] = loop;
      final ring = <dynamic>[1];
      ring.add(ring);
      final calls = moon();
      for (final (given, at) in <(dynamic, String)>[
        (() => 1, ''),
        (Object(), ''),
        (String, ''),
        (Stream<int>.empty(), ''),
        (File('none'), ''),
        ((name: 1), ''),
        (loop, '.self'),
        (ring, '.1'),
        ([loop], '.0.self'),
        ([1, () => 1], '.1'),
        ({Object()}, '.0'),
        ({'a': Object()}, '.a'),
        ({'a': [{'b': () => 1}]}, '.a.0.b'),
        ([[_Key('r1')]], '.0.0'),
        ({'a': {'b': double.nan}}, '.a.b'),
      ]) {
        for (final name in ['id', 'filter', 'trace', 'mark']) {
          final said = await _refusal(() => calls.call({
                'reqmatch': {'id': 'm1', name: given}
              }));
          ok(
              said.startsWith('request_param_encode ') &&
                  said.contains('the value of "$name$at" has no text ('),
              said);
        }
      }
      final deep = moon({'style': 'deepObject'});
      for (final (given, at) in <(dynamic, String)>[
        ({'a': [1, Object()]}, '.a.1'),
        ({'a': [{'b': Object()}]}, '.a.0.b'),
        ([[_Key('r1'), Object()]], '.0.1'),
        (loop, '.self'),
      ]) {
        final said = await _refusal(() => deep.call({
              'reqmatch': {'id': 'm1', 'filter': given}
            }));
        ok(said.contains('the value of "filter$at" has no text ('), said);
      }
      deepEqual([], [...calls.sent, ...deep.sent]);

      final req = await calls.call({
        'reqmatch': {
          'id': double.nan,
          'filter': [double.infinity, double.negativeInfinity]
        }
      });
      equal('GET http://api.test/moon/NaN?f=Infinity&f=-Infinity', req['line']);
    });

    test('so is one of the entity, of the control or of a hook, by the name it has there',
        (t) async {
      Future<void> refused(
          _Calls calls, String place, Map<String, dynamic> args,
          [Map<String, dynamic>? ctrl]) async {
        final said = await _refusal(() => calls.call(args, ctrl));
        ok(said.endsWith('the value of "$place" has no text (Object)'), said);
        deepEqual([], calls.sent, place);
      }

      final calls = moon();
      calls.entity.match({'id': Object()});
      await refused(calls, 'id', {});
      calls.entity.match({'id': 'm1'});
      for (final name in ['moon_id', 'f']) {
        await refused(calls, name, {
          'reqmatch': {name: Object()}
        });
      }
      await refused(calls, 'X-A.0', {}, {
        'headers': {'X-A': [Object()]}
      });
      for (final (place, write) in <(String, void Function(dynamic))>[
        ('id', (spec) => spec.params['id'] = Object()),
        ('filter', (spec) => spec.query['f'] = Object()),
        ('x-b', (spec) => spec.headers['x-b'] = Object()),
      ]) {
        final hooked = moon();
        hooked.client.utility().featureAdd(hooked.client.rootctx, _Sets(write));
        await refused(hooked, place, {
          'reqmatch': {'id': 'm1'}
        });
      }
    });

    test('so is a whole argument that holds no names, such as one given without its await',
        (t) async {
      for (final (place, args, ctrl)
          in <(String, Map<String, dynamic>, Map<String, dynamic>?)>[
        ('match', {'reqmatch': Future.value({'id': 'm1'})}, null),
        ('data', {'reqdata': Future.value({'id': 'm1'})}, null),
        (
          'headers',
          {'reqmatch': {'id': 'm1'}},
          {'headers': Future.value({'X-A': 'one'})}
        ),
      ]) {
        final calls = moon();
        final said = await _refusal(() => calls.call(args, ctrl));
        ok(
            said.startsWith('request_param_encode ') &&
                said.contains('the value of "$place" has no text (Future<'),
            said);
        deepEqual([], calls.sent, place);
      }
    });

    test('what a hook sets goes out by the form a call\'s own value has', (t) async {
      final calls = moon();
      calls.client.utility().featureAdd(calls.client.rootctx, _Sets((spec) {
        spec.params['id'] = _Key('r1');
        spec.query['f'] = {day};
        spec.headers['x-b'] = day;
      }));
      final req = await calls.call({
        'reqmatch': {'id': 'm1'}
      });
      equal('GET http://api.test/moon/r1?f=$dayText', Uri.decodeComponent(req['line']));
      equal(dayText, calls.headers.last['x-b']);
    });

    test('test mode refuses it too, and finds the record a text names', (t) async {
      final volume = _Volume.seeded();
      final said = await _refusal(() => volume.ids('load', {'id': Object()}));
      ok(said.endsWith('the value of "id" has no text (Object)'), said);
      deepEqual(['v1'], await volume.make().ids('load', {'id': _Key('v1')}));
      deepEqual(['v2'], await volume.make().ids('load', {'shelf_id': _Key('b')}));
    });
  });

  // An int holds 64 bits, where a double tells whole numbers apart below 2^53.
  describe('call:large-number', () {
    const digits = [
      '1234567890123456',
      '9007199254740993',
      '-9007199254740993',
      '9223372036854775807',
    ];

    test('one read from an answer goes back in the digits it came in', (t) async {
      var places = 0;
      for (final text in digits) {
        final calls = _Calls('update', {
          'method': 'PUT',
          'orig': '/moon/{id}',
          'parts': ['moon', '{id}'],
          'params': ['id'],
          'args': {
            'params': [
              {'name': 'id', 'orig': 'id'}
            ],
            'path': [
              {'name': 'id'}
            ],
            'query': <dynamic>[
              {'name': 'after', 'orig': 'after'}
            ],
            'header': [
              {'name': 'since', 'orig': 'X-Since'}
            ],
            'cookie': [
              {'name': 'mark', 'orig': 'mark'}
            ],
          },
        });
        dynamic sent;
        final utility = calls.client.utility();
        final inner = utility.fetcher;
        utility.fetcher = (dynamic ctx, dynamic url, dynamic fetchdef) {
          final headers = fetchdef['headers'];
          sent = ['$url', headers['x-since'], headers['cookie'], fetchdef['body']];
          return inner(ctx, url, fetchdef);
        };
        await calls.call({
          'reqdata': jsonDecode('{"id":$text,"after":[$text,1],"since":$text,'
              '"mark":$text,"at":$text}')
        });
        deepEqual([
          'http://api.test/moon/$text?after=$text&after=1',
          text,
          'mark=$text',
          '{"at":$text}'
        ], sent);
        places += sent.length as int;
      }
      print('numbers: ${digits.length} sent back in $places place(s)');
    });

    test('two that a double takes for one are two ids in test mode', (t) async {
      final ids = [9007199254740992, 9007199254740993];
      final volume = _Volume.seeded({
        for (final id in ids) '$id': <String, dynamic>{}
      });
      Future<String> found(String op, Map<String, dynamic> args) async =>
          (await volume.ids(op, args)).join(' ');
      for (final id in ids) {
        equal(await found('load', {'id': id}), '$id');
        equal(await found('update', {'id': id, 'title': 'new'}), '$id');
      }
      equal(await found('list', {}), ids.join(' '));
    });
  });

  describe('call:explain-record', () {
    const key = 'k0123456789abcdef';
    _Calls list() => _Calls('list', {
          'orig': '/moon',
          'parts': ['moon'],
        }, {
          'clean': {
            'values': [key]
          }
        });

    test('a record is masked in place, whatever the caller typed it', (t) async {
      for (final record in <dynamic>[
        <String, dynamic>{},
        <String, Object>{},
        <Object, Object>{}
      ]) {
        final req = await list().call({
          'reqmatch': {'q': key}
        }, {
          'explain': record
        });
        ok(req['line'].contains(key));
        final fetchdef = jsonEncode(record['fetchdef']);
        ok(fetchdef.contains('http://api.test/moon') && !fetchdef.contains(key),
            '${record.runtimeType}: $fetchdef');
        ok(record['spec'] is Map, '${record.runtimeType}: ${record['spec']}');
      }
    });

    test('a record with no room for the masked value loses the raw one', (t) {
      final calls = list();
      final record = <String, Spec>{
        'spec': Spec({'url': 'http://api.test/$key'})
      };
      final ctx = calls.client.utility().makeContext({
        'ctrl': <String, dynamic>{'explain': record},
      }, calls.client.rootctx);
      calls.client.utility().cleanExplain(ctx);
      deepEqual(record, {});
      equal(ctx.ctrl['explain']['spec']['url'], 'http://api.test/[redacted]');
    });
  });
}
