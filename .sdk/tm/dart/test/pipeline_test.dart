// Direct unit tests for the operation-pipeline utilities. The generated
// entity tests exercise the happy path; these drive the error and edge
// branches (missing spec/response/result, 4xx handling, transport
// failures, feature ordering, auth header shaping) that a normal
// success-path op never reaches. All utilities are reached through
// `stdutil`, so this suite is API-agnostic. Port of ts test/pipeline.test.ts.

import 'dart:async';
import 'dart:convert';
import 'dart:io'
    show
        ContentType,
        HttpException,
        HttpRequest,
        HttpServer,
        InternetAddress,
        Platform,
        Process,
        ServerSocket,
        Socket,
        gzip;
import 'dart:typed_data';

import 'harness.dart';
import 'utility.dart'
    show
        UNKEYED,
        atHome,
        atPath,
        credential,
        extendedClient,
        homeOf,
        live,
        mocked,
        pathOf,
        place,
        resolveTestPath,
        schemeOf,
        slotIds,
        unsigned;

import '../lib/ProjectNameSDK.dart'
    show ProjectNameEntityBase, ProjectNameSDK, config, stdutil;
import '../lib/ProjectNameError.dart';
import '../lib/Operation.dart';
import '../lib/Point.dart';
import '../lib/Response.dart';
import '../lib/Result.dart';
import '../lib/Schema.dart' show OPTSPEC;
import '../lib/Spec.dart';
import '../lib/feature/base/BaseFeature.dart';
import '../lib/utility/CleanUtility.dart' show CLEAN_DEFAULTS, makeCleanConfig;
import '../lib/utility/ErrUtility.dart';
import '../lib/utility/FetcherUtility.dart'
    show defaultUserAgent, httpFetch, proxyRoute;
import '../lib/utility/OptionUtility.dart'
    show DERIVED, OPTION, featureOption, option;
import '../lib/utility/ParamUtility.dart' show directParams;
import '../lib/utility/Utility.dart';
import '../lib/utility/voxgig_struct.dart' as vs;
import '../lib/feature/test/TestFeature.dart';
import '../lib/utility/FetcherUtility.dart' show FetchSignal;

// Transport-shaped response with a re-readable body + lowercased headers.
Map<String, dynamic> resp(int status, [dynamic data, Map<String, dynamic>? headers]) {
  final h = <String, dynamic>{};
  (headers ?? {}).forEach((k, v) => h[k.toLowerCase()] = v);
  return {
    'status': status,
    'statusText': status < 400 ? 'OK' : 'ERR',
    'body': 'body',
    'json': () => data,
    'headers': h,
  };
}

dynamic base([Map<String, dynamic>? over]) {
  final ctx = stdutil.makeContext({});
  ctx.utility = stdutil;
  ctx.ctrl = {};
  ctx.op = Operation({'name': 'load', 'entity': 'x'});
  over?.forEach((k, v) {
    switch (k) {
      case 'op':
        ctx.op = v is Operation || null == v ? v : Operation(v);
        break;
      case 'options':
        ctx.options = atPath(v);
        break;
      case 'spec':
        ctx.spec = v is Map ? Spec(v) : v;
        break;
      case 'response':
        ctx.response = v is Map ? Response(v) : v;
        break;
      case 'result':
        ctx.result = v is Map ? Result(v) : v;
        break;
      case 'out':
        ctx.out = Map<String, dynamic>.from(v);
        break;
      case 'ctrl':
        ctx.ctrl = v is Map ? Map<String, dynamic>.from(v) : v;
        break;
      case 'utility':
        ctx.utility = v;
        break;
      case 'entity':
        ctx.entity = v;
        break;
      case 'client':
        ctx.client = v;
        break;
      case 'config':
        ctx.config = v is Map && v['options'] is Map
            ? {...v, 'options': atPath(v['options'])}
            : v;
        break;
    }
  });
  return ctx;
}

// A utility whose fetcher (or other member) is overridden (makeRequest tests).
Utility utilWith(dynamic fetcher) {
  final u = Utility();
  u.fetcher = fetcher;
  return u;
}

// A server that reads each request and never answers it, or answers with
// `head` alone and lets the rest of the body never come. It records each
// request line, skipping a chunked body, and counts the connections the
// client has closed.
class _Silent {
  final ServerSocket server;
  final List<Socket> _socks = [];
  final List<String> requests = [];
  int accepted = 0;
  int closed = 0;
  _Silent(this.server);

  String get url => 'http://127.0.0.1:${server.port}';

  Future<bool> heard(int count, Duration within) async {
    final end = DateTime.now().add(within);
    while (requests.length < count && DateTime.now().isBefore(end)) {
      await Future.delayed(Duration(milliseconds: 20));
    }
    return requests.length >= count;
  }

  Future<bool> allClosed(Duration within) async {
    final end = DateTime.now().add(within);
    while (closed < accepted && DateTime.now().isBefore(end)) {
      await Future.delayed(Duration(milliseconds: 20));
    }
    return closed == accepted;
  }

  Future<void> stop() async {
    for (final sock in _socks) {
      sock.destroy();
    }
    await server.close();
  }

  static Future<_Silent> start([String? head]) async {
    final silent = _Silent(await ServerSocket.bind(InternetAddress.loopbackIPv4, 0));
    silent.server.listen((Socket sock) {
      silent._socks.add(sock);
      silent.accepted++;
      var buf = '';
      sock.listen((data) {
        buf += latin1.decode(data);
        while (buf.contains('\r\n\r\n')) {
          final line = buf.substring(0, buf.indexOf('\r\n'));
          buf = buf.substring(buf.indexOf('\r\n\r\n') + 4);
          if (RegExp(r'^[A-Z]+ \S+ HTTP/1\.1$').hasMatch(line)) {
            silent.requests.add(line);
            if (null != head) {
              sock.add(latin1.encode(head));
            }
          }
        }
      }, onError: (_e) {}, onDone: () => silent.closed++);
    });
    return silent;
  }
}

// Entity fake for the list-wrapping test.
class _FakeEnt {
  final List made;
  _FakeEnt(this.made);
  String get name => 'x';
  dynamic make() => _FakeEnt(made);
  dynamic data(dynamic d) {
    made.add(d);
  }
}

// A config that declares auth, as one generated for an API with a scheme
// does (prepareAuth tests).
const Object _NOWRONG = Object();

// A value the spec at a leaf refuses, else _NOWRONG.
dynamic _wrongType(dynamic spec) {
  final text = spec is List ? spec.join(' ') : spec.toString();
  if (text.contains(r'`$NUMBER`') || text.contains(r'`$INTEGER`')) {
    return 'not a number';
  }
  if (text.contains(r'`$FUNCTION`')) {
    return 'not a function';
  }
  if (text.contains(r'`$BOOLEAN`')) {
    return 'not a boolean';
  }
  if (text.contains(r'`$STRING`')) {
    return 12;
  }
  return _NOWRONG;
}

// A cookie credential as prepareAuth writes the key `K`: `<name>=K`.
final _COOKIE_PAIR = RegExp(r'^[^=;]+=K$');

// A first set of several schemes places each where the API declares it, and
// takes no auth.prefix.
final String? _SEVERAL = config.sets.isNotEmpty &&
        1 < ((vs.getprop(config.sets[0], 'scheme') as List?)?.length ?? 1)
    ? 'the first set of this SDK sends several schemes, each placed where the API declares it'
    : null;

// Client fake exposing only options() (prepareAuth tests).
class _OptClient {
  final dynamic opts;
  _OptClient(dynamic opts) : opts = atPath(opts);
  dynamic options() => opts;
}

// Client fake exposing only features (featureAdd tests).
class _FeatClient {
  List features = [];
}

// Client fake the test feature switches into test mode.
class _ModeClient {
  String mode = 'live';
}

// A local server answering each request with a small JSON body. `ports`
// holds the client port of every request, one port per connection.
class _Local {
  final HttpServer server;
  final List<int> ports = [];
  final List<String> paths = [];
  _Local(this.server);

  String get url => 'http://127.0.0.1:${server.port}';

  static Future<_Local> start([Future<void> Function(HttpRequest)? slow]) async {
    final local = _Local(await HttpServer.bind(InternetAddress.loopbackIPv4, 0));
    local.server.listen((req) async {
      local.ports.add(req.connectionInfo!.remotePort);
      local.paths.add(req.uri.path);
      try {
        if (null != slow) {
          await slow(req);
        }
        req.response.headers.contentType = ContentType.json;
        req.response.write('{"path": "${req.uri.path}"}');
        await req.response.close();
      } catch (_e) {
        // The client cut the request off.
      }
    });
    return local;
  }
}

// A local server answering each path `moves` names with that status and, when
// one is given, that Location, and any other path with a small JSON body.
// `seen` holds each request's method, path, headers and body.
class _Moves {
  final HttpServer server;
  final Map<String, List<dynamic>> moves = {};
  final List<Map<String, dynamic>> seen = [];
  _Moves(this.server);

  String get url => 'http://127.0.0.1:${server.port}';

  List<String> get paths => [for (final req in seen) req['path'] as String];

  Future<void> stop() => server.close(force: true);

  static Future<_Moves> start() async {
    final moved = _Moves(await HttpServer.bind(InternetAddress.loopbackIPv4, 0));
    moved.server.listen((req) async {
      final headers = <String, String>{};
      req.headers.forEach((name, values) => headers[name] = values.join(', '));
      final body = await utf8.decoder.bind(req).join();
      moved.seen.add(<String, dynamic>{
        'method': req.method,
        'path': req.uri.path,
        'headers': headers,
        'body': body,
      });
      final move = moved.moves[req.uri.path];
      if (null != move) {
        req.response.statusCode = move[0];
        if (null != move[1]) {
          req.response.headers.set('location', move[1]);
        }
        if (2 < move.length) {
          req.response.add(move[2] as List<int>);
        }
      } else {
        req.response.headers.contentType = ContentType.json;
        req.response.write(jsonEncode({'path': req.uri.path}));
      }
      await req.response.close();
    });
    return moved;
  }
}

// The secret a redirect test's client registers, as its apikey option.
const _secret = 'K3Y-REDIRECT-0001';

// Each credential a redirect test sends: by name, by the clean keys, and an
// innocuous name holding the registered secret.
const _credentials = [
  'x-api-key',
  'private-token',
  'authorization',
  'cookie',
  'proxy-authorization',
  'x-note',
];

Map<String, dynamic> _credentialed() => <String, dynamic>{
      'x-api-key': _secret,
      'private-token': 'PRIVATE-TOKEN-0002',
      'authorization': 'Bearer AUTH-0003',
      'cookie': 'session=COOKIE-0004',
      'proxy-authorization': 'Basic UFJPWFktMDAwNQ==',
      'x-note': 'holds $_secret within',
      'x-trace': 'trace-0006',
    };

// A raw HTTP server that answers the first request on each connection and
// lets `next` decide what a later one on the same connection gets: null
// drops the connection without an answer, as a server does that closes an
// idle connection just as a request arrives.
class _Raw {
  final ServerSocket server;
  final List<Socket> _socks = [];
  final List<String> requests = [];
  int accepted = 0;
  final Completer<void> firstClosed = Completer();
  _Raw(this.server);

  String get url => 'http://127.0.0.1:${server.port}';

  Future<void> stop() async {
    for (final sock in _socks) {
      sock.destroy();
    }
    await server.close();
  }

  static Future<_Raw> start({bool dropFirst = false}) async {
    final raw = _Raw(await ServerSocket.bind(InternetAddress.loopbackIPv4, 0));
    raw.server.listen((Socket sock) {
      raw._socks.add(sock);
      raw.accepted++;
      var seen = 0;
      var buf = '';
      sock.listen((data) {
        buf += latin1.decode(data);
        while (buf.contains('\r\n\r\n')) {
          final head = buf.substring(0, buf.indexOf('\r\n\r\n'));
          buf = buf.substring(buf.indexOf('\r\n\r\n') + 4);
          raw.requests.add(head.split('\r\n').first);
          seen++;
          if (1 < seen || dropFirst) {
            sock.destroy();
            return;
          }
          sock.add(latin1.encode('HTTP/1.1 200 OK\r\n'
              'content-type: application/json\r\n'
              'content-length: 11\r\n\r\n{"ok":true}'));
        }
      }, onError: (_e) {}, onDone: () {
        sock.destroy();
        if (!raw.firstClosed.isCompleted) {
          raw.firstClosed.complete();
        }
      });
    });
    return raw;
  }
}

// A forward proxy on a raw socket. It records the request line and the
// Proxy-Authorization of each request, answers a plain request itself, and
// joins a CONNECT to the loopback port it names.
class _Proxy {
  final ServerSocket server;
  final List<Socket> _socks = [];
  final List<String> requests = [];
  final List<String?> auths = [];
  _Proxy(this.server);

  String get address => '127.0.0.1:${server.port}';

  Future<void> stop() async {
    for (final sock in _socks) {
      sock.destroy();
    }
    await server.close();
  }

  static Future<_Proxy> start() async {
    final proxy = _Proxy(await ServerSocket.bind(InternetAddress.loopbackIPv4, 0));
    proxy.server.listen((Socket sock) {
      proxy._socks.add(sock);
      Socket? tunnel;
      var buf = '';
      sock.listen((data) {
        if (null != tunnel) {
          tunnel!.add(data);
          return;
        }
        buf += latin1.decode(data);
        final end = buf.indexOf('\r\n\r\n');
        if (end < 0) {
          return;
        }
        final head = buf.substring(0, end).split('\r\n');
        final fields = <String, String>{};
        for (final line in head.skip(1)) {
          final colon = line.indexOf(':');
          fields[line.substring(0, colon).trim().toLowerCase()] =
              line.substring(colon + 1).trim();
        }
        final length = int.tryParse(fields['content-length'] ?? '') ?? 0;
        if (buf.length < end + 4 + length) {
          return;
        }
        buf = buf.substring(end + 4 + length);
        proxy.requests.add(head.first);
        proxy.auths.add(fields['proxy-authorization']);
        final target = head.first.split(' ');
        if ('CONNECT' == target[0]) {
          final at = target[1].lastIndexOf(':');
          if ('127.0.0.1' != target[1].substring(0, at)) {
            sock.add(latin1.encode('HTTP/1.1 403 Forbidden\r\n\r\n'));
            sock.destroy();
            return;
          }
          Socket.connect(InternetAddress.loopbackIPv4,
                  int.parse(target[1].substring(at + 1)))
              .then((joined) {
            proxy._socks.add(joined);
            tunnel = joined;
            joined.listen(sock.add, onError: (_e) {}, onDone: sock.destroy);
            sock.add(latin1.encode('HTTP/1.1 200 Connection established\r\n\r\n'));
          });
          return;
        }
        sock.add(latin1.encode('HTTP/1.1 200 OK\r\n'
            'content-type: application/json\r\n'
            'content-length: 15\r\n\r\n{"via":"proxy"}'));
      }, onError: (_e) {}, onDone: () {
        tunnel?.destroy();
        sock.destroy();
      });
    });
    return proxy;
  }
}

ProjectNameSDK _proxied(String base, Map<String, dynamic> proxy) =>
    ProjectNameSDK(live(<String, dynamic>{
      'base': base,
      'auth': {'active': false},
      'feature': {
        'proxy': {'active': true, ...proxy}
      }
    }));

// A local server whose paths answer: /json a JSON body, /page a page,
// /missing a JSON 404 and /blank nothing.
Future<HttpServer> _answers() async {
  final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
  server.listen((req) {
    final path = req.uri.path;
    if ('/page' == path) {
      req.response.headers.contentType = ContentType.html;
      req.response.write('<p>a page</p>');
    } else if ('/blank' != path) {
      req.response.statusCode = '/missing' == path ? 404 : 200;
      req.response.headers.contentType = ContentType.json;
      req.response.write(('/marked' == path ? '\uFEFF' : '') +
          '{"id": "t01", "n": [1, 2.5]}');
    }
    req.response.close();
  });
  return server;
}

// The SDK's own transport, called as an entity operation calls it.
Future<dynamic> _fetchAsEntity(ProjectNameSDK client, String url) {
  final ctx = client.utility().makeContext(
      <String, dynamic>{'entity': _FakeEnt([])}, client.rootctx);
  return client.utility().fetcher(ctx, url, <String, dynamic>{'method': 'GET'});
}

// The same, as a read with no entity, such as direct(), calls it.
Future<dynamic> _fetchAsReader(ProjectNameSDK client, String url) {
  final ctx = client.utility().makeContext(<String, dynamic>{}, client.rootctx);
  return client.utility().fetcher(ctx, url, <String, dynamic>{'method': 'GET'});
}

// The same, with the fetch definition given.
Future<dynamic> _fetchWith(
    ProjectNameSDK client, String url, Map<String, dynamic> fetchdef) {
  final ctx = client.utility().makeContext(<String, dynamic>{}, client.rootctx);
  return client.utility().fetcher(ctx, url, fetchdef);
}

// An entity operation's result step over its fetch, as its caller sees it.
Future<Map<String, dynamic>> _opShown(ProjectNameSDK client, String url) async {
  final ctx = base({
    'spec': {'step': 's'},
    'response': await _fetchAsEntity(client, url),
    'result': {'ok': false},
  });
  await stdutil.makeResponse(ctx);
  return {
    'ok': ctx.result.ok,
    'body': ctx.result.body,
    'err': null == ctx.result.err ? null : ctx.result.err.toString(),
    'text': ctx.response.body,
  };
}

// A direct() result, less the date a server stamps on each response.
Map<String, dynamic> _directShown(dynamic res) => {
      'ok': res['ok'],
      'status': res['status'],
      'headers': Map<String, dynamic>.from(res['headers'] as Map)
        ..remove('date'),
      'data': res['data'],
      'text': res.containsKey('text') ? res['text'] : '(no text key)',
      'err': null == res['err'] ? null : res['err'].toString(),
    };

// A keyless live client, as every model allows one with auth off.
ProjectNameSDK _live(String url, [Map<String, dynamic>? over]) =>
    ProjectNameSDK(live(<String, dynamic>{'base': url, 'auth': {'active': false}, ...?over}));

// The features named, with those a project may start for every client off.
Map<String, dynamic> _bare([Map<String, dynamic> on = const {}]) => {
      'feature': {
        for (final name in ['retry', 'cache', 'timeout'])
          if (config.hasFeature(name)) name: {'active': false},
        ...on,
      }
    };

// The context of an operation's request over the client's own transport, once
// its answer is read.
Future<dynamic> _asked(ProjectNameSDK client, String url,
    [String method = 'GET']) async {
  final utility = client.utility();
  final ctx = utility.makeContext(<String, dynamic>{
    'opname': 'load',
    'entity': _FakeEnt([]),
  }, client.rootctx);
  ctx.point = Point({
    'response': {'kind': 'json'}
  });
  ctx.spec = Spec({'method': method, 'base': url, 'path': 'a'});
  await utility.makeRequest(ctx);
  await utility.makeResponse(ctx);
  return ctx;
}

Map<String, dynamic> _cached() => {
      'feature': {
        'cache': {'active': true, 'ttl': 60000}
      }
    };

BaseFeature _feat(String name, [Map<String, dynamic>? opts]) {
  final f = BaseFeature();
  f.name = name;
  if (null != opts) {
    f.options = opts;
  }
  return f;
}

const allow = {
  'op': ['load', 'list', 'create', 'update', 'remove'],
  'method': ['GET', 'PUT', 'POST', 'PATCH', 'DELETE']
};

void tests() {
  describe('pipeline:makePoint + makeSpec', () {
    test('makePoint rejects a disallowed operation', (t) {
      final ctx = base({
        'op': {'name': 'nope', 'points': []},
        'options': {
          'allow': {
            'op': ['load']
          }
        }
      });
      equal('point_op_allow', errcode(stdutil.makePoint(ctx)));
    });

    test('an allow list names whole operations, in any case', (t) {
      final op = {
        'name': 'load',
        'points': [
          {
            'method': 'GET',
            'parts': ['a']
          }
        ]
      };
      equal(
          'point_op_allow',
          errcode(stdutil.makePoint(base({
            'op': op,
            'options': {
              'allow': {
                'op': ['reload', 'unload']
              }
            }
          }))));
      final ctx = base({
        'op': op,
        'options': {
          'allow': {
            'op': ['list', ' LOAD']
          }
        }
      });
      equal(true, identical(stdutil.makePoint(ctx), ctx.op.points[0]));
    });

    test('an allow list entry may name an action: <entity>.<op>:<action>',
        (t) {
      final plain = {
        'method': 'GET',
        'parts': ['episode', '{id}'],
        'select': {
          'exist': ['id']
        }
      };
      final audio = {
        'method': 'GET',
        'parts': ['episode', '{id}', 'audio'],
        'select': {
          'exist': ['id'],
          r'$action': 'audio'
        }
      };
      // The index of the point reached, else the refusal's code.
      dynamic point(List<String> allowop, Map<String, dynamic> reqmatch,
          [String entity = 'episode', dynamic ent]) {
        final ctx = base({
          'op': {
            'name': 'load',
            'entity': entity,
            'input': 'match',
            'points': [plain, audio]
          },
          'options': {
            'allow': {'op': allowop}
          },
          if (null != ent) 'entity': ent,
        });
        ctx.reqmatch = reqmatch;
        ctx.match = <String, dynamic>{};
        final r = stdutil.makePoint(ctx);
        return iserr(r)
            ? errcode(r)
            : ctx.op.points.indexWhere((p) => identical(p, r));
      }

      final audiocall = <String, dynamic>{r'$action': 'audio', 'id': 'e1'};
      final plaincall = <String, dynamic>{'id': 'e1'};

      equal(1, point(['episode.load:audio'], audiocall));
      equal('point_op_allow', point(['episode.load:audio'], plaincall));
      equal('point_op_allow', point(['episode.load:video'], audiocall));

      equal(1, point(['episode.load'], audiocall));
      equal(0, point(['EPISODE.LOAD'], plaincall));
      equal('point_op_allow', point(['planet.load'], plaincall));
      equal(0, point(['episode.load'], plaincall, '', {'name': 'episode'}));

      equal(0, point(['load'], plaincall));
      equal('point_op_allow', point(['list', 'remove'], plaincall));

      equal(1, point(['*'], audiocall));
      equal('point_op_allow', point(['episode.*', '*.load'], plaincall));

      final ctx = base({
        'op': {
          'name': 'load',
          'entity': 'episode',
          'input': 'match',
          'points': [plain, audio]
        },
        'options': {
          'allow': {
            'op': ['episode.load:video']
          }
        }
      });
      ctx.reqmatch = audiocall;
      equal(
          'Operation "load:audio" not allowed by SDK option ' +
              pathOf('allow.op') +
              ' value: "episode.load:video"',
          errmsg(stdutil.makePoint(ctx)));
    });

    test('an allow list names whole methods', (t) {
      final ctx = base({
        'op': {'name': 'update', 'points': []},
        'options': {
          'allow': {
            'method': ['GET', 'PUT']
          },
          'base': 'http://x'
        }
      });
      ctx.point = Point({
        'method': 'pu',
        'parts': ['a']
      });
      equal('spec_method_allow', errcode(stdutil.makeSpec(ctx)));
    });

    test('a patch, like an update, takes the request data as its input', (t) {
      equal('data', stdutil.makeContext({'opname': 'patch'}).op.input);
      equal('data', stdutil.makeContext({'opname': 'update'}).op.input);
      equal('match', stdutil.makeContext({'opname': 'load'}).op.input);
    });

    test('makePoint rejects an operation with no endpoints', (t) {
      final ctx = base({
        'op': {'name': 'load', 'points': []},
        'options': {'allow': allow}
      });
      equal('point_no_points', errcode(stdutil.makePoint(ctx)));
    });

    test('makePoint returns the single point', (t) {
      final ctx = base({
        'op': {
          'name': 'load',
          'points': [
            {
              'method': 'GET',
              'parts': ['a']
            }
          ]
        },
        'options': {'allow': allow}
      });
      final r = stdutil.makePoint(ctx);
      equal(true, identical(r, ctx.op.points[0]));
    });

    String pointCode(List<dynamic> declared, dynamic called) {
      final ctx = base({
        'op': {
          'name': 'load',
          'points': [
            for (final action in declared)
              {
                'method': 'DELETE',
                'parts': ['items', 'all'],
                'select': null == action ? {} : {r'$action': action}
              }
          ]
        },
        'options': {'allow': allow}
      });
      ctx.reqmatch = null == called ? {} : {r'$action': called};
      final r = stdutil.makePoint(ctx);
      return iserr(r) ? errcode(r) : 'ok';
    }

    test('makePoint reaches a lone action route only with its action', (t) {
      equal('point_action_required', pointCode(['purge'], null));
      equal('ok', pointCode(['purge'], 'purge'));
      equal('point_action_invalid', pointCode(['purge'], 'other'));
    });

    test('makePoint refuses an action a lone plain route does not have', (t) {
      equal('point_action_invalid', pointCode([null], 'nope'));
      equal('ok', pointCode([null], null));
    });

    test('makePoint needs an action when every route is one', (t) {
      equal('point_action_required', pointCode(['purge', 'archive'], null));
      equal('ok', pointCode(['purge', 'archive'], 'archive'));
    });

    // The index of the point makePoint picks among `points`, after `fill`
    // sets the call's argument and the entity's state on the context.
    int pickPoint(String opname, List<Map<String, dynamic>> points,
        void Function(dynamic ctx) fill) {
      final ctx = base({
        'op': {
          'name': opname,
          'input': 'create' == opname ? 'data' : 'match',
          'points': points
        },
        'options': {'allow': allow}
      });
      ctx.match = <String, dynamic>{};
      ctx.reqmatch = <String, dynamic>{};
      ctx.data = <String, dynamic>{};
      ctx.reqdata = <String, dynamic>{};
      fill(ctx);
      final r = stdutil.makePoint(ctx);
      return ctx.op.points.indexWhere((p) => identical(p, r));
    }

    Map<String, dynamic> pt(List<String> parts,
            {List<String> params = const [],
            List<String> exist = const [],
            Map<String, dynamic>? alias,
            Map<String, String> orig = const {},
            List<List<String>> unless = const [],
            String? action}) =>
        {
          'method': 'GET',
          'parts': parts,
          'args': {
            'params': [
              for (final n in params)
                {'name': n, if (orig.containsKey(n)) 'orig': orig[n]}
            ]
          },
          'select': {
            'exist': exist,
            if (unless.isNotEmpty) 'unless': unless,
            if (null != action) r'$action': action
          },
          if (null != alias) 'alias': alias,
        };

    dynamic withParams(dynamic c, Map<String, dynamic> params) =>
        c.options = atPath(<String, dynamic>{'allow': allow, 'params': params});

    // The error makePoint answers for `points`, after `fill`.
    dynamic pointErr(List<Map<String, dynamic>> points,
        void Function(dynamic ctx) fill) {
      final ctx = base({
        'op': {'name': 'load', 'input': 'match', 'points': points},
        'options': {'allow': allow}
      });
      ctx.match = <String, dynamic>{};
      ctx.data = <String, dynamic>{};
      ctx.reqdata = <String, dynamic>{};
      fill(ctx);
      return stdutil.makePoint(ctx);
    }

    // A path parameter satisfies a point wherever param() finds its value.
    test('makePoint: a create reaches the route its match fills', (t) {
      final points = [
        pt(['pet', '{id}'], params: ['id'], exist: ['id']),
        pt(['pet'])
      ];
      equal(0, pickPoint('create', points, (c) => c.match = {'id': 101}));
      equal(0, pickPoint('create', points, (c) => c.reqmatch = {'id': 101}));
      equal(0, pickPoint('create', points, (c) => c.reqdata = {'id': 101}));
      equal(1, pickPoint('create', points, (c) {}));
    });

    test('makePoint: a create reaches the route a params default fills', (t) {
      final points = [
        pt(['pet', '{id}'],
            params: ['id'], exist: ['id'], orig: {'id': 'petId'}),
        pt(['pet'])
      ];
      equal(0, pickPoint('create', points, (c) => withParams(c, {'id': 101})));
      equal(0,
          pickPoint('create', points, (c) => withParams(c, {'petId': 101})));
      equal(1, pickPoint('create', points, (c) => withParams(c, {'other': 1})));
    });

    // A route whose placeholder the call cannot fill went out with a literal
    // `{id}` in it.
    final byid = pt(['public', 'database', '{database_id}', 'permission', '{id}'],
        exist: ['api_key', 'database_id', 'id']);
    final permanent = pt(
        ['public', 'database', '{database_id}', 'permission', 'permanent', '{msisdn}'],
        exist: ['api_key', 'database_id', 'msisdn']);

    test('makePoint: the fallback takes a route the call can fill', (t) {
      equal(
          1,
          pickPoint('load', [byid, permanent],
              (c) => c.reqmatch = {'database_id': 1, 'msisdn': 'm'}));
      equal(
          0,
          pickPoint('load', [byid, permanent],
              (c) => c.reqmatch = {'database_id': 1, 'id': 'i'}));
    });

    test('makePoint: a call that can fill no route is refused, naming what is missing',
        (t) {
      final err = pointErr(
          [byid, permanent], (c) => c.reqmatch = {'database_id': 1});
      equal('point_no_match', errcode(err));
      equal(
          'Operation "load" has no endpoint whose path parameters are all given (missing: id).',
          errmsg(err));
    });

    // The action names a declared endpoint, so the refusal is the field it
    // lacks; point_action_invalid is for an action no endpoint declares.
    test('makePoint: an unbuildable action is refused, naming what is missing',
        (t) {
      final plain = pt(['planet', '{id}'], exist: ['not_a_real_key']);
      final action = pt(['planet', '{id}', 'terraform'],
          exist: ['not_a_real_key'], action: 'terraform');
      final short = pt(['terraform'],
          exist: ['not_a_real_key'], action: 'terraform');
      final nested = pt(['systems', '{system_id}', 'planets', '{id}'],
          exist: ['not_a_real_key']);
      for (final points in [
        [plain, action],
        [nested, short]
      ]) {
        final err = pointErr(
            points, (c) => c.reqmatch = {'id': 'x', r'$action': 'terraform'});
        equal('point_no_match', errcode(err));
        equal(
            'Operation "load" action "terraform" has no endpoint whose required fields are all given (missing: not_a_real_key).',
            errmsg(err));
      }
    });

    // Only a path parameter widens: a record's other fields never steer a list.
    test('makePoint: a key that is not a path parameter is read as before',
        (t) {
      final points = [
        pt(['planet', 'search'], exist: ['q']),
        pt(['planet'])
      ];
      equal(1, pickPoint('load', points, (c) => c.data = {'q': 'held'}));
      equal(0, pickPoint('load', points, (c) => c.reqmatch = {'q': 'asked'}));
    });

    // A header every call sends must not shadow the route the call names.
    test('makePoint: the route the call names most closely wins', (t) {
      final points = [
        pt(['v2', 'users'], exist: ['lw_client']),
        pt(['v2', 'seats', '{seat_id}', 'users'],
            params: ['seat_id'], exist: ['seat_id']),
        pt(['v2', 'user_groups', '{user_group_id}', 'users'],
            params: ['user_group_id'], exist: ['user_group_id']),
      ];
      equal(
          1,
          pickPoint('load', points,
              (c) => c.reqmatch = {'seat_id': 'p1', 'lw_client': 'h1', 'page': 'v1'}));
      equal(
          2,
          pickPoint('load', points,
              (c) => c.reqmatch = {'user_group_id': 'g1', 'lw_client': 'h1'}));
      equal(0, pickPoint('load', points, (c) => c.reqmatch = {'lw_client': 'h1'}));
    });

    test('makePoint: a path parameter named under its alias counts', (t) {
      final points = [
        pt(['planet']),
        pt(['planet', '{id}'],
            params: ['id'], exist: ['id'], alias: {'id': 'planet_id'}),
      ];
      equal(1, pickPoint('load', points, (c) => c.reqmatch = {'planet_id': 'p1'}));
    });

    test('makePoint: of points named equally, the first wins', (t) {
      final one = pt(['a', '{id}'], params: ['id'], exist: ['id']);
      final two = pt(['b', '{id}'], params: ['id'], exist: ['id']);
      equal(0, pickPoint('load', [one, two], (c) => c.reqmatch = {'id': 'x'}));
      equal(0, pickPoint('load', [two, one], (c) => c.reqmatch = {'id': 'x'}));
    });

    test('makePoint: a point steps aside for one that asks for more of what the call gives',
        (t) {
      final own = pt(['payments', '{id}'], params: ['id'], exist: ['id'], unless: [
        ['kind', 'page'],
        ['type']
      ]);
      final typed = pt(['reconcile'], exist: ['id', 'type']);
      final paged = pt(['pages'], exist: ['id', 'kind', 'page']);
      for (final points in [
        [own, typed, paged],
        [paged, typed, own]
      ]) {
        String taken(Map<String, dynamic> call, [Map<String, dynamic>? held]) {
          final at = pickPoint('remove', points, (c) {
            c.reqmatch = call;
            if (null != held) c.match = held;
          });
          return -1 == at ? 'none' : points[at]['parts'][0];
        }

        equal('payments', taken({'id': 'p'}));
        equal('reconcile', taken({'id': 'p', 'type': 'invoice'}));
        equal('payments', taken({'id': 'p', 'kind': 'k'}));
        equal('pages', taken({'id': 'p', 'kind': 'k', 'page': 2}));
        equal('payments', taken({'id': 'p'}, {'id': 'p', 'type': 'invoice'}));
      }
    });

    // What the entity holds satisfies a point but does not draw the call to it.
    test('makePoint: entity state does not outrank the call', (t) {
      final points = [
        pt(['planet'], exist: ['x']),
        pt(['system', '{id}', 'planet'], params: ['id'], exist: ['id', 'x']),
      ];
      equal(
          0,
          pickPoint('load', points, (c) {
            c.reqmatch = {'x': 1};
            c.match = {'id': 's1'};
          }));
      equal(
          0,
          pickPoint('load', points, (c) {
            c.reqmatch = {'x': 1};
            withParams(c, {'id': 's2'});
          }));
      equal(1, pickPoint('load', points, (c) => c.reqmatch = {'x': 1, 'id': 's3'}));
    });

    test('makePoint short-circuits a feature-supplied point', (t) {
      final preset = {'method': 'GET'};
      final ctx = base({
        'out': {'point': preset}
      });
      equal(true, identical(preset, stdutil.makePoint(ctx)));
    });

    test('makeSpec short-circuits a feature-supplied spec', (t) {
      final preset = {'method': 'GET'};
      final ctx = base({
        'out': {'spec': preset}
      });
      equal(true, identical(preset, stdutil.makeSpec(ctx)));
    });
  });

  describe('pipeline:prepare + direct', () {
    test('prepare sends a method allow.method names, in upper case', (t) async {
      final sdk = ProjectNameSDK.test({}, atPath({
        'allow': {
          'method': ['PUT', ' get']
        }
      }));
      final fetchdef = await sdk.prepare({'path': '/a', 'method': 'get'});
      equal('GET', fetchdef['method']);
      equal('spec_method_allow',
          errcode(await sdk.prepare({'path': '/a', 'method': 'POST'})));
      equal('spec_method_allow',
          errcode(await sdk.prepare({'path': '/a', 'method': 'PU'})));
    });

    test('prepare refuses every method under an empty allow.method',
        (t) async {
      final sdk = ProjectNameSDK.test({}, atPath({
        'allow': {'method': []}
      }));
      equal('spec_method_allow',
          errcode(await sdk.prepare({'path': '/a', 'method': 'get'})));
    });

    // The maps holding allow.method and allow.op, where the model puts them.
    Map<String, dynamic> allowAs(dynamic val) {
      final opts = <String, dynamic>{};
      for (final id in ['allow.method', 'allow.op']) {
        final keys = pathOf(id).split('.')..removeLast();
        if (keys.isNotEmpty) {
          vs.setpath(opts, keys, val);
        }
      }
      return opts;
    }

    // A null allow takes the defaults. A null list is read as the spec reads
    // it, an empty list, and permits nothing.
    test('a null allow takes the default, and a null list permits nothing',
        (t) async {
      final methods = OPTION['allow.method']!.dflt;
      final ops = OPTION['allow.op']!.dflt;
      final whole = ProjectNameSDK.test({}, allowAs(null));
      deepEqual(methods, vs.getpath(whole.options(), pathOf('allow.method')));
      deepEqual(ops, vs.getpath(whole.options(), pathOf('allow.op')));
      equal('POST',
          (await whole.prepare({'path': '/a', 'method': 'post'}))['method']);
      equal('spec_method_allow',
          errcode(await whole.prepare({'path': '/a', 'method': 'HEAD'})));

      final nomethod = ProjectNameSDK.test({}, atPath({
        'allow': {'method': null}
      }));
      deepEqual([], vs.getpath(nomethod.options(), pathOf('allow.method')));
      deepEqual(ops, vs.getpath(nomethod.options(), pathOf('allow.op')));
      equal('spec_method_allow',
          errcode(await nomethod.prepare({'path': '/a', 'method': 'get'})));

      final noop = ProjectNameSDK.test({}, atPath({
        'allow': {'op': null}
      }));
      deepEqual([], vs.getpath(noop.options(), pathOf('allow.op')));
      final res = await noop.direct({'path': '/a'});
      equal(false, res['ok']);
      ok(res['err'].toString().endsWith('direct: operation not allowed by SDK option ' +
          pathOf('allow.op') + ' value: ""'), '${res['err']}');
    });

    test('a list the allow option omits takes the default', (t) async {
      final methods = OPTION['allow.method']!.dflt;
      final ops = OPTION['allow.op']!.dflt;
      final sdk = ProjectNameSDK.test({}, allowAs(<String, dynamic>{}));
      deepEqual(methods, vs.getpath(sdk.options(), pathOf('allow.method')));
      deepEqual(ops, vs.getpath(sdk.options(), pathOf('allow.op')));
      equal('spec_method_allow',
          errcode(await sdk.prepare({'path': '/a', 'method': 'HEAD'})));

      // The caller's allow replaces a config allow that is null or not a map.
      final at = pathOf('allow.op').split('.');
      dynamic over(dynamic cfgallow, dynamic allow) =>
          stdutil.makeOptions(stdutil.makeContext({
            'utility': stdutil,
            'options': mocked({'allow': allow}),
            'config': {
              'options': at.reversed.skip(1).fold(cfgallow,
                  (inner, key) => <String, dynamic>{key: inner})
            },
          }));
      for (final cfgallow in <dynamic>['x', null]) {
        final opts = over(cfgallow, {
          'op': ['load']
        });
        deepEqual(methods, vs.getpath(opts, pathOf('allow.method')));
        deepEqual(['load'], vs.getpath(opts, pathOf('allow.op')));
      }
      deepEqual(
          ops,
          vs.getpath(
              over('x', {
                'method': ['GET']
              }),
              pathOf('allow.op')));
    });

    test('one options map builds two clients, each over its own model', (t) {
      Map<String, dynamic> literal() => {
            'base': 'http://api.test',
            'auth': <String, dynamic>{'active': false},
            'allow': <String, dynamic>{
              'op': ['create', 'load', 'list']
            },
            'headers': <String, dynamic>{'x-caller': 'c1'},
            'params': <String, dynamic>{'widget_id': 'c1'},
          };
      // The constructor reads the generated config, so a client over the
      // model narrowed to GET is the makeOptions it runs, given that model.
      final cfgopts = vs.clone(config.options);
      vs.setpath(cfgopts, pathOf('allow.method'), ['GET']);
      dynamic getOnly(dynamic options) =>
          stdutil.makeOptions(stdutil.makeContext({
            'utility': stdutil,
            'options': options,
            'config': {...config.toMap(), 'options': cfgopts},
          }));
      final model = vs.clone(config.options);
      final shared = live(literal());
      ProjectNameSDK(shared);
      deepEqual(live(literal()), shared,
          'the first client changed the options map');
      deepEqual(model, config.options, 'the first client changed the model');
      final second = getOnly(shared);
      deepEqual(getOnly(live(literal())), second, 'the second client');
      deepEqual(['GET'], vs.getpath(second, pathOf('allow.method')));
    });

    test('direct is refused by a list that names only indirect', (t) async {
      final sdk = ProjectNameSDK.test({}, atPath({
        'allow': {
          'op': ['indirect', 'reload']
        }
      }));
      final res = await sdk.direct({'path': '/a'});
      equal(false, res['ok']);
      ok(
          res['err'].toString().endsWith('not allowed by SDK option ' +
              pathOf('allow.op') + ' value: "indirect,reload"'),
          '${res['err']}');
    });

    test('direct answers a method allow.method refuses with a result map',
        (t) async {
      final sdk = ProjectNameSDK.test({}, atPath({
        'allow': {
          'method': ['GET']
        }
      }));
      final res = await sdk.direct({'path': '/a', 'method': 'POST'});
      equal(false, res['ok']);
      equal('spec_method_allow', errcode(res['err']));
    });

    test('the params option fills a direct path placeholder the call does not',
        (t) async {
      final sdk = ProjectNameSDK.test({}, atPath({
        'base': 'http://api.test',
        'params': {'zz_id': 'z1'}
      }));
      final filled = await sdk.prepare({'path': '/zz/{zz_id}/item'});
      ok(filled['url'].toString().contains('/zz/z1/item'), '${filled['url']}');
      final given = await sdk.prepare({
        'path': '/zz/{zz_id}/item',
        'params': {'zz_id': 'z2'}
      });
      ok(given['url'].toString().contains('/zz/z2/item'), '${given['url']}');
      equal('url_param_missing',
          errcode(await sdk.prepare({'path': '/zz/{zz_other}/item'})));
    });

    test('a direct placeholder takes the params option under a model name for it',
        (t) {
      final ctx = base({
        'config': {
          'entity': {
            'pet': {
              'op': {
                'load': {
                  'points': [
                    {
                      'args': {
                        'params': [
                          {'name': 'pet_id', 'orig': 'petId'},
                          {'name': 'id', 'orig': 'petId'},
                        ]
                      }
                    }
                  ]
                }
              }
            }
          }
        },
      });
      dynamic fill(Map<String, dynamic> params, [dynamic given]) {
        ctx.options = atPath(<String, dynamic>{'params': params});
        return directParams(ctx, '/pet/{petId}', given);
      }

      deepEqual({'petId': 'p1'}, fill({'pet_id': 'p2', 'id': 'p1'}));
      deepEqual({'petId': 'p2'}, fill({'pet_id': 'p2'}));
      deepEqual({'petId': 'p3'}, fill({'petId': 'p3'}));
      deepEqual({'petId': 'mine'}, fill({'id': 'p1'}, {'petId': 'mine'}));
      deepEqual(<String, dynamic>{}, fill({'other': 'p4'}));
    });

    test('direct reports a body the transport marks as not JSON', (t) async {
      // The value is a credential where the SDK takes one, else a value to clean.
      final keys = credential('NONJSON-SECRET-7f2c');
      final given = <String, dynamic>{
        'base': 'http://nonjson.test',
        ...(keys.isEmpty
            ? {
                'clean': {
                  'values': ['NONJSON-SECRET-7f2c']
                }
              }
            : keys),
        'headers': {'user-agent': 'Probe/1.0'},
        'system': {
          'fetch': (dynamic url, dynamic fetchdef) => {
                'status': 200,
                'statusText': 'OK',
                'headers': {'content-type': 'text/html'},
                'body': '<html>key NONJSON-SECRET-7f2c ' + 'x' * 300 + '</html>',
                'json': () => null,
                'unreadable': true,
              }
        }
      };
      for (final name in config.credential) {
        place(given, homeOf('$name'), 'NONJSON-SECRET-7f2c');
      }
      final opts = unsigned(live(given));
      if (null == opts) {
        t.skip(UNKEYED);
        return;
      }
      final sdk = ProjectNameSDK(opts);
      final res = await sdk.direct({'path': '/a'});
      equal(false, res['ok']);
      equal('response_content_type', errcode(res['err']));
      equal(200, res['err'].status);
      final String msg = res['err'].message;
      ok(msg.contains('expected JSON, got text/html (HTTP 200, '
          'content-type text/html, user-agent Probe/1.0, body: <html>key '));
      ok(!msg.contains('NONJSON-SECRET-7f2c'));
      ok(msg.endsWith('...)'));
    });
  });

  describe('pipeline:makeResponse', () {
    test('guards missing spec / response / result', (t) async {
      equal(
          'response_no_spec',
          errcode(await stdutil.makeResponse(
              base({'spec': null, 'response': {}, 'result': {}}))));
      equal(
          'response_no_response',
          errcode(await stdutil.makeResponse(
              base({'spec': {}, 'response': null, 'result': {}}))));
      equal(
          'response_no_result',
          errcode(await stdutil.makeResponse(
              base({'spec': {}, 'response': {}, 'result': null}))));
    });

    test('a 4xx response sets result.err and copies headers', (t) async {
      final ctx = base({
        'spec': {'step': 's'},
        'response': resp(404, null, {'x-a': '1'}),
        'result': {'ok': false}
      });
      await stdutil.makeResponse(ctx);
      ok(null != ctx.result.err);
      equal(404, ctx.result.status);
      equal('1', ctx.result.headers['x-a']);
    });

    test('a 2xx response parses the body and marks ok', (t) async {
      final ctx = base({
        'spec': {'step': 's'},
        'response': resp(200, {'v': 1}),
        'result': {'ok': false}
      });
      await stdutil.makeResponse(ctx);
      equal(true, ctx.result.ok);
      deepEqual(ctx.result.body, {'v': 1});
    });

    test('records to ctrl.explain when explain is on', (t) async {
      final ctx = base({
        'ctrl': {'explain': {}},
        'spec': {'step': 's'},
        'response': resp(200, {'v': 2}),
        'result': {'ok': false}
      });
      await stdutil.makeResponse(ctx);
      ok(null != ctx.ctrl['explain']['result']);
    });

    test('a body marked as not JSON is named by its label', (t) async {
      Future<dynamic> run(int status, String? type, String body) async {
        final r = resp(status, null,
            null == type ? null : <String, dynamic>{'content-type': type});
        r['body'] = body;
        r['unreadable'] = true;
        final ctx = base({
          'spec': {
            'step': 's',
            'headers': {'user-agent': 'Probe/1.0'}
          },
          'response': r,
          'result': {'ok': false}
        });
        await stdutil.makeResponse(ctx);
        return ctx.result.err;
      }

      final bad = await run(200, 'application/json', '{"a": ');
      equal('response_json_invalid', bad.code);
      ok(bad.message.contains('body is not valid JSON (HTTP 200, '
          'content-type application/json, user-agent Probe/1.0, body: {"a":)'));
      final untyped = await run(200, null, 'not json');
      equal('response_json_invalid', untyped.code);
      ok(untyped.message.contains('content-type none'));
      final html = await run(200, 'text/html', '<p>\n  challenge </p>');
      equal('response_content_type', html.code);
      ok(html.message.contains('expected JSON, got text/html'));
      ok(html.message.contains('body: <p> challenge </p>)'));
      final failed = await run(503, 'text/html', '<p>down</p>');
      equal('request_status', failed.code);
      ok(failed.message.contains('request: 503: ERR (HTTP 503, '
          'content-type text/html, user-agent Probe/1.0, body: <p>down</p>)'));
    });

    test('an answer of bytes is named by its type, and its body is never quoted',
        (t) async {
      // The first bytes of a PNG, which are not UTF-8.
      final png = [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A];
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      server.listen((req) async {
        req.response.headers.contentType = ContentType('image', 'png');
        req.response.add(png);
        await req.response.close();
      });
      final url = 'http://127.0.0.1:${server.port}';
      try {
        final ctx = base({
          'spec': {'step': 's'},
          'response': await _fetchAsEntity(_live(url), url + '/image'),
          'result': {'ok': false},
        });
        await stdutil.makeResponse(ctx);
        final err = ctx.result.err;
        equal('response_content_type', err.code);
        ok(err.message.contains('expected JSON, got image/png'), err.message);
        ok(!err.message.contains('body:'), err.message);
      } finally {
        await server.close(force: true);
      }

      // A response the model marks as bytes, whatever type it declares.
      final r = resp(502, null, <String, dynamic>{'content-type': 'text/plain'});
      r['body'] = 'GIF89a';
      r['unreadable'] = true;
      final marked = base({
        'spec': {'step': 's'},
        'response': r,
        'result': {'ok': false},
      });
      marked.point = Point({
        'response': {'binary': true}
      });
      await stdutil.makeResponse(marked);
      equal('request_status', marked.result.err.code);
      ok(!marked.result.err.message.contains('GIF89a'), marked.result.err.message);
    });

    test('a body-parse exception is captured on result.err', (t) async {
      final throwing = resp(200, null);
      throwing['json'] = () => throw StateError('bad json');
      final ctx = base({
        'spec': {'step': 's'},
        'response': throwing,
        'result': {'ok': false}
      });
      await stdutil.makeResponse(ctx);
      ok(null != ctx.result.err);
    });

    test('short-circuits when a feature already supplied the response',
        (t) async {
      final preset = resp(299);
      final ctx = base({
        'out': {'response': preset},
        'spec': {},
        'response': {},
        'result': {}
      });
      equal(true, identical(preset, await stdutil.makeResponse(ctx)));
    });
  });

  // A transport may answer with its `json` alone.
  describe('pipeline:an answer and its body', () {
    const item = {'id': 'mock01'};
    const none = [true, null, ''];
    dynamic bad() => throw FormatException('no json');
    dynamic cut() => throw HttpException('terminated');

    // What two operations and two raw requests make of an answer, and how often
    // its json was called.
    Future<List<dynamic>> read(Map<String, dynamic> more,
        dynamic Function() json, bool cached) async {
      var calls = 0;
      final client = _live('http://h', {
        'system': {
          'fetch': (dynamic _url, dynamic _init) => <String, dynamic>{
                'status': 200,
                'statusText': 'OK',
                'headers': <String, dynamic>{},
                'json': () async {
                  calls++;
                  return json();
                },
                ...more,
              }
        },
        ..._bare({if (cached) 'cache': {'active': true, 'ttl': 10000}}),
      });
      final seen = <dynamic>[];
      for (var n = 0; n < 2; n++) {
        final ctx = await _asked(client, 'http://h');
        seen.add([ctx.result.ok, ctx.result.body, errcode(ctx.result.err)]);
      }
      for (var n = 0; n < 2; n++) {
        final res = await client.direct({'path': 'b'});
        equal(more['status'] ?? 200, res['status']);
        seen.add([res['ok'], res['data'], errcode(res['err'])]);
      }
      return [seen, calls];
    }

    // Each answer, its json, what a request makes of it, and the calls of json
    // without the cache and with it.
    final cases = <(String, Map<String, dynamic>, dynamic Function(), List<dynamic>, int, int)>[
      ('one that names no body is read by its json', {}, () => item,
        [true, item, ''], 4, 2),
      ('a null body is no content', {'body': null}, () => item, none, 0, 0),
      ('a 204 that names no body has no content', {'status': 204}, () => item,
        none, 0, 0),
      ('nor has an answer of no length',
        {'headers': <String, dynamic>{'Content-Length': 0}}, () => item, none, 0, 0),
      ('a json that finds no JSON is an error', {}, bad,
        [false, null, 'response_json_invalid'], 4, 4),
      ('a json that fails to read its body', {}, cut,
        [false, null, 'response_body_read'], 4, 4),
      ('an HTTP failure stays the error', {'status': 500}, bad,
        [false, null, 'request_status'], 4, 4),
      ('an HTTP failure whose body is cut off', {'status': 500}, cut,
        [false, null, 'request_status'], 4, 4),
      ('an HTTP failure that names a body', {'status': 500, 'body': 'x'}, bad,
        [false, null, 'request_status'], 4, 4),
    ];
    for (final (name, more, json, want, calls, cached) in cases) {
      test(name, (t) async {
        deepEqual([[want, want, want, want], calls], await read(more, json, false));
      });
      if (config.hasFeature('cache')) {
        test('$name, with the cache', (t) async {
          deepEqual(
              [[want, want, want, want], cached], await read(more, json, true));
        });
      }
    }

    test('a body that could not be read names the kind of failure, and holds it',
        (t) async {
      final client = _live('http://h', {
        'system': {
          'fetch': (dynamic _url, dynamic _init) => <String, dynamic>{
                'status': 200,
                'headers': <String, dynamic>{'content-type': 'application/json'},
                'json': cut,
              }
        },
        ..._bare(),
      });
      final op = (await _asked(client, 'http://h')).result.err;
      final raw = (await client.direct({'path': 'b'}))['err'];
      for (final err in [op, raw]) {
        ok(
            err.message.contains('response: body could not be read (HttpException) '
                '(HTTP 200, content-type application/json)'),
            err.message);
        ok(err.cause is HttpException, '${err.cause}');
        ok(!jsonEncode(err).contains('terminated'), 'its record quotes the failure');
      }
    });

    test('an error the SDK coded itself stands', (t) async {
      final client = _live('http://h', {
        'system': {
          'fetch': (dynamic _url, dynamic _init) => <String, dynamic>{
                'status': 200,
                'json': () => throw ProjectNameError('own', 'its own'),
              }
        },
        ..._bare(),
      });
      equal('own', errcode((await _asked(client, 'http://h')).result.err));
      equal('own', errcode((await client.direct({'path': 'b'}))['err']));
    });
  });

  // A server that answers with an event stream where the model gives JSON.
  describe('pipeline:event stream', () {
    const type = 'text/event-stream';
    const text = 'event: ping\ndata: {"id": "e1"}\n\ndata: [DONE]\n\n';

    // As a transport that reads JSON itself marks the text, or as a caller's
    // own raises on it.
    Map<String, dynamic> reply(String? body,
        {String kind = type, int status = 200, bool marks = false}) {
      dynamic parsed() => jsonDecode(body ?? '');
      var unreadable = false;
      if (marks && null != body) {
        try {
          parsed();
        } on FormatException {
          unreadable = '' != body;
        }
      }
      return {
        'status': status,
        'statusText': status < 400 ? 'OK' : 'ERR',
        'headers': <String, dynamic>{'content-type': kind},
        'body': body,
        'json': marks && (unreadable || '' == body) ? () => null : parsed,
        if (marks) 'unreadable': unreadable,
      };
    }

    Future<dynamic> ran(String opname, dynamic res,
        [Map<String, dynamic>? over]) async {
      final ctx = base({
        'op': {'name': opname, 'entity': 'x'},
        'utility': utilWith((c, u, f) async => res),
        'entity': _FakeEnt([]),
        'spec': {'method': 'POST', 'headers': {}, 'base': 'http://h', 'path': 'thing'},
        ...?over,
      });
      ctx.point = Point({
        'response': {'kind': 'json', 'media': 'application/json'},
        'transform': {'res': '`body.item`'},
      });
      await stdutil.makeRequest(ctx);
      await stdutil.makeResponse(ctx);
      stdutil.makeResult(ctx);
      return ctx;
    }

    test('its text is the record, which no response transform reads', (t) async {
      for (final opname in ['load', 'create', 'update', 'patch', 'remove']) {
        for (final marks in [false, true]) {
          final result = (await ran(opname, reply(text, marks: marks))).result;
          deepEqual([null, true, {r'$body': text}],
              [result.err, result.ok, result.resdata], '$opname $marks');
        }
      }
    });

    test('only a failure at its JSON leaves the text', (t) async {
      for (final (raised, code) in <(Object, String)>[
        (FormatException('no json'), ''),
        (HttpException('reset'), 'response_body_read'),
        (ProjectNameError('own', 'its own'), 'own'),
      ]) {
        final res = {...reply(text), 'json': () => throw raised};
        final raw = await _live('http://h', {
          'system': {'fetch': (dynamic _url, dynamic _init) => res},
          ..._bare(),
        }).direct({'path': 'thing'});
        deepEqual([code, code],
            [errcode((await ran('load', res)).result.err), errcode(raw['err'])]);
      }
    });

    test('its type counts in any case, and with parameters', (t) async {
      for (final kind in [
        'text/event-stream; charset=utf-8',
        'TEXT/Event-Stream',
        'text/event-stream;x=y'
      ]) {
        deepEqual({r'$body': text},
            (await ran('create', reply(text, kind: kind))).result.resdata, kind);
      }
    });

    test('an empty one is an empty text, and a 204 has none', (t) async {
      for (final marks in [false, true]) {
        deepEqual({r'$body': ''},
            (await ran('load', reply('', marks: marks))).result.resdata, '$marks');
      }
      final none = (await ran('load', reply(null, status: 204))).result;
      deepEqual([null, true, null], [none.err, none.ok, none.resdata]);
    });

    test('a body that is one JSON value is its record, not a text', (t) async {
      for (final marks in [false, true]) {
        deepEqual(
            {'id': 'e1'},
            (await ran('load', reply('{"item": {"id": "e1"}}', marks: marks)))
                .result
                .resdata);
      }
    });

    test('a list, another type and a failed status keep their errors', (t) async {
      for (final marks in [false, true]) {
        for (final (opname, kind) in [
          ('list', type),
          ('load', 'text/html'),
          ('load', 'text/plain')
        ]) {
          equal(
              'response_content_type',
              errcode((await ran(opname, reply(text, kind: kind, marks: marks)))
                  .result
                  .err),
              '$opname $kind $marks');
        }
        final refused =
            (await ran('load', reply(text, status: 401, marks: marks))).result.err;
        equal('request_status', refused.code);
        ok(refused.message.contains('body: event: ping'), refused.message);
      }
    });

    test('it is held to limit.buffer', (t) async {
      final options = {
        'limit': {'buffer': 64}
      };
      final held = await ran('load', reply('x' * 64), {'options': options});
      equal(64, held.result.resdata[r'$body'].length);
      // Three bytes each as UTF-8.
      for (final long in ['x' * 65, '\u20AC' * 22]) {
        final err = (await ran('load', reply(long), {'options': options})).result.err;
        equal('response_too_large', errcode(err));
        ok(
            err.message.contains(
                'body is longer than ${pathOf('limit.buffer')} (64 bytes)'),
            err.message);
      }
    });

    test('a cleaned copy masks a secret in it', (t) async {
      const secret = 'PIPELINE-STREAM-a1b2c3d4e5f6';
      final ctx = await ran('load', reply('data: $secret\n\n'));
      ctx.cleancfg = makeCleanConfig({'mask': '[redacted]'});
      stdutil.cleanAdd(ctx, secret);
      equal('data: [redacted]\n\n',
          stdutil.clean(ctx, ctx.result)['body'][r'$body']);
    });

    test('direct answers its text as the data', (t) async {
      Future<dynamic> direct(dynamic res) => _live('http://h', {
            'system': {'fetch': (dynamic _url, dynamic _init) => res},
            ..._bare(),
          }).direct({
            'method': 'POST',
            'path': 'thing',
            'body': {'stream': true}
          });
      for (final marks in [false, true]) {
        for (final whole in [text, '']) {
          final res = await direct(
              reply(whole, kind: '$type; charset=utf-8', marks: marks));
          deepEqual([null, true, whole, whole],
              [res['err'], res['ok'], res['data'], res['text']], '$marks');
        }
        deepEqual({'id': 'e1'},
            (await direct(reply('{"id": "e1"}', marks: marks)))['data']);
        equal(
            'response_content_type',
            errcode((await direct(reply(text, kind: 'text/html', marks: marks)))[
                'err']));
        final refused = await direct(reply(text, status: 401, marks: marks));
        deepEqual(
            [false, 'request_status'], [refused['ok'], errcode(refused['err'])]);
      }
    });
  });

  describe('pipeline:makeResult', () {
    test('guards missing spec / result', (t) {
      equal('result_no_spec',
          errcode(stdutil.makeResult(base({'spec': null, 'result': {}}))));
      equal('result_no_result',
          errcode(stdutil.makeResult(base({'spec': {}, 'result': null}))));
    });

    test('list op wraps resdata into entity instances', (t) {
      final made = [];
      final ctx = base({
        'op': {'name': 'list', 'entity': 'x'},
        'entity': _FakeEnt(made),
        'spec': {'step': 's'},
        'result': {
          'resdata': [
            {'a': 1},
            {'a': 2}
          ]
        },
      });
      final r = stdutil.makeResult(ctx);
      equal(2, r.resdata.length);
      equal(2, made.length);
    });

    test('an empty list yields an empty resdata array', (t) {
      final ctx = base({
        'op': {'name': 'list', 'entity': 'x'},
        'entity': _FakeEnt([]),
        'spec': {'step': 's'},
        'result': {'resdata': []},
      });
      final r = stdutil.makeResult(ctx);
      deepEqual(r.resdata, []);
    });

    test('short-circuits on a preset result', (t) {
      final preset = {'ok': true};
      equal(
          true,
          identical(
              preset,
              stdutil.makeResult(base({
                'out': {'result': preset},
                'spec': {},
                'result': {}
              }))));
    });
  });

  describe('pipeline:makeUrl', () {
    dynamic asked(String path,
        [Map<String, dynamic> query = const {},
        Map<String, dynamic> at = const {}]) {
      final ctx = base({
        'result': <String, dynamic>{},
        'spec': {
          'base': 'http://h',
          'path': path,
          'params': {'id': 'u1', 'author_id': 'a1'},
          'query': query,
          'authquery': ['api_key'],
          ...at,
        },
      });
      final url = stdutil.makeUrl(ctx);
      final Map match = ctx.result.resmatch ?? {};
      ok(!match.containsKey('api_key'), '$path: $match');
      return url;
    }

    test('the parameters follow the query a path holds, and its fragment ends the URL',
        (t) {
      const size = <String, dynamic>{'size': 5};
      for (final (path, query, url) in [
        ('/x?page=2', const <String, dynamic>{}, '/x?page=2'),
        ('/x?page=2', size, '/x?page=2&size=5'),
        ('/x?page=2&', size, '/x?page=2&size=5'),
        ('/x?page=2', {'api_key': 'KEY01'}, '/x?page=2&api_key=KEY01'),
        ('/x?page=2#top', size, '/x?page=2&size=5#top'),
        ('/x#top', size, '/x?size=5#top'),
        ('/x?', size, '/x?size=5'),
        ('/x/?next=https://a/b', const <String, dynamic>{}, '/x/?next=https://a/b'),
        ('/x/{id}?user={id}', const <String, dynamic>{}, '/x/u1?user=u1'),
        ('?page=2', const <String, dynamic>{}, '/?page=2'),
        ('', size, '/?size=5'),
      ]) {
        equal('http://h' + url, asked(path, query), path);
      }
      equal('http://h/v1/x/?page=2', asked('/x/?page=2', {}, {'prefix': '/v1/'}));
      equal('https://api.test/v1?page=2',
          asked('?page=2', {}, {'base': 'https://api.test/v1'}));
    });

    test('a parameter is filled at every place the route names it', (t) {
      equal('http://h/authors/a1/books/a1',
          asked('/authors/{author_id}/books/{author_id}'));
    });

    test('a query or a fragment with no value for its parameter is refused', (t) {
      for (final path in ['/x?user={name}', '/x#{name}']) {
        equal('url_param_missing', errcode(asked(path)), path);
      }
    });

    test('a whole . or .. is refused only where the route holds the parameter', (t) {
      for (final id in ['.', '..']) {
        final given = {'params': {'id': id}};
        equal('http://h/graphql', asked('/graphql', {}, given));
        equal('http://h/x?q=$id', asked('/x?q={id}', {}, given));
        equal('url_param_invalid', errcode(asked('/x/{id}', {}, given)), id);
      }
    });

    test('a list or a map in a path goes out in the simple style, and an empty one fills nothing',
        (t) {
      for (final (id, route) in <(dynamic, String)>[
        (['a', 'b c'], 'a,b%20c'),
        ([1, null, true], '1,true'),
        ({'r': 1, 'g': true, 'n': null}, 'g,true,r,1'),
        ('a,b', 'a%2Cb'),
        (5.0, '5'),
      ]) {
        equal('http://h/x/' + route, asked('/x/{id}', {}, {'params': {'id': id}}),
            '$id');
      }
      for (final id in [[], {}, [null]]) {
        equal('url_param_missing',
            errcode(asked('/x/{id}', {}, {'params': {'id': id}})), '$id');
      }
      equal('url_param_invalid',
          errcode(asked('/x/{id}', {}, {'params': {'id': ['..']}})));
    });

    test('a null in a list or a map of the query goes out empty, and a null alone is not sent',
        (t) {
      equal('http://h/x?a=1&b=&q=a&q=&q=b', asked('/x', {
        'm': {'a': 1, 'b': null},
        'q': ['a', null, 'b'],
        'z': null,
      }));
    });
  });

  describe('pipeline:makeRequest', () {
    test('guards a missing spec', (t) async {
      equal('request_no_spec',
          errcode(await stdutil.makeRequest(base({'spec': null}))));
    });

    test('a null transport result becomes a response error', (t) async {
      final ctx = base({
        'utility': utilWith((c, u, f) async => null),
        'spec': {'step': 's', 'method': 'GET', 'headers': {}}
      });
      final r = await stdutil.makeRequest(ctx);
      ok(null != r.err);
    });

    test('an Error transport result is carried on the response', (t) async {
      final boom = ProjectNameError('boom', 'boom', null);
      final ctx = base({
        'utility': utilWith((c, u, f) async => boom),
        'spec': {'step': 's', 'method': 'GET', 'headers': {}}
      });
      final r = await stdutil.makeRequest(ctx);
      equal(true, identical(boom, r.err));
    });

    test('a normal transport response is wrapped', (t) async {
      final ctx = base({
        'utility': utilWith((c, u, f) async => resp(200, {'a': 1})),
        'spec': {'step': 's', 'method': 'GET', 'headers': {}}
      });
      final r = await stdutil.makeRequest(ctx);
      equal(200, r.status);
    });

    test('records the fetchdef to ctrl.explain', (t) async {
      final ctx = base({
        'ctrl': {'explain': {}},
        'utility': utilWith((c, u, f) async => resp(200, {})),
        'spec': {'step': 's', 'method': 'GET', 'headers': {}},
      });
      await stdutil.makeRequest(ctx);
      ok(null != ctx.ctrl['explain']['fetchdef']);
    });

    test('a stream reaches the transport as the bytes it holds', (t) async {
      dynamic sent;
      final ctx = base({
        'utility': utilWith((c, u, f) async {
          sent = f['body'];
          return resp(200, {});
        }),
        'spec': {
          'step': 's',
          'method': 'POST',
          'headers': {},
          'body': Stream<List<int>>.fromIterable([[1, 2], [3]]),
        },
      });
      await stdutil.makeRequest(ctx);
      ok(sent is Uint8List, '$sent');
      deepEqual([1, 2, 3], sent);
    });

    test('a fetchdef error surfaces as a response error', (t) async {
      final u = Utility();
      u.makeFetchDef = (dynamic c) => ProjectNameError('fetchdef_boom', 'boom', null);
      final ctx = base({
        'utility': u,
        'spec': {'step': 's', 'method': 'GET', 'headers': {}}
      });
      final r = await stdutil.makeRequest(ctx);
      ok(null != r.err);
    });

    test('short-circuits a feature-supplied request', (t) async {
      final preset = resp(201);
      equal(
          true,
          identical(
              preset,
              await stdutil.makeRequest(base({
                'out': {'request': preset},
                'spec': {}
              }))));
    });
  });

  describe('pipeline:makeFetchDef', () {
    test('guards a missing spec', (t) {
      equal('fetchdef_no_spec',
          errcode(stdutil.makeFetchDef(base({'spec': null}))));
    });

    test('serialises an object body to JSON and inits a missing result', (t) {
      final ctx = base({
        'result': null,
        'spec': {
          'step': 's',
          'method': 'POST',
          'headers': {},
          'base': 'http://h',
          'prefix': '',
          'suffix': '',
          'parts': ['a'],
          'path': 'a',
          'body': {'x': 1}
        },
      });
      final fd = stdutil.makeFetchDef(ctx);
      ok(fd['body'] is String);
      ok(fd['url'].toString().contains('http://h'));
      ok(null != ctx.result); // result was lazily created
    });

    test('bytes go out as they are, and a list of numbers as JSON unless the request is raw',
        (t) {
      dynamic sent(dynamic body, [Map<String, dynamic>? point]) {
        final ctx = base({
          'spec': {
            'step': 's',
            'method': 'POST',
            'headers': {},
            'base': 'http://h',
            'prefix': '',
            'suffix': '',
            'parts': ['a'],
            'path': 'a',
            'body': body,
          },
        });
        ctx.point = point;
        return stdutil.makeFetchDef(ctx)['body'];
      }

      final raw = <String, dynamic>{
        'body': {'kind': 'raw', 'media': 'image/png', 'binary': true},
      };
      final numbers = <int>[1, 2];
      final bytes = Uint8List.fromList(numbers);
      ok(identical(bytes, sent(bytes)));
      ok(identical(bytes, sent(bytes, raw)));
      ok(identical(numbers, sent(numbers, raw)));
      equal('[1,2]', sent(numbers));
    });

    test('a map that goes out for bytes is described in a copy, by the text sent',
        (t) {
      final body = <String, dynamic>{
        'page': 'the text',
        'count': BigInt.parse('18446744073709551615'),
      };
      const text = '{"page":"the text","count":18446744073709551615}';
      final ctx = base({
        'spec': {
          'method': 'POST',
          'headers': {},
          'base': 'http://h',
          'path': 'a',
          'body': body,
        },
      });
      ctx.reqdata = <String, dynamic>{r'$body': body};
      ctx.point = <String, dynamic>{
        'body': {'kind': 'raw', 'media': 'image/png', 'binary': true},
      };
      final fetchdef = stdutil.makeFetchDef(ctx);
      equal(text, fetchdef['body']);
      deepEqual({r'binary$': 'bytes', 'size': text.length, 'type': 'image/png'},
          stdutil.clean(ctx, fetchdef)['body']);
    });

    // The headers a request goes out with: the call's own, or else the client's.
    dynamic sent(String method, {dynamic body, Map<String, dynamic>? call}) =>
        stdutil.makeFetchDef(base({
          'ctrl': {'headers': call},
          'spec': {
            'base': 'http://h',
            'path': 'a',
            'method': method,
            'body': body,
            'headers': {...?call, if (null == call) 'content-type': 'application/json'},
          },
        }))['headers'];

    const writes = ['POST', 'PUT', 'PATCH', 'DELETE'];

    test('a write or a DELETE without a body states no content type', (t) {
      for (final method in writes) {
        deepEqual({}, sent(method), method);
      }
    });

    test('a write or a DELETE without a body keeps the content type its call passes',
        (t) {
      for (final method in writes) {
        deepEqual({'Content-Type': 'text/plain'},
            sent(method, call: {'Content-Type': 'text/plain'}), method);
      }
    });

    test('a body keeps that of the client, as a GET or a HEAD does without one',
        (t) {
      for (final method in writes) {
        deepEqual({'content-type': 'application/json'},
            sent(method, body: {'x': 1}), method);
      }
      deepEqual({'content-type': 'application/json'}, sent('GET'));
      deepEqual({'content-type': 'application/json'}, sent('HEAD'));
    });
  });

  describe('pipeline:makeError + done', () {
    test('done returns resdata on success', (t) {
      equal(
          42,
          stdutil.done(base({
            'result': {'ok': true, 'resdata': 42}
          })));
    });

    test('done throws the error when not ok', (t) {
      var threw = false;
      try {
        stdutil.done(base({
          'result': {'ok': false}
        }));
      } catch (_e) {
        threw = true;
      }
      equal(true, threw);
    });

    test('done cleans ctrl.explain on success', (t) {
      final ctx = base({
        'ctrl': {
          'explain': {
            'result': {'err': 'x'}
          }
        },
        'result': {'ok': true, 'resdata': 7}
      });
      equal(7, stdutil.done(ctx));
    });

    test('makeError returns resdata instead of throwing when ctrl.throw is false',
        (t) {
      final ctx = base({
        'ctrl': {'throw': false},
        'result': {'ok': false, 'resdata': 'fallback'}
      });
      equal('fallback', stdutil.makeError(ctx));
    });

    test('makeError records to ctrl.explain', (t) {
      final ctx = base({
        'ctrl': {'throw': false, 'explain': {}},
        'result': {'ok': false}
      });
      stdutil.makeError(ctx);
      ok(null != ctx.ctrl['explain']['err']);
    });
  });

  describe('pipeline:featureAdd ordering', () {
    _FeatClient client() =>
        _FeatClient()..features = [_feat('a'), _feat('b')];

    String names(_FeatClient c) =>
        c.features.map((f) => (f as dynamic).name).join(',');

    test('appends by default', (t) {
      final c = client();
      stdutil.featureAdd(base({'client': c}), _feat('z'));
      equal('a,b,z', names(c));
    });

    test('__before__ inserts ahead of the named feature', (t) {
      final c = client();
      stdutil.featureAdd(
          base({'client': c}), _feat('z', {'__before__': 'b'}));
      equal('a,z,b', names(c));
    });

    test('__after__ inserts behind the named feature', (t) {
      final c = client();
      stdutil.featureAdd(base({'client': c}), _feat('z', {'__after__': 'a'}));
      equal('a,z,b', names(c));
    });

    test('__replace__ swaps the named feature', (t) {
      final c = client();
      stdutil.featureAdd(
          base({'client': c}), _feat('z', {'__replace__': 'a'}));
      equal('z,b', names(c));
    });
  });

  describe('pipeline:feature order', () {
    // The config declares each feature named here, and the server the options
    // name: makeOptions refuses any other. The order is of the active ones, as
    // the constructor reads it: an option filled in names its feature too.
    dynamic resolve(dynamic feature) {
      final options = live({'feature': feature});
      final ctx = stdutil.makeContext({
        'utility': stdutil,
        'options': options,
        'config': {
          'options': {},
          'servers': [
            {
              'name': vs.getpath(options, pathOf('server.name')),
              'url': 'https://order.example.test'
            }
          ],
          'feature': {'cache': {}, 'metrics': {}, 'retry': {}, 'test': {}},
        },
      });
      final o = stdutil.makeOptions(ctx);
      final order = (option(ctx, DERIVED['featureorder']) as List)
          .where((name) => true == featureOption(ctx, '$name', 'active'));
      return {'o': atHome(o), 'order': order.join(',')};
    }

    test('map form is ordered test-first (test is the base transport)', (t) {
      final o = resolve({
        'metrics': {'active': true},
        'test': {'active': true}
      });
      equal('test,metrics', o['order']);
    });

    test('array form preserves the explicit developer-specified order', (t) {
      final resolved = resolve([
        {'name': 'metrics', 'active': true},
        {'name': 'test', 'active': true}
      ]);
      equal('metrics,test', resolved['order']);
      // the List is normalized to a map for merge/init, opts preserved
      final o = resolved['o'];
      equal(true, o['feature']['metrics']['active']);
      equal(true, o['feature']['test']['active']);
    });

    test('map form with no test orders names deterministically', (t) {
      final o = resolve({
        'retry': {'active': true},
        'cache': {'active': true}
      });
      equal('cache,retry', o['order']);
    });
  });

  describe('pipeline:makeOptions and the feature options', () {
    dynamic options(dynamic feature, Map<String, dynamic> cfgfeature) {
      final ctx = stdutil.makeContext({
        'utility': stdutil,
        'options': mocked({'feature': feature}),
        'config': {'options': {}, 'feature': cfgfeature},
      });
      final opts = stdutil.makeOptions(ctx);
      return {'opts': opts, 'ctx': ctx};
    }

    final cfgfeature = <String, dynamic>{
      'zzon': {
        'options': {'active': true, 'x': 1, 'list': [1, 2]},
        'optspec': {'sink': r'`$FUNCTION`'},
        'strict': true,
      },
      'zzoff': {
        'options': {'active': false, 'y': 1},
        'strict': true,
      },
      'zzopen': {
        'options': {'active': false},
        'strict': false,
      },
    };

    test('a feature starts from its model options, the caller\'s replacing them key by key',
        (t) {
      final o = options({
        'zzon': {'x': 2, 'list': [3]}
      }, cfgfeature)['opts'];
      deepEqual({'active': true, 'x': 2, 'list': [3]}, o['feature']['zzon']);
      equal(null, o['feature']['zzoff']);
    });

    String order(dynamic made) =>
        option(made['ctx'], DERIVED['featureorder']).join(',');

    test('a feature its model switches on is on with no caller option', (t) {
      final made = options(null, cfgfeature);
      deepEqual({'active': true, 'x': 1, 'list': [1, 2]},
          made['opts']['feature']['zzon']);
      equal('zzon', order(made));
    });

    test('a feature on by default follows the ones an array names', (t) {
      final made = options([
        {'name': 'zzoff', 'active': true}
      ], cfgfeature);
      equal('zzoff,zzon', order(made));
    });

    // The option spec names each key a generated feature takes: another under
    // a closed feature refuses construction, naming it. A feature the SDK
    // does not generate is open.
    test('a key a feature does not declare refuses construction, naming it', (t) {
      final strict = OPTION.values
          .where((entry) =>
              entry.active &&
              null != entry.feature &&
              vs.getpath(OPTSPEC, ['feature', entry.feature]) is List)
          .map((entry) => entry.feature!)
          .firstOrNull;
      if (null == strict) {
        t.skip('this SDK generates no feature with options of its own');
        return;
      }
      try {
        options({
          strict: {'zzretires': 5}
        }, cfgfeature);
        fail('a misspelled option was accepted');
      } catch (err) {
        equal('options_invalid', errcode(err), errmsg(err));
        ok(errmsg(err).contains('zzretires'), errmsg(err));
      }
      options({
        'zzopen': {'anything': 1}
      }, cfgfeature);
      options({
        'zzon': {'sink': (dynamic _x) {}}
      }, cfgfeature);
    });

    // A wrong type at an option the model moved deeper into its feature is
    // refused at its leaf, and the key the feature's source reads is refused
    // where it was.
    test('an option the model moves deeper into its feature is typed at its leaf',
        (t) {
      final deeper = OPTION.values
          .where((entry) =>
              entry.active &&
              null != entry.feature &&
              null != entry.key &&
              entry.was.isNotEmpty &&
              entry.path!.split('.').length >
                  ('feature.' + entry.feature! + '.' + entry.key!)
                      .split('.')
                      .length &&
              _wrongType(vs.getpath(OPTSPEC, entry.path)) != _NOWRONG)
          .firstOrNull;
      if (null == deeper) {
        t.skip('this SDK moves no typed feature option deeper');
        return;
      }
      final within = deeper.path!.substring(
          ('feature.' + deeper.feature! + '.').length);
      Map<String, dynamic> at(dynamic value) {
        final opts = <String, dynamic>{};
        vs.setpath(opts, within, value);
        return {deeper.feature!: opts};
      }

      final parent = within.split('.')..removeLast();
      final emptied = <String, dynamic>{};
      vs.setpath(emptied, parent.join('.'), <String, dynamic>{});
      options({deeper.feature!: emptied}, cfgfeature);
      try {
        options(at(_wrongType(vs.getpath(OPTSPEC, deeper.path))), cfgfeature);
        fail('a moved option of the wrong type was accepted');
      } catch (err) {
        equal('options_invalid', errcode(err), errmsg(err));
        ok(errmsg(err).contains(within.split('.').last), errmsg(err));
      }
      final was = deeper.was.first;
      try {
        final opts = <String, dynamic>{};
        vs.setpath(opts, was.substring('feature.'.length), 1);
        options(opts, cfgfeature);
        fail('the key the source reads was accepted where it was');
      } catch (err) {
        equal('option_moved', errcode(err), errmsg(err));
        ok(errmsg(err).endsWith(
            'the $was option has moved: set ${deeper.path} instead'), errmsg(err));
      }
    });

    test('the clean registry sits beside the options, not in them', (t) {
      final made = options(null, cfgfeature);
      equal(false, (made['opts'] as Map).containsKey('__derived__'));
      equal(null, made['opts']['cleancfg']);
      ok(made['ctx'].cleancfg is Map);

      const canary = 'CANARYKEY-q1w2e3r4';
      // The canary is a credential where the SDK takes one, else a header.
      final keys = credential(canary);
      final given = <String, dynamic>{
        ...(keys.isEmpty
            ? {
                'headers': {'x-api-key': canary}
              }
            : keys),
      };
      for (final name in config.credential) {
        if (null == vs.getpath(given, homeOf('$name'))) {
          place(given, homeOf('$name'), 'CREDENTIAL-$name');
        }
      }
      final opts = unsigned(live(given));
      if (null == opts) {
        t.skip(UNKEYED);
        return;
      }
      final canaryAt = keys.isEmpty
          ? 'headers.x-api-key'
          : slotIds(schemeOf(opts) ?? config.schemes[0])[0];
      final client = ProjectNameSDK(opts);
      final seen = <String>[];
      void walk(dynamic v) {
        if (v is Map) {
          v.forEach((k, x) {
            seen.add(k.toString());
            walk(x);
          });
        } else if (v is List) {
          v.forEach(walk);
        } else if (v is String) {
          seen.add(v);
        }
      }

      final held = client.options();
      walk(held);
      equal(canary, vs.getpath(atHome(held), canaryAt));
      equal(1, seen.where((s) => s.contains(canary)).length);
      for (final form in [
        base64Encode(utf8.encode(canary)),
        Uri.encodeComponent(canary),
      ]) {
        ok(!seen.any((s) => s.contains(form) && s != canary),
            'options() carries an encoded form of the credential');
      }
      equal('key [redacted]', client.utility().clean(client.rootctx, 'key ' + canary));
    });
  });

  describe('pipeline:extend', () {
    test('an extend instance takes its slot, and is installed only while active',
        (t) {
      if (null != OPTION['extend']?.retired) {
        t.skip('this SDK retires the extend option');
        return;
      }
      final carried = _feat('zzcarried');
      final off = _feat('zzoff');
      off.active = false;
      final own = _feat('zzown');
      final optedOut = _feat('zzoptedout');
      final client = ProjectNameSDK.test(null, {
        'feature': {
          'zzcarried': {'active': true},
          'zzoptedout': {'active': false},
        },
        'extend': [own, carried, off, optedOut],
      });
      // A project can start features of its own, which take slots here too.
      equal(
          'test,zzcarried,zzown',
          client.features
              .map((f) => f.name as String)
              .where((name) => 'test' == name || name.startsWith('zz'))
              .join(','));
    });
  });

  describe('test feature: an update or patch finds its record as a load does', () {
    final config = <String, dynamic>{
      'entity': {
        'moon': {
          'id': {
            'field': 'id',
            'from': {'planet_id': 'planet.id'}
          },
          'op': {
            for (final op in ['load', 'update', 'patch'])
              op: {
                'points': [
                  {
                    'parts': ['planet', '{planet_id}', 'moon', '{id}'],
                    'args': {
                      'params': [
                        {'name': 'planet_id', 'reqd': true},
                        {'name': 'id', 'reqd': true},
                      ]
                    },
                  }
                ]
              }
          },
        }
      }
    };

    Future<dynamic> run(String op, Map<String, dynamic> reqdata,
        [Map<String, dynamic>? match]) async {
      final u = Utility();
      final f = TestFeature();
      f.init(base({'utility': u, 'client': _ModeClient()}), {
        'active': true,
        'entity': {
          'moon': {
            'm1': {'planet_id': 'p1', 'title': 'a'},
            'm2': {'planet_id': 'p2', 'title': 'b'},
            'm3': {
              'planet': {'id': 'p3'},
              'title': 'c'
            },
            'm4': {'planet_id': 'p2', 'title': 'd'},
          }
        },
      });
      final ctx = base({
        'utility': u,
        'op': {'name': op, 'entity': 'moon'},
        'entity': {'name': 'moon'},
      });
      ctx.config = config;
      ctx.reqdata = reqdata;
      ctx.match = match ?? {};
      ctx.data = {};
      final dynamic res = await Future.value(u.fetcher(ctx, 'http://x/', {}));
      return {'status': res['status'], 'data': res['json']()};
    }

    test('a record under another parent is not found', (t) async {
      for (final op in ['update', 'patch']) {
        final res = await run(op, {'id': 'm1', 'planet_id': 'p2', 'title': 'x'});
        equal(404, res['status'], op);
      }
    });

    test('a record under its own parent is updated', (t) async {
      final res = await run('update', {'id': 'm1', 'planet_id': 'p1', 'title': 'x'});
      equal(200, res['status']);
      equal('m1', res['data']['id']);
      equal('x', res['data']['title']);
    });

    test('with no id in the call, the entity\'s held id stands in', (t) async {
      final res =
          await run('patch', {'planet_id': 'p2', 'title': 'y'}, {'id': 'm4'});
      equal(200, res['status']);
      equal('m4', res['data']['id']);
      equal('y', res['data']['title']);
    });

    test('a part id.from locates is found where the record keeps it', (t) async {
      final res = await run('update', {'id': 'm3', 'planet_id': 'p3', 'title': 'z'});
      equal(200, res['status']);
      equal('m3', res['data']['id']);
    });
  });

  describe('test feature: a record is found by its entity\'s own id field', () {
    final config = <String, dynamic>{
      'entity': {
        'star': {
          'id': {'field': 'id'},
          'op': {
            'remove': {
              'points': [
                {
                  'parts': ['star', '{star_id}'],
                  'args': {
                    'params': [
                      {'name': 'star_id', 'reqd': true},
                    ]
                  },
                }
              ]
            },
          },
        }
      }
    };

    // A mock over the seed, for an entity routed as `cfg` says, whose calls
    // take the point `taken`.
    Future<Map<String, dynamic>> Function(String,
            {Map<String, dynamic>? reqmatch, Map<String, dynamic>? reqdata})
        mock(Map<String, dynamic> seed,
            [Map<String, dynamic>? routed, Map<String, dynamic>? taken]) {
      final cfg = routed ?? config;
      final u = Utility();
      TestFeature().init(base({'utility': u, 'client': _ModeClient(), 'config': cfg}),
          {'active': true, 'entity': seed});
      return (op, {reqmatch, reqdata}) async {
        final ctx = base({
          'utility': u,
          'op': {'name': op, 'entity': 'star'},
          'entity': {'name': 'star'},
        });
        ctx.config = cfg;
        if (null != taken) {
          ctx.point = Point(taken);
        }
        ctx.reqmatch = reqmatch ?? {};
        ctx.reqdata = reqdata ?? {};
        ctx.match = {};
        ctx.data = {};
        final dynamic res = await Future.value(u.fetcher(ctx, 'http://x/', {}));
        return {'status': res['status'], 'data': res['json']?.call()};
      };
    }

    Future<Map<String, dynamic>> run(String op, Map<String, dynamic> seed,
            {Map<String, dynamic>? reqmatch, Map<String, dynamic>? reqdata}) =>
        mock(seed)(op, reqmatch: reqmatch, reqdata: reqdata);

    // The config of a star whose operation takes these parameters.
    Map<String, dynamic> routed(String op, List<String> path, [List<String> query = const []]) {
      List<dynamic> required(List<String> names) => [
            for (final name in names) {'name': name, 'reqd': true}
          ];
      return {
        'entity': {
          'star': {
            'op': {
              op: {
                'points': [
                  {
                    'parts': ['star', for (final name in path) '{$name}'],
                    'args': {'params': required(path), 'query': required(query)},
                  }
                ]
              }
            }
          }
        }
      };
    }

    test('a number finds the record its text names', (t) async {
      final call = mock({
        'star': <String, Map<String, dynamic>>{
          '7': {'title': 'seven'},
          '8': {'title': 'eight'},
        }
      });
      Future<dynamic> title(dynamic id) async =>
          (await call('load', reqmatch: {'id': id}))['data']?['title'];

      deepEqual(['eight', 'eight', null], [await title(8), await title('8'), await title(9)]);
      await call('update', reqdata: {'id': 7, 'title': 'sept'});
      equal('sept', await title(7));
      final made = await call('create', reqdata: {'id': 5, 'title': 'five'});
      equal(5, made['data']['id']);
      deepEqual(['five', 'five'], [await title(5), await title('5')]);
      await call('remove', reqmatch: {'id': '5'});
      equal(null, await title(5));
      await call('remove', reqmatch: {'id': 7});
      equal(null, await title(7));
    });

    test('a number and its text match each other', (t) async {
      final call = mock({
        'star': <String, Map<String, dynamic>>{
          'a': {'size': 2},
          'b': {'size': '2'},
          'c': {'size': 3},
        }
      }, routed('list', [], ['size']));
      Future<List<dynamic>> ids(dynamic size) async => [
            for (final record in (await call('list', reqmatch: {'size': size}))['data'])
              record['id']
          ];
      deepEqual(['a', 'b'], await ids(2));
      deepEqual(['a', 'b'], await ids('2'));
      deepEqual([], await ids(4));
    });

    test('a seed keeps what it says of its route\'s parameter', (t) async {
      final call = mock({
        'star': {
          's1': {'title': 'one'},
          's2': {'star_id': 'own', 'title': 'two'},
        }
      }, routed('load', ['star_id']));
      Future<dynamic> title(String id) async =>
          (await call('load', reqmatch: {'star_id': id}))['data']?['title'];
      deepEqual(['one', 'two', null],
          [await title('s1'), await title('own'), await title('s2')]);
    });

    test('a parameter beside {id} keeps the value its seed gives', (t) async {
      final call = mock({
        'star': {
          's1': {'planet_id': 'p1', 'filename': 'one.txt', 'title': 'one'},
          's2': {'planet_id': 'p2', 'title': 'two'},
        }
      }, routed('load', ['planet_id', 'id', 'filename']));
      Future<dynamic> title(String id, String planet, String filename) async =>
          (await call('load', reqmatch: {'id': id, 'planet_id': planet, 'filename': filename}))['data']
              ?['title'];
      equal('one', await title('s1', 'p1', 'one.txt'));
      equal(null, await title('s1', 'p1', 's1'));
      equal('two', await title('s2', 'p2', 's2'));
    });

    test('a seeded record is removed by the id its route names', (t) async {
      final seed = <String, dynamic>{
        'star': {
          's1': {'title': 'a'},
          's2': {'title': 'b'},
        }
      };
      final res = await run('remove', seed, reqmatch: {'star_id': 's1'});
      equal(200, res['status']);
      deepEqual(['s2'], (seed['star'] as Map).keys.toList());
    });

    test('a written record keeps no raw body', (t) async {
      final call = mock({
        'star': <String, Map<String, dynamic>>{
          's1': {'title': 'one'}
        }
      });
      final given = {r'$body': 'a text', 'title': 'two'};
      for (final op in ['create', 'update']) {
        final res = await call(op, reqdata: {...given, 'id': 's1'});
        deepEqual({'id': 's1', 'star_id': 's1', 'title': 'two'}, res['data'], op);
      }
    });

    test('a call that names an action acts on the record its id names', (t) async {
      Map<String, dynamic> route(List<String> parts, List<String> names, [String? action]) => {
            'parts': parts,
            'args': {
              'params': [
                for (final name in names) {'name': name, 'reqd': true}
              ],
              'query': <dynamic>[],
            },
            if (null != action) 'select': {r'$action': action},
          };
      final lend = route(['star', '{id}', 'lend'], ['id', 'reader'], 'lend');
      final points = {
        'points': [lend, route(['star', '{id}'], ['id'])]
      };
      final call = mock({
        'star': <String, Map<String, dynamic>>{
          's1': {'title': 'one'},
          's2': {'title': 'two'},
        }
      }, {
        'entity': {
          'star': {
            'op': {
              for (final op in ['load', 'list', 'create', 'update', 'patch', 'remove']) op: points
            }
          }
        }
      }, lend);
      final sent = <String, dynamic>{'id': 's1', 'reader': 'ann', r'$action': 'lend'};

      equal('one', (await call('load', reqmatch: sent))['data']['title']);
      deepEqual(['s1'],
          [for (final record in (await call('list', reqmatch: sent))['data']) record['id']]);
      deepEqual({'title': 'one', 'id': 's1', 'reader': 'ann'},
          (await call('update', reqdata: sent))['data']);
      deepEqual({'title': 'one', 'id': 's1', 'reader': 'bo'},
          (await call('patch', reqdata: {...sent, 'reader': 'bo'}))['data']);
      deepEqual({'title': 'one', 'id': 's1', 'reader': 'ann', 'page': 7},
          (await call('create', reqdata: {...sent, 'page': 7}))['data']);
      equal(404, (await call('update', reqdata: {...sent, 'id': 's9'}))['status']);
      equal(200, (await call('remove', reqmatch: sent))['status']);
      equal(7, (await call('load', reqmatch: sent))['data']?['page']);
    });

    test('a list that a call gives replaces the stored one, and a map is merged by name',
        (t) async {
      final lend = <String, dynamic>{
        'parts': ['star', '{id}', 'lend'],
        'args': {
          'params': [
            {'name': 'id', 'reqd': true}
          ]
        },
        'select': {r'$action': 'lend'},
      };
      for (final (op, point) in [('update', null), ('patch', null), ('create', lend)]) {
        final call = mock({
          'star': <String, Map<String, dynamic>>{
            's1': {
              'tags': ['x', 'y', 'z'],
              'box': {
                'codes': ['p'],
                'name': 'n',
                'deep': {'rows': [[1, 2], {'a': 1, 'b': 2}], 'kept': true}
              }
            }
          }
        }, null, point);
        final tags = ['u'];
        final res = await call(op, reqdata: {
          'id': 's1',
          'tags': tags,
          'box': {
            'codes': [],
            'deep': {'rows': [[3], {'a': 4}]}
          }
        });
        tags.add('late');
        final want = {
          'tags': ['u'],
          'box': {
            'codes': [],
            'name': 'n',
            'deep': {'rows': [[3], {'a': 4}], 'kept': true}
          },
          'id': 's1',
          'star_id': 's1',
        };
        deepEqual(want, res['data'], op);
        deepEqual(want, (await call('load', reqmatch: {'id': 's1'}))['data'], op);
      }
    });

    test('a created record carries the id its route names', (t) async {
      final res = await run('create', {'star': <String, dynamic>{}},
          reqdata: {'title': 'n'});
      equal(200, res['status']);
      ok(null != res['data']['id']);
      equal(res['data']['id'], res['data']['star_id']);
    });
  });

  describe('pipeline:the GET-only guard', () {
    test('a GET-only run refuses every method but GET before it is sent',
        (t) async {
      final run = await Process.run(Platform.resolvedExecutable,
          ['run', resolveTestPath('test/getonly_probe.dart')],
          environment: {'VOXGIG_GETONLY_GUARD': 'TRUE'});
      final line = run.stdout.toString().trim().split('\n').last;
      final out = jsonDecode(line);
      equal('fetch_getonly_block', out['post']['code']);
      ok(out['post']['message'].toString()
          .contains('[GET-ONLY GUARD] blocked POST /planet/p1'));
      ok(!line.contains('GUARDKEY01'), 'the guard printed the query');
      ok('fetch_getonly_block' != out['get']['code'], 'a GET was refused');
      if (null != out['exchange']) {
        equal('fetch_getonly_block', out['exchange']['code'],
            'the token refresh was not refused: ' + line);
      }
      if (null != out['vault']) {
        equal('fetch_getonly_block', out['vault']['code'],
            'the vault login was not refused: ' + line);
        ok(out['vault']['message'].toString().contains(
            '[GET-ONLY GUARD] blocked POST /v1/auth/approle/login'));
      } else if (null != out['exchange']) {
        print('skip - a GET-only run refuses a vault provider\'s login '
            '(no vault plugin group)');
      }
      if (config.hasFeature('secrets') && null == atHome(config.options)['auth']) {
        print('skip - a GET-only run refuses a token refresh '
            '(this SDK\'s config declares no auth, so it refreshes none)');
      } else if (config.hasFeature('secrets') && null != out['unkeyed']) {
        print('skip - a GET-only run refuses a token refresh (' +
            out['unkeyed'] +
            ')');
      }
    });
  });

  describe('pipeline:prepareAuth', () {
    if (null != _SEVERAL) {
      test('every case', (t) {
        t.skip(_SEVERAL);
      });
      return;
    }

    // The first scheme decides what goes out: a key or a token as it is, HTTP
    // Basic the user and password joined and base64-encoded (RFC 7617).
    final dynamic first = config.schemes.isEmpty ? null : config.schemes[0];
    final basic = 'basic' == vs.getprop(first, 'kind');
    String b64(String s) => base64Encode(utf8.encode(s));
    String sent(String key, [String? pass]) =>
        basic ? b64(key + ':' + (pass ?? '')) : key;

    dynamic authCtx(dynamic options, dynamic spec, [dynamic cfg]) {
      return base({
        'client': _OptClient(options),
        'spec': spec,
        'config': cfg ?? config.toMap(),
      });
    }

    Map<String, dynamic> bags() =>
        {'headers': <String, dynamic>{}, 'query': <String, dynamic>{}};

    // Run prepareAuth with both containers present and see which one it
    // writes to, and under what name. Null means this SDK places no
    // credential at all, a public API, which the cases below then assert
    // instead. `pair` is the `<scheme>=` lead-in of a cookie credential, which
    // rides the header bag under the key `cookie`.
    Map<String, String>? probe(dynamic options) {
      final ctx = authCtx(options, bags());
      stdutil.prepareAuth(ctx);
      for (final where in ['headers', 'query']) {
        final bag = 'headers' == where ? ctx.spec.headers : ctx.spec.query;
        if (bag is! Map || bag.isEmpty) {
          continue;
        }
        final name = bag.keys.first.toString();
        final value = bag[name].toString();
        final pair = 'cookie' == name &&
                'headers' == where &&
                _COOKIE_PAIR.hasMatch(value)
            ? value.substring(0, value.length - 1)
            : '';
        return {'where': where, 'name': name, 'value': value, 'pair': pair};
      }
      return null;
    }

    final cred = probe({
      ...credential('K'),
      'auth': {'prefix': 'Bearer'}
    });

    // Every credential this SDK could place: each slot its scheme binds set,
    // so something lands unless the API is public.
    final any = probe({
      ...credential('K', 'S'),
      'auth': {'prefix': 'Bearer'}
    });

    dynamic placed(dynamic options, [String? seed]) {
      final spec = bags();
      if (null != cred && null != seed) {
        spec[cred['where']!][cred['name']!] = cred['pair']! + seed;
      }
      final ctx = authCtx(options, spec);
      stdutil.prepareAuth(ctx);
      if (null == cred) {
        return null;
      }
      final bag = 'headers' == cred['where'] ? ctx.spec.headers : ctx.spec.query;
      return bag[cred['name']];
    }

    // A config whose primary scheme is this SDK's, placed as given; null
    // where this SDK's primary places no credential.
    dynamic placedAs(Map<String, dynamic> auth) => null == first ||
            'hmac' == first['kind'] ||
            slotIds(first).isEmpty
        ? null
        : {
            'options': <String, dynamic>{},
            'schemes': [
              {...first, 'auth': auth}
            ],
            'sets': [
              {
                'name': first['name'],
                'scheme': [
                  {...first, 'auth': auth}
                ],
                'option': slotIds(first),
                'credential': <String>[],
              }
            ],
          };

    const unplaced = 'this SDK declares no scheme that places a credential';

    test('guards a missing spec', (t) {
      equal(
          'auth_no_spec',
          errcode(stdutil.prepareAuth(authCtx({
            'auth': {'prefix': ''},
            ...credential('K')
          }, null))));
    });

    // Without this the cases below cannot fail for an SDK whose credential
    // the probe misses: every one of them takes the public-API path instead.
    test('the probe finds the credential this SDK places', (t) {
      equal(null != cred, null != any);
      final needs = vs.getprop(first, 'needs');
      if (null != first &&
          'hmac' != first['kind'] &&
          needs is List &&
          needs.isNotEmpty) {
        ok(null != cred,
            'the probe found no credential the ${first['kind']} scheme places');
      }
    });

    test('the credential is placed where this API puts it', (t) {
      if (null == cred) {
        // A public API places nothing, and that is the whole assertion.
        equal(
            null,
            placed({
              ...credential('K'),
              'auth': {'prefix': 'Bearer'}
            }));
        return;
      }
      ok('headers' == cred['where'] || 'query' == cred['where']);
      if ('' != cred['pair']) {
        // A cookie credential is a `<scheme>=<key>` pair, and the scheme name
        // leaves no room for the option's prefix.
        ok(_COOKIE_PAIR.hasMatch(cred['value']!), cred['value']);
        return;
      }
      // A header credential is prefix-joined; a query credential is the raw
      // key, because a query parameter has nowhere to put a scheme name.
      equal('headers' == cred['where'] ? 'Bearer ' + sent('K') : 'K',
          cred['value']);
    });

    test('a raw credential (empty prefix) goes in as-is', (t) {
      final raw = null == cred ? null : cred['pair']! + sent('K');
      equal(
          raw,
          placed({
            ...credential('K'),
            'auth': {'prefix': ''}
          }));
    });

    // Where no credential is placed, what holds the scheme's name is the
    // caller's and goes out.
    final left = null == cred ? null : cred['pair']! + 'stale';

    test('an empty credential places none', (t) {
      equal(
          left,
          placed({
            ...credential(''),
            'auth': {'prefix': 'Bearer'}
          }, 'stale'));
    });

    test('auth switched off places no credential', (t) {
      equal(
          left,
          placed({
            ...credential('K'),
            'auth': {'active': false}
          }, 'stale'));
    });

    test('a missing credential option places no credential', (t) {
      equal(
          left,
          placed({
            'auth': {'prefix': 'Bearer'}
          }, 'stale'));
    });

    // A header's name has no case, the header that holds the cookies included;
    // a cookie's and a query parameter's name has one. A query argument gives
    // way to the credential.
    test('a credential replaces the caller\'s under its name, and what a call passes stays',
        (t) {
      if (null == cred) {
        return;
      }
      final where = cred['where']!;
      final pair = cred['pair']!;
      final name =
          '' == pair ? cred['name']! : pair.substring(0, pair.length - 1);
      final kind = '' != pair ? 'cookie' : ('query' == where ? where : 'header');
      final upper = name.toUpperCase() == name
          ? name.toLowerCase()
          : name.toUpperCase();
      final seeded = <String, Map<String, dynamic>>{
        'header': {'x-other': '1', upper: 'stale'},
        'cookie': {'Cookie': 'other=1; $upper=2; $name=stale'},
        'query': {'other': '1', upper: '2', name: 'stale'},
      }[kind]!;
      final wanted = <String, Map<String, dynamic>>{
        'header': {'x-other': '1', name: sent('K')},
        'cookie': {'cookie': 'other=1; $upper=2; $name=K'},
        'query': {'other': '1', upper: '2', name: 'K'},
      }[kind]!;
      for (final (given, want) in [
        (<String, dynamic>{}, wanted),
        (<String, dynamic>{'own': 'stale'}, 'query' == kind ? wanted : seeded),
      ]) {
        final ctx = authCtx({
          ...credential('K'),
          'auth': {'prefix': ''}
        }, {
          ...bags(),
          where: {...seeded}
        });
        ctx.point = {
          'args': {
            kind: [
              {'name': 'own', 'orig': name, 'kind': kind}
            ]
          }
        };
        ctx.reqmatch = given;
        stdutil.prepareAuth(ctx);
        deepEqual(want, 'query' == where ? ctx.spec.query : ctx.spec.headers,
            '$given');
      }
    });

    // HTTP Basic joins the user with a password, which may be empty (RFC
    // 7617): Lob documents its key as the user with a blank password.
    test('HTTP Basic sends the user with a blank password', (t) {
      if (!basic) {
        return;
      }
      ok(null != cred,
          "the probe found no credential this SDK's HTTP Basic scheme places");
      if ('headers' != cred!['where'] || '' != cred['pair']) {
        return;
      }
      const auth = {'prefix': 'Basic'};
      equal('Basic ' + b64('K:S'),
          placed({...credential('K', 'S'), 'auth': auth}));
      equal('Basic ' + b64('K:'), placed({...credential('K'), 'auth': auth}));
      equal('Basic ' + b64('K:'),
          placed({...credential('K', ''), 'auth': auth}));
      equal('stale', placed({...credential('', 'S'), 'auth': auth}, 'stale'));
    });

    test('a config that declares no scheme places no credential', (t) {
      final ctx = authCtx({
        ...credential('K'),
        'auth': {'prefix': 'Bearer'}
      }, {
        'headers': <String, dynamic>{}
      }, {
        'options': <String, dynamic>{}
      });
      stdutil.prepareAuth(ctx);
      equal(null, ctx.spec.headers['authorization']);
    });

    test('a config that declares no scheme leaves the request\'s own header',
        (t) {
      final ctx = authCtx({
        ...credential('K'),
        'auth': {'prefix': 'Bearer'}
      }, {
        'headers': {'authorization': 'mine'}
      }, {
        'options': <String, dynamic>{}
      });
      stdutil.prepareAuth(ctx);
      equal('mine', ctx.spec.headers['authorization']);
    });

    // A query parameter has no room for a prefix, and HTTP Basic is a header
    // form: the credential goes in as given.
    test('a key in the query goes under its name, in no header', (t) {
      final cfg = placedAs({'prefix': '', 'in': 'query', 'name': 'api_key'});
      if (null == cfg) {
        t.skip(unplaced);
        return;
      }
      final ctx = authCtx(credential('K', 'S'), bags(), cfg);
      stdutil.prepareAuth(ctx);
      equal('K', ctx.spec.query['api_key']);
      equal(null, ctx.spec.headers['authorization']);
    });

    test('a key in a cookie replaces its own piece of the cookie header', (t) {
      final cfg = placedAs({'prefix': '', 'in': 'cookie', 'name': 'session'});
      if (null == cfg) {
        t.skip(unplaced);
        return;
      }
      final ctx = authCtx(credential('K'), {
        'headers': {'cookie': 'a=1; session=old'}
      }, cfg);
      stdutil.prepareAuth(ctx);
      equal('a=1; session=K', ctx.spec.headers['cookie']);
      equal(null, ctx.spec.headers['authorization']);
    });

    test('a named header carries the key under its lower-cased name', (t) {
      final cfg = placedAs({'prefix': '', 'name': 'X-Api-Key'});
      if (null == cfg) {
        t.skip(unplaced);
        return;
      }
      final ctx = authCtx(credential('K'), {'headers': <String, dynamic>{}}, cfg);
      stdutil.prepareAuth(ctx);
      equal(sent('K'), ctx.spec.headers['x-api-key']);
      equal(null, ctx.spec.headers['authorization']);
    });

    test('a call\'s own header of the scheme\'s name, in any case, is a credential a redirect drops',
        (t) {
      if (null == placedAs({})) {
        t.skip(unplaced);
        return;
      }
      dynamic ownCtx(Map<String, dynamic> own, String where) {
        final ctx = authCtx({
          ...credential('K3Y-OPTION-0007'),
          'auth': {'prefix': '', 'name': 'X-Renamed'}
        }, {
          'headers': {...own, 'x-trace': 'trace-0009'}
        }, placedAs({'prefix': '', 'in': where, 'name': 'X-Ident'}));
        ctx.ctrl = {'headers': own};
        ctx.cleancfg = makeCleanConfig(CLEAN_DEFAULTS);
        return ctx;
      }

      for (final own in [
        {'X-IDENT': 'OWN-IDENT-0008'},
        {'x-ident': 'OWN-IDENT-0008'},
        {'X-Renamed': 'OWN-IDENT-0008'},
      ]) {
        final ctx = ownCtx(own, 'header');
        equal(false, stdutil.cleanSecret(ctx, 'x-other', 'OWN-IDENT-0008'), '$own before');
        stdutil.prepareAuth(ctx);
        equal(true, stdutil.cleanSecret(ctx, 'x-other', 'OWN-IDENT-0008'), '$own');
        equal(false, stdutil.cleanSecret(ctx, 'x-trace', 'trace-0009'), '$own: x-trace');
      }

      final query = ownCtx({'X-Ident': 'OWN-IDENT-0008'}, 'query');
      stdutil.prepareAuth(query);
      equal(false, stdutil.cleanSecret(query, 'x-other', 'OWN-IDENT-0008'),
          'a query scheme has no header of its own');
    });

    test('a header argument of the scheme\'s name goes in place of the client\'s credential',
        (t) {
      final cfg = placedAs({'prefix': 'Bearer'});
      if (null == cfg) {
        t.skip(unplaced);
        return;
      }
      dynamic argCtx(dynamic val) {
        final ctx = authCtx({
          ...credential('K'),
          'auth': {'prefix': 'Bearer'}
        }, {
          'headers': {
            if (null != val) 'Authorization': val,
          }
        }, cfg);
        ctx.point = {
          'args': {
            'header': [
              {'name': 'authorization', 'orig': 'Authorization', 'kind': 'header'}
            ]
          }
        };
        ctx.reqmatch = {'authorization': val};
        return ctx;
      }

      final own = argCtx('Basic arg');
      stdutil.prepareAuth(own);
      equal('Basic arg', own.spec.headers['Authorization']);
      equal(null, own.spec.headers['authorization']);
      equal(true, own.out['credential']['sent']);

      final absent = argCtx(null);
      stdutil.prepareAuth(absent);
      equal('Bearer ' + sent('K'), absent.spec.headers['authorization']);
    });

    test('a call leaves no mark where the secrets or station feature supplies the credential',
        (t) {
      final cfg = placedAs({'prefix': 'Bearer'});
      if (null == cfg) {
        t.skip(unplaced);
        return;
      }
      for (final name in ['', 'secrets', 'station']) {
        final ctx = authCtx({
          ...credential(''),
          'auth': {'prefix': 'Bearer'},
          if ('' != name)
            'feature': {
              name: {'active': true}
            }
        }, bags(), cfg);
        stdutil.prepareAuth(ctx);
        equal('' == name, null != ctx.out['credential'], 'supplied by: $name');
      }
    });

    // A set whose two keys share one name, sent as a query parameter and as a
    // header: a call's own header of that name is kept, and the parameter is
    // the caller's until this step places its key there.
    test('a call header leaves a parameter of its name to this step', (t) {
      if (null == placedAs({})) {
        t.skip(unplaced);
        return;
      }
      final id = slotIds(first)[0];
      dynamic keyed(String name, String where) => {
            'name': name,
            'kind': 'apikey',
            'slot': {'key': id},
            'auth': {'in': where, 'name': 'key', 'prefix': ''},
          };
      final schemes = [keyed('qkey', 'query'), keyed('hkey', 'header')];
      final cfg = {
        'options': <String, dynamic>{},
        'schemes': schemes,
        'sets': [
          {
            'name': 'qkey+hkey',
            'scheme': schemes,
            'option': [id],
            'credential': <String>[],
          }
        ],
      };
      final spec = Spec({
        'headers': {'accept': 'application/json', 'key': 'OWN'},
        'query': {'key': 'OLD', 'page': '2'},
      });
      final steps = [
        (null, true, 'OWN', 'OLD'),
        ('Q', true, 'OWN', 'Q'),
        ('Q', false, 'Q', 'Q'),
      ];
      for (final (i, (value, own, header, param)) in steps.indexed) {
        final ctx = authCtx(
            null == value ? <String, dynamic>{} : credential(value, null, first),
            spec,
            cfg);
        ctx.point = {
          'args': {
            'header': [
              {'name': 'key', 'orig': 'key', 'kind': 'header'}
            ]
          }
        };
        if (own) {
          ctx.reqmatch = {'key': 'OWN'};
        }
        stdutil.prepareAuth(ctx);
        deepEqual(ctx.spec.headers, {'accept': 'application/json', 'key': header},
            'step $i headers');
        deepEqual(ctx.spec.query, {'page': '2', 'key': param}, 'step $i query');
      }
    });
  });

  describe('pipeline:prepareBody', () {
    // What the generated config holds for an update whose definition declares
    // no body.
    Point point() => Point(<String, dynamic>{
          'method': 'PUT',
          'parts': ['thing', '{id}', 'seen'],
          'params': ['id'],
          'args': {
            'params': [
              {'name': 'id', 'orig': 'id', 'kind': 'param'}
            ],
            'header': [
              {'name': 'trace', 'orig': 'X-Trace', 'kind': 'header'}
            ],
            'query': [
              {'name': 'full', 'orig': 'full', 'kind': 'query'}
            ],
            'path': [
              {'name': 'id'}
            ],
          },
          'transform': {'req': '`reqdata`', 'res': '`body`'},
          'body': {'kind': 'none'},
        });

    Map<String, dynamic> sent(Map<String, dynamic> data,
        [Map<String, dynamic>? call]) {
      final ctx = base({
        'op': {'name': 'update', 'entity': 'x', 'input': 'data'},
        'ctrl': {'headers': call},
        'spec': {
          'base': 'http://h',
          'path': 'a',
          'method': 'PUT',
          'headers': {...?call, if (null == call) 'content-type': 'application/json'}
        },
      });
      ctx.point = point();
      ctx.reqdata = data;
      return {
        'params': stdutil.prepareParams(ctx),
        'body': ctx.spec.body = stdutil.prepareBody(ctx),
        'headers': stdutil.makeFetchDef(ctx)['headers'],
      };
    }

    test('an operation that declares no body sends its arguments without one', (t) {
      deepEqual({
        'params': {'id': 't1'},
        'body': null,
        'headers': {},
      }, sent({'id': 't1', 'trace': 'a1', 'full': true}));
    });

    test('without a body, the content type a call passes itself stays', (t) {
      deepEqual({
        'params': {'id': 't1'},
        'body': null,
        'headers': {'Content-Type': 'text/plain'},
      }, sent({'id': 't1'}, {'Content-Type': 'text/plain'}));
    });

    test('a name beyond the arguments is sent as the body', (t) {
      deepEqual({
        'params': {'id': 't1'},
        'body': {'note': 'n'},
        'headers': {'content-type': 'application/json'},
      }, sent({'id': 't1', 'trace': 'a1', 'note': 'n'}));
    });
  });

  describe('pipeline:result helpers', () {
    test('resultHeaders with a plain map copies entries', (t) {
      final ctx = base({
        'response': {'headers': {}},
        'result': {}
      });
      stdutil.resultHeaders(ctx);
      deepEqual(ctx.result.headers, {});
    });

    test('resultBody skips parsing when the body is absent', (t) async {
      final ctx = base({
        'response': {
          'json': () => {'a': 1},
          'body': null
        },
        'result': {}
      });
      await stdutil.resultBody(ctx);
      equal(null, ctx.result.body);
    });
  });

  // A transform that is one plain path reads a value and shapes none.
  describe('pipeline:a transform of one path', () {
    const text = '{"items":{"id":"item0","b":[1,{"x":null}],"a":2.5}}';

    dynamic read(dynamic body, dynamic form) {
      final ctx = base({
        'result': {'ok': true, 'status': 200, 'body': body},
      });
      ctx.point = Point({
        'transform': {'res': form}
      });
      stdutil.transformResponse(ctx);
      return ctx.result.resdata;
    }

    test('hands on the answer\'s own value', (t) {
      final body = jsonDecode(text);
      ok(identical(body, read(body, '`body`')), 'the whole answer is a copy');
      ok(identical(body['items'], read(body, '`body.items`')), 'the record is a copy');
      equal('item0', read(body, '`body.items.id`'));
      equal(2.5, read(body, '`body.items.a`'));
      equal(null, read(body, '`body.items.b.1.x`'));
      equal(null, read(body, '`body.nope`'));
      equal(null, read(null, '`body.items`'));
      deepEqual({'id': 'item0'}, read(body, {'id': '`body.items.id`'}));
      deepEqual(jsonDecode(text), body);
    });

    test('copies a value that no hook could write into', (t) {
      final narrow = <String, Map<String, int>>{
        'items': {'n': 1}
      };
      const fixed = <String, dynamic>{
        'items': <String, dynamic>{'n': 1}
      };
      for (final body in <Map>[narrow, fixed]) {
        read(body, '`body.items`')['n'] = 'written';
        deepEqual({
          'items': {'n': 1}
        }, body);
      }
    });

    test('gives a request a body of its own', (t) {
      final given = jsonDecode('{"name":"n","list":[{"n":1.5}],"none":null}');
      final ctx = stdutil.makeContext({
        'point': {
          'transform': {'req': '`reqdata`'}
        },
        'reqdata': given,
      });
      ctx.utility = stdutil;
      final body = stdutil.transformRequest(ctx);
      deepEqual(given, body);
      body['name'] = 'written';
      body['list'][0]['n'] = 'written';
      deepEqual(jsonDecode('{"name":"n","list":[{"n":1.5}],"none":null}'), given);
    });
  });

  // A header, cookie or query argument travels where the definition declares
  // it. Port of the ts pathquery.test.ts cases.
  describe('pipeline:prepareHeaders + prepareQuery + transformRequest', () {
    dynamic hctx(Map<String, dynamic> point, Map<String, dynamic> reqmatch,
        Map<String, dynamic> reqdata,
        [Map<String, dynamic>? headers]) {
      final ctx = stdutil.makeContext({
        'point': point,
        'reqmatch': reqmatch,
        'reqdata': reqdata,
      });
      ctx.utility = stdutil;
      ctx.client = _OptClient({'headers': headers ?? <String, dynamic>{}});
      return ctx;
    }

    final headerPoint = <String, dynamic>{
      'args': {
        'header': [
          {'name': 'idempotency_key', 'orig': 'Idempotency-Key', 'kind': 'header'},
          {'name': 'x_trace', 'orig': 'X-Trace', 'kind': 'header'},
          {'name': 'page_size', 'orig': 'Page-Size', 'kind': 'header'},
        ]
      }
    };

    test('a header argument from the match goes out under its orig', (t) {
      deepEqual({'user-agent': 'sdk', 'idempotency-key': 'k1', 'page-size': '3'},
          stdutil.prepareHeaders(hctx(headerPoint,
              {'idempotency_key': 'k1', 'page_size': 3}, {}, {'user-agent': 'sdk'})));
    });

    test('a header argument from the data goes out too', (t) {
      deepEqual({'x-trace': 't1'},
          stdutil.prepareHeaders(hctx(headerPoint, {}, {'x_trace': 't1', 'name': 'n'})));
    });

    test('an absent or null header argument is not sent', (t) {
      deepEqual({}, stdutil.prepareHeaders(hctx(headerPoint, {'idempotency_key': null}, {})));
    });

    test('a header argument replaces a default of the same name in any case', (t) {
      deepEqual({'user-agent': 'sdk', 'idempotency-key': 'call'},
          stdutil.prepareHeaders(hctx(headerPoint, {'idempotency_key': 'call'}, {},
              {'Idempotency-Key': 'default', 'user-agent': 'sdk'})));
    });

    test('a header goes out as text, whatever the call gives', (t) {
      dynamic sent(Map<String, dynamic> call) {
        final ctx = hctx(headerPoint, {'x_trace': ['a', 1]}, {}, {'x-d': 'client'});
        ctx.ctrl = {'headers': call};
        return stdutil.prepareHeaders(ctx);
      }

      for (final (given, text) in <(dynamic, String)>[
        (5, '5'),
        (2.5, '2.5'),
        (false, 'false'),
        (['a', 1], 'a,1'),
        ({'a': 1, 'b': null}, 'a,1'),
      ]) {
        deepEqual({'x-d': 'client', 'X-A': text, 'x-trace': 'a,1'},
            sent({'X-A': given}), '$given');
      }
      deepEqual({'Cookie': 'a=1; b=2', 'x-trace': 'a,1'},
          sent({'Cookie': ['a=1', 'b=2'], 'X-D': null}));
    });

    final cookiePoint = <String, dynamic>{
      'args': {
        'header': [
          {'name': 'x_trace', 'orig': 'X-Trace', 'kind': 'header'}
        ],
        'cookie': [
          {'name': 'session_id', 'orig': 'SESSIONID', 'kind': 'cookie'},
          {'name': 'theme', 'orig': 'theme', 'kind': 'cookie'},
          {'name': 'prefs', 'orig': 'prefs', 'kind': 'cookie'},
        ],
      }
    };

    test('a cookie argument goes out in the cookie header as name=value', (t) {
      deepEqual({'cookie': 'SESSIONID=s1; theme=dark'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': 's1'},
              {'theme': 'dark', 'name': 'n'})));
    });

    test('a cookie argument follows the cookies the caller sends, whatever the header case', (t) {
      deepEqual({'user-agent': 'sdk', 'cookie': 'lang=en; SESSIONID=s1'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': 's1'}, {},
              {'Cookie': 'lang=en', 'user-agent': 'sdk'})));
    });

    test('an absent or null cookie argument leaves the headers alone', (t) {
      deepEqual({'Cookie': 'lang=en'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': null}, {},
              {'Cookie': 'lang=en'})));
    });

    test('a cookie argument is form serialized and percent-encoded', (t) {
      deepEqual({'cookie': 'SESSIONID=a%20b%3Bc%2Cd; theme=dark; theme=x%20y; lang=en%20gb; size=2'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': 'a b;c,d'},
              {'theme': ['dark', 'x y'], 'prefs': {'size': 2, 'lang': 'en gb'}})));
    });

    test('a cookie argument replaces a cookie of the same name the caller sends', (t) {
      deepEqual({'cookie': 'theme=dark; lang=en; SESSIONID=s1'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': 's1'}, {},
              {'Cookie': 'SESSIONID=old; theme=dark ;lang=en'})));
    });

    test('a map cookie argument replaces the cookies its keys name, in their encoded form', (t) {
      deepEqual({'cookie': 'theme=dark; SESSIONID=s1; lang=en; size=2'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': 's1'},
              {'prefs': {'lang': 'en', 'size': 2}}, {'Cookie': 'lang=old; theme=dark'})));
      deepEqual({'cookie': 'theme=dark; SESSIONID=s1; x%20y=new'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': 's1'},
              {'prefs': {'x y': 'new'}}, {'Cookie': 'x%20y=old; theme=dark'})));
    });

    test('a default cookie whose value holds pairs is kept whole', (t) {
      deepEqual({'cookie': 'session=a=b&theme=old; SESSIONID=s1; theme=dark'},
          stdutil.prepareHeaders(hctx(cookiePoint, {'session_id': 's1'},
              {'theme': 'dark'}, {'Cookie': 'session=a=b&theme=old'})));
    });

    test('the declared response media is asked for, unless the caller set an accept', (t) {
      final media = <String, dynamic>{
        'response': {'kind': 'json', 'media': 'application/vnd.api+json'},
        'body': {'kind': 'json', 'media': 'application/vnd.api+json'},
      };
      deepEqual({'accept': 'application/vnd.api+json', 'content-type': 'application/vnd.api+json'},
          stdutil.prepareHeaders(hctx(media, {}, {}, {'content-type': 'application/json'})));
      deepEqual({'Accept': 'text/plain', 'content-type': 'text/plain'},
          stdutil.prepareHeaders(hctx(media, {}, {},
              {'Accept': 'text/plain', 'content-type': 'text/plain'})));
    });

    final queryPoint = <String, dynamic>{
      'params': ['id'],
      'transform': {'req': '`reqdata`'},
      'args': {
        'params': [
          {'name': 'id'}
        ],
        'query': [
          {'name': 'page_size', 'orig': 'pageSize', 'kind': 'query'},
          {'name': 'lang', 'orig': 'lang', 'kind': 'query'},
          {'name': 'trace', 'orig': 'trace', 'kind': 'query'},
        ],
        'header': [
          {'name': 'x_trace', 'orig': 'X-Trace', 'kind': 'header'},
          {'name': 'trace', 'orig': 'trace', 'kind': 'header'},
        ],
        'cookie': [
          {'name': 'session_id', 'orig': 'SESSIONID', 'kind': 'cookie'},
          {'name': 'lang', 'orig': 'lang', 'kind': 'cookie'},
        ],
      }
    };

    test('a path, header or cookie argument stays out of the query', (t) {
      deepEqual({'q': 'x'},
          stdutil.prepareQuery(hctx(queryPoint,
              {'id': 'i1', 'x_trace': 't1', 'session_id': 's1', 'q': 'x', r'$action': 'a'}, {})));
    });

    test('a query argument goes out under its orig, from the match or the data', (t) {
      deepEqual({'pageSize': 3, 'lang': 'en'},
          stdutil.prepareQuery(hctx(queryPoint, {'page_size': 3}, {'lang': 'en'})));
    });

    test('a query argument that shares a header or cookie name still goes out', (t) {
      deepEqual({'lang': 'en', 'trace': 't1'},
          stdutil.prepareQuery(hctx(queryPoint, {'lang': 'en', 'trace': 't1'}, {})));
    });

    test('the params option gives a query argument the call does not', (t) {
      dynamic query(Map<String, dynamic> params, Map<String, dynamic> reqmatch,
          [Map<String, dynamic>? reqdata]) {
        final ctx = hctx(queryPoint, reqmatch, reqdata ?? {});
        ctx.options = atPath(<String, dynamic>{'params': params});
        return stdutil.prepareQuery(ctx);
      }

      deepEqual({'pageSize': 25}, query({'page_size': 25}, {}));
      deepEqual({'pageSize': 25}, query({'pageSize': 25}, {}));
      deepEqual({'pageSize': 3}, query({'page_size': 25}, {'page_size': 3}));
      deepEqual({'pageSize': 4}, query({'page_size': 25}, {}, {'page_size': 4}));
      deepEqual({}, query({'id': 'i1', 'q': 'x', 'x_trace': 't1'}, {}));
    });

    test('a routed argument is left out of the body', (t) {
      deepEqual({'title': 'T'},
          stdutil.transformRequest(hctx(queryPoint, {},
              {'x_trace': 't1', 'session_id': 's1', 'page_size': 2, 'title': 'T', r'$action': 'a'})));
    });

    test('an argument the point marks as a field the body keeps stays in the body', (t) {
      for (final kind in ['header', 'cookie', 'query']) {
        final point = <String, dynamic>{
          'transform': {'req': '`reqdata`'},
          'args': {
            kind: [
              {'name': 'locale', 'orig': 'Locale', 'field': true},
              {'name': 'session_id', 'orig': 'SESSIONID'},
            ],
          },
        };
        deepEqual({'name': 'n', 'locale': 'en'},
            stdutil.transformRequest(
                hctx(point, {}, {'name': 'n', 'locale': 'en', 'session_id': 's1'})));
      }
    });

    final fieldsPoint = <String, dynamic>{
      'params': ['id'],
      'fields': ['id', 'q', 'size', 'lang', r'$action'],
      'args': {
        'params': [
          {'name': 'id'}
        ],
        'query': [
          {'name': 'lang', 'orig': 'lang', 'kind': 'query'},
        ],
      }
    };
    final fieldsMatch = <String, dynamic>{
      'id': 'i1',
      'q': 'x',
      'size': 2,
      'lang': 'en',
      'page': 1,
      r'$action': 'search',
    };

    test('a field the body declares stays out of the query, unless a query argument shares its name', (t) {
      deepEqual({'lang': 'en', 'page': 1},
          stdutil.prepareQuery(hctx(fieldsPoint, fieldsMatch, {})));
    });

    test('a match op sends the fields its body declares as its body', (t) {
      final ctx = hctx(fieldsPoint, fieldsMatch, {});
      ctx.op = Operation({'name': 'list', 'entity': 'x', 'input': 'match'});
      deepEqual({'q': 'x', 'size': 2}, stdutil.prepareBody(ctx));

      final empty = hctx(fieldsPoint, {}, {});
      empty.op = Operation({'name': 'list', 'entity': 'x', 'input': 'match'});
      deepEqual({}, stdutil.prepareBody(empty));

      final plain = hctx(queryPoint, fieldsMatch, {});
      plain.op = Operation({'name': 'list', 'entity': 'x', 'input': 'match'});
      equal(null, stdutil.prepareBody(plain));
    });

    test('a raw request body is sent as given', (t) {
      final ctx = hctx(<String, dynamic>{
        'body': {'kind': 'raw', 'media': 'text/plain'},
      }, {}, {r'$body': 'hello'});
      ctx.op = Operation({'name': 'create', 'entity': 'x', 'input': 'data'});
      equal('hello', stdutil.prepareBody(ctx));
    });
  });

  describe('fetcher:httpFetch', () {
    test('a timeout in the fetch definition bounds the whole request', (t) async {
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      server.listen((_req) {});
      try {
        final started = DateTime.now();
        dynamic failed;
        try {
          await httpFetch('http://127.0.0.1:${server.port}/silent',
              {'method': 'POST', 'body': '{}', 'timeout': 300});
        } catch (err) {
          failed = err;
        }
        ok(null != failed, 'a silent server held the request past its bound');
        ok(DateTime.now().difference(started).inMilliseconds < 5000);
      } finally {
        await server.close(force: true);
      }
    });

    test('a timeout in the fetch definition bounds a redirect chain, not each hop',
        (t) async {
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      server.listen((req) async {
        try {
          await Future<void>.delayed(const Duration(milliseconds: 300));
          final hop = int.parse(req.uri.path.substring(1));
          if (hop < 4) {
            req.response.statusCode = 302;
            req.response.headers.set('location', '/${hop + 1}');
          }
          await req.response.close();
        } catch (_e) {
          // The client gave this hop up.
        }
      });
      final url = 'http://127.0.0.1:${server.port}';
      try {
        final whole = await httpFetch('$url/1', <String, dynamic>{'method': 'GET'});
        equal(200, whole['status'], '$whole');
        final clock = Stopwatch()..start();
        dynamic failed;
        try {
          await httpFetch('$url/1', <String, dynamic>{'method': 'GET', 'timeout': 700});
        } catch (err) {
          failed = err;
        }
        ok(failed is TimeoutException, 'four hops of 300ms each outlasted 700ms: $failed');
        ok(clock.elapsedMilliseconds < 1100, '${clock.elapsedMilliseconds}ms');
      } finally {
        await server.close(force: true);
      }
    });

    test('text goes out as UTF-8, or in the charset its content type names, and bytes as they are',
        (t) async {
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      final got = <List<int>>[];
      final lengths = <int>[];
      server.listen((req) async {
        lengths.add(req.contentLength);
        got.add(await req.fold<List<int>>(<int>[], (all, part) => all..addAll(part)));
        await req.response.close();
      });
      final url = 'http://127.0.0.1:${server.port}';
      final client = _live(url);
      Future<List<int>> sent(dynamic body, [String? type]) async {
        await httpFetch('$url/', <String, dynamic>{
          'method': 'POST',
          'headers': <String, dynamic>{if (null != type) 'content-type': type},
          'body': body,
        });
        equal(got.last.length, lengths.last);
        return got.last;
      }

      try {
        const text = '{"name": "caf\u00e9 \u20ac \u2603 \u{1f389}"}';
        for (final type in [null, 'application/json', 'application/json; charset=utf-8']) {
          deepEqual(utf8.encode(text), await sent(text, type), '$type');
        }
        deepEqual([0x63, 0xe9], await sent('c\u00e9', 'text/plain; charset=ISO-8859-1'));

        final bytes = Uint8List.fromList([0x89, 0x50, 0x00, 0xff]);
        for (final body in <dynamic>[bytes, bytes.toList(), bytes.buffer]) {
          deepEqual(bytes.toList(), await sent(body, 'image/png'), '${body.runtimeType}');
        }

        client.rootctx.config = <String, dynamic>{
          ...client.rootctx.config as Map,
          'entity': {
            'zzmoon': {
              'op': {
                'create': {
                  'points': [
                    <String, dynamic>{
                      'method': 'POST',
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
        const name = 'caf\u00e9 \u20ac \u2603 \u{1f389}';
        final record = <String, dynamic>{'name': name};
        await entity.stream('create', {'reqdata': record}).toList();
        deepEqual(utf8.encode('{"name":"$name"}'), got.last);
        final res = await client.direct(
            <String, dynamic>{'path': '/', 'method': 'PUT', 'body': record});
        equal(true, res['ok'], '$res');
        deepEqual(record, jsonDecode(utf8.decode(got.last)));

        final streamed = await client.direct(<String, dynamic>{
          'path': '/', 'method': 'POST', 'body': Stream<List<int>>.fromIterable([[0x89, 0x50], [0xff]])});
        equal(true, streamed['ok'], '$streamed');
        deepEqual([0x89, 0x50, 0xff], got.last);
      } finally {
        client.close();
        await server.close(force: true);
      }
    });

    // Some servers answer 411 to a write that states no length, or 400 to an
    // empty body declared as JSON.
    test('a write without a body states a length of zero and no type', (t) async {
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      final seen = <String, Map<String, dynamic>>{};
      server.listen((req) {
        seen[req.method] = {
          for (final name in ['content-length', 'transfer-encoding', 'content-type'])
            if (null != req.headers.value(name)) name: req.headers.value(name)
        };
        req.response.close();
      });
      try {
        for (final method in ['POST', 'PUT', 'PATCH', 'GET', 'DELETE']) {
          await httpFetch('http://127.0.0.1:${server.port}/',
              <String, dynamic>{'method': method, 'headers': <String, dynamic>{}});
          deepEqual(
              {if (method.startsWith('P')) 'content-length': '0'}, seen[method], method);
        }
      } finally {
        await server.close(force: true);
      }
    });

    test('a header that is no text goes out as one', (t) async {
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      final seen = <String, String?>{};
      server.listen((req) {
        for (final name in ['x-n', 'x-list', 'cookie', 'x-none']) {
          seen[name] = req.headers.value(name);
        }
        req.response.close();
      });
      try {
        await httpFetch('http://127.0.0.1:${server.port}/', <String, dynamic>{
          'method': 'GET',
          'headers': <String, dynamic>{
            'x-n': 5, 'x-list': ['a', 1], 'cookie': ['a=1', 'b=2'], 'x-none': null
          },
        });
        deepEqual({'x-n': '5', 'x-list': 'a,1', 'cookie': 'a=1; b=2', 'x-none': null},
            seen);
      } finally {
        await server.close(force: true);
      }
    });

    test('marks a body that is not JSON and sends the default agent', (t) async {
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      server.listen((req) {
        final agent = req.headers.value('user-agent') ?? '';
        if ('/json' == req.uri.path) {
          req.response.headers.contentType = ContentType.json;
          req.response.write('{"agent": "$agent"}');
        } else if ('/page' == req.uri.path) {
          req.response.headers.contentType = ContentType.html;
          req.response.write('<p>$agent</p>');
        }
        req.response.close();
      });
      try {
        final url = 'http://127.0.0.1:${server.port}';
        equal('Mozilla/5.0 (compatible; ProjectNameSDK/1.0)', defaultUserAgent);

        final sent = <String, dynamic>{};
        final page = await httpFetch('$url/page', {'method': 'GET', 'headers': sent});
        equal(true, page['unreadable']);
        equal('<p>$defaultUserAgent</p>', page['body']);
        equal(defaultUserAgent, sent['user-agent']);

        final bare = <String, dynamic>{'method': 'GET'};
        final blank = await httpFetch('$url/blank', bare);
        equal(false, blank['unreadable']);
        equal(null, blank['body']);
        equal(defaultUserAgent, bare['headers']['user-agent']);

        final own = <String, dynamic>{'User-Agent': 'Probe/1.0'};
        final data = await httpFetch('$url/json', {'method': 'GET', 'headers': own});
        equal(false, data['unreadable']);
        equal('Probe/1.0', data['json']()['agent']);
        equal('{"agent": "Probe/1.0"}', data['body']);
        equal(1, own.length);
      } finally {
        await server.close(force: true);
      }
    });
  });

  describe('fetcher:a redirect', () {
    // An older server sends its 3xx page in Latin-1.
    test('a body that is not UTF-8 reads with replacement characters, and a redirect carrying one is followed',
        (t) async {
      final latin = [0x52, 0xE9, 0x73, 0x75, 0x6D, 0xE9];
      final moves = await _Moves.start();
      moves.moves['/latin'] = [302, '/latin/done', latin];
      moves.moves['/gone'] = [410, null, latin];
      moves.moves['/page'] = [200, null, latin];
      final client = _live(moves.url);
      try {
        final res = await _fetchWith(client, '${moves.url}/latin',
            {'method': 'GET', 'headers': <String, dynamic>{}});
        equal(200, res['status'], '$res');
        deepEqual({'path': '/latin/done'}, res['json']());

        final gone = await _fetchWith(client, '${moves.url}/gone',
            {'method': 'GET', 'headers': <String, dynamic>{}});
        equal(410, gone['status'], '$gone');
        equal('R\uFFFDsum\uFFFD', gone['body']);
        equal(true, gone['unreadable']);

        final page = await _fetchAsEntity(client, '${moves.url}/page');
        equal(200, page['status'], '$page');
        equal('R\uFFFDsum\uFFFD', page['body']);
        equal(true, page['unreadable']);
      } finally {
        client.close();
        await moves.stop();
      }
    });

    // A Django route answers its slashless form with a relative Location.
    test('each hop is followed, a relative Location too, and a manual fetch answers the 3xx',
        (t) async {
      final moves = await _Moves.start();
      moves.moves['/redirect/r1'] = [301, '/redirect/r1/'];
      moves.moves['/redirect/r1/'] = [308, 'done'];
      final client = _live(moves.url);
      try {
        final res = await _fetchWith(client, '${moves.url}/redirect/r1',
            {'method': 'GET', 'headers': <String, dynamic>{}});
        equal(200, res['status'], '$res');
        deepEqual({'path': '/redirect/r1/done'}, res['json']());
        deepEqual(['/redirect/r1', '/redirect/r1/', '/redirect/r1/done'], moves.paths);

        final manual = await _fetchWith(client, '${moves.url}/redirect/r1',
            {'method': 'GET', 'headers': <String, dynamic>{}, 'redirect': 'manual'});
        equal(301, manual['status']);
        equal('/redirect/r1/', manual['headers']['location']);
        equal(4, moves.seen.length);
      } finally {
        client.close();
        await moves.stop();
      }
    });

    test('a hop to another origin carries no credential, and one on its own origin every header',
        (t) async {
      final first = await _Moves.start();
      final second = await _Moves.start();
      final client = _live(first.url, {
        ...credential(_secret),
        'clean': {
          'values': [_secret]
        },
      });
      try {
        for (final status in [301, 302, 303, 307, 308]) {
          first.moves['/away/$status'] = [status, '${second.url}/landed/$status'];
          first.moves['/home/$status'] = [status, '/landed/$status'];

          final away = await _fetchWith(client, '${first.url}/away/$status',
              {'method': 'GET', 'headers': _credentialed()});
          equal(200, away['status'], '$status to another origin: $away');
          final there = second.seen.last;
          equal('GET /landed/$status', '${there['method']} ${there['path']}');
          for (final name in _credentials) {
            equal(null, there['headers'][name], '$status: $name reached another origin');
          }
          equal('trace-0006', there['headers']['x-trace'], '$status: x-trace');

          final home = await _fetchWith(client, '${first.url}/home/$status',
              {'method': 'GET', 'headers': _credentialed()});
          equal(200, home['status'], '$status on its own origin: $home');
          final here = first.seen.last;
          equal('GET /landed/$status', '${here['method']} ${here['path']}');
          _credentialed().forEach((name, value) =>
              equal(value, here['headers'][name], '$status: $name on its own origin'));
        }
      } finally {
        client.close();
        await first.stop();
        await second.stop();
      }
    });

    test('the client\'s clean keys and values mark a credential with clean off, and the fixed names whatever the keys',
        (t) async {
      final first = await _Moves.start();
      final second = await _Moves.start();
      final client = _live(first.url, {
        ...credential(_secret),
        'clean': {
          'active': false,
          'keys': ['apikey'],
          'values': [_secret],
        },
      });
      first.moves['/away'] = [307, '${second.url}/landed'];
      try {
        final away = await _fetchWith(client, '${first.url}/away',
            {'method': 'GET', 'headers': _credentialed()});
        equal(200, away['status'], '$away');
        final there = second.seen.single['headers'];
        for (final name in _credentials.where((n) => 'private-token' != n)) {
          equal(null, there[name], '$name reached another origin');
        }
        equal('PRIVATE-TOKEN-0002', there['private-token'], 'not a credential by these keys');
        equal('trace-0006', there['x-trace']);
      } finally {
        client.close();
        await first.stop();
        await second.stop();
      }
    });

    test('a request that keeps its body is not followed to another origin: the 3xx answers',
        (t) async {
      final first = await _Moves.start();
      final second = await _Moves.start();
      final client = _live(first.url);
      final sends = {'POST 307': '/post307', 'POST 308': '/post308', 'PUT 301': '/put301'};
      try {
        for (final send in sends.entries) {
          final status = int.parse(send.key.split(' ')[1]);
          first.moves[send.value] = [status, '${second.url}/landed'];
          final res = await _fetchWith(client, first.url + send.value, {
            'method': send.key.split(' ')[0],
            'headers': <String, dynamic>{'content-type': 'application/json'},
            'body': '{"a":1}',
          });
          equal(status, res['status'], '${send.key}: $res');
          equal('${second.url}/landed', res['headers']['location']);
        }
        deepEqual(sends.values.toList(), first.paths);
        deepEqual([], second.seen, 'a body went to another origin');
      } finally {
        client.close();
        await first.stop();
        await second.stop();
      }
    });

    test('a 307 or 308, and a PUT answered 301, on its own origin send the request again with its body',
        (t) async {
      final moves = await _Moves.start();
      final client = _live(moves.url);
      try {
        for (final send in {'POST 307': '/post307', 'POST 308': '/post308', 'PUT 301': '/put301'}
            .entries) {
          final method = send.key.split(' ')[0];
          moves.moves[send.value] = [int.parse(send.key.split(' ')[1]), '/landed'];
          final res = await _fetchWith(client, moves.url + send.value, {
            'method': method,
            'headers': <String, dynamic>{'content-type': 'application/json'},
            'body': '{"a":1}',
          });
          equal(200, res['status'], '${send.key}: $res');
          final landed = moves.seen.last;
          equal('$method /landed', '${landed['method']} ${landed['path']}', send.key);
          equal('{"a":1}', landed['body'], send.key);
          equal('application/json', landed['headers']['content-type'], send.key);
        }
      } finally {
        client.close();
        await moves.stop();
      }
    });

    test('a POST answered 301 or 302, and a 303 to any method but GET or HEAD, go on as a GET without the body',
        (t) async {
      final moves = await _Moves.start();
      final client = _live(moves.url);
      try {
        for (final send in {
          'POST 301': '/post301',
          'POST 302': '/post302',
          'POST 303': '/post303',
          'PUT 303': '/put303',
          'DELETE 303': '/delete303',
        }.entries) {
          moves.moves[send.value] = [int.parse(send.key.split(' ')[1]), '/landed'];
          final res = await _fetchWith(client, moves.url + send.value, {
            'method': send.key.split(' ')[0],
            'headers': <String, dynamic>{
              'content-type': 'application/json',
              'content-language': 'en',
              'x-trace': 'trace-0006',
            },
            'body': '{"a":1}',
          });
          equal(200, res['status'], '${send.key}: $res');
          final landed = moves.seen.last;
          equal('GET /landed', '${landed['method']} ${landed['path']}', send.key);
          equal('', landed['body'], send.key);
          equal(null, landed['headers']['content-type'], send.key);
          equal(null, landed['headers']['content-language'], send.key);
          equal('trace-0006', landed['headers']['x-trace'], send.key);
        }
      } finally {
        client.close();
        await moves.stop();
      }
    });

    test('past five hops, and with no Location or one that is not a URL, the 3xx answers',
        (t) async {
      final moves = await _Moves.start();
      for (var hop = 0; hop < 7; hop++) {
        moves.moves['/hop$hop'] = [302, '/hop${hop + 1}'];
      }
      moves.moves['/nowhere'] = [302, null];
      moves.moves['/garbled'] = [301, 'http://[::1'];
      final client = _live(moves.url);
      try {
        final far = await _fetchWith(client, '${moves.url}/hop0', {'method': 'GET'});
        equal(302, far['status'], '$far');
        equal('/hop6', far['headers']['location']);
        deepEqual(['/hop0', '/hop1', '/hop2', '/hop3', '/hop4', '/hop5'], moves.paths);

        final nowhere = await _fetchWith(client, '${moves.url}/nowhere', {'method': 'GET'});
        equal(302, nowhere['status'], '$nowhere');
        final garbled = await _fetchWith(client, '${moves.url}/garbled', {'method': 'GET'});
        equal(301, garbled['status'], '$garbled');
        equal(8, moves.seen.length);
      } finally {
        client.close();
        await moves.stop();
      }
    });

    test('a supplied system.fetch is the caller\'s own: it gets the definition as given, and its 3xx answers',
        (t) async {
      final defs = <dynamic>[];
      Future<dynamic> fetch(dynamic _url, dynamic fetchdef) async {
        defs.add(fetchdef);
        return {
          'status': 302,
          'statusText': 'Found',
          'headers': <String, dynamic>{'location': 'http://127.0.0.1:9/elsewhere'},
          'body': null,
          'json': () => null,
        };
      }

      final client = _live('http://127.0.0.1:9', {
        'system': {'fetch': fetch}
      });
      final fetchdef = <String, dynamic>{'method': 'GET', 'headers': _credentialed()};
      final res = await _fetchWith(client, 'http://127.0.0.1:9/start', fetchdef);
      equal(302, res['status'], '$res');
      equal(1, defs.length);
      ok(identical(fetchdef, defs.single), 'the definition was not the one given');
      equal(false, fetchdef.containsKey('redirect'));
      deepEqual(_credentialed(), fetchdef['headers']);
    });

    test('httpFetch called directly sends another origin only Accept and Content-Type',
        (t) async {
      final first = await _Moves.start();
      final second = await _Moves.start();
      first.moves['/away'] = [302, '${second.url}/landed'];
      first.moves['/home'] = [302, '/landed'];
      const kept = {'accept': 'application/json', 'content-type': 'application/json'};
      Map<String, dynamic> sent() => _credentialed()
        ..addAll(kept)
        ..['user-agent'] = 'caller-agent/1.0';
      try {
        final away = await httpFetch('${first.url}/away', {'method': 'GET', 'headers': sent()});
        equal(200, away['status'], '$away');
        final there = second.seen.single['headers'];
        sent().forEach((name, value) => equal(
            kept[name] ?? ('user-agent' == name ? defaultUserAgent : null),
            there[name],
            '$name to another origin'));

        final home = await httpFetch('${first.url}/home', {'method': 'GET', 'headers': sent()});
        equal(200, home['status'], '$home');
        final here = first.seen.last;
        equal('/landed', here['path']);
        sent().forEach((name, value) =>
            equal(value, here['headers'][name], '$name on its own origin'));

        final manual = await httpFetch('${first.url}/away',
            {'method': 'GET', 'headers': sent(), 'redirect': 'manual'});
        equal(302, manual['status'], '$manual');
        equal(1, second.seen.length);
      } finally {
        await first.stop();
        await second.stop();
      }
    });

    test('a timeout feature deadline covers the chain and ends the hop in flight',
        (t) async {
      if (!config.hasFeature('timeout')) {
        t.skip('this SDK has no timeout feature');
        return;
      }
      final silent = await _Silent.start();
      final moves = await _Moves.start();
      moves.moves['/start'] = [302, '${silent.url}/stall'];
      final client = ProjectNameSDK(live(<String, dynamic>{
        'base': moves.url,
        'auth': {'active': false},
        'feature': {
          'timeout': {'active': true, 'ms': 300},
        },
      }));
      try {
        final got = await client.direct({'path': '/start'});
        equal('timeout', errcode(got['err']), 'not a timeout: $got');
        ok(await silent.allClosed(Duration(seconds: 2)),
            '${silent.accepted - silent.closed} connections stayed open');
        deepEqual(['GET /stall HTTP/1.1'], silent.requests);
        deepEqual(['/start'], moves.paths);
      } finally {
        client.close(force: true);
        await silent.stop();
        await moves.stop();
      }
    });
  });

  describe('fetcher:a proxy', () {
    test('a proxy URL is spelt as HttpClient reads it, or refused', (t) {
      String? route(dynamic proxy) => proxyRoute({'proxy': proxy});
      equal(null, route(null));
      equal(null, route(''));
      equal('PROXY 127.0.0.1:3128', route('http://127.0.0.1:3128'));
      equal('PROXY proxy.local:8080', route('proxy.local:8080'));
      equal('PROXY proxy.local:80', route('http://proxy.local/'));
      equal('PROXY [::1]:8080', route('http://[::1]:8080'));
      equal('PROXY usér:p@ss:w@proxy.local:8080',
          route('http://us%C3%A9r:p%40ss:w@proxy.local:8080'));
      for (final refused in [
        'https://proxy.local:8443',
        'socks5://proxy.local:1080',
        'http://user@proxy.local:8080',
        'http://user:@proxy.local:8080',
        'http://user:p%3Bw@proxy.local:8080',
        'http://user:%20pw@proxy.local:8080',
      ]) {
        try {
          route(refused);
          fail('$refused: no error');
        } on HttpException catch (err) {
          ok(err.message.startsWith('proxy: '), '$refused: $err');
          ok(!err.message.contains('pw'), '$refused: $err');
        }
      }
    });

    test('a request the proxy feature routes goes through the proxy', (t) async {
      if (!config.hasFeature('proxy')) {
        print('skip - a proxy (this SDK has no proxy feature)');
        return;
      }
      final local = await _Local.start();
      final proxy = await _Proxy.start();
      final client = _proxied(local.url,
          {'url': 'http://us%C3%A9r:p%40ss:w@${proxy.address}'});
      try {
        final got = await client.direct({'path': '/one'});
        deepEqual({'via': 'proxy'}, got['data'], '$got');
        await _fetchAsEntity(client, '${local.url}/two');
        final ctx = client.utility().makeContext(<String, dynamic>{}, client.rootctx);
        final posted = await client.utility().fetcher(ctx, '${local.url}/three',
            <String, dynamic>{'method': 'POST', 'body': '{"a":1}'});
        equal(200, posted['status'], '$posted');

        deepEqual([
          'GET ${local.url}/one HTTP/1.1',
          'GET ${local.url}/two HTTP/1.1',
          'POST ${local.url}/three HTTP/1.1',
        ], proxy.requests);
        final basic = 'Basic ' + base64Encode(utf8.encode('usér:p@ss:w'));
        deepEqual([basic, basic, basic], proxy.auths);
        deepEqual([], local.paths, 'requests went direct');
        equal(3, client.track['proxy']['routed']);
      } finally {
        client.close();
        await proxy.stop();
        await local.server.close(force: true);
      }
    });

    test('an https request goes through a CONNECT tunnel to its host', (t) async {
      if (!config.hasFeature('proxy')) {
        print('skip - a proxy (this SDK has no proxy feature)');
        return;
      }
      final proxy = await _Proxy.start();
      final target = await ServerSocket.bind(InternetAddress.loopbackIPv4, 0);
      final first = Completer<int>();
      target.listen((sock) {
        sock.listen((data) {
          if (!first.isCompleted) {
            first.complete(data.first);
          }
          sock.destroy();
        }, onError: (_e) {});
      });
      final client = _proxied(
          'https://127.0.0.1:${target.port}', {'url': 'http://user:pw@${proxy.address}'});
      try {
        final res = await client.direct({'path': '/one'});
        equal(false, res['ok'], 'the target speaks no TLS: $res');
        equal(22, await first.future.timeout(Duration(seconds: 10)),
            'no TLS handshake record reached the target');
        deepEqual(['CONNECT 127.0.0.1:${target.port} HTTP/1.1'], proxy.requests);
        deepEqual(['Basic ' + base64Encode(utf8.encode('user:pw'))], proxy.auths);
      } finally {
        client.close(force: true);
        await proxy.stop();
        await target.close();
      }
    });

    test('a host bypass names, and a proxy feature with no url, go direct',
        (t) async {
      if (!config.hasFeature('proxy')) {
        print('skip - a proxy (this SDK has no proxy feature)');
        return;
      }
      final local = await _Local.start();
      final proxy = await _Proxy.start();
      final clients = [
        _proxied(local.url, {
          'url': 'http://${proxy.address}',
          'bypass': ['127.0.0.1']
        }),
        _proxied(local.url, {}),
        _proxied(local.url, {'env': false}),
      ];
      try {
        for (final client in clients) {
          equal(true, (await client.direct({'path': '/one'}))['ok']);
          equal(null, client.track['proxy'], 'a request was counted as routed');
        }
        deepEqual(['/one', '/one', '/one'], local.paths);
        deepEqual([], proxy.requests);
      } finally {
        for (final client in clients) {
          client.close();
        }
        await proxy.stop();
        await local.server.close(force: true);
      }
    });

    test('a proxy dart:io cannot reach fails the request, which is not sent',
        (t) async {
      if (!config.hasFeature('proxy')) {
        print('skip - a proxy (this SDK has no proxy feature)');
        return;
      }
      final local = await _Local.start();
      final client = _proxied(local.url, {'url': 'https://user:pw@127.0.0.1:9'});
      try {
        final res = await client.direct({'path': '/one'});
        equal(false, res['ok']);
        ok(res['err'].toString().contains('over http only'), '${res['err']}');
        deepEqual([], local.paths);
      } finally {
        client.close();
        await local.server.close(force: true);
      }
    });

    test('env reads the proxy, and the hosts that bypass it, from the environment',
        (t) async {
      if (!config.hasFeature('proxy')) {
        print('skip - a proxy (this SDK has no proxy feature)');
        return;
      }
      final local = await _Local.start();
      final proxy = await _Proxy.start();
      final own = await _Proxy.start();
      final routed = 'http://localhost:${local.server.port}';
      try {
        // HTTP_PROXY, not HTTPS_PROXY, which the dart tool's own https
        // requests in the child would also take.
        final probe = await Process.run(
            Platform.resolvedExecutable,
            [
              'run',
              resolveTestPath('test/proxy_probe.dart'),
              jsonEncode({'base': routed}),
              jsonEncode({'base': local.url}),
              jsonEncode({
                'base': local.url,
                'proxy': {
                  'url': 'http://${own.address}',
                  'bypass': ['localhost']
                }
              }),
            ],
            environment: {
              'HTTPS_PROXY': '',
              'https_proxy': '',
              'HTTP_PROXY': 'http://user:pw@${proxy.address}',
              'NO_PROXY': '127.0.0.1',
            }).timeout(Duration(seconds: 120));
        equal(0, probe.exitCode, '${probe.stdout} ${probe.stderr}');
        final reads = LineSplitter.split(probe.stdout.toString())
            .where((line) => line.startsWith('{'))
            .map(jsonDecode)
            .toList();
        equal(3, reads.length, '${probe.stdout}');
        deepEqual({'via': 'proxy'}, reads[0]['data']);
        equal(1, reads[0]['proxy']['routed']);
        ok(reads[0]['proxy']['url'].toString().endsWith('@${proxy.address}'),
            'the routed URL is not the environment\'s: ${reads[0]}');
        deepEqual({'path': '/env'}, reads[1]['data']);
        equal(null, reads[1]['proxy'], 'the NO_PROXY host was counted as routed');

        final mine = proxy.requests.indexOf('GET $routed/env HTTP/1.1');
        ok(0 <= mine, 'not through the proxy: ${proxy.requests}');
        equal('Basic ' + base64Encode(utf8.encode('user:pw')), proxy.auths[mine]);
        ok(!proxy.requests.any((line) => line.contains(local.url)),
            'a NO_PROXY host went through the proxy: ${proxy.requests}');
        deepEqual(['/env'], local.paths);

        // An option that is set wins over the environment.
        deepEqual({'via': 'proxy'}, reads[2]['data']);
        deepEqual(['GET ${local.url}/env HTTP/1.1'], own.requests);
      } finally {
        await own.stop();
        await proxy.stop();
        await local.server.close(force: true);
      }
    });
  });

  describe('fetcher:connections', () {
    test('requests from one client share a kept-alive connection', (t) async {
      final local = await _Local.start();
      final client = _live(local.url);
      try {
        for (final path in ['/one', '/two', '/three']) {
          final res = await client.direct({'path': path});
          equal(true, res['ok'], 'GET $path: $res');
          equal(path, res['data']['path']);
        }
        equal(3, local.ports.length);
        equal(1, local.ports.toSet().length, 'connections: ${local.ports}');

        // A write is not sent again after a failure, so it has its own.
        final made = await client.direct({'path': '/made', 'method': 'POST', 'body': {}});
        equal(true, made['ok'], 'POST: $made');
        equal(2, local.ports.toSet().length, 'connections: ${local.ports}');

        // Each client has its own connections.
        final other = _live(local.url);
        equal(true, (await other.direct({'path': '/other'}))['ok']);
        other.close();
        equal(3, local.ports.toSet().length, 'connections: ${local.ports}');
      } finally {
        client.close();
        await local.server.close(force: true);
      }
    });

    test('a connection the server closed while idle is replaced', (t) async {
      final local = await _Local.start();
      local.server.idleTimeout = Duration(milliseconds: 100);
      final client = _live(local.url);
      try {
        equal(true, (await client.direct({'path': '/one'}))['ok']);
        await Future.delayed(Duration(milliseconds: 400));
        final two = await client.direct({'path': '/two'});
        equal(true, two['ok'], 'after the server closed: $two');
        equal(2, local.ports.toSet().length);
      } finally {
        client.close();
        await local.server.close(force: true);
      }
    });

    test('a request the server drops on a reused connection goes again on a new one',
        (t) async {
      final raw = await _Raw.start();
      final client = _live(raw.url);
      try {
        equal(true, (await client.direct({'path': '/one'}))['ok']);
        final two = await client.direct({'path': '/two'});
        equal(true, two['ok'], 'the dropped request failed: $two');
        equal(2, raw.accepted);
        deepEqual(['GET /one HTTP/1.1', 'GET /two HTTP/1.1', 'GET /two HTTP/1.1'],
            raw.requests);
      } finally {
        client.close();
        await raw.stop();
      }
    });

    test('a request dropped on a new connection is not sent again', (t) async {
      final raw = await _Raw.start(dropFirst: true);
      final client = _live(raw.url);
      try {
        final one = await client.direct({'path': '/one'});
        equal(false, one['ok']);
        equal(1, raw.accepted);
        deepEqual(['GET /one HTTP/1.1'], raw.requests);
      } finally {
        client.close();
        await raw.stop();
      }
    });

    test('close ends the idle connection, twice is harmless, and the client still sends',
        (t) async {
      final raw = await _Raw.start();
      final client = _live(raw.url);
      try {
        client.close();
        equal(true, (await client.direct({'path': '/one'}))['ok']);
        client.close();
        await raw.firstClosed.future.timeout(Duration(milliseconds: 800),
            onTimeout: () => fail('close() left the idle connection open'));
        client.close();
        equal(true, (await client.direct({'path': '/two'}))['ok']);
        equal(2, raw.accepted);
      } finally {
        client.close();
        await raw.stop();
      }
    });

    test('a request in flight when close is called completes; with force it ends',
        (t) async {
      final local = await _Local.start((req) async {
        await Future.delayed(Duration(milliseconds: 300));
      });
      final client = _live(local.url);
      try {
        var res = client.direct({'path': '/slow'});
        await Future.delayed(Duration(milliseconds: 100));
        client.close();
        equal(true, (await res)['ok'], 'close() cut off a request in flight');

        // On a reused connection, which a server's close would send again.
        equal(true, (await client.direct({'path': '/warm'}))['ok']);
        res = client.direct({'path': '/slow'});
        await Future.delayed(Duration(milliseconds: 100));
        client.close(force: true);
        equal(false, (await res)['ok'], 'close(force: true) let a request finish');
        equal(2, local.paths.where((p) => '/slow' == p).length,
            'a request close(force: true) cut off went again: ${local.paths}');

        equal(true, (await client.direct({'path': '/after'}))['ok']);
      } finally {
        client.close();
        await local.server.close(force: true);
      }
    });

    test('a request left waiting does not hold up the next', (t) async {
      final stalled = Completer<void>();
      final local = await _Local.start((req) async {
        if ('/stall' == req.uri.path) {
          await stalled.future;
        }
      });
      final client = _live(local.url);
      try {
        final left = client.direct({'path': '/stall'});
        await Future.delayed(Duration(milliseconds: 100));
        final next = await client.direct({'path': '/next'});
        equal(true, next['ok'], 'the next request: $next');
        equal(2, local.ports.toSet().length);
        stalled.complete();
        equal(true, (await left)['ok']);
      } finally {
        client.close();
        await local.server.close(force: true);
      }
    });

    test('a bound in the fetch definition still covers a body that stalls',
        (t) async {
      final stalled = Completer<void>();
      final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
      server.listen((req) async {
        try {
          req.response.contentLength = 100;
          req.response.add(utf8.encode('{"part":'));
          await req.response.flush();
          await stalled.future;
          await req.response.close();
        } catch (_e) {}
      });
      final client = _live('http://127.0.0.1:${server.port}');
      try {
        final started = DateTime.now();
        dynamic failed;
        try {
          await client.utility().fetcher(client.rootctx,
              'http://127.0.0.1:${server.port}/stall', {'method': 'GET', 'timeout': 300});
        } catch (err) {
          failed = err;
        }
        ok(failed is TimeoutException, 'a stalled body outlived its bound: $failed');
        ok(DateTime.now().difference(started).inMilliseconds < 5000);
      } finally {
        stalled.complete();
        client.close();
        await server.close(force: true);
      }
    });

    test('a timeout feature deadline leaves the client able to send', (t) async {
      if (!config.hasFeature('timeout')) {
        t.skip('this SDK has no timeout feature');
        return;
      }
      final stalled = Completer<void>();
      final local = await _Local.start((req) async {
        if ('/stall' == req.uri.path) {
          await stalled.future;
        }
      });
      final client = ProjectNameSDK(live(<String, dynamic>{
        'base': local.url,
        'auth': {'active': false},
        'feature': {
          'timeout': {'active': true, 'ms': 200},
        },
      }));
      try {
        final late = await client.direct({'path': '/stall'});
        equal(false, late['ok']);
        equal('timeout', errcode(late['err']), 'not a timeout: $late');
        final next = await client.direct({'path': '/next'});
        equal(true, next['ok'], 'after a timeout: $next');
      } finally {
        stalled.complete();
        client.close();
        await local.server.close(force: true);
      }
    });

    test('a program that never calls close exits soon after its last response',
        (t) async {
      final local = await _Local.start();
      try {
        final probe = await Process.start(Platform.resolvedExecutable,
            ['run', resolveTestPath('test/transport_probe.dart'), local.url]);
        final done = Stopwatch();
        final lines = <String>[];
        probe.stdout.transform(utf8.decoder).transform(const LineSplitter()).listen((line) {
          lines.add(line);
          if (line.startsWith('done')) {
            done.start();
          }
        });
        final err = probe.stderr.transform(utf8.decoder).join();
        final code = await probe.exitCode.timeout(Duration(seconds: 120), onTimeout: () {
          probe.kill();
          return -1;
        });
        equal(0, code, 'the probe failed: ${lines.join('\n')} ${await err}');
        ok(done.isRunning, 'the probe printed no done line: $lines');
        ok(done.elapsedMilliseconds < 5000,
            'the probe ran on ${done.elapsedMilliseconds} ms after its last response');
        equal(1, local.ports.toSet().length, 'connections: ${local.ports}');
      } finally {
        await local.server.close(force: true);
      }
    });
  });

  describe('fetcher:a request the timeout feature gives up on', () {
    test('ends at the deadline, and is not sent again', (t) async {
      if (!config.hasFeature('timeout')) {
        t.skip('this SDK has no timeout feature');
        return;
      }
      final silent = await _Silent.start();
      final client = ProjectNameSDK(live(<String, dynamic>{
        'base': silent.url,
        'auth': {'active': false},
        'feature': {
          'timeout': {'active': true, 'ms': 200},
          if (config.hasFeature('retry')) 'retry': {'active': true},
        },
      }));
      try {
        final watch = Stopwatch()..start();
        final got = await client.direct({'path': '/get'});
        equal('timeout', errcode(got['err']), 'not a timeout: $got');
        final ctx = client.utility().makeContext(<String, dynamic>{}, client.rootctx);
        final posted = await client.utility().fetcher(ctx, '${silent.url}/post',
            <String, dynamic>{'method': 'POST', 'body': '{"a":1}'});
        equal('timeout', errcode(posted));
        final shut = await silent.allClosed(Duration(seconds: 2));
        ok(shut, '${silent.accepted - silent.closed} of ${silent.accepted}'
            ' connections stayed open ${watch.elapsedMilliseconds} ms on');
        await Future.delayed(Duration(milliseconds: 500));
        deepEqual(['GET /get HTTP/1.1', 'POST /post HTTP/1.1'], silent.requests);
        equal(2, silent.accepted, 'a request was sent again');
        equal(null, client.track['retry'], 'retried after the deadline');
      } finally {
        client.close(force: true);
        await silent.stop();
      }
    });

    test('a body that stops part way is cut off at the deadline', (t) async {
      if (!config.hasFeature('timeout')) {
        t.skip('this SDK has no timeout feature');
        return;
      }
      final silent = await _Silent.start('HTTP/1.1 200 OK\r\n'
          'content-type: application/json\r\n'
          'content-length: 100\r\n\r\n{"id": "t01", ');
      final client = ProjectNameSDK(live(<String, dynamic>{
        'base': silent.url,
        'auth': {'active': false},
        'feature': {
          'timeout': {'active': true, 'ms': 200},
        },
      }));
      try {
        final read = await client.direct({'path': '/text'});
        equal('timeout', errcode(read['err']), 'not a timeout: $read');
        final ctx = client.utility().makeContext(
            <String, dynamic>{'entity': _FakeEnt([])}, client.rootctx);
        final parsed = await client.utility().fetcher(
            ctx, '${silent.url}/bytes', <String, dynamic>{'method': 'GET'});
        equal('timeout', errcode(parsed));
        ok(await silent.allClosed(Duration(seconds: 2)),
            '${silent.accepted - silent.closed} connections stayed open');
      } finally {
        client.close(force: true);
        await silent.stop();
      }
    });

    test('a program whose server never answers exits soon after the deadline',
        (t) async {
      if (!config.hasFeature('timeout')) {
        t.skip('this SDK has no timeout feature');
        return;
      }
      final silent = await _Silent.start();
      Process? probe;
      try {
        probe = await Process.start(Platform.resolvedExecutable,
            ['run', resolveTestPath('test/timeout_probe.dart'), silent.url]);
        final done = Stopwatch();
        final ran = Completer<void>();
        final lines = <String>[];
        probe.stdout.transform(utf8.decoder).transform(const LineSplitter()).listen((line) {
          lines.add(line);
          if (line.startsWith('done') && !ran.isCompleted) {
            done.start();
            ran.complete();
          }
        });
        final err = StringBuffer();
        probe.stderr.transform(utf8.decoder).listen(err.write);
        final exited = probe.exitCode;
        await Future.any([ran.future, exited])
            .timeout(Duration(seconds: 120), onTimeout: () => null);
        ok(done.isRunning, 'the probe printed no done line: $lines $err');
        final code = await exited.timeout(Duration(seconds: 10), onTimeout: () => -1);
        ok(-1 != code, 'the probe still ran 10 s after its deadline: $lines');
        equal(0, code, 'the probe failed: $lines $err');
        ok(lines.firstWhere((line) => line.startsWith('done')).contains('timeout'),
            'not a timeout: $lines');
        ok(done.elapsedMilliseconds < 2000,
            'the probe ran on ${done.elapsedMilliseconds} ms after its deadline');
      } finally {
        probe?.kill();
        await silent.stop();
      }
    });

    test('a caller\'s own signal ends its request, under the timeout as well',
        (t) async {
      final silent = await _Silent.start();
      final client = ProjectNameSDK(live(<String, dynamic>{
        'base': silent.url,
        'auth': {'active': false},
        'feature': {
          if (config.hasFeature('timeout'))
            'timeout': {'active': true, 'ms': 30000},
        },
      }));
      try {
        final before = FetchSignal()..abort();
        final refused = await httpFetch('${silent.url}/before',
            <String, dynamic>{'signal': before}).then((r) => r, onError: (e) => e);
        ok('$refused'.contains('request aborted'), 'sent: $refused');

        final signal = FetchSignal();
        final ctx = client.utility().makeContext(<String, dynamic>{}, client.rootctx);
        final sent = client.utility().fetcher(ctx, '${silent.url}/during',
            <String, dynamic>{'method': 'GET', 'signal': signal});
        ok(await silent.heard(1, Duration(seconds: 5)), 'the request never came');
        final watch = Stopwatch()..start();
        signal.abort();
        final ended = await sent.then((r) => r, onError: (e) => e)
            .timeout(Duration(seconds: 5), onTimeout: () => 'still waiting');
        ok('$ended'.contains('request aborted'), 'not aborted: $ended');
        ok(await silent.allClosed(Duration(seconds: 2)),
            'the connection stayed open ${watch.elapsedMilliseconds} ms on');
        deepEqual(['GET /during HTTP/1.1'], silent.requests);
        equal(1, silent.accepted);
      } finally {
        client.close(force: true);
        await silent.stop();
      }
    });
  });

  describe('fetcher:the body text', () {
    test('an entity operation keeps the parsed body and not its text', (t) async {
      final server = await _answers();
      final url = 'http://127.0.0.1:${server.port}';
      final client = _live(url);
      try {
        final fetched = await _fetchAsEntity(client, '$url/json');
        equal(null, fetched['body'], 'the text was kept beside the parsed body');
        equal(true, fetched['parsed']);
        equal(false, fetched['unreadable']);

        final ctx = base({'response': fetched, 'result': <String, dynamic>{}});
        await stdutil.resultBody(ctx);
        deepEqual({'id': 't01', 'n': [1, 2.5]}, ctx.result.body);
        equal(null, ctx.response.toJSON()['body']);

        final blank = await _fetchAsEntity(client, '$url/blank');
        equal(null, blank['body']);
        equal(false, blank['parsed']);
        equal(false, blank['unreadable']);
      } finally {
        client.close();
        await server.close(force: true);
      }
    });

    test('JSON after a byte-order mark is read, with its text kept or not',
        (t) async {
      const want = {'id': 't01', 'n': [1, 2.5]};
      final server = await _answers();
      final url = 'http://127.0.0.1:${server.port}';
      final client = _live(url);
      try {
        final fetched = await _fetchAsEntity(client, '$url/marked');
        deepEqual([null, true, want],
            [fetched['body'], fetched['parsed'], await fetched['json']()]);
        final direct = await client.direct({'path': '/marked'});
        deepEqual([true, want], [direct['ok'], direct['data']]);
      } finally {
        client.close();
        await server.close(force: true);
      }
    });

    test('a body that is not JSON keeps its text for the error', (t) async {
      final server = await _answers();
      final url = 'http://127.0.0.1:${server.port}';
      final client = _live(url);
      try {
        final fetched = await _fetchAsEntity(client, '$url/page');
        equal('<p>a page</p>', fetched['body']);
        equal(true, fetched['unreadable']);
        equal(false, fetched['parsed']);

        final ctx = base({
          'response': fetched,
          'result': <String, dynamic>{'status': 200, 'headers': fetched['headers']},
        });
        await stdutil.resultBody(ctx);
        equal('response_content_type', errcode(ctx.result.err));
        ok(ctx.result.err.message.contains('body: <p>a page</p>'),
            'no preview: ${ctx.result.err.message}');
        equal('<p>a page</p>', ctx.response.toJSON()['body']);
      } finally {
        client.close();
        await server.close(force: true);
      }
    });

    test('direct, an error status, the log feature and an extend feature keep the text',
        (t) async {
      const text = '{"id": "t01", "n": [1, 2.5]}';
      final server = await _answers();
      final url = 'http://127.0.0.1:${server.port}';
      final clients = <ProjectNameSDK>[_live(url)];
      try {
        final direct = await clients[0].direct({'path': '/json'});
        equal(text, direct['text']);
        deepEqual({'id': 't01', 'n': [1, 2.5]}, direct['data']);

        final missing = await _fetchAsEntity(clients[0], '$url/missing');
        equal(404, missing['status']);
        equal(text, missing['body']);

        if (null == OPTION['extend']?.retired) {
          clients.add(extendedClient(<String, dynamic>{
            'base': url,
            'auth': {'active': false},
            'extend': [_feat('zzreader')],
          }));
          equal(text, (await _fetchAsEntity(clients.last, '$url/json'))['body'],
              'with an extend feature');
        } else {
          print('skip - an extend feature keeps the text (this SDK retires the extend option)');
        }

        if (config.hasFeature('log')) {
          clients.add(ProjectNameSDK(live(<String, dynamic>{
            'base': url,
            'auth': {'active': false},
            'feature': {
              'log': {'active': true, 'logger': (dynamic _record) {}},
            },
          })));
          equal(text, (await _fetchAsEntity(clients.last, '$url/json'))['body'],
              'with the log feature');
        } else {
          print('skip - the log feature keeps the text (this SDK has no log feature)');
        }
      } finally {
        for (final client in clients) {
          client.close();
        }
        await server.close(force: true);
      }
    });
  });

  // A connection that ends in the middle of an answer.
  test('fetcher:an answer that breaks off is no answer', (t) async {
    final lines = 'data: one\n\n' * 40;
    final record = {'id': 'mock01', 'title': 'x' * 300};
    final kinds = <(String, String, dynamic)>[
      ('application/json', jsonEncode(record), record),
      ('text/event-stream', lines, {r'$body': lines}),
    ];

    List<int> half(List<int> data) => data.sublist(0, data.length >> 1);
    List<int> chunk(List<int> data) => [
          ...latin1.encode(data.length.toRadixString(16) + '\r\n'),
          ...data,
          ...latin1.encode('\r\n')
        ];
    String length(List<int> data) => 'Content-Length: ${data.length}';
    const chunked = 'Transfer-Encoding: chunked';
    const zipped = 'Content-Encoding: gzip\r\n';

    // Each way to end: the headers, what is sent of the body, and whether that is
    // all of it. A platform whose gzip decoder stops at a member's end cannot read
    // two.
    List<(String, String, List<int>, bool)> forms(String text) {
      final data = utf8.encode(text);
      final gz = gzip.encode(data);
      final two = [
        ...gzip.encode(half(data)),
        ...gzip.encode(data.sublist(data.length >> 1))
      ];
      List<int> less(List<int> all, int count) =>
          all.sublist(0, all.length - count);
      return [
        ('at its end', length(data), data, true),
        ('at the end of its connection', 'X-Cut: 0', data, true),
        ('short of its length', length(data), half(data), false),
        ('between two chunks', chunked, chunk(half(data)), false),
        ('inside a chunk', chunked, half(chunk(data)), false),
        ('at the end of its gzip data', zipped + length(gz), gz, true),
        if (gzip.decode(two).length == data.length)
          ('at the end of its second gzip member', zipped + length(two), two, true),
        ('short of its gzip data\'s length', zipped + length(gz), half(gz), false),
        for (final count in [1, 4, 8, 9, gz.length >> 1, gz.length - 12])
          ('$count byte(s) short of its gzip data', zipped + length(less(gz, count)),
            less(gz, count), false),
        ('inside its gzip data, by the connection\'s end', zipped + 'X-Cut: 1',
          half(gz), false),
      ];
    }

    var whole = 0;
    var broken = 0;
    final misread = <String>[];
    for (final (type, text, want) in kinds) {
      for (final (form, headers, sent, complete) in forms(text)) {
        final server = await ServerSocket.bind(InternetAddress.loopbackIPv4, 0);
        server.listen((sock) {
          sock.done.ignore();
          var heard = false;
          sock.listen((_data) async {
            if (heard) {
              return;
            }
            heard = true;
            sock.add(latin1.encode('HTTP/1.1 200 OK\r\nContent-Type: $type\r\n'
                '$headers\r\nConnection: close\r\n\r\n'));
            sock.add(sent);
            await sock.flush();
            await sock.close();
          }, onError: (_e) {});
        });
        final url = 'http://127.0.0.1:${server.port}';
        final client = _live(url, _bare());
        try {
          final ctx = await _asked(client, url);
          final raw = await client.direct({'path': 'a'});
          final told = '$type that ends $form: ${ctx.result.err} ${raw['err']}';
          if (complete) {
            whole++;
          } else {
            broken++;
          }
          if (complete
              ? !deq([true, want, true], [ctx.result.ok, ctx.result.body, raw['ok']])
              : true == ctx.result.ok || true == raw['ok']) {
            misread.add(told);
          }
        } finally {
          client.close();
          await server.close();
        }
      }
    }
    print('answers: $whole whole and $broken cut short, ${misread.length} misread');
    deepEqual([], misread);
  });

  // A server hears the method a call asks for, and a HEAD's answer states a
  // length but has no body.
  test('fetcher:a direct request goes out under the method it names', (t) async {
    const methods = ['HEAD', 'OPTIONS', 'PURGE'];
    final server = await ServerSocket.bind(InternetAddress.loopbackIPv4, 0);
    server.listen((sock) {
      sock.done.ignore();
      sock.listen((data) async {
        final heard = latin1.decode(data).split(' ').first;
        final item = utf8.encode('{"id":"e1"}');
        final head = 'HEAD' == heard;
        sock.add(latin1.encode('HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n'
            '${head ? 'Content-Encoding: gzip\r\n' : ''}'
            'Content-Length: ${item.length}\r\nX-Asked: $heard\r\n'
            'Connection: close\r\n\r\n'));
        if (!head) {
          sock.add(item);
        }
        await sock.flush();
        await sock.close();
      }, onError: (_e) {});
    });
    final client = _live('http://127.0.0.1:${server.port}', {
      'allow': {'method': methods},
      ..._bare(),
    });
    try {
      final heard = <String>[];
      for (final method in methods) {
        for (final given in [method, method.toLowerCase()]) {
          final res = await client.direct({'path': 'a', 'method': given});
          deepEqual(
              [null, true, 200, method, 'HEAD' == method ? null : {'id': 'e1'}],
              [
                res['err'],
                res['ok'],
                res['status'],
                res['headers']['x-asked'],
                res['data']
              ],
              given);
        }
        heard.add(method);
      }
      final refused = await client.direct({'path': 'a', 'method': 'TRACE'});
      deepEqual([false, 'spec_method_allow'],
          [refused['ok'], errcode(refused['err'])]);
      ok(refused['err'].message.contains('"HEAD,OPTIONS,PURGE"'),
          refused['err'].message);
      print('methods: ${heard.join(', ')} went out as given, and TRACE was refused');
    } finally {
      client.close();
      await server.close();
    }
  });

  // A server that would go on for as long as it is heard.
  test('fetcher:an event stream is read to one byte past limit.buffer', (t) async {
    const most = 64;
    const last = 2000;
    final line = utf8.encode('data: one\n\n');
    var sent = 0;
    final left = Completer<void>();
    final server = await ServerSocket.bind(InternetAddress.loopbackIPv4, 0);
    server.listen((sock) {
      var gone = false;
      void leave() {
        gone = true;
        // A socket left open keeps the program from exiting.
        sock.destroy();
        if (!left.isCompleted) {
          left.complete();
        }
      }

      sock.done.then((_v) => leave(), onError: (_e) => leave());
      sock.listen((_data) async {
        sock.add(latin1.encode('HTTP/1.1 200 OK\r\n'
            'Content-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n'));
        while (!gone && sent < last) {
          sent++;
          sock.add([
            ...latin1.encode('${line.length.toRadixString(16)}\r\n'),
            ...line,
            ...latin1.encode('\r\n')
          ]);
          await Future.delayed(Duration(milliseconds: 2));
        }
        if (!gone) {
          sock.add(latin1.encode('0\r\n\r\n'));
          await sock.flush();
          await sock.close();
        }
      }, onError: (_e) => leave(), onDone: leave);
    });
    final url = 'http://127.0.0.1:${server.port}';
    final client = _live(url, {
      'limit': {'buffer': most},
      ..._bare(),
    });
    try {
      final err = (await _asked(client, url)).result.err;
      equal('response_too_large', errcode(err), '$err');
      await left.future.timeout(Duration(seconds: 5));
      ok(sent < last >> 2, 'the server sent on to chunk $sent');
      print('event stream: let go past $most byte(s), at chunk $sent of $last');

      // One that states a length past the bound is not waited for.
      final silent = await _Silent.start('HTTP/1.1 200 OK\r\n'
          'Content-Type: text/event-stream\r\nContent-Length: 1000\r\n\r\ndata: one\n\n');
      final stated = _live(silent.url, {
        'limit': {'buffer': most},
        ..._bare(),
      });
      try {
        final refused = (await _asked(stated, silent.url)
                .timeout(Duration(seconds: 5)))
            .result
            .err;
        equal('response_too_large', errcode(refused), '$refused');
        ok(refused.message.contains('of 1000 bytes exceeds'), refused.message);
        ok(await silent.allClosed(Duration(seconds: 5)),
            'the connection stayed open');
      } finally {
        stated.close(force: true);
        await silent.stop();
      }
    } finally {
      client.close(force: true);
      await server.close();
    }
  });

  test('fetcher:a raw request reads an event stream whole', (t) async {
    final server = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
    final text = '\uFEFF' + 'data: one\n\n' * 40;
    server.listen((req) async {
      req.response.headers.contentType = ContentType('text', 'event-stream');
      req.response.add(utf8.encode(text));
      await req.response.close();
    });
    final url = 'http://127.0.0.1:${server.port}';
    final client = _live(url, {
      'limit': {'buffer': 64},
      ..._bare(),
    });
    try {
      final res = await client.direct({'path': '/a'});
      deepEqual([null, true, 440], [res['err'], res['ok'], res['data'].length]);
      equal(res['data'], res['text']);
    } finally {
      client.close();
      await server.close(force: true);
    }
  });

  describe('fetcher:the cache', () {
    test('a JSON, a text and an empty body read the same through the cache',
        (t) async {
      if (!config.hasFeature('cache')) {
        print('skip - the cache (this SDK has no cache feature)');
        return;
      }
      final server = await _answers();
      final url = 'http://127.0.0.1:${server.port}';
      final clients = <ProjectNameSDK>[_live(url)];
      try {
        for (final path in ['/json', '/page', '/blank']) {
          // dart:io declares text/plain for a body given no type, so only
          // the JSON body is stored.
          final stored = '/json' == path ? 1 : 0;
          final want = {'hit': stored, 'miss': stored, 'bypass': 2 - 2 * stored};

          final direct = _directShown(await clients[0].direct({'path': path}));
          clients.add(_live(url, _cached()));
          for (final turn in ['first', 'again']) {
            deepEqual(direct,
                _directShown(await clients.last.direct({'path': path})),
                'direct $path, $turn');
          }
          deepEqual(want, clients.last.track['cache'], 'direct $path');

          final op = await _opShown(clients[0], url + path);
          clients.add(_live(url, _cached()));
          for (final turn in ['first', 'again']) {
            deepEqual(op, await _opShown(clients.last, url + path),
                'operation $path, $turn');
          }
          deepEqual(want, clients.last.track['cache'], 'operation $path');
        }
      } finally {
        for (final client in clients) {
          client.close();
        }
        await server.close(force: true);
      }
    });

    test('an entry kept without its text does not answer a read that shows it',
        (t) async {
      if (!config.hasFeature('cache')) {
        print('skip - the cache (this SDK has no cache feature)');
        return;
      }
      final local = await _Local.start();
      final client = _live(local.url, _cached());
      final url = '${local.url}/thing';
      try {
        final first = await _fetchAsEntity(client, url);
        equal(null, first['body'], 'an operation was handed text it does not read');

        final read = await _fetchAsReader(client, url);
        equal('{"path": "/thing"}', read['body']);
        deepEqual({'path': '/thing'}, read['json']());

        final again = await _fetchAsEntity(client, url);
        equal(null, again['body']);
        deepEqual({'path': '/thing'}, again['json']());
        equal(true, again['parsed']);

        equal(2, local.paths.length);
        deepEqual({'hit': 1, 'miss': 2, 'bypass': 0}, client.track['cache']);
      } finally {
        client.close();
        await local.server.close(force: true);
      }
    });

    test('a body the caller\'s fetch cannot parse passes on unstored', (t) async {
      if (!config.hasFeature('cache')) {
        print('skip - the cache (this SDK has no cache feature)');
        return;
      }
      Future<dynamic> fetch(dynamic _url, dynamic _init) async => {
            'status': 200,
            'statusText': 'OK',
            'headers': <String, dynamic>{'content-type': 'text/plain'},
            'body': 'a note',
            'json': () => jsonDecode('a note'),
          };
      const url = 'http://127.0.0.1:9/note';
      final plain = _live('http://127.0.0.1:9', {
        'system': {'fetch': fetch}
      });
      final cached = _live('http://127.0.0.1:9', {
        'system': {'fetch': fetch},
        ..._cached(),
      });

      final direct = _directShown(await plain.direct({'path': '/note'}));
      final op = await _opShown(plain, url);
      ok(op['err'].toString().contains('expected JSON, got text/plain'),
          op['err'].toString());
      for (final turn in ['first', 'again']) {
        deepEqual(direct, _directShown(await cached.direct({'path': '/note'})),
            'direct, $turn');
        deepEqual(op, await _opShown(cached, url), 'operation, $turn');
      }
      deepEqual({'hit': 0, 'miss': 0, 'bypass': 4}, cached.track['cache']);
    });
  });

  describe('feature:test mock envelope', () {
    test('a list whose items each wrap the record answers the wrappers', (t) {
      final spec = [r'`$EACH`', 'body', {r'`$MERGE`': '`.badge`'}];
      final out = mockEnvelope(spec, [{'id': 'b1'}, {'id': 'b2'}]);
      deepEqual([{'badge': {'id': 'b1'}}, {'badge': {'id': 'b2'}}], out);
      deepEqual([{'id': 'b1'}, {'id': 'b2'}], vs.transform({'body': out}, spec));
    });

    test('a deeper response path answers every segment', (t) {
      final one = mockEnvelope('`body.data.thing`', {'id': 'g1'});
      deepEqual({'data': {'thing': {'id': 'g1'}}}, one);
      deepEqual({'id': 'g1'}, vs.transform({'body': one}, '`body.data.thing`'));
      final many = mockEnvelope('`body.data.things`', [{'id': 'g1'}, {'id': 'g2'}]);
      deepEqual([{'id': 'g1'}, {'id': 'g2'}], vs.transform({'body': many}, '`body.data.things`'));
    });
  });
}
