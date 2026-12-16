import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data' show BytesBuilder, Uint8List;

import 'voxgig_struct.dart' as vs;

// Several CDNs refuse a library's own agent, so a request without one
// carries the browser-shaped agent the other targets send.
const defaultUserAgent = 'Mozilla/5.0 (compatible; ProjectNameSDK/1.0)';

// Make HTTP call using dart:io. Replace this utility for mocking etc.
Future<dynamic> fetcher(dynamic ctx, dynamic fullurl, dynamic fetchdef) async {
  if ('live' != ctx.client.mode) {
    return ctx.error(
        'fetch_mode_block',
        'Request blocked by mode: "' +
            ctx.client.mode.toString() +
            '" (URL was: "' +
            fullurl.toString() +
            '")');
  }

  final options = ctx.client.options();

  if (true == vs.getpath(options, 'feature.test.active')) {
    return ctx.error(
        'fetch_test_block',
        'Request blocked as test feature is active' +
            ' (URL was: "' +
            fullurl.toString() +
            '")');
  }

  final fetch = vs.getpath(options, 'system.fetch') ?? httpFetch;

  // The SDK's own transport; a supplied one is the caller's, and a mock sends
  // nothing.
  if (identical(fetch, httpFetch)) {
    final refused = getOnlyRefusal(ctx, fullurl, fetchdef);
    if (null != refused) {
      return refused;
    }
    return _clientFetch(
        ctx.client, fullurl, fetchdef, showsText(ctx, options));
  }

  final response = await Future.value(fetch(fullurl, fetchdef));

  return response;
}

// Only an entity operation reads the parsed body alone. direct() returns the
// text, the log feature records the response, and an extend feature's hooks
// can read it.
bool showsText(dynamic ctx, dynamic options) {
  final extend = vs.getprop(options, 'extend');
  return null == ctx.entity ||
      true == vs.getpath(options, 'feature.log.active') ||
      (extend is List && extend.isNotEmpty);
}

const GETONLY_ENV = 'VOXGIG_GETONLY_GUARD';

// A GET-only live run refuses any other method before it is sent. The error
// names the path alone: the query can carry a credential.
dynamic getOnlyRefusal(dynamic ctx, dynamic fullurl, dynamic fetchdef) {
  final method =
      (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString().toUpperCase();
  if ('TRUE' != Platform.environment[GETONLY_ENV] || 'GET' == method) {
    return null;
  }
  final url = fullurl.toString();
  final scheme = url.indexOf('://');
  final rest = scheme < 0
      ? url
      : url.substring(scheme + 3).replaceFirst(RegExp(r'^[^/?#]*'), '');
  final path = rest.split(RegExp(r'[?#]'))[0];
  return ctx.error('fetch_getonly_block',
      '[GET-ONLY GUARD] blocked ' + method + ' ' + ('' == path ? '/' : path));
}

// Default live transport over dart:io HttpClient. Returns a transport-shaped
// map: { status, statusText, headers, body, json } — the same shape as the
// test feature's mock, so the result pipeline treats both identically, plus
// `unreadable` and `parsed`. A `timeout` in the fetch definition bounds the
// whole request, in ms.
//
// Called directly, each request has a connection of its own. Set as
// `system.fetch`, the default, an SDK client sends through _clientFetch.
Future<dynamic> httpFetch(dynamic fullurl, dynamic fetchdef) =>
    _alone(fullurl, fetchdef, true);

// On a client of its own, closed when the request ends, so a bound covers the
// connect as well.
Future<dynamic> _alone(
    dynamic fullurl, dynamic fetchdef, bool keepText) async {
  final client = _httpClient(proxyRoute(fetchdef));
  final bound = _bound(fetchdef);
  if (null != bound) {
    client.connectionTimeout = bound;
  }
  try {
    final sent = _send(client, fullurl, fetchdef, keepText);
    return await (null == bound ? sent : sent.timeout(bound));
  } finally {
    client.close(force: true);
  }
}

Duration? _bound(dynamic fetchdef) {
  final limit = vs.getprop(fetchdef, 'timeout');
  return limit is num && 0 < limit ? Duration(milliseconds: limit.toInt()) : null;
}

// A request with no route keeps HttpClient's own default, which takes a proxy
// from http_proxy, https_proxy and no_proxy in the environment.
HttpClient _httpClient(String? route) {
  final http = HttpClient();
  if (null != route) {
    http.findProxy = (_url) => route;
  }
  return http;
}

// The `proxy` a fetch definition names, as HttpClient.findProxy spells it, or
// null for none. HttpClient reaches a proxy over http alone, and tunnels an
// https request through it with CONNECT.
String? proxyRoute(dynamic fetchdef) {
  final given = vs.getprop(fetchdef, 'proxy');
  if (given is! String || '' == given.trim()) {
    return null;
  }
  final text = given.trim();
  final uri = Uri.tryParse(text.contains('://') ? text : 'http://' + text);
  if (null == uri) {
    throw const HttpException('proxy: the proxy URL cannot be read');
  }
  if ('' == uri.host) {
    throw const HttpException('proxy: the proxy URL names no host');
  }
  if ('http' != uri.scheme.toLowerCase()) {
    throw HttpException(
        'proxy: dart:io reaches a proxy over http only, not ' + uri.scheme);
  }
  final host = uri.host.contains(':') ? '[${uri.host}]' : uri.host;
  final address = host + ':' + uri.port.toString();
  if ('' == uri.userInfo) {
    return 'PROXY ' + address;
  }
  final pair = _credentials(uri.userInfo);
  // HttpClient sends Basic credentials as it reads them back from the route:
  // split at the first colon, each side trimmed, neither empty, no semicolon.
  final colon = pair.indexOf(':');
  final user = pair.substring(0, colon).trim();
  final password = pair.substring(colon + 1).trim();
  if ('' == user ||
      '' == password ||
      pair.contains(';') ||
      '$user:$password' != pair) {
    throw const HttpException('proxy: HttpClient cannot send the user and'
        ' password of the proxy URL: one is empty, holds a semicolon, or'
        ' starts or ends with white space');
  }
  return 'PROXY ' + pair + '@' + address;
}

String _credentials(String info) {
  final at = info.indexOf(':');
  try {
    return Uri.decodeComponent(at < 0 ? info : info.substring(0, at)) +
        ':' +
        (at < 0 ? '' : Uri.decodeComponent(info.substring(at + 1)));
  } catch (_e) {
    throw const HttpException(
        'proxy: the user or password of the proxy URL cannot be decoded');
  }
}

// RFC 9110's idempotent methods: one may be sent again when the kept-alive
// connection it went out on turns out to have been closed by the server.
const _resendable = {'GET', 'HEAD', 'OPTIONS', 'TRACE', 'PUT', 'DELETE'};

// A connection idle this long is closed, and a program that never calls the
// client's close() exits this long after its last response.
const _idleTimeout = Duration(seconds: 1);

// The connections one SDK client keeps between requests, on one HttpClient
// for each proxy route and one for requests with none.
class _Connections {
  final Map<String, HttpClient> _http = {};

  // When each connection last finished a response, by its socket's addresses.
  final Map<String, int> _finished = {};

  HttpClient open(String? route) =>
      _http[route ?? ''] ??= _httpClient(route)..idleTimeout = _idleTimeout;

  bool reused(String? socket) => null != socket && _finished.containsKey(socket);

  // False once close() has run, whose force cuts a request off on purpose.
  bool current(HttpClient http) => _http.values.any((h) => identical(h, http));

  void finish(String? socket) {
    final now = DateTime.now().millisecondsSinceEpoch;
    final kept = 2 * _idleTimeout.inMilliseconds;
    _finished.removeWhere((_k, at) => now - at > kept);
    if (null != socket) {
      _finished[socket] = now;
    }
  }

  void close(bool force) {
    final all = _http.values.toList();
    _http.clear();
    _finished.clear();
    for (final http in all) {
      http.close(force: force);
    }
  }
}

final Expando<_Connections> _connections = Expando();

class _Stale implements Exception {
  const _Stale();
}

// A request that can go out again, and carries no bound of its own, shares
// its SDK client's kept-alive connections; any other has one of its own.
Future<dynamic> _clientFetch(
    dynamic owner, dynamic fullurl, dynamic fetchdef, bool keepText) async {
  final method =
      (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString().toUpperCase();
  if (null == owner ||
      null != _bound(fetchdef) ||
      !_resendable.contains(method)) {
    return _alone(fullurl, fetchdef, keepText);
  }
  final route = proxyRoute(fetchdef);
  final conns = _connections[owner] ??= _Connections();
  try {
    return await _send(conns.open(route), fullurl, fetchdef, keepText, conns);
  } on _Stale {
    return _alone(fullurl, fetchdef, keepText);
  }
}

// Ends the connections an SDK client keeps: idle ones at once, and one that
// carries a request when its response ends, or at once with `force`.
void closeConnections(dynamic owner, {bool force = false}) {
  if (null != owner) {
    _connections[owner]?.close(force);
  }
}

String? _socketOf(HttpConnectionInfo? info) => null == info
    ? null
    : '${info.remoteAddress.address} ${info.remotePort} ${info.localPort}';

final _jsonBytes = utf8.decoder.fuse(json.decoder);

// A fetch definition's `signal`. abort() ends the request that carries it,
// and refuses any later one; onAbort() adds an action to the abort, and
// returns the function that takes it back.
class FetchSignal {
  bool _aborted = false;
  final Set<void Function()> _actions = {};

  bool get aborted => _aborted;

  void abort() {
    if (!_aborted) {
      _aborted = true;
      final actions = _actions.toList();
      _actions.clear();
      for (final action in actions) {
        action();
      }
    }
  }

  void Function() onAbort(void Function() action) {
    if (_aborted) {
      action();
      return () {};
    }
    _actions.add(action);
    return () {
      _actions.remove(action);
    };
  }
}

class _Abandoned implements Exception {
  const _Abandoned();

  @override
  String toString() => 'request aborted by its fetch definition signal';
}

// Ends a request whose signal aborts: one not yet sent is refused, one waiting
// for its response is aborted, and one part way through its body is no longer
// read. Its connection is dropped, and a client of the request's own is
// closed, which also cancels its connect.
class _Stop {
  final HttpClient? _own;
  void Function()? _off;
  bool aborted = false;
  HttpClientRequest? _request;
  StreamSubscription<List<int>>? _read;
  Completer<Uint8List>? _body;

  _Stop(dynamic signal, this._own) {
    if (signal is FetchSignal) {
      if (signal.aborted) {
        throw const _Abandoned();
      }
      _off = signal.onAbort(_abort);
    }
  }

  void done() {
    _off?.call();
    _off = null;
  }

  void _abort() {
    aborted = true;
    _request?.abort(const _Abandoned());
    _read?.cancel();
    final body = _body;
    if (null != body && !body.isCompleted) {
      body.completeError(const _Abandoned());
    }
    _own?.close(force: true);
  }

  void started(HttpClientRequest req) {
    _request = req;
    if (aborted) {
      req.abort(const _Abandoned());
      req.done.ignore();
      throw const _Abandoned();
    }
  }

  Future<Uint8List> read(Stream<List<int>> stream) {
    final all = BytesBuilder(copy: false);
    final body = _body = Completer<Uint8List>();
    _read = stream.listen(all.add, onError: (Object err, StackTrace st) {
      if (!body.isCompleted) {
        body.completeError(err, st);
      }
    }, onDone: () {
      if (!body.isCompleted) {
        body.complete(all.takeBytes());
      }
    }, cancelOnError: true);
    if (aborted) {
      _abort();
    }
    return body.future;
  }
}

Future<dynamic> _send(
    HttpClient client, dynamic fullurl, dynamic fetchdef, bool keepText,
    [_Connections? conns]) async {
  final stop =
      _Stop(vs.getprop(fetchdef, 'signal'), null == conns ? client : null);
  try {
    return await _sendTo(client, fullurl, fetchdef, keepText, conns, stop);
  } finally {
    stop.done();
  }
}

// A body is decoded straight from its bytes to JSON, and its text is kept only
// where something reads it, or where it is not JSON or not a success.
Future<dynamic> _sendTo(HttpClient client, dynamic fullurl, dynamic fetchdef,
    bool keepText, _Connections? conns, _Stop stop) async {
  final uri = Uri.parse(fullurl.toString());
  final method =
      (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString();

  final HttpClientRequest req;
  try {
    req = await client.openUrl(method, uri);
  } catch (_e) {
    if (stop.aborted) {
      throw const _Abandoned();
    }
    rethrow;
  }
  stop.started(req);
  final socket = null == conns ? null : _socketOf(req.connectionInfo);
  final reused = null != conns && conns.reused(socket);

  // Manual redirects: fetchdef['redirect'] == 'manual' surfaces a 3xx as
  // an ordinary response instead of auto-following it — HttpClient would
  // otherwise replay the request, headers included, against whatever host
  // Location names. Set by the station feature's transport middleware
  // under an egress hosts policy (mirrors the ts fetch option).
  if ('manual' == vs.getprop(fetchdef, 'redirect')) {
    req.followRedirects = false;
  }

  var headers = vs.getprop(fetchdef, 'headers');
  if (headers is! Map && fetchdef is Map) {
    headers = <String, dynamic>{};
    fetchdef['headers'] = headers;
  }
  var hasAgent = false;
  if (headers is Map) {
    headers.forEach((k, v) {
      if (null != v) {
        if ('user-agent' == k.toString().toLowerCase()) hasAgent = true;
        req.headers.set(k.toString(), v.toString());
      }
    });
  }
  // Recorded with the headers the request sent.
  if (!hasAgent) {
    req.headers.set('user-agent', defaultUserAgent);
    if (headers is Map) headers['user-agent'] = defaultUserAgent;
  }

  final body = vs.getprop(fetchdef, 'body');
  if (null != body) {
    if (null == req.headers.value('content-type')) {
      req.headers.set('content-type', 'application/json');
    }
    req.write(body.toString());
  }

  final HttpClientResponse res;
  try {
    res = await req.close();
  } on IOException {
    // A kept-alive connection the server closed as the request went out.
    if (null != conns && reused && conns.current(client)) {
      throw const _Stale();
    }
    rethrow;
  }
  final keep = keepText || 200 > res.statusCode || 300 <= res.statusCode;
  String? text = keep ? utf8.decode(await stop.read(res)) : null;

  dynamic parsed;
  var unreadable = false;
  var read = false;
  if (null != text) {
    if ('' != text.trim()) {
      try {
        parsed = jsonDecode(text);
        read = true;
      } catch (_e) {
        unreadable = true;
      }
    }
  } else {
    final whole = await stop.read(res);
    try {
      parsed = _jsonBytes.convert(whole);
      read = true;
    } on FormatException {
      text = utf8.decode(whole);
      unreadable = '' != text.trim();
    }
  }
  conns?.finish(socket);

  final hmap = <String, dynamic>{};
  res.headers.forEach((name, values) {
    hmap[name.toLowerCase()] = values.join(', ');
  });

  dynamic jsonBody() => parsed;

  return {
    'status': res.statusCode,
    'statusText': res.reasonPhrase,
    'headers': hmap,
    'body': null == text || '' == text ? null : text,
    'json': jsonBody,
    'unreadable': unreadable,
    'parsed': read,
  };
}
