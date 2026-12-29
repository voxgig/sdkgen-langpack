import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

import 'voxgig_struct.dart' as vs;

import 'CleanUtility.dart' show cleanSecret;
import 'MediaUtility.dart' show headerValue, isEventStream, jsonText;
import 'OptionUtility.dart' show OPTION, featureOption, option;
import 'ResultBodyUtility.dart' show eventBytes;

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

  if (true == featureOption(ctx, 'test', 'active')) {
    return ctx.error(
        'fetch_test_block',
        'Request blocked as test feature is active' +
            ' (URL was: "' +
            fullurl.toString() +
            '")');
  }

  final fetch = option(ctx, OPTION['system.fetch']) ?? httpFetch;

  // The SDK's own transport; a supplied one is the caller's, and a mock sends
  // nothing.
  if (identical(fetch, httpFetch)) {
    final refused = getOnlyRefusal(ctx, fullurl, fetchdef);
    if (null != refused) {
      return refused;
    }
    final keepText = showsText(ctx);
    final most = eventBytes(ctx);
    Future<dynamic> send(dynamic url, dynamic def) =>
        _clientFetch(ctx.client, url, def, keepText, most);
    return _follows(fetchdef)
        ? _followRedirects(ctx, send, fullurl, fetchdef)
        : send(fullurl, fetchdef);
  }

  final response = await Future.value(fetch(fullurl, fetchdef));

  return response;
}

// Only an entity operation reads the parsed body alone. direct() returns the
// text, the log feature records the response, and an extend feature's hooks
// can read it.
bool showsText(dynamic ctx) {
  final extend = option(ctx, OPTION['extend']);
  return null == ctx.entity ||
      true == featureOption(ctx, 'log', 'active') ||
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

const REDIRECT_STATUS = [301, 302, 303, 307, 308];
const REDIRECT_MAX = 5;
const CREDENTIAL_HEADERS = ['authorization', 'cookie', 'proxy-authorization'];

bool _follows(dynamic fetchdef) {
  final redirect = vs.getprop(fetchdef, 'redirect');
  return null == redirect || 'follow' == redirect;
}

// The scheme, host and port of an http URL, or '' for any other text.
String originOf(String url) {
  try {
    return Uri.parse(url).origin;
  } catch (_e) {
    return '';
  }
}

// What a hop to another origin keeps of the caller's headers: a client's
// call drops each secret, by its name or its value. With no context no secret
// value is known, so Accept and Content-Type alone go on.
bool _keptAcross(dynamic ctx, String name, dynamic value) {
  final lower = name.toLowerCase();
  if (null == ctx) {
    return 'accept' == lower || 'content-type' == lower;
  }
  return !CREDENTIAL_HEADERS.contains(lower) &&
      true != (ctx.utility?.cleanSecret ?? cleanSecret)(ctx, name, value);
}

// HttpClient sends every custom header on wherever a redirect points, so the
// SDK follows one itself: each hop passes the GET-only guard; past REDIRECT_MAX
// hops, or where a body would change origin, the 3xx answers.
Future<dynamic> _followRedirects(
    dynamic ctx,
    Future<dynamic> Function(dynamic url, dynamic def) fetch,
    dynamic fullurl,
    dynamic fetchdef) async {
  var url = fullurl.toString();
  dynamic def = fetchdef;
  final bound = _bound(fetchdef);
  final clock = Stopwatch()..start();

  for (var hops = 0;; hops++) {
    final res = await fetch(url, def);

    final status = vs.getprop(res, 'status');
    final location = vs.getprop(vs.getprop(res, 'headers'), 'location');
    if (location is! String ||
        '' == location ||
        !REDIRECT_STATUS.contains(status) ||
        REDIRECT_MAX <= hops) {
      return res;
    }

    final String next;
    try {
      next = Uri.parse(url).resolve(location).toString();
    } on FormatException {
      return res;
    }

    // As the platform does: a 303, or a 301 or 302 to a POST, becomes a GET.
    final method =
        (vs.getprop(def, 'method', 'GET') ?? 'GET').toString().toUpperCase();
    final toget = 303 == status
        ? 'HEAD' != method && 'GET' != method
        : 'POST' == method && 307 != status && 308 != status;
    final cross = originOf(next) != originOf(url);
    final body = toget ? null : vs.getprop(def, 'body');

    if (null != body && cross) {
      return res;
    }

    final headers = <String, dynamic>{};
    final given = vs.getprop(def, 'headers');
    if (given is Map) {
      given.forEach((name, value) {
        final key = name.toString();
        final dropped = (toget && key.toLowerCase().startsWith('content-')) ||
            (cross && !_keptAcross(ctx, key, value));
        if (!dropped) {
          headers[key] = value;
        }
      });
    }

    final nextdef = <String, dynamic>{};
    if (def is Map) {
      def.forEach((k, v) => nextdef[k.toString()] = v);
    }
    nextdef['method'] = toget ? 'GET' : method;
    nextdef['headers'] = headers;
    if (null == body) {
      nextdef.remove('body');
    } else {
      nextdef['body'] = body;
    }
    if (null != bound) {
      final left = (bound - clock.elapsed).inMilliseconds;
      if (left < 1) {
        throw TimeoutException('redirect chain outlasted its timeout', bound);
      }
      nextdef['timeout'] = left;
    }

    final refused = null == ctx ? null : getOnlyRefusal(ctx, next, nextdef);
    if (null != refused) {
      return refused;
    }

    url = next;
    def = nextdef;
  }
}

// Default live transport over dart:io HttpClient. Returns a transport-shaped
// map: { status, statusText, headers, body, json } — the same shape as the
// test feature's mock, so the result pipeline treats both identically, plus
// `url`, `unreadable`, `parsed` and `bytes`. A `timeout` in the fetch
// definition bounds the whole request, every hop of a redirect included, in ms.
//
// Called directly, each request has a connection of its own. Set as
// `system.fetch`, the default, an SDK client sends through _clientFetch.
Future<dynamic> httpFetch(dynamic fullurl, dynamic fetchdef) {
  Future<dynamic> alone(dynamic url, dynamic def) =>
      _alone(url, def, true, null);
  return _follows(fetchdef)
      ? _followRedirects(null, alone, fullurl, fetchdef)
      : alone(fullurl, fetchdef);
}

// On a client of its own, closed when the request ends, so a bound covers the
// connect as well.
Future<dynamic> _alone(
    dynamic fullurl, dynamic fetchdef, bool keepText, int? most) async {
  final client = _httpClient(proxyRoute(fetchdef));
  final bound = _bound(fetchdef);
  if (null != bound) {
    client.connectionTimeout = bound;
  }
  try {
    final sent = _send(client, fullurl, fetchdef, keepText, most);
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
//
// It hands gzip data that breaks off over as whole, so _bodyOf decodes it.
HttpClient _httpClient(String? route) {
  final http = HttpClient()..autoUncompress = false;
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
Future<dynamic> _clientFetch(dynamic owner, dynamic fullurl, dynamic fetchdef,
    bool keepText, int? most) async {
  final method =
      (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString().toUpperCase();
  if (null == owner ||
      null != _bound(fetchdef) ||
      !_resendable.contains(method)) {
    return _alone(fullurl, fetchdef, keepText, most);
  }
  final route = proxyRoute(fetchdef);
  final conns = _connections[owner] ??= _Connections();
  try {
    return await _send(
        conns.open(route), fullurl, fetchdef, keepText, most, conns);
  } on _Stale {
    return _alone(fullurl, fetchdef, keepText, most);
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

// Settles as `wait` does unless the request's signal aborts first, which runs
// `stop` and fails as the request does.
Future<T> untilAbort<T>(Future<T> wait, dynamic fetchdef,
    [void Function()? stop]) {
  final signal = vs.getprop(fetchdef, 'signal');
  if (signal is! FetchSignal) {
    return wait;
  }
  final out = Completer<T>();
  final off = signal.onAbort(() {
    if (!out.isCompleted) {
      out.completeError(const _Abandoned());
      stop?.call();
    }
  });
  wait.then((T value) {
    off();
    if (!out.isCompleted) {
      out.complete(value);
    }
  }, onError: (Object err, StackTrace st) {
    off();
    if (!out.isCompleted) {
      out.completeError(err, st);
    }
  });
  return out.future;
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

  // The whole body, or at least its first `most` bytes: what is left of it is
  // never read, and the connection is dropped.
  Future<Uint8List> read(Stream<List<int>> stream, [int? most]) {
    final all = BytesBuilder(copy: false);
    final body = _body = Completer<Uint8List>();
    void whole() {
      if (!body.isCompleted) {
        body.complete(all.takeBytes());
      }
    }

    void enough() {
      if (null != most && most <= all.length) {
        _read?.cancel();
        whole();
      }
    }

    _read = stream.listen((chunk) {
      all.add(chunk);
      enough();
    }, onError: (Object err, StackTrace st) {
      if (!body.isCompleted) {
        body.completeError(err, st);
      }
    }, onDone: whole, cancelOnError: true);
    enough();
    if (aborted) {
      _abort();
    }
    return body.future;
  }
}

Future<dynamic> _send(HttpClient client, dynamic fullurl, dynamic fetchdef,
    bool keepText, int? most,
    [_Connections? conns]) async {
  final stop =
      _Stop(vs.getprop(fetchdef, 'signal'), null == conns ? client : null);
  try {
    return await _sendTo(
        client, fullurl, fetchdef, keepText, most, conns, stop);
  } finally {
    stop.done();
  }
}

// As fetch's text() reads a body: a byte sequence that is not UTF-8 becomes
// U+FFFD, so a redirect's page in another charset is still followed.
String _text(List<int> bytes) => utf8.decode(bytes, allowMalformed: true);

// The bytes of JSON as its parser takes them, without a byte-order mark.
List<int> _unmarked(Uint8List bytes) => 2 < bytes.length &&
        0xEF == bytes[0] &&
        0xBB == bytes[1] &&
        0xBF == bytes[2]
    ? Uint8List.sublistView(bytes, 3)
    : bytes;

Future<Uint8List> _bodyOf(_Stop stop, HttpClientResponse res,
    Map<String, dynamic> headers, int? most) async {
  final coding = (headers['content-encoding'] ?? '').toString();
  if ('gzip' != coding.trim().toLowerCase()) {
    return stop.read(res, most);
  }
  final sent = BytesBuilder(copy: false);
  final whole = await stop.read(
      res.map<List<int>>((chunk) {
        sent.add(chunk);
        return chunk;
      }).transform(gzip.decoder),
      most);
  if ((null == most || whole.length < most) &&
      _brokeOff(sent.takeBytes(), whole.length)) {
    throw const HttpException('the gzip data of the body broke off');
  }
  return whole;
}

// Whether gzip data lacks the end that states the length of what it holds. The
// end of several members states that of the last alone, so no such data is judged.
bool _brokeOff(Uint8List sent, int length) {
  if (sent.isEmpty || 0x1F != sent[0]) {
    return false;
  }
  if (sent.length < 18) {
    return true;
  }
  final stated = ByteData.sublistView(sent, sent.length - 4);
  if (length % 0x100000000 == stated.getUint32(0, Endian.little)) {
    return false;
  }
  for (var at = 1; at < sent.length - 2; at++) {
    if (0x1F == sent[at] && 0x8B == sent[at + 1] && 8 == sent[at + 2]) {
      return false;
    }
  }
  return true;
}

// Text goes out in the charset its content type names, and as UTF-8 where that
// names none.
List<int>? _bodyBytes(dynamic body, String type) {
  if (null == body) {
    return null;
  }
  if (body is TypedData) {
    return body.buffer.asUint8List(body.offsetInBytes, body.lengthInBytes);
  }
  if (body is ByteBuffer) {
    return body.asUint8List();
  }
  if (body is List<int>) {
    return body;
  }
  return (Encoding.getByName(ContentType.parse(type).charset) ?? utf8)
      .encode(body.toString());
}

// A body is decoded straight from its bytes to JSON, and its text is kept only
// where something reads it, or where it is not JSON or not a success.
Future<dynamic> _sendTo(HttpClient client, dynamic fullurl, dynamic fetchdef,
    bool keepText, int? most, _Connections? conns, _Stop stop) async {
  final uri = Uri.parse(fullurl.toString());
  final method =
      (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString();

  var headers = vs.getprop(fetchdef, 'headers');
  if (headers is! Map && fetchdef is Map) {
    headers = <String, dynamic>{};
    fetchdef['headers'] = headers;
  }
  final body = _bodyBytes(
      vs.getprop(fetchdef, 'body'), headerValue(headers, 'content-type'));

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

  // A redirect is the answer, or _followRedirects follows it.
  req.followRedirects = false;

  var hasAgent = false;
  try {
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

    // Without a length, dart:io sends an empty body in chunks.
    req.contentLength = body?.length ?? 0;
    if (null != body) {
      if (null == req.headers.value('content-type')) {
        req.headers.set('content-type', 'application/json');
      }
      req.add(body);
    }
  } catch (_e) {
    // A request left open keeps the program from exiting.
    req.done.ignore();
    req.abort();
    rethrow;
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

  final hmap = <String, dynamic>{};
  res.headers.forEach((name, values) {
    hmap[name.toLowerCase()] = values.join(', ');
  });

  final events = isEventStream(res.statusCode, hmap);
  final takes = !events || null == most
      ? null
      : most <= res.contentLength
          ? 0
          : most;
  final whole = await _bodyOf(stop, res, hmap, takes);
  if (null == takes || whole.length < takes) {
    conns?.finish(socket);
  }

  final keep =
      keepText || events || 200 > res.statusCode || 300 <= res.statusCode;
  String? text = keep ? _text(whole) : null;

  dynamic parsed;
  var unreadable = false;
  var read = false;
  if (null != text) {
    if ('' != text.trim()) {
      try {
        parsed = jsonDecode(jsonText(text));
        read = true;
      } catch (_e) {
        unreadable = true;
      }
    }
  } else {
    try {
      parsed = _jsonBytes.convert(_unmarked(whole));
      read = true;
    } on FormatException {
      text = _text(whole);
      unreadable = '' != text.trim();
    }
  }

  dynamic jsonBody() => parsed;

  return {
    'status': res.statusCode,
    'statusText': res.reasonPhrase,
    'url': uri.toString(),
    'headers': hmap,
    'body': null == text || ('' == text && !events) ? null : text,
    'json': jsonBody,
    'unreadable': unreadable,
    'parsed': read,
    'bytes': whole.length,
  };
}
