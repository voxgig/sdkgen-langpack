import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data' show BytesBuilder;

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
        ctx.client, fullurl, fetchdef, _showsText(ctx, options));
  }

  final response = await Future.value(fetch(fullurl, fetchdef));

  return response;
}

// Only an entity operation reads the parsed body alone. direct() returns the
// text, the log feature records the response, and an extend feature's hooks
// can read it.
bool _showsText(dynamic ctx, dynamic options) {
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
  final client = HttpClient();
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

// RFC 9110's idempotent methods: one may be sent again when the kept-alive
// connection it went out on turns out to have been closed by the server.
const _resendable = {'GET', 'HEAD', 'OPTIONS', 'TRACE', 'PUT', 'DELETE'};

// A connection idle this long is closed, and a program that never calls the
// client's close() exits this long after its last response.
const _idleTimeout = Duration(seconds: 1);

// The connections one SDK client keeps between requests.
class _Connections {
  HttpClient? _http;

  // When each connection last finished a response, by its socket's addresses.
  final Map<String, int> _finished = {};

  HttpClient open() => _http ??= HttpClient()..idleTimeout = _idleTimeout;

  bool reused(String? socket) => null != socket && _finished.containsKey(socket);

  // False once close() has run, whose force cuts a request off on purpose.
  bool current(HttpClient http) => identical(http, _http);

  void finish(String? socket) {
    final now = DateTime.now().millisecondsSinceEpoch;
    final kept = 2 * _idleTimeout.inMilliseconds;
    _finished.removeWhere((_k, at) => now - at > kept);
    if (null != socket) {
      _finished[socket] = now;
    }
  }

  void close(bool force) {
    final http = _http;
    _http = null;
    _finished.clear();
    http?.close(force: force);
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
  final conns = _connections[owner] ??= _Connections();
  try {
    return await _send(conns.open(), fullurl, fetchdef, keepText, conns);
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

// A body is decoded straight from its bytes to JSON, and its text is kept only
// where something reads it, or where it is not JSON or not a success.
Future<dynamic> _send(
    HttpClient client, dynamic fullurl, dynamic fetchdef, bool keepText,
    [_Connections? conns]) async {
  final uri = Uri.parse(fullurl.toString());
  final method =
      (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString();

  final req = await client.openUrl(method, uri);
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
  String? text = keep ? await res.transform(utf8.decoder).join() : null;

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
    final bytes = await res.fold<BytesBuilder>(
        BytesBuilder(copy: false), (all, chunk) => all..add(chunk));
    final whole = bytes.takeBytes();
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
