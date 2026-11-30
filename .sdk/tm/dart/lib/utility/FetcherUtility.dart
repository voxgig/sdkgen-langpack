import 'dart:async';
import 'dart:convert';
import 'dart:io';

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
  }

  final response = await Future.value(fetch(fullurl, fetchdef));

  return response;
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
// test feature's mock, so the result pipeline treats both identically. A
// `timeout` in the fetch definition bounds the whole request, in ms.
Future<dynamic> httpFetch(dynamic fullurl, dynamic fetchdef) async {
  final client = HttpClient();
  final limit = vs.getprop(fetchdef, 'timeout');
  final bound = limit is num && 0 < limit
      ? Duration(milliseconds: limit.toInt())
      : null;
  if (null != bound) {
    client.connectionTimeout = bound;
  }
  try {
    final sent = _send(client, fullurl, fetchdef);
    return await (null == bound ? sent : sent.timeout(bound));
  } finally {
    client.close(force: true);
  }
}

Future<dynamic> _send(
    HttpClient client, dynamic fullurl, dynamic fetchdef) async {
  final uri = Uri.parse(fullurl.toString());
  final method =
      (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString();

  final req = await client.openUrl(method, uri);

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

  final res = await req.close();
  final text = await res.transform(utf8.decoder).join();

  final hmap = <String, dynamic>{};
  res.headers.forEach((name, values) {
    hmap[name.toLowerCase()] = values.join(', ');
  });

  dynamic parsed;
  var unreadable = false;
  if ('' != text.trim()) {
    try {
      parsed = jsonDecode(text);
    } catch (_e) {
      unreadable = true;
    }
  }

  dynamic jsonBody() => parsed;

  return {
    'status': res.statusCode,
    'statusText': res.reasonPhrase,
    'headers': hmap,
    'body': '' == text ? null : text,
    'json': jsonBody,
    'unreadable': unreadable,
  };
}
