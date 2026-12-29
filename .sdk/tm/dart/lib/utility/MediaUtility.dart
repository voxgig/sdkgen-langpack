import 'dart:typed_data';

import 'voxgig_struct.dart' as vs;

import 'ParamUtility.dart';
import 'PlainUtility.dart' show hasForm, jsonBody, plain;

// The media types a point declares: `response` (the model's `rs`) for the
// Accept header, and `body` (the model's `rb`) for the request body.

// The data key of a raw request body; like `$action`, never an argument name.
const RAW_BODY = r'$body';

bool isJsonMedia(dynamic type) {
  final media =
      (null == type ? '' : type.toString()).split(';')[0].trim().toLowerCase();
  return 'application/json' == media ||
      'text/json' == media ||
      media.endsWith('+json');
}

// Text is no declared type, text/*, or a structured text format; any other
// type is bytes.
bool isTextMedia(dynamic type) {
  final media =
      (null == type ? '' : type.toString()).split(';')[0].trim().toLowerCase();
  return '' == media ||
      media.startsWith('text/') ||
      RegExp('json|xml|html|javascript|ecmascript|yaml|urlencoded|graphql')
          .hasMatch(media);
}

// A response whose body is bytes: by the model, or by the type it declares.
bool isBinaryResponse(dynamic point, dynamic type) =>
    true == vs.getprop(pointProp(point, 'response'), 'binary') ||
    !isTextMedia(type);

// A header's value, from a map in any spelling of its name.
String headerValue(dynamic headers, String name) {
  if (headers is Map) {
    for (final key in headers.keys) {
      if (name == key.toString().toLowerCase()) {
        return headers[key].toString();
      }
    }
  }
  return '';
}

// A response that has no body: a 204, a 304, or a zero content-length.
bool noBody(dynamic status, dynamic headers) =>
    204 == status ||
    304 == status ||
    '0' == headerValue(headers, 'content-length');

// A null body is no content; an answer that names no body is read by its json.
// One read already may keep no text.
bool hasBody(dynamic res) =>
    res is Map &&
    (true == res['parsed'] ||
        (res.containsKey('body')
            ? null != res['body']
            : !noBody(res['status'], res['headers'])));

// A server's event stream: text, and no record.
bool isEventStream(dynamic status, dynamic headers) =>
    status is num &&
    status < 400 &&
    204 != status &&
    304 != status &&
    'text/event-stream' ==
        headerValue(headers, 'content-type').split(';')[0].trim().toLowerCase();

// The text as the JSON parser takes it, without a byte-order mark.
String jsonText(String text) =>
    text.startsWith('\uFEFF') ? text.substring(1) : text;

// The declared JSON type alone, else every declared type in model order; nothing without a body.
String? acceptOf(dynamic point) {
  final res = pointProp(point, 'response');
  final media = vs.getprop(res, 'media');
  if (media is! String || '' == media) return null;
  if ('json' == vs.getprop(res, 'kind')) return media;
  final all = <String>[media];
  final alts = vs.getprop(res, 'alternatives');
  if (alts is List) {
    for (final alt in alts) {
      final m = vs.getprop(alt, 'media');
      if (m is String && '' != m) all.add(m);
    }
  }
  return all.join(', ');
}

bool isRawRequest(dynamic point) =>
    'raw' == vs.getprop(pointProp(point, 'body'), 'kind');

dynamic rawBody(dynamic reqdata) => reqdata is Map ? reqdata[RAW_BODY] : null;

// Bytes go out as they are. A list of numbers is bytes only as the body of a
// raw request; anywhere else it is a JSON array.
bool isBytes(dynamic body, dynamic point) =>
    body is TypedData || (body is List<int> && isRawRequest(point));

// Bytes and a stream go as given, and every other body as JSON. Where the point
// declares no JSON body, a text goes as given too, and a value JSON has no form
// for is the transport's to send.
dynamic requestBody(dynamic point, dynamic body) {
  if (null == body || body is Stream || isBytes(body, point)) {
    return body;
  }
  final val = plain(body);
  final json = 'json' == vs.getprop(pointProp(point, 'body'), 'kind');
  return json || (val is! String && hasForm(val)) ? jsonBody(val) : val;
}

// A stream is read in full before the request goes out, so that a retry and a
// redirect send the same bytes.
Future<void> holdBody(dynamic fetchdef) async {
  final body = fetchdef['body'];
  if (body is Stream<List<int>>) {
    final all = BytesBuilder(copy: false);
    await body.forEach(all.add);
    fetchdef['body'] = all.takeBytes();
  }
}

bool hasHeader(dynamic headers, String name) =>
    (headers as Map).keys.any((key) => name == key.toString().toLowerCase());

// A caller's accept wins. A declared request type replaces each JSON
// content-type, the SDK default, and leaves any other the caller set.
dynamic mediaHeaders(dynamic point, dynamic headers) {
  final accept = acceptOf(point);
  if (null != accept && !hasHeader(headers, 'accept')) {
    headers['accept'] = accept;
  }

  final body = pointProp(point, 'body');
  final kind = vs.getprop(body, 'kind');
  final media = vs.getprop(body, 'media');
  if (('raw' == kind || 'json' == kind) && media is String && '' != media) {
    for (final key in List.from(headers.keys)) {
      if ('content-type' == key.toString().toLowerCase() &&
          isJsonMedia(headers[key])) {
        headers.remove(key);
      }
    }
    if (!hasHeader(headers, 'content-type')) {
      headers['content-type'] = media;
    }
  }

  return headers;
}
