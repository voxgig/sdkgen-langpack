import 'dart:async';
import 'dart:convert';

import '../ProjectNameError.dart';
import 'MediaUtility.dart';
import 'OptionUtility.dart' show OPTION, option, optionPath;
import 'ParamUtility.dart' show pointProp;
import 'voxgig_struct.dart' as vs;

const previewLength = 160;

const defaultMaxBuffer = 16777216;

Future<dynamic> resultBody(dynamic ctx) async {
  final response = ctx.response;
  final result = ctx.result;

  if (null != result && null != response) {
    final sent = ctx.spec?.headers;
    final events = eventAnswer(ctx, result.status, response.headers);
    if (null != response.jsonFn && response.readable) {
      try {
        result.body =
            events ? await _readEvents(ctx, response) : await response.json();
      } catch (err) {
        result.err = bodyError(ctx, result.status, result.headers,
            response.body, sent, result.err, err);
        return result;
      }
    }
    if (response.unreadable && !events) {
      result.err = unreadableBody(ctx, result.status, result.headers,
          response.body, sent, result.err);
    }
  }

  return result;
}

// Whether an operation takes an event stream as its text. A list keeps its
// error: a stream is no list of records.
bool takesEvents(dynamic ctx) =>
    'list' != ctx.op?.name &&
    'raw' != vs.getprop(pointProp(ctx.point, 'response'), 'kind');

// An event stream where the model gives JSON.
bool eventAnswer(dynamic ctx, dynamic status, dynamic headers) =>
    null == ctx.result?.err &&
    takesEvents(ctx) &&
    isEventStream(status, headers);

// Whether the record is an event stream's text, which no response transform
// reads.
bool eventRecord(dynamic ctx) {
  final body = ctx.result?.body;
  return body is Map &&
      body[RAW_BODY] is String &&
      eventAnswer(ctx, ctx.result.status, ctx.response?.headers);
}

// JSON sent under this type is read as JSON.
Future<dynamic> _readEvents(dynamic ctx, dynamic response) async {
  final text = response.body;
  if (text is String) {
    _refuseLong(ctx, response, text);
  }
  dynamic json;
  try {
    json = await response.json();
  } on FormatException {
    if (text is! String) {
      rethrow;
    }
  }
  return null == json && text is String
      ? <String, dynamic>{RAW_BODY: text}
      : json;
}

int maxBuffer(dynamic ctx) {
  final entry = OPTION['limit.buffer'];
  for (final limit in [option(ctx, entry), entry?.dflt]) {
    if (limit is num && limit.isFinite && 0 <= limit && limit == limit.truncate()) {
      return limit.toInt();
    }
  }
  return defaultMaxBuffer;
}

// The most bytes of an event stream the transport reads for this call: one past
// the bound shows it is longer. A raw request reads every answer whole.
int? eventBytes(dynamic ctx) => null == ctx.out['direct'] && takesEvents(ctx)
    ? maxBuffer(ctx) + 1
    : null;

void _refuseLong(dynamic ctx, dynamic response, String text) {
  final most = maxBuffer(ctx);
  final stated = int.tryParse(headerValue(response.headers, 'content-length'));
  final declared = null != stated && most < stated;
  if (declared || most < (response.bytes ?? utf8.encode(text).length)) {
    throw ctx.error(
        'response_too_large',
        'response: body ${declared ? 'of $stated bytes exceeds' : 'is longer than'}'
            ' ${optionPath('limit.buffer')} ($most bytes)');
  }
}

// What reading a body raised, as a call reports it.
dynamic bodyError(dynamic ctx, dynamic status, dynamic headers, dynamic text,
    dynamic sent, dynamic failed, dynamic err) {
  if (err is FormatException) {
    return unreadableBody(ctx, status, headers, text, sent, failed);
  }
  return failed ??
      (err is ProjectNameError ? err : _readError(ctx, status, headers, err));
}

// A body that stopped before its end, named by the failure's kind alone: its
// message can carry a value.
dynamic _readError(dynamic ctx, dynamic status, dynamic headers, dynamic err) {
  final type = headerValue(headers, 'content-type');
  return ctx.error(
      'response_body_read',
      'response: body could not be read (${err.runtimeType}) (HTTP $status, '
          'content-type ${'' == type ? 'none' : type})')
    ..cause = err;
}

// A body that is not JSON. An HTTP failure keeps its own error, with the
// response described; otherwise the code tells a wrong content type from
// malformed JSON.
dynamic unreadableBody(dynamic ctx, dynamic status, dynamic headers,
    dynamic text, dynamic sent, dynamic failed) {
  final type = headerValue(headers, 'content-type');
  // Only text is quoted: bytes are a file's, by the model or by their type.
  final quoted = null != text && !isBinaryResponse(ctx.point, type);
  final agent = _clean(ctx, headerValue(sent, 'user-agent'));
  final detail = 'HTTP $status, content-type ${'' == type ? 'none' : type}'
      ', user-agent ${'' == agent ? 'transport default' : agent}'
      '${quoted ? ', body: ${_preview(ctx, text)}' : ''}';

  if (failed is ProjectNameError) {
    failed.message = '${failed.message} ($detail)';
    return failed;
  }
  if (null != failed) {
    return ctx.error('', '$failed ($detail)');
  }

  return '' == type || type.toLowerCase().contains('json')
      ? ctx.error(
          'response_json_invalid', 'response: body is not valid JSON ($detail)')
      : ctx.error('response_content_type',
          'response: expected JSON, got $type ($detail)');
}

String _clean(dynamic ctx, String text) {
  final cleaned = ctx.utility.clean(ctx, text);
  return null == cleaned ? text : cleaned.toString();
}

// Cleaned whole: a secret the bound would split could leave its prefix.
String _preview(dynamic ctx, dynamic text) {
  final flat = _clean(ctx, text.toString().replaceAll(RegExp(r'\s+'), ' ').trim());
  final runes = flat.runes;
  return runes.length <= previewLength
      ? flat
      : String.fromCharCodes(runes.take(previewLength)) + '...';
}
