import 'dart:async';

import 'utility/MediaUtility.dart' show hasBody;
import 'utility/voxgig_struct.dart' as vs;

class Response {
  dynamic status;
  dynamic statusText;
  dynamic headers;
  dynamic jsonFn;
  dynamic err;
  dynamic body;
  // Set by a transport that could not read a non-blank body as JSON.
  bool unreadable = false;
  // Set by a transport that read the body as JSON, which may keep no text.
  bool parsed = false;
  // The bytes of the body, set by a transport that counted them.
  int? bytes;
  // Whether there is a body for json to read.
  bool readable = false;

  Response(dynamic resmap) {
    status = vs.getprop(resmap, 'status', -1);
    statusText = vs.getprop(resmap, 'statusText', '');
    headers = vs.getprop(resmap, 'headers');
    jsonFn = vs.getprop(resmap, 'json');
    body = vs.getprop(resmap, 'body');
    err = vs.getprop(resmap, 'err');
    unreadable = true == vs.getprop(resmap, 'unreadable');
    parsed = true == vs.getprop(resmap, 'parsed');
    final count = vs.getprop(resmap, 'bytes');
    bytes = count is int ? count : null;
    readable = hasBody(resmap);
  }

  Future<dynamic> json() async =>
      null == jsonFn ? null : await Future.value(jsonFn());

  Map<String, dynamic> toJson() => toJSON();

  Map<String, dynamic> toJSON() => {
        'status': status,
        'statusText': statusText,
        'headers': headers,
        'body': body,
        'err': err,
      };
}
