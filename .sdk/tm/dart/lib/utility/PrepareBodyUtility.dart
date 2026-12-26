import 'voxgig_struct.dart' as vs;

import 'MediaUtility.dart';
import 'ParamUtility.dart';

dynamic prepareBody(dynamic ctx) {
  final op = ctx.op;

  final utility = ctx.utility;
  final error = utility.makeError;
  final transformRequest = utility.transformRequest;

  dynamic body;

  if ('data' == op.input) {
    if (isRawRequest(ctx.point)) {
      return rawBody(ctx.reqdata);
    }

    try {
      body = transformRequest(ctx);
    } catch (err) {
      return error(ctx, err);
    }
  } else {
    final fields = pointProp(ctx.point, 'fields');
    if (fields is List && fields.isNotEmpty) {
      body = matchBody(ctx, fields);
    }
  }

  // Where the definition declares no body, one goes out only where the call
  // gives more than the operation's arguments.
  return 'none' == vs.getprop(pointProp(ctx.point, 'body'), 'kind') &&
          vs.isempty(body)
      ? null
      : body;
}

// A list, load or remove routed to a method with a body sends the match
// fields that body declares, never a path parameter, and never a header,
// cookie or query argument the body does not also declare as a field.
Map<String, dynamic> matchBody(dynamic ctx, List fields) {
  final point = ctx.point;
  final params = pointProp(point, 'params');

  final routed = <dynamic>[
    ...(params is List ? params : const []),
    for (final arg in argList(point, 'params')) vs.getprop(arg, 'name'),
    for (final kind in ['header', 'cookie', 'query'])
      for (final arg in argList(point, kind))
        if (true != vs.getprop(arg, 'field')) vs.getprop(arg, 'name'),
  ];

  final body = <String, dynamic>{};
  for (final name in fields) {
    final val = vs.getprop(ctx.reqmatch, name);
    if (null != val && r'$action' != name && !routed.contains(name)) {
      body['$name'] = val;
    }
  }

  return body;
}
