import '../Result.dart';

import 'ErrUtility.dart';
import 'MediaUtility.dart' show requestBody;
import 'ParamUtility.dart' show callArgs, givenName, pointProp, queryArg;
import 'PlainUtility.dart' show headerText, nameMap, plain, textless;
import 'PrepareHeadersUtility.dart' show dropHeaders, ownNames, placed;
import 'voxgig_struct.dart' as vs;

dynamic makeFetchDef(dynamic ctx) {
  final spec = ctx.spec;
  final utility = ctx.utility;
  final makeUrl = utility.makeUrl;

  if (null == spec) {
    return ctx.error(
        'fetchdef_no_spec', 'Expected context spec property to be defined.');
  }

  if (null == ctx.result) {
    ctx.result = Result({});
  }

  spec.step = 'prepare';

  // A hook may have set these.
  spec.params = plain(spec.params);
  spec.query = plain(spec.query);
  final refused = _refusedText(ctx, spec);
  if (null != refused) {
    // The error holds a copy of the headers, which linked values would make endless.
    spec.headers = plain(spec.headers);
    return ctx.error('request_param_encode', refused);
  }
  _textHeaders(spec.headers);

  final url = makeUrl(ctx);
  if (iserr(url)) {
    return url;
  }

  spec.url = url;
  _dropUnusedType(ctx, spec);

  final fetchdef = <String, dynamic>{
    'url': url,
    'method': spec.method,
    'headers': spec.headers,
  };

  if (null != spec.body) {
    try {
      fetchdef['body'] = requestBody(ctx.point, spec.body);
    } on FormatException catch (err) {
      return ctx.error('request_body_encode', err.message);
    }
  }

  return fetchdef;
}

// The refusal of a value that the URL or a header has no text for, by the name
// its call gives it. A GraphQL operation's parameters travel in its body.
String? _refusedText(dynamic ctx, dynamic spec) {
  final point = ctx.point;
  final graphql = 'graphql' == pointProp(point, 'kind');

  String? found;
  void check(String name, dynamic val, [bool deep = false]) =>
      found ??= textless(val, name, deep);
  void each(dynamic held, void Function(String, dynamic) read) {
    if (held is Map) {
      held.forEach((name, val) => read('$name', val));
    }
  }
  // One given without its await would pass as an argument that holds nothing.
  void whole(String name, dynamic given) {
    final val = plain(given);
    if (val is! Map && val is! List) {
      check(name, val);
    }
  }

  whole('match', ctx.reqmatch);
  whole('data', ctx.reqdata);
  whole('headers', vs.getprop(ctx.ctrl, 'headers'));
  each(graphql ? null : spec.params, (name, val) {
    final alias = vs.getprop(pointProp(point, 'alias'), name);
    check(givenName(ctx, name, alias), val);
  });
  each(spec.query, (wire, val) {
    final arg = queryArg(point, wire);
    final name = vs.getprop(arg, 'name');
    check(givenName(ctx, name is String ? name : wire, wire), val,
        'deepObject' == vs.getprop(arg, 'style'));
  });
  for (final kind in ['header', 'cookie']) {
    for (final arg in callArgs(ctx, kind)) {
      check(arg['name'], arg['val']);
    }
  }
  each(nameMap(vs.getprop(ctx.ctrl, 'headers')), check);
  each(spec.headers, check);
  return found;
}

// A hook may leave a header that is no text.
void _textHeaders(dynamic headers) {
  if (headers is Map) {
    for (final name in [...headers.keys]) {
      final val = headers[name];
      if (null != val && val is! String && val is! num && val is! bool) {
        headers[name] = headerText('$name', plain(val));
      }
    }
  }
}

// A server may refuse a content type without a body. A GET, where none does,
// keeps the client's, and a call that passes a type itself keeps its own.
void _dropUnusedType(dynamic ctx, dynamic spec) {
  final bare = null == spec.body && !['GET', 'HEAD'].contains(spec.method);
  if (bare && !ownNames(ctx).contains(placed('header', 'content-type'))) {
    dropHeaders(spec.headers, ['content-type']);
  }
}
