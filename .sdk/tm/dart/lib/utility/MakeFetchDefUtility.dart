import '../Result.dart';

import 'ErrUtility.dart';
import 'MediaUtility.dart' show requestBody;
import 'PrepareHeadersUtility.dart' show dropHeaders, ownNames, placed;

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

// A server may refuse a content type without a body. A GET, where none does,
// keeps the client's, and a call that passes a type itself keeps its own.
void _dropUnusedType(dynamic ctx, dynamic spec) {
  final bare = null == spec.body && !['GET', 'HEAD'].contains(spec.method);
  if (bare && !ownNames(ctx).contains(placed('header', 'content-type'))) {
    dropHeaders(spec.headers, ['content-type']);
  }
}
