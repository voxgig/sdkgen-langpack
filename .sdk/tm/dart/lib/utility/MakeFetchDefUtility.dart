import '../Result.dart';

import 'voxgig_struct.dart' as vs;

import 'ErrUtility.dart';
import 'MediaUtility.dart' show isBytes;
import 'ParamUtility.dart' show pointProp;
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
    fetchdef['body'] = vs.isnode(spec.body) && !isBytes(spec.body, ctx.point)
        ? vs.jsonify(spec.body, {'indent': 0})
        : spec.body;
  }

  return fetchdef;
}

// A server may refuse a content type without a body. A GET, where none does,
// keeps the client's, and a call that passes a type itself keeps its own.
void _dropUnusedType(dynamic ctx, dynamic spec) {
  final bare = null == spec.body &&
      ('DELETE' == spec.method ||
          'none' == vs.getprop(pointProp(ctx.point, 'body'), 'kind'));
  if (bare && !ownNames(ctx).contains(placed('header', 'content-type'))) {
    dropHeaders(spec.headers, ['content-type']);
  }
}
