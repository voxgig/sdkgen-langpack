import '../Result.dart';

import 'voxgig_struct.dart' as vs;

import 'ErrUtility.dart';
import 'MediaUtility.dart' show isBytes;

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
