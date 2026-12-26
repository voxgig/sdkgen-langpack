import 'voxgig_struct.dart' as vs;
import 'ParamUtility.dart';

dynamic makeUrl(dynamic ctx) {
  final spec = ctx.spec;
  final result = ctx.result;

  if (null == spec) {
    return ctx.error(
        'url_no_spec', 'Expected context spec property to be defined.');
  }

  if (null == result) {
    return ctx.error(
        'url_no_result', 'Expected context result property to be defined.');
  }

  // TODO: use parts to avoid regexp?
  // join merges a // that a followed link holds, and where the base has no
  // origin, a path that starts with // names a host.
  final followed = true == spec.followed;
  var url = followed
      ? spec.base +
          '/' +
          (spec.path ?? '').replaceFirst(RegExp('' == spec.base ? r'^/+' : r'^/'), '')
      : vs.join([spec.base, spec.prefix, spec.path, spec.suffix], '/', true);

  // A route that ends in a slash keeps it, and so does a path given to direct.
  // A followed link keeps its own ending, whatever the route's.
  final orig = followed ? null : pointProp(ctx.point, 'orig');
  bool slashed(dynamic path) => path is String && path.endsWith('/');
  if ((slashed(orig) || slashed(spec.path)) &&
      '' == (spec.suffix ?? '') &&
      !slashed(url)) {
    url = url + '/';
  }

  final resmatch = <String, dynamic>{};

  final params = spec.params;

  for (final item in vs.items(params)) {
    final key = item[0];
    final val = item[1];
    if (null != val) {
      // A whole . or .. is a dot segment, which moves the request to another
      // route.
      final text = val.toString();
      if ('.' == text || '..' == text) {
        return ctx.error('url_param_invalid',
            'URL path parameter $key cannot be "$text".');
      }
      url = url.replaceFirst(
          RegExp('\\{' + vs.escre(key) + '\\}'), vs.escurl(text));
      resmatch[key] = val;
    }
  }

  // A placeholder left in the route would send the request to the wrong route.
  // The base's own placeholders are server variables, resolved with the options.
  final base = (spec.base is String ? spec.base as String : '')
      .replaceFirst(RegExp(r'/+$'), '');
  final String route =
      url.startsWith(base) ? url.substring(base.length) : url;
  final unfilled = RegExp(r'\{[^{}/]+\}')
      .allMatches(route)
      .map((m) => m.group(0))
      .toList();
  if (unfilled.isNotEmpty) {
    return ctx.error(
        'url_param_missing', 'URL path has no value for ' + unfilled.join(', ') + '.');
  }

  // Append query string from spec.query. Entity ops populate this via
  // PrepareQueryUtility from the operation's reqmatch; direct() callers
  // pass it as fetchargs.query.
  // Sent with the request, never recorded as the entity's match.
  final authquery = spec.authquery is List ? spec.authquery as List : const [];

  var qsep = '?';
  for (final item in vs.items(spec.query)) {
    final key = item[0];
    final val = item[1];
    if (null != val) {
      for (final pair in queryPairs(ctx, key, val)) {
        url = url + qsep + pair;
        qsep = '&';
      }
      if (!authquery.contains(key)) {
        resmatch[key] = val;
      }
    }
  }

  result.resmatch = resmatch;

  return url;
}

const _queryDelimiter = {
  'spaceDelimited': '%20',
  'pipeDelimited': '%7C',
  'tabDelimited': '%09',
};

String _esc(dynamic val) => vs.escurl(val is String ? val : val.toString());

// A query value as its parameter's style and explode send it, where OpenAPI's
// default is form and exploded. An empty list or map sends nothing.
List<String> queryPairs(dynamic ctx, dynamic key, dynamic val) {
  final isList = vs.islist(val);
  final isMap = vs.ismap(val);
  if (!isList && !isMap) return [_esc(key) + '=' + _esc(val)];
  final args = argList(ctx.point, 'query');
  final arg = args.firstWhere((a) => key == vs.getprop(a, 'orig'),
      orElse: () =>
          args.firstWhere((a) => key == vs.getprop(a, 'name'), orElse: () => null));
  final style = vs.getprop(arg, 'style');
  final styleName = style is String ? style : 'form';
  final flag = vs.getprop(arg, 'explode');
  final explode = flag is bool ? flag : 'form' == styleName;
  final pairs = <String>[];
  final parts = <String>[];
  for (final item in vs.items(val)) {
    final k = item[0].toString();
    final v = item[1];
    if (isMap && 'deepObject' == styleName) {
      pairs.add(_esc(key.toString() + '[' + k + ']') + '=' + _esc(v));
    } else if (explode) {
      pairs.add(_esc(isList ? key : k) + '=' + _esc(v));
    } else if (isList) {
      parts.add(_esc(v));
    } else {
      parts
        ..add(_esc(k))
        ..add(_esc(v));
    }
  }
  if (parts.isNotEmpty) {
    pairs.add(_esc(key) + '=' + parts.join(_queryDelimiter[styleName] ?? ','));
  }
  return pairs;
}
