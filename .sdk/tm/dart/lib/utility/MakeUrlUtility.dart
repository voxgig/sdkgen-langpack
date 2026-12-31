import 'voxgig_struct.dart' as vs;
import 'ParamUtility.dart';
import 'PlainUtility.dart' show isFlat, wireText;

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

  // join merges a // that a path's own query or a followed link holds, and
  // where the base has no origin, a path that starts with // names a host.
  final path = spec.path is String ? spec.path as String : '';
  final route = partUrl(path).route;
  var tail = path.substring(route.length);
  final followed = true == spec.followed;
  var url = followed
      ? spec.base +
          '/' +
          route.replaceFirst(RegExp('' == spec.base ? r'^/+' : r'^/'), '')
      : vs.join([spec.base, spec.prefix, route, spec.suffix], '/', true);

  // A route that ends in a slash keeps it, and so does a path given to direct.
  // A followed link keeps its own ending, whatever the route's. A host with no
  // path takes one.
  final orig = followed ? null : pointProp(ctx.point, 'orig');
  if (((orig is String && partUrl(orig).route.endsWith('/')) ||
          route.endsWith('/')) &&
      '' == (spec.suffix ?? '') &&
      !url.endsWith('/')) {
    url = url + '/';
  }
  final authority = url.indexOf('://');
  if (0 < authority && !url.contains(RegExp(r'[/?#]'), authority + 3)) {
    url = url + '/';
  }

  final resmatch = <String, dynamic>{};

  final params = spec.params;

  for (final item in vs.items(params)) {
    final key = item[0];
    final sent = simpleItems(item[1]);
    if (sent.isNotEmpty) {
      // A whole . or .. in the route is a dot segment, which moves the request
      // to another one.
      final text = sent.map(_esc).join(',');
      if (url.contains('{$key}') && ('.' == text || '..' == text)) {
        return ctx.error('url_param_invalid',
            'URL path parameter $key cannot be "$text".');
      }
      url = url.replaceAll('{$key}', text);
      tail = tail.replaceAll('{$key}', text);
      resmatch[key] = item[1];
    }
  }

  // A placeholder left in the route would send the request to the wrong route.
  // The base's own placeholders are server variables, resolved with the options.
  final base = (spec.base is String ? spec.base as String : '')
      .replaceFirst(RegExp(r'/+$'), '');
  final String rest = url.startsWith(base) ? url.substring(base.length) : url;
  final unfilled = RegExp(r'\{[^{}/]+\}')
      .allMatches(rest + tail)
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

  final (route: _, query: own, :fragment) = partUrl(tail);
  url = url + own;
  var qsep = '' == own
      ? '?'
      : own.endsWith('?') || own.endsWith('&')
          ? ''
          : '&';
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

  return url + fragment;
}

// A URL's or a path's route, its query with the ?, and its fragment with the #.
({String route, String query, String fragment}) partUrl(String url) {
  final hash = url.indexOf('#');
  final before = hash < 0 ? url : url.substring(0, hash);
  final mark = before.indexOf('?');
  return (
    route: mark < 0 ? before : before.substring(0, mark),
    query: mark < 0 ? '' : before.substring(mark),
    fragment: hash < 0 ? '' : url.substring(hash),
  );
}

const _queryDelimiter = {
  'spaceDelimited': '%20',
  'pipeDelimited': '%7C',
  'tabDelimited': '%09',
};

// The simple style of a path or a header: a list's items, or a map's names and
// values in turn.
List<dynamic> simpleItems(dynamic val) {
  if (val is Map) {
    return [
      for (final item in vs.itemsPairs(val))
        if (null != item[1]) ...item,
    ];
  }
  return [
    for (final item in val is List ? val : [val])
      if (null != item) item,
  ];
}

String _esc(dynamic val) => null == val ? '' : vs.escurl(wireText(val));

// A value as the pairs that brackets send: a map's under each name, a list's
// under [] where every item is plain, else under its position. A null sends
// nothing.
List<(String, dynamic)> deepPairs(String name, dynamic val) {
  if (null == val) return const [];
  if (val is! Map && val is! List) return [(name, val)];
  final flat = isFlat(val);
  final held = val is Map ? val : (val as List).asMap();
  return [
    for (final item in held.entries)
      ...deepPairs('$name[${flat ? '' : item.key}]', item.value),
  ];
}

// What a name of a deepObject's map holds: a list of plain values is one text,
// with commas, and a null an empty one.
dynamic _deepHeld(dynamic val) {
  if (null == val || !isFlat(val)) return val ?? '';
  final sent = simpleItems(val).map(wireText);
  return sent.isEmpty ? null : sent.join(',');
}

// A query value as its parameter's style and explode send it, where OpenAPI's
// default is form and exploded. An empty list or map sends nothing. A followed
// link's names go out as it holds them, declared or not.
List<String> queryPairs(dynamic ctx, dynamic key, dynamic val) {
  final isList = vs.islist(val);
  final isMap = vs.ismap(val);
  if (!isList && !isMap) return [_esc(key) + '=' + _esc(val)];
  final arg = true == ctx.spec.followed ? null : queryArg(ctx.point, key);
  final style = vs.getprop(arg, 'style');
  final styleName = style is String ? style : 'form';
  final flag = vs.getprop(arg, 'explode');
  final explode = flag is bool ? flag : 'form' == styleName;
  if ('deepObject' == styleName) {
    final held = isList
        ? deepPairs('$key', val)
        : [
            for (final item in vs.items(val))
              ...deepPairs('$key[${item[0]}]', _deepHeld(item[1])),
          ];
    return [for (final (name, item) in held) _esc(name) + '=' + _esc(item)];
  }
  final pairs = <String>[];
  final parts = <String>[];
  for (final item in vs.items(val)) {
    final k = item[0].toString();
    final v = item[1];
    if (explode) {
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
