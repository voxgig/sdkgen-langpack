import 'voxgig_struct.dart' as vs;

import 'OptionUtility.dart' show OPTION, option;
import 'PlainUtility.dart' show plain;

/* Find value of a match parameter, possibly using an alias.
 *
 * The match parameter may have an alias key. For example, the parameter
 * `foo_id` may be aliased to `id` in the entity data.
 *
 * This function returns null rather than failing.
 */
dynamic param(dynamic ctx, dynamic paramdef) {
  final point = ctx.point;
  final spec = ctx.spec;

  final key =
      paramdef is String ? paramdef : vs.getprop(paramdef, 'name');

  final akey = vs.getprop(pointProp(point, 'alias'), key);

  if (null != spec &&
      null != akey &&
      null == vs.getprop(ctx.reqmatch, key) &&
      null == vs.getprop(ctx.match, key)) {
    vs.setprop(spec.alias, akey, key);
  }

  return paramValue(ctx, point, key);
}

// The value the call or its entity gives a point's parameter, under its name
// or the point's alias for it, else the client's default for a declared one.
dynamic paramValue(dynamic ctx, dynamic point, dynamic key) {
  final match = ctx.match;
  final reqmatch = ctx.reqmatch;
  final data = ctx.data;
  final reqdata = ctx.reqdata;

  final akey = vs.getprop(pointProp(point, 'alias'), key);

  dynamic val = vs.getprop(reqmatch, key);

  if (null == val) {
    val = plain(vs.getprop(match, key));
  }

  if (null == val && null != akey) {
    val = vs.getprop(reqmatch, akey);
  }

  if (null == val) {
    val = vs.getprop(reqdata, key);
  }

  if (null == val) {
    val = plain(vs.getprop(data, key));
  }

  if (null == val && null != akey) {
    val = vs.getprop(reqdata, akey);

    if (null == val) {
      val = plain(vs.getprop(data, akey));
    }
  }

  if (null == val) {
    for (final pd in argList(point, 'params')) {
      if (pd is Map && key == vs.getprop(pd, 'name')) {
        val = paramDefault(ctx, key, vs.getprop(pd, 'orig'));
        break;
      }
    }
  }

  return val;
}

// The name a call gives an argument: the model's, unless only the other is given.
String givenName(dynamic ctx, String name, dynamic other) {
  bool gives(String key) => [ctx.reqmatch, ctx.reqdata, ctx.match, ctx.data]
      .any((held) => null != vs.getprop(held, key));
  return other is String && !gives(name) && gives(other) ? other : name;
}

// The client's params option for a parameter, under the model's name for it,
// else the API's.
dynamic paramDefault(dynamic ctx, dynamic name, [dynamic orig]) {
  final params = option(ctx, OPTION['params']);

  dynamic val = vs.getprop(params, name);

  if (null == val && orig is String && '' != orig) {
    val = vs.getprop(params, orig);
  }

  return val;
}

final Expando<Map<String, List<String>>> _modelNames = Expando();

// The model's names for each name the API gives a path parameter, sorted,
// from every point the config declares. Derived once per config.
Map<String, List<String>> modelNames(dynamic ctx) {
  final config = ctx.config;
  final keyed = config is Map;
  final known = keyed ? _modelNames[config] : null;
  if (null != known) {
    return known;
  }

  final found = <String, Set<String>>{};
  final entities = vs.getprop(config, 'entity');
  for (final entity in (entities is Map ? entities.values : const [])) {
    final ops = vs.getprop(entity, 'op');
    for (final op in (ops is Map ? ops.values : const [])) {
      final points = vs.getprop(op, 'points');
      for (final point in (points is List ? points : const [])) {
        final params = vs.getpath(point, 'args.params');
        for (final pd in (params is List ? params : const [])) {
          final name = vs.getprop(pd, 'name');
          final orig = vs.getprop(pd, 'orig');
          if (name is String && '' != name && orig is String && '' != orig) {
            found.putIfAbsent(orig, () => <String>{}).add(name);
          }
        }
      }
    }
  }

  final names = <String, List<String>>{
    for (final entry in found.entries) entry.key: entry.value.toList()..sort(),
  };
  if (keyed) {
    _modelNames[config] = names;
  }
  return names;
}

// The client's params option for a placeholder of a direct call's path, which
// has no point to name its parameter: under the first model name the API's
// name stands for, in sorted order, that the option holds, else the API's.
dynamic directDefault(dynamic ctx, String name) {
  for (final model in modelNames(ctx)[name] ?? const <String>[]) {
    final val = paramDefault(ctx, model);
    if (null != val) {
      return val;
    }
  }
  return paramDefault(ctx, name);
}

final _directPlaceholder = RegExp(r'\{([^{}/]+)\}');

// A direct call's path parameters: the call's own, and the client's params
// option for each other placeholder its path names.
Map<String, dynamic> directParams(dynamic ctx, dynamic path, dynamic params) {
  final out = <String, dynamic>{};
  if (params is Map) {
    params.forEach((key, val) => out[key.toString()] = val);
  }

  for (final match
      in _directPlaceholder.allMatches(null == path ? '' : path.toString())) {
    final name = match.group(1)!;
    if (null == vs.getprop(out, name)) {
      final val = directDefault(ctx, name);
      if (null != val) {
        vs.setprop(out, name, val);
      }
    }
  }

  return out;
}

// A point is the Point class, or the map a feature supplies in its place.
dynamic pointProp(dynamic point, String key) {
  if (null == point) return null;
  if (point is Map) return vs.getprop(point, key);
  switch (key) {
    case 'kind':
      return point.kind;
    case 'graphql':
      return point.graphql;
    case 'select':
      return point.select;
    case 'orig':
      return point.orig;
    case 'args':
      return point.args;
    case 'params':
      return point.params;
    case 'transform':
      return point.transform;
    case 'response':
      return point.response;
    case 'body':
      return point.body;
    case 'alias':
      return point.alias;
    case 'fields':
      return point.fields;
  }
  return null;
}

List<dynamic> argList(dynamic point, String kind) {
  final args = vs.getprop(pointProp(point, 'args'), kind);
  return args is List ? args : [];
}

// The query argument sent under a name, else the one the model calls so.
dynamic queryArg(dynamic point, dynamic name) {
  for (final key in const ['orig', 'name']) {
    for (final arg in argList(point, 'query')) {
      if (name == vs.getprop(arg, key)) return arg;
    }
  }
  return null;
}

// A declared header, cookie or query argument of the point, with the name it
// travels under and the value the call passes in its match or data.
List<Map<String, dynamic>> callArgs(dynamic ctx, String kind) {
  final out = <Map<String, dynamic>>[];
  for (final arg in argList(ctx.point, kind)) {
    final name = vs.getprop(arg, 'name');
    if (name is! String || '' == name) continue;
    final orig = vs.getprop(arg, 'orig');
    out.add({
      'name': name,
      'wire': (orig is String && '' != orig) ? orig : name,
      'val': vs.getprop(ctx.reqmatch, name) ?? vs.getprop(ctx.reqdata, name),
    });
  }
  return out;
}
