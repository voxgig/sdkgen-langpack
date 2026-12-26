import 'voxgig_struct.dart' as vs;

import 'CleanUtility.dart' show cleanAddSensitive;
import 'MediaUtility.dart';
import 'OptionUtility.dart' show OPTION, declaredSet, option;
import 'ParamUtility.dart';

dynamic prepareHeaders(dynamic ctx) {
  // A call's own headers replace the client's of the same name, whatever its case.
  final own = vs.clone(option(ctx, OPTION['headers']) ?? <String, dynamic>{});
  final call = vs.getprop(ctx.ctrl, 'headers');
  if (call is Map && own is Map) {
    cleanAddSensitive(ctx, {'headers': call});
    for (final name in call.keys) {
      dropHeaders(own, [name.toString().toLowerCase()]);
      if (null != call[name]) {
        own[name.toString()] = call[name];
      }
    }
  }

  final out = mediaHeaders(ctx.point, own);

  // A header argument replaces a default of the same name, whatever its case.
  for (final arg in callArgs(ctx, 'header')) {
    if (null != arg['val']) {
      final wire = (arg['wire'] as String).toLowerCase();
      dropHeaders(out, [wire]);
      out[wire] = vs.stringify(arg['val']);
    }
  }

  // A cookie argument travels in the cookie header, form serialized and
  // percent-encoded, replacing a same-named cookie the caller's headers send.
  final sent =
      callArgs(ctx, 'cookie').where((arg) => null != arg['val']).toList();
  if (0 < sent.length) {
    final names = <String>[];
    for (final arg in sent) {
      if (vs.ismap(arg['val'])) {
        names.addAll(
            vs.keysof(arg['val']).map((key) => vs.escurl(key).toString()));
      } else {
        names.add(arg['wire'] as String);
      }
    }
    final kept = <String>[];
    for (final key in List.from(out.keys)) {
      if ('cookie' != key.toString().toLowerCase()) continue;
      if (out[key] is String) kept.addAll(cookieKeep(out[key], names));
      out.remove(key);
    }
    for (final arg in sent) {
      final pair = cookiePair(arg['wire'] as String, arg['val']);
      if ('' != pair) kept.add(pair);
    }
    if (0 < kept.length) out['cookie'] = kept.join('; ');
  }

  return out;
}

// The form style of a cookie parameter: a list repeats the name, a map sends
// its own keys, and every value is percent-encoded.
String cookiePair(String wire, dynamic val) {
  String esc(dynamic v) => vs.escurl(vs.stringify(v)).toString();
  final List<String> pairs = vs.islist(val)
      ? (val as List).map((item) => wire + '=' + esc(item)).toList()
      : vs.ismap(val)
          ? vs
              .keysof(val)
              .map((key) => vs.escurl(key).toString() + '=' + esc(val[key]))
              .toList()
          : [wire + '=' + esc(val)];
  return pairs.join('; ');
}

// The caller's cookie pieces with the named cookies removed: a cookie is one
// `;`-delimited piece, whatever its value holds.
List<String> cookieKeep(String header, List<String> names) {
  final kept = <String>[];
  for (final piece in header.split(';')) {
    final cookie = piece.trim();
    if ('' != cookie && !names.contains(cookie.split('=')[0].trim())) {
      kept.add(cookie);
    }
  }
  return kept;
}

// Removes the headers of these lower-case names, however each is spelled.
void dropHeaders(dynamic headers, Iterable<String> names) {
  if (headers is Map) {
    headers.removeWhere((key, _) => names.contains('$key'.toLowerCase()));
  }
}

// The control of a direct call, with the headers it passes beside it over the
// control's own.
dynamic directCtrl(dynamic fetchargs) {
  final ctrl = vs.getprop(fetchargs, 'ctrl') ?? <String, dynamic>{};
  final given = vs.getprop(fetchargs, 'headers');
  if (ctrl is! Map || given is! Map) {
    return ctrl;
  }
  final beneath = vs.getprop(ctrl, 'headers');
  final headers =
      Map<String, dynamic>.from(beneath is Map ? beneath : const {});
  dropHeaders(headers, [for (final name in given.keys) '$name'.toLowerCase()]);
  headers.addAll(Map<String, dynamic>.from(given));
  return Map<String, dynamic>.from(ctrl)..['headers'] = headers;
}

// The lower-case names of the headers a call passes itself.
List<String> ownHeaders(dynamic ctx) {
  final call = vs.getprop(ctx.ctrl, 'headers');
  return <String>[
    for (final arg in callArgs(ctx, 'header'))
      if (null != arg['val']) '${arg['wire']}'.toLowerCase(),
    if (call is Map)
      for (final name in call.keys)
        if (null != call[name]) '$name'.toLowerCase(),
  ];
}

List<dynamic> setSchemes(dynamic set) {
  final schemes = vs.getprop(set, 'scheme');
  return schemes is List ? schemes : const <dynamic>[];
}

List<dynamic> _sets(dynamic ctx) {
  final sets = vs.getprop(ctx.config, 'sets');
  return sets is List ? sets : const <dynamic>[];
}

// The schemes of the set the API declares first.
List<dynamic> firstSchemes(dynamic ctx) =>
    _sets(ctx).take(1).expand(setSchemes).toList();

// Where a scheme sends its credential: in a header unless it says otherwise.
String schemePlace(dynamic scheme) {
  final where = '${vs.getpath(scheme, 'auth.in')}'.toLowerCase();
  return 'query' == where || 'cookie' == where ? where : 'header';
}

// The name a scheme declares for its credential.
String declaredName(dynamic scheme) {
  final name = vs.getpath(scheme, 'auth.name');
  return name is String && '' != name ? name : 'Authorization';
}

// The lower-case names of the headers the schemes send a credential in.
List<String> schemeHeaders(dynamic ctx, List<dynamic> schemes, bool lone) {
  final asked = lone ? option(ctx, OPTION['auth.name']) : null;
  final names = <dynamic>[
    for (final scheme in schemes)
      if ('hmac' == vs.getprop(scheme, 'kind'))
        vs.getpath(scheme, 'hmac.header')
      else if ('header' == schemePlace(scheme)) ...[
        declaredName(scheme),
        asked,
      ],
  ];
  return <String>[
    for (final name in names)
      if (name is String && '' != name) name.toLowerCase(),
  ];
}

// Beside a credential of the client's, a caller's header under a scheme's name
// stays only where the call passes it or its scheme lacks a credential.
void dropCallerHeaders(
    dynamic ctx, dynamic headers, List<String> own, List<dynamic> lacking) {
  final set = setSchemes(declaredSet(ctx));
  final lone = 1 == set.length;
  final kept = [...own, ...schemeHeaders(ctx, lacking, lone)];
  final names = [
    ...schemeHeaders(ctx, firstSchemes(ctx), false),
    ...schemeHeaders(ctx, set, lone),
  ];
  dropHeaders(headers, names.where((name) => !kept.contains(name)).toList());
}

// A redirect to another origin drops only the headers the registry knows.
void registerHeaders(dynamic ctx) {
  final set = setSchemes(declaredSet(ctx));
  final names = [
    ...schemeHeaders(ctx, _sets(ctx).expand(setSchemes).toList(), false),
    ...schemeHeaders(ctx, set, 1 == set.length),
  ];
  final headers = ctx.spec.headers;
  if (headers is Map) {
    headers.forEach((name, val) {
      if (null != val && names.contains('$name'.toLowerCase())) {
        ctx.utility.cleanAdd(ctx, vs.stringify(val));
      }
    });
  }
}
