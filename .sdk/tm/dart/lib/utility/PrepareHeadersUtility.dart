import 'voxgig_struct.dart' as vs;

import 'CleanUtility.dart' show cleanAddSensitive;
import 'MakeUrlUtility.dart' show partUrl;
import 'MediaUtility.dart';
import 'OptionUtility.dart' show OPTION, declaredSet, featureOption, option;
import 'ParamUtility.dart';
import 'PlainUtility.dart';

dynamic prepareHeaders(dynamic ctx) {
  // A call's own headers replace the client's of the same name, whatever its case.
  final own = vs.clone(option(ctx, OPTION['headers']) ?? <String, dynamic>{});
  final call = headerMap(vs.getprop(ctx.ctrl, 'headers'));
  if (null != call && own is Map) {
    cleanAddSensitive(ctx, {'headers': call});
    for (final name in call.keys) {
      dropHeaders(own, [name.toLowerCase()]);
      if (null != call[name]) {
        own[name] = call[name];
      }
    }
  }

  final out = mediaHeaders(ctx.point, own);

  // A header argument replaces a default of the same name, whatever its case.
  for (final arg in callArgs(ctx, 'header')) {
    if (null != arg['val']) {
      final wire = (arg['wire'] as String).toLowerCase();
      dropHeaders(out, [wire]);
      out[wire] = headerText(wire, arg['val']);
    }
  }

  // A cookie argument travels in the cookie header, form serialized and
  // percent-encoded, replacing a same-named cookie the caller's headers send.
  final sent =
      callArgs(ctx, 'cookie').where((arg) => null != arg['val']).toList();
  if (sent.isNotEmpty) {
    final names = <String>[
      for (final arg in sent)
        if (vs.ismap(arg['val']))
          for (final key in vs.keysof(arg['val'])) '${vs.escurl(key)}'
        else
          arg['wire'] as String,
    ];
    final pairs = sent
        .map((arg) => cookiePair(arg['wire'] as String, arg['val']))
        .where((pair) => '' != pair);
    setCookies(out, [...sentCookies(out, names), ...pairs]);
  }

  // One cookie header goes out, however often the caller spells its name.
  if (out is Map &&
      1 < out.keys.where((key) => 'cookie' == '$key'.toLowerCase()).length) {
    setCookies(out, sentCookies(out, const []));
  }

  return out;
}

// The form style of a cookie parameter: a list repeats the name, a map sends
// its own keys, and every value is percent-encoded.
String cookiePair(String wire, dynamic val) {
  String esc(dynamic v) => vs.escurl(wireText(v)).toString();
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

// The cookies these headers send, however the header is spelled, less the
// named ones.
List<String> sentCookies(dynamic headers, List<String> names) => <String>[
      if (headers is Map)
        for (final key in headers.keys)
          if ('cookie' == '$key'.toLowerCase() && headers[key] is String)
            ...cookieKeep(headers[key], names),
    ];

void setCookies(dynamic headers, List<String> cookies) {
  dropHeaders(headers, ['cookie']);
  if (cookies.isNotEmpty) {
    headers['cookie'] = cookies.join('; ');
  }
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

// A name after the place it is sent in. A header's has no case; a cookie's
// and a query parameter's have one.
String placed(String where, String name) =>
    where + ':' + ('header' == where ? name.toLowerCase() : name);

({String name, String value}) _parted(String pair) {
  final at = pair.indexOf('=');
  return at < 0
      ? (name: pair.trim(), value: '')
      : (name: pair.substring(0, at).trim(), value: pair.substring(at + 1).trim());
}

String _unescaped(String text) {
  try {
    return Uri.decodeComponent(text);
  } catch (_err) {
    return text;
  }
}

List<({String name, String value})> _pathQuery(dynamic path) {
  final query = path is String ? partUrl(path).query : '';
  return [
    for (final pair in query.replaceFirst('?', '').split('&'))
      if ('' != pair)
        (name: _unescaped(_parted(pair).name), value: _parted(pair).value),
  ];
}

List<String> _cookieNames(List<String> cookies) =>
    [for (final cookie in cookies) placed('cookie', _parted(cookie).name)];

List<String> _namesIn(dynamic headers, dynamic query, dynamic path) {
  List<String> names(dynamic bag) => <String>[
        if (bag is Map)
          for (final key in bag.keys)
            if (null != bag[key]) '$key',
      ];
  return [
    for (final name in names(headers)) placed('header', name),
    ..._cookieNames(sentCookies(headers, const [])),
    for (final name in names(query)) placed('query', name),
    for (final pair in _pathQuery(path)) placed('query', pair.name),
  ];
}

// The names a call passes itself: in its headers, in the header and cookie
// arguments its operation declares, and in the query of a direct call or of
// the path. A query argument gives way to the client's credential: the types
// name it, so a call may pass a placeholder there.
List<String> ownNames(dynamic ctx) {
  Iterable<Map<String, dynamic>> given(String kind) =>
      callArgs(ctx, kind).where((arg) => null != arg['val']);
  final cookies =
      given('cookie').map((arg) => cookiePair(arg['wire'] as String, arg['val']));
  final direct = vs.getprop(ctx.out, 'direct');
  return [
    for (final arg in given('header')) placed('header', arg['wire'] as String),
    ..._cookieNames(cookieKeep(cookies.join(';'), const [])),
    ..._namesIn(
        headerMap(vs.getprop(ctx.ctrl, 'headers')),
        vs.getprop(direct, 'query'),
        vs.getprop(direct, 'path') ?? pointProp(ctx.point, 'orig')),
  ];
}

// The names under which a request carries what the caller wrote.
List<String> sentNames(dynamic ctx) =>
    _namesIn(ctx.spec.headers, ctx.spec.query, ctx.spec.path);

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

// The names the schemes send a credential under, each after its place.
List<String> schemeNames(dynamic ctx, List<dynamic> schemes, bool lone) {
  final asked = lone ? option(ctx, OPTION['auth.name']) : null;
  final names = <(String, dynamic)>[
    for (final scheme in schemes)
      if ('hmac' == vs.getprop(scheme, 'kind'))
        ('header', vs.getpath(scheme, 'hmac.header'))
      else ...[
        (schemePlace(scheme), declaredName(scheme)),
        (schemePlace(scheme), asked),
      ],
  ];
  return <String>[
    for (final (where, name) in names)
      if (name is String && '' != name) placed(where, name),
  ];
}

// The names these schemes and the client's own set send a credential under.
List<String> _credentialNames(dynamic ctx, List<dynamic> schemes) {
  final set = setSchemes(declaredSet(ctx));
  return [
    ...schemeNames(ctx, schemes, false),
    ...schemeNames(ctx, set, 1 == set.length),
  ];
}

// The names any set of the API sends a credential under.
List<String> credentialNames(dynamic ctx) =>
    _credentialNames(ctx, _sets(ctx).expand(setSchemes).toList());

// Beside a credential of the client's, what the caller set under a scheme's
// name stays only where the call passes it or its scheme lacks a credential.
// Takes the rest out of the headers, and returns the query parameters that go.
List<String> dropCaller(
    dynamic ctx, dynamic headers, List<String> own, List<dynamic> lacking) {
  final lone = 1 == setSchemes(declaredSet(ctx)).length;
  final kept = [...own, ...schemeNames(ctx, lacking, lone)];
  final names = _credentialNames(ctx, firstSchemes(ctx))
      .where((name) => !kept.contains(name))
      .toList();
  List<String> sentIn(String where) => [
        for (final name in names)
          if (name.startsWith(where + ':')) name.substring(where.length + 1),
      ];
  dropHeaders(headers, sentIn('header'));
  final cookies = sentCookies(headers, sentIn('cookie'));
  if (cookies.length < sentCookies(headers, const []).length) {
    setCookies(headers, cookies);
  }
  return sentIn('query');
}

void _registerNamed(
    dynamic ctx, List<String> names, String name, List<dynamic> values) {
  for (final value in names.contains(name) ? values : const []) {
    if (null != value) {
      ctx.utility.cleanAdd(ctx, wireText(value));
    }
  }
}

// A value the caller sends under a scheme's name is a credential: a redirect
// to another origin and a cleaned copy drop only what the registry knows. A
// parameter the call does not pass itself may yet give way to what the secrets
// feature resolves, so that feature registers those it leaves.
void registerCaller(dynamic ctx, List<String> own) {
  final spec = ctx.spec;
  final names = credentialNames(ctx);
  final headers = spec.headers;
  if (headers is Map) {
    headers.forEach((name, value) =>
        _registerNamed(ctx, names, placed('header', '$name'), [value]));
  }
  for (final cookie in sentCookies(headers, const []).map(_parted)) {
    _registerNamed(ctx, names, placed('cookie', cookie.name),
        [cookie.value, _unescaped(cookie.value)]);
  }
  final resolves = true == featureOption(ctx, 'secrets', 'active');
  final query = spec.query;
  if (query is Map) {
    query.forEach((key, value) {
      final name = placed('query', '$key');
      if (!resolves || own.contains(name)) {
        _registerNamed(ctx, names, name, [value]);
      }
    });
  }
  registerQuery(ctx, spec.path, spec.params);
}

// Registers what the query of a URL or a path carries under a scheme's name.
void registerQuery(dynamic ctx, dynamic url, [dynamic params]) {
  final names = credentialNames(ctx);
  for (final pair in _pathQuery(url)) {
    final param = RegExp(r'^\{(.*)\}$').firstMatch(pair.value)?.group(1);
    _registerNamed(
        ctx,
        names,
        placed('query', pair.name),
        null == param
            ? [pair.value, _unescaped(pair.value)]
            : [vs.getprop(params, param)]);
  }
}
