import 'dart:convert';

import 'voxgig_struct.dart' as vs;

import 'OptionUtility.dart'
    show
        OPTION,
        declaredSet,
        featureOption,
        option,
        optionAt,
        optionPath,
        secretsActive,
        slotOption;
import 'ParamUtility.dart' show callArgs;
import 'PrepareHeadersUtility.dart' show cookieKeep;

typedef _Placement = ({String where, String declared, String name, String prefix});

typedef _At = ({String where, String name});

dynamic prepareAuth(dynamic ctx) {
  final spec = ctx.spec;

  if (null == spec) {
    return ctx.error(
        'auth_no_spec', 'Expected context spec property to be defined.');
  }

  // A config that declares no set is an SDK configured with authentication
  // off: it places no credential and clears none.
  final first = _schemes(_firstSet(ctx));
  if (first.isEmpty) {
    return spec;
  }

  final set = declaredSet(ctx);
  final schemes = _schemes(set);
  final lone = 1 == schemes.length;
  final off = false == option(ctx, OPTION['auth.active']);
  final own = _ownHeaders(ctx, schemes);

  // Every name the API's first set and this set send under is this step's,
  // and what it does not send there goes: a credential left under one would
  // travel beside the set's.
  for (final scheme in [...first, ...schemes]) {
    for (final at in _names(ctx, scheme, lone && schemes.contains(scheme))) {
      if (!('header' == at.where && own.contains(at.name))) {
        _place(spec, at.where, at.name, null);
      }
    }
  }

  final carried = _carriedHeaders(spec);
  // A call's own header under the scheme's name is its credential.
  bool ownCarries(dynamic scheme) => _names(ctx, scheme, lone)
      .any((at) => 'header' == at.where && own.contains(at.name));

  // A client with auth switched off sends no credential, and is marked
  // before its set is read.
  var marked = off;
  final lacking = off
      ? schemes.where((scheme) => !ownCarries(scheme)).toList()
      : <dynamic>[];
  String? feature;
  for (final scheme in off ? const <dynamic>[] : schemes) {
    if (ownCarries(scheme)) {
      marked = true;
      continue;
    }

    // The hmac feature writes the signature on each attempt, after this step.
    if ('hmac' == vs.getprop(scheme, 'kind')) {
      if (true != featureOption(ctx, 'hmac', 'active')) {
        marked = true;
        lacking.add(scheme);
        feature ??= 'hmac';
      }
      continue;
    }

    marked = true;
    final at = _placement(ctx, scheme, lone);
    final cred = _credential(ctx, scheme, at.where);
    if (null == cred || '' == cred) {
      lacking.add(scheme);
      // A token is bought by the secrets feature where the caller holds none.
      feature ??= 'secrets' == vs.getprop(scheme, 'feature') ? 'secrets' : null;
    } else {
      // A raw credential (empty prefix, e.g. an apiKey scheme) goes in as-is;
      // only a non-empty prefix (Bearer/Basic/OAuth) is space-joined.
      _place(spec, at.where, at.name,
          'header' == at.where && '' != at.prefix ? at.prefix + ' ' + '$cred' : '$cred');
    }
  }

  if (marked) {
    _credentialMark(ctx, set, lacking, carried, feature);
  }
  return spec;
}

dynamic _firstSet(dynamic ctx) {
  final sets = vs.getprop(ctx.config, 'sets');
  return sets is List && sets.isNotEmpty ? sets[0] : null;
}

List<dynamic> _schemes(dynamic set) {
  final schemes = vs.getprop(set, 'scheme');
  return schemes is List ? schemes : const <dynamic>[];
}

// Where a scheme sends its credential, and under what name. A set of one
// scheme takes the client's auth.name and auth.prefix options, beneath which
// make-options sets the scheme's own.
_Placement _placement(dynamic ctx, dynamic scheme, bool lone) {
  final where = _authIn(vs.getpath(scheme, 'auth.in'));
  final declared = _authName(vs.getpath(scheme, 'auth.name'), where);
  final asked = lone ? option(ctx, OPTION['auth.name']) : null;
  final prefix =
      lone ? option(ctx, OPTION['auth.prefix']) : vs.getpath(scheme, 'auth.prefix');
  return (
    where: where,
    declared: declared,
    name: asked is String && '' != asked ? _authName(asked, where) : declared,
    prefix: prefix is String ? prefix : '',
  );
}

// The names a scheme's credential may sit under: the declared one and the
// client's own; a signature's header, which the hmac feature writes.
List<_At> _names(dynamic ctx, dynamic scheme, bool lone) {
  if ('hmac' == vs.getprop(scheme, 'kind')) {
    final name = vs.getpath(scheme, 'hmac.header');
    return name is String && '' != name
        ? [(where: 'header', name: name.toLowerCase())]
        : const <_At>[];
  }
  final at = _placement(ctx, scheme, lone);
  return [(where: at.where, name: at.declared), (where: at.where, name: at.name)];
}

// What a scheme sends: the option its kind binds. The secrets feature places
// what it resolves at the transport, after this step.
dynamic _credential(dynamic ctx, dynamic scheme, String where) {
  // HTTP Basic joins the user and the password, base64-encoded. The password
  // may be empty (RFC 7617): Lob, for one, documents the key as the user with
  // a blank password (`curl -u key:`).
  if ('basic' == vs.getprop(scheme, 'kind') && 'header' == where) {
    final user = slotOption(ctx, scheme, 'user');
    if (null == user || '' == user) {
      return null;
    }
    final pass = slotOption(ctx, scheme, 'pass');
    final b64 =
        base64Encode(utf8.encode('$user:' + (null == pass ? '' : '$pass')));
    // The joined, encoded pair is a wire form neither credential's own
    // registration covers.
    ctx.utility.cleanAdd(ctx, b64);
    return b64;
  }
  return slotOption(ctx, scheme);
}

// The header names of a set's schemes, declared and the client's own.
List<String> _headerNames(dynamic ctx, List<dynamic> schemes) => [
      for (final scheme in schemes)
        for (final at in _names(ctx, scheme, 1 == schemes.length))
          if ('header' == at.where) at.name
    ];

// A call's own header under a scheme's name is the caller's credential: each
// is registered, since a redirect to another origin drops what the registry
// knows. So is a header of that name the request carries already.
List<String> _ownHeaders(dynamic ctx, List<dynamic> schemes) {
  final named = _headerNames(ctx, schemes);
  final own = <String>[];
  void keep(String name, dynamic val) {
    if (null != val && named.contains(name)) {
      own.add(name);
      ctx.utility.cleanAdd(ctx, vs.stringify(val));
    }
  }

  for (final arg in callArgs(ctx, 'header')) {
    keep(arg['wire'].toString().toLowerCase(), arg['val']);
  }
  final call = vs.getprop(ctx.ctrl, 'headers');
  if (call is Map) {
    call.forEach((key, val) => keep(key.toString().toLowerCase(), val));
  }
  final headers = ctx.spec.headers;
  if (headers is Map) {
    headers.forEach((key, val) {
      if (null != val && named.contains(key.toString().toLowerCase())) {
        ctx.utility.cleanAdd(ctx, vs.stringify(val));
      }
    });
  }
  return own;
}

// The header names the request carries before this step places a credential:
// a caller's header under a scheme's name in another case is not cleared, and
// goes out.
List<String> _carriedHeaders(dynamic spec) {
  final headers = spec.headers;
  return headers is Map
      ? headers.keys.map((key) => key.toString().toLowerCase()).toList()
      : <String>[];
}

// Whether the set's credential went onto this request, kept on the call's
// context for the error a 401 or 403 becomes, with the feature it needed and
// lacked. A scheme this step did not place counts as sent where the caller's
// own header carries it, and with every one so carried there is no mark. None
// where the secrets feature places the credential, later and perhaps on
// another thread.
void _credentialMark(dynamic ctx, dynamic set, List<dynamic> lacking,
    List<String> carried, String? feature) {
  if (null == ctx.out || secretsActive(ctx)) {
    return;
  }
  final lone = 1 == _schemes(set).length;
  final missing = lacking
      .where((scheme) => !_names(ctx, scheme, lone)
          .any((at) => 'header' == at.where && carried.contains(at.name)))
      .toList();
  if (missing.isEmpty) {
    if (lacking.isEmpty) {
      ctx.out['credential'] = {'sent': true};
    }
    return;
  }
  final listed = vs.getprop(set, 'option');
  final needs = [
    for (final id in listed is List ? listed : const []) optionPath('$id')
  ];
  final theirs = [
    for (final scheme in missing)
      for (final id in (vs.getprop(scheme, 'slot') is Map
          ? (vs.getprop(scheme, 'slot') as Map).values
          : const []))
        optionPath('$id')
  ];
  ctx.out['credential'] = {
    'sent': false,
    'off': false == option(ctx, OPTION['auth.active']),
    'needs': needs,
    'unset': needs.where((need) {
      final val = optionAt(ctx, need);
      return theirs.contains(need) && (val is! String || '' == val);
    }).toList(),
    if (null != feature) 'feature': feature,
  };
}

String _authIn(dynamic where) {
  final lower = null == where ? '' : where.toString().toLowerCase();
  return 'query' == lower || 'cookie' == lower ? lower : 'header';
}

// A header name travels lower-cased.
String _authName(dynamic name, String where) {
  final given = null == name || '' == name ? 'Authorization' : name.toString();
  return 'header' == where ? given.toLowerCase() : given;
}

// Sets the credential under a name, or with none removes it.
void _place(dynamic spec, String where, String name, String? value) {
  if ('query' == where) {
    if (null == value) {
      vs.delprop(spec.query, name);
    } else {
      vs.setprop(spec.query, name, value);
    }
  } else if ('cookie' == where) {
    _setCookie(spec.headers, name, value);
  } else if (null == value) {
    vs.delprop(spec.headers, name);
  } else {
    vs.setprop(spec.headers, name, value);
  }
}

// A cookie has no header of its own: the credential is one `name=value`
// piece of the cookie header, beside the caller's other cookies.
void _setCookie(dynamic headers, String name, String? value) {
  final existing = vs.getprop(headers, 'cookie');
  final kept =
      existing is String ? cookieKeep(existing, [name]) : <String>[];
  if (null != value) {
    kept.add(name + '=' + value);
  }
  if (kept.isEmpty) {
    vs.delprop(headers, 'cookie');
  } else {
    vs.setprop(headers, 'cookie', kept.join('; '));
  }
}
