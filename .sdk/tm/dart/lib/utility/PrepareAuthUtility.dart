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
import 'PrepareHeadersUtility.dart'
    show
        declaredName,
        dropCaller,
        dropHeaders,
        firstSchemes,
        ownNames,
        registerCaller,
        schemeNames,
        schemePlace,
        sentCookies,
        sentNames,
        setCookies,
        setSchemes;

typedef _Placement = ({String where, String name, String prefix});

dynamic prepareAuth(dynamic ctx) {
  final spec = ctx.spec;

  if (null == spec) {
    return ctx.error(
        'auth_no_spec', 'Expected context spec property to be defined.');
  }

  // A config that declares no set is an SDK configured with authentication
  // off: it places no credential and clears none.
  if (firstSchemes(ctx).isEmpty) {
    return spec;
  }

  final set = declaredSet(ctx);
  final schemes = setSchemes(set);
  final lone = 1 == schemes.length;
  final off = false == option(ctx, OPTION['auth.active']);
  final own = ownNames(ctx);

  // What a call passes itself under the scheme's name is its credential.
  bool ownCarries(dynamic scheme) =>
      schemeNames(ctx, [scheme], lone).any(own.contains);

  // A client with auth switched off sends no credential, and is marked
  // before its set is read.
  var marked = off;
  var signed = false;
  final sends = <({_Placement at, String value})>[];
  final lacking = off
      ? schemes.where((scheme) => !ownCarries(scheme)).toList()
      : <dynamic>[];
  String? feature;
  for (final scheme in off ? const <dynamic>[] : schemes) {
    // The hmac feature writes the signature on each attempt, after this step.
    final signs = 'hmac' == vs.getprop(scheme, 'kind');
    if (signs && true == featureOption(ctx, 'hmac', 'active')) {
      signed = true;
      continue;
    }

    marked = true;
    if (ownCarries(scheme)) {
      continue;
    }

    if (signs) {
      lacking.add(scheme);
      feature ??= 'hmac';
      continue;
    }

    final at = _placement(ctx, scheme, lone);
    final cred = _credential(ctx, scheme, at.where);
    if (null == cred || '' == cred) {
      lacking.add(scheme);
      // A token is bought by the secrets feature where the caller holds none.
      feature ??= 'secrets' == vs.getprop(scheme, 'feature') ? 'secrets' : null;
    } else {
      // A raw credential (empty prefix, e.g. an apiKey scheme) goes in as-is;
      // only a non-empty prefix (Bearer/Basic/OAuth) is space-joined.
      sends.add((
        at: at,
        value: 'header' == at.where && '' != at.prefix
            ? at.prefix + ' ' + '$cred'
            : '$cred'
      ));
    }
  }

  if (signed || sends.isNotEmpty) {
    for (final name in dropCaller(ctx, spec.headers, own, lacking)) {
      vs.delprop(spec.query, name);
    }
  }
  // What the caller set carries, read before the credentials go in.
  registerCaller(ctx, own);
  final carried = sentNames(ctx);
  for (final send in sends) {
    _place(spec, send.at.where, send.at.name, send.value);
  }

  if (marked) {
    _credentialMark(ctx, set, lacking, carried, feature);
  }
  return spec;
}

// Where a scheme sends its credential, and under what name. A set of one
// scheme takes the client's auth.name and auth.prefix options, beneath which
// make-options sets the scheme's own.
_Placement _placement(dynamic ctx, dynamic scheme, bool lone) {
  final where = schemePlace(scheme);
  final asked = lone ? option(ctx, OPTION['auth.name']) : null;
  final name = asked is String && '' != asked ? asked : declaredName(scheme);
  final prefix =
      lone ? option(ctx, OPTION['auth.prefix']) : vs.getpath(scheme, 'auth.prefix');
  return (
    where: where,
    // A header name travels lower-cased.
    name: 'header' == where ? name.toLowerCase() : name,
    prefix: prefix is String ? prefix : '',
  );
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

// Whether the set's credential went onto this request, kept on the call's
// context for the error a 401 or 403 becomes, with the feature it needed and
// lacked. A scheme this step did not place counts as sent where what the
// caller set carries it, and with every one so carried there is no mark. None
// where the secrets or station feature places the credential, later.
void _credentialMark(dynamic ctx, dynamic set, List<dynamic> lacking,
    List<String> carried, String? feature) {
  if (null == ctx.out || secretsActive(ctx)) {
    return;
  }
  final lone = 1 == setSchemes(set).length;
  final missing = lacking
      .where((scheme) =>
          !schemeNames(ctx, [scheme], lone).any(carried.contains))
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

// Sets the credential under a name.
void _place(dynamic spec, String where, String name, String value) {
  if ('query' == where) {
    vs.setprop(spec.query, name, value);
  } else if ('cookie' == where) {
    // A cookie has no header of its own: its pair sits in the cookie header.
    setCookies(spec.headers,
        [...sentCookies(spec.headers, [name]), name + '=' + value]);
  } else {
    dropHeaders(spec.headers, [name.toLowerCase()]);
    vs.setprop(spec.headers, name, value);
  }
}
