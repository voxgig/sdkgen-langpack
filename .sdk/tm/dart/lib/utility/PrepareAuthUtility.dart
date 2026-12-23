import 'dart:convert';

import 'voxgig_struct.dart' as vs;

import 'OptionUtility.dart'
    show
        OPTION,
        authScheme,
        configOption,
        option,
        optionAt,
        secretsActive,
        slotOption;
import 'ParamUtility.dart' show callArgs;
import 'PrepareHeadersUtility.dart' show cookieKeep;

dynamic prepareAuth(dynamic ctx) {
  final spec = ctx.spec;

  if (null == spec) {
    return ctx.error(
        'auth_no_spec', 'Expected context spec property to be defined.');
  }

  // A config that declares no scheme is an SDK configured with authentication
  // off: it places no credential and clears none.
  if (null == _primary(ctx)) {
    return spec;
  }

  // The credential travels where the primary scheme places it (a header, the
  // query or a cookie), under its name; a header name travels lower-cased.
  final where = _where(ctx);
  final declared = _declaredName(ctx, where);
  final name = _credName(option(ctx, OPTION['auth.name']), declared, where);

  _cleanOwn(ctx);

  // A call's own header of that name, as an argument its operation declares or
  // in its control, goes in place of the client's.
  if (_callOwn(ctx)) {
    _credentialMark(ctx, true);
    return spec;
  }

  // A client with auth switched off sends no credential.
  if (false == option(ctx, OPTION['auth.active'])) {
    _clearCredential(spec, where, declared);
    _credentialMark(ctx, false);
    return spec;
  }

  final scheme = authScheme(ctx);

  // A signing scheme's credential is the signature the hmac feature writes on
  // each attempt, so nothing is placed here.
  if ('hmac' == vs.getprop(scheme, 'kind')) {
    _clearCredential(spec, where, declared);
    return spec;
  }

  final prefix = option(ctx, OPTION['auth.prefix']);

  // A credential left under the declared name would travel beside the renamed one.
  if (declared != name) {
    _clearCredential(spec, where, declared);
  }

  final cred = slotOption(ctx, scheme);
  final sent = null != cred && '' != cred;

  // HTTP Basic joins the user and the password, base64-encoded; a single
  // token can never authenticate against an API that checks
  // `Authorization: Basic base64(user:pass)`. Basic is a header scheme, and
  // the password may be empty (RFC 7617).
  if ('basic' == vs.getprop(scheme, 'kind') && 'header' == where) {
    final pass = slotOption(ctx, scheme, 'pass');
    if (!sent) {
      _clearCredential(spec, where, name);
    } else {
      final b64 = base64Encode(
          utf8.encode(cred.toString() + ':' + (null == pass ? '' : '$pass')));
      // The joined, encoded pair is a wire form neither credential's own
      // registration covers.
      ctx.utility.cleanAdd(ctx, b64);
      vs.setprop(spec.headers, name, _prefixed(prefix, b64));
    }
    _credentialMark(ctx, sent);
    return spec;
  }

  if (!sent) {
    _clearCredential(spec, where, name);
  } else if ('query' == where) {
    vs.setprop(spec.query, name, cred.toString());
  } else if ('cookie' == where) {
    _setCookie(spec.headers, name, cred.toString());
  } else {
    vs.setprop(spec.headers, name, _prefixed(prefix, cred));
  }

  _credentialMark(ctx, sent);
  return spec;
}

// The scheme the config declares first, which places every credential.
dynamic _primary(dynamic ctx) {
  final schemes = vs.getprop(ctx.config, 'schemes');
  return schemes is List && schemes.isNotEmpty ? schemes[0] : null;
}

String _where(dynamic ctx) => _authIn(vs.getpath(_primary(ctx), 'auth.in'));

// The name the API declares, as the primary scheme or the config's options give it.
String _declaredName(dynamic ctx, String where) => _authName(
    vs.getpath(_primary(ctx), 'auth.name') ??
        configOption(ctx, OPTION['auth.name']),
    where);

// The client's `auth.name` option, when set, replaces the name the API declares.
String _credName(dynamic name, String declared, String where) =>
    name is String && '' != name ? _authName(name, where) : declared;

// Whether a credential went onto this request under the scheme's name, kept
// on the call's context for the error a 401 or 403 becomes. None where the
// config declares no scheme, or where the secrets feature places the
// credential, later and perhaps on another thread.
void _credentialMark(dynamic ctx, bool sent) {
  if (null == _primary(ctx) ||
      secretsActive(ctx) ||
      (!sent && _ownSpelled(ctx))) {
    return;
  }
  final listed =
      vs.getprop(authScheme(ctx), 'needs') ?? vs.getprop(ctx.config, 'needs');
  final needs = (listed is List ? listed : const [])
      .map((need) => need.toString())
      .toList();
  ctx.out['credential'] = sent
      ? {'sent': true}
      : {
          'sent': false,
          'off': false == option(ctx, OPTION['auth.active']),
          'needs': needs,
          'unset': needs.where((need) {
            final val = optionAt(ctx, need);
            return val is! String || '' == val;
          }).toList(),
        };
}

// A header the caller set under the scheme's name in another case is not
// cleared, and goes out.
bool _ownSpelled(dynamic ctx) {
  final named = _headerNames(ctx);
  final headers = ctx.spec.headers;
  return headers is Map &&
      headers.keys.any((key) => named.contains(key.toString().toLowerCase()));
}

bool _callOwn(dynamic ctx) {
  final named = _headerNames(ctx);
  final call = vs.getprop(ctx.ctrl, 'headers');
  return callArgs(ctx, 'header').any((arg) =>
          null != arg['val'] &&
          named.contains(arg['wire'].toString().toLowerCase())) ||
      (call is Map &&
          call.keys.any((key) =>
              null != call[key] &&
              named.contains(key.toString().toLowerCase())));
}

// A call's own header of the scheme's name is the caller's credential too: a
// redirect to another origin drops what the registry knows.
void _cleanOwn(dynamic ctx) {
  final named = _headerNames(ctx);
  final headers = ctx.spec.headers;
  if (headers is Map) {
    headers.forEach((key, val) {
      if (null != val && named.contains(key.toString().toLowerCase())) {
        ctx.utility.cleanAdd(ctx, vs.stringify(val));
      }
    });
  }
}

// The names a header scheme travels under, declared and as the options rename
// it. A query or cookie scheme has none.
Set<String> _headerNames(dynamic ctx) {
  if (null == _primary(ctx) || 'header' != _where(ctx)) {
    return const {};
  }
  final declared = _declaredName(ctx, 'header');
  return {
    declared,
    _credName(option(ctx, OPTION['auth.name']), declared, 'header'),
  };
}

String _authIn(dynamic where) {
  final lower = null == where ? '' : where.toString().toLowerCase();
  return 'query' == lower || 'cookie' == lower ? lower : 'header';
}

String _authName(dynamic name, String where) {
  final given = null == name || '' == name ? 'Authorization' : name.toString();
  return 'header' == where ? given.toLowerCase() : given;
}

// A raw credential (empty prefix, e.g. an apiKey scheme) goes in as-is; only
// a non-empty prefix (Bearer/Basic/OAuth) is space-joined.
dynamic _prefixed(dynamic prefix, dynamic credential) {
  return (null != prefix && '' != prefix)
      ? prefix.toString() + ' ' + credential.toString()
      : credential;
}

void _clearCredential(dynamic spec, String where, String name) {
  if ('query' == where) {
    vs.delprop(spec.query, name);
  } else if ('cookie' == where) {
    _setCookie(spec.headers, name, null);
  } else {
    vs.delprop(spec.headers, name);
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
