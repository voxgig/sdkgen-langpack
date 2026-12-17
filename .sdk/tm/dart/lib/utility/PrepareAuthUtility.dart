import 'dart:convert';

import 'voxgig_struct.dart' as vs;

import 'OptionUtility.dart'
    show OPTION, configOption, option, optionAt, secretsActive;
import 'ParamUtility.dart' show callArgs;
import 'PrepareHeadersUtility.dart' show cookieKeep;

dynamic prepareAuth(dynamic ctx) {
  final spec = ctx.spec;

  if (null == spec) {
    return ctx.error(
        'auth_no_spec', 'Expected context spec property to be defined.');
  }

  // A config that declares no auth is an SDK configured with authentication
  // off: it places no credential and clears none.
  if (null == configOption(ctx, OPTION['auth'])) {
    return spec;
  }

  // The credential travels where `auth.in` says (a header, the query or a
  // cookie), under `auth.name`; a header name travels lower-cased.
  final where = _authIn(option(ctx, OPTION['auth.in']));
  final name = _authName(option(ctx, OPTION['auth.name']), where);

  _cleanOwn(ctx);

  // A call's own header of that name, as an argument its operation declares or
  // in its control, goes in place of the client's.
  if (_callOwn(ctx)) {
    _credentialMark(ctx, true);
    return spec;
  }

  // Public APIs that need no auth omit the options.auth block entirely.
  if (null == option(ctx, OPTION['auth'])) {
    _clearCredential(spec, where, name);
    _credentialMark(ctx, false);
    return spec;
  }

  final prefix = option(ctx, OPTION['auth.prefix']);

  final apikey = option(ctx, OPTION['apikey']);
  final noApikey = null == apikey || '' == apikey;

  // True HTTP Basic Auth joins the two credentials, base64-encoded; a single
  // token can never authenticate against an API that checks
  // `Authorization: Basic base64(user:pass)`. Basic is a header scheme, and
  // the password may be empty (RFC 7617).
  if ('header' == where && true == option(ctx, OPTION['auth.basic'])) {
    final secret = option(ctx, OPTION['password']);
    final pass = null == secret ? '' : secret.toString();

    if (noApikey) {
      _clearCredential(spec, where, name);
    } else {
      final b64 = base64Encode(utf8.encode(apikey.toString() + ':' + pass));
      // The joined, encoded pair is a wire form neither credential's own
      // registration covers.
      ctx.utility.cleanAdd(ctx, b64);
      vs.setprop(spec.headers, name, _prefixed(prefix, b64));
    }

    _credentialMark(ctx, !noApikey);
    return spec;
  }

  if (noApikey) {
    _clearCredential(spec, where, name);
  } else if ('query' == where) {
    vs.setprop(spec.query, name, apikey.toString());
  } else if ('cookie' == where) {
    _setCookie(spec.headers, name, apikey.toString());
  } else {
    vs.setprop(spec.headers, name, _prefixed(prefix, apikey));
  }

  _credentialMark(ctx, !noApikey);
  return spec;
}

// Whether a credential went onto this request under the scheme's name, kept
// on the call's context for the error a 401 or 403 becomes. None where the
// config declares no auth, or where the secrets feature places the
// credential, later and perhaps on another thread.
void _credentialMark(dynamic ctx, bool sent) {
  if (null == configOption(ctx, OPTION['auth']) ||
      secretsActive(ctx) ||
      (!sent && _ownSpelled(ctx))) {
    return;
  }
  final listed = vs.getprop(ctx.config, 'needs');
  final needs = (listed is List ? listed : const [])
      .map((need) => need.toString())
      .toList();
  ctx.out['credential'] = sent
      ? {'sent': true}
      : {
          'sent': false,
          'off': null == option(ctx, OPTION['auth']),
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
  if ('header' != _authIn(configOption(ctx, OPTION['auth.in']))) {
    return const {};
  }
  return {
    _authName(configOption(ctx, OPTION['auth.name']), 'header'),
    if (null != option(ctx, OPTION['auth']))
      _authName(option(ctx, OPTION['auth.name']), 'header'),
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
