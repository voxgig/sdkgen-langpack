// ignore_for_file: non_constant_identifier_names

import 'dart:async';
import 'dart:convert';
import 'dart:math' show max;

import '../../ProjectNameError.dart';
import '../../utility/ErrUtility.dart';
import '../../utility/voxgig_struct.dart' as vs;
import '../../utility/FetcherUtility.dart'
    show fetcher, getOnlyRefusal, untilAbort;
import '../../utility/MakeUrlUtility.dart' show partUrl;
import '../../utility/PrepareHeadersUtility.dart'
    show
        dropCaller,
        dropHeaders,
        ownNames,
        registerQuery,
        schemeNames,
        sentCookies,
        setCookies;
import '../../utility/OptionUtility.dart'
    show
        OPTION,
        OptionEntry,
        configOption,
        declaredSet,
        featureOption,
        featurePath,
        heldOption,
        option,
        optionPath,
        slotId;

import '../base/BaseFeature.dart';

// The plugin DEFINITIONS the model selected for this feature, emitted by
// Config generically from the catalogue's active `plugin.def` entries.
// Upstream sekreto's contract since the registry was retired: a kind not
// passed in `plugins` is unknown to that Sekreto, so the model's choice of
// plugin groups IS the SDK's provider vocabulary.
//
// Config.dart imports this file (the generated #ImportFeatures block) and
// this file imports Config.dart back, which is a CYCLE - legal in Dart, and
// safe here because `FEATURE_PLUGINS` is a lazily-initialised top-level
// final that is first read in `init`, long after both libraries have
// loaded. Config emits the map unconditionally (empty when no group is
// active), so this import resolves in an SDK that carries the feature
// source without selecting a single plugin group.
import '../../Config.dart' show FEATURE_PLUGINS;

import 'sekreto/src/provider.dart';
import 'sekreto/src/sekreto.dart';
import 'sekreto/src/spec.dart';
import 'sekreto/src/support.dart';


// The URL with the credential's pair in its query, as makeUrl writes one,
// holding the token in place of what stood there, or with no token no pair.
String _requery(String url, String name, String? token) {
  final key = '${vs.escurl(name)}';
  final (route: base, :query, :fragment) = partUrl(url);
  final pairs = query.length < 2 ? <String>[] : query.substring(1).split('&');
  final first = pairs.indexWhere((pair) => key == pair.split('=')[0]);
  if (null == token && first < 0) {
    return url;
  }
  final kept = pairs.where((pair) => key != pair.split('=')[0]).toList();
  if (null != token) {
    kept.insert(
        first < 0 ? kept.length : first, key + '=' + '${vs.escurl(token)}');
  }
  return base + (kept.isEmpty ? '' : '?' + kept.join('&')) + fragment;
}


// The values given in code, each under its record's own name: two records
// that meet as environment names keep a value each.
class _Given extends Provider {
  final Map<String, String> values;

  _Given(this.values);

  @override
  String? lookup(String name) => values[name];

  @override
  String describe() => 'options';
}


// Secret access via a vendored @voxgig/sekreto provider chain, and the
// access-token exchange some APIs require on top of it. The dart port of
// tm/ts/src/feature/secrets/SecretsFeature.ts - same contract, dart idiom,
// and structurally the GO port rather than the ts one (see below).
//
// The scheme's credential option keeps exactly its old meaning: an explicit
// credential given in code. This feature makes it ONE SOURCE among several
// rather than the only one: when active, the credential is resolved through a
// sekreto chain in which the explicit option (when set) is the FIRST
// provider - a store named `options`, holding each value under its record's
// own name - so an explicit value always wins, by sekreto's own first-hit
// rule rather than by special-case logic.
// When the option is unset, the remaining providers (env, dotenv, a vault)
// are asked in order, and moving a credential from code to a vault becomes
// a configuration change.
//
// WHY THE TRANSPORT SEAM, AND NOT PreSpec. Dart's feature hooks ARE
// awaited (EntityBase's `fres = featureHook(ctx, 'PreSpec'); if (fres is
// Future) await fres;`), so a PreSpec resolve COULD fail an entity op the
// ts way. It would not be enough. `ProjectNameSDK.prepare()` runs no
// feature hooks at all, and `direct()` and `graphql()` reach the wire
// through it - so a feature that only resolved in PreSpec would leave both
// RAW paths uncredentialed and, worse, fail OPEN: a broken vault would
// still send the request, unauthenticated. Every wire path instead crosses
// one mutable field, `ctx.utility.fetcher`, so this feature wraps that -
// the same seam the netsim/retry/cache features wrap - and resolves there.
// One gate, every path, entity and raw alike.
//
// THE CREDENTIAL LIVES IN FEATURE STATE, never in the shared options map.
// The ts reference hands the credential to the synchronous prepareAuth
// from the client; here the transport wrapper rewrites the header
// itself, from the same `options.auth.prefix` prepareAuth uses, so the two
// cannot drift and the options map stays exactly as makeOptions built it.
// (go documents the same choice for a stronger reason - a shared map read
// by concurrent goroutines. Dart is single-isolate, so this is not a data
// race here; it is what makes the raw paths work and keeps the seam the
// single writer of the credential.)
//
// MISS vs ERROR (sekreto's invariant): a provider MISS falls through - the
// op proceeds, unauthenticated if nothing else supplies a credential. A
// provider ERROR (unreachable vault, bad creds) must FAIL the op: a broken
// vault never degrades into an unauthenticated request. The wrapper
// refuses to call the inner transport at all in that case, and answers
// with the provider's OWN message.
//
// EXCHANGE: some APIs will not take a long-lived credential at all. What
// the chain resolves is then a REFRESH token, or under `exchange.grant:
// 'client_credentials'` the client's id and secret, which refreshes a
// short-lived ACCESS token from a token endpoint (`exchange.url`, else
// `exchange.path` relative to options.base); the access token is what every
// request carries. It is renewed once its `expires_in` has passed, and when
// a response status in `exchange.statuses` (401) says it is spent the
// wrapper refreshes it and retries the same request once. Concurrent
// refreshes share the one in-flight exchange; test mode refreshes nothing
// and answers with a deterministic fake token.
class SecretsFeature extends BaseFeature {
  dynamic _client;

  // The client's root context, whose options this feature reads and never writes.
  dynamic _initctx;

  // Whether the config declares auth: where it does not, prepareAuth places
  // no credential, and neither does this feature.
  bool _declared = false;

  // The client's set, each scheme placed where prepareAuth places it. A
  // refreshed token goes to the scheme that refreshes its token, else to the
  // set's first that sends a credential.
  List<dynamic> _schemes = const [];
  dynamic _target;
  bool _lone = true;
  String? _tokenid;

  // Each record the chain is asked for, by id, with the name it is asked by;
  // those a scheme sends as its credential; and what the chain resolved.
  final Map<String, String> _names = {};
  final Set<String> _sends = {};
  final Map<String, String?> _held = {};

  Sekreto? _sekreto;
  String _secretname = '';
  String _refreshname = '';
  List<String> _clientnames = [CLIENT_ID, CLIENT_SECRET];
  bool _cache = true;

  // A chain that would not BUILD (an unknown provider kind, a spec a
  // definition refused). init cannot fail construction the way ts's
  // throwing init does, so the failure is held here and the transport gate
  // refuses to send - a misconfigured chain is fail-closed, not silently
  // unauthenticated.
  Object? _initerr;

  // The RESOLVED credential, held in feature state and injected into each
  // request at the transport seam.
  String _cred = '';

  // The one in-flight resolution concurrent operations share. Dart is
  // single-isolate, so a plain nullable Future is all go's mutex and
  // channel machinery collapses to.
  Future<void>? _resolving;

  // Exchange state: null config when off; the refresh token the chain gave
  // last and the one to send next, or the client pair it resolved; the single
  // in-flight refresh.
  _Exchange? _exchange;
  String _stored = '';
  String _refresh = '';
  String _clientid = '';
  String _clientsecret = '';
  Future<String>? _refreshing;

  // Epoch milliseconds; zero when the refresh stated no life.
  int _renewat = 0;

  SecretsFeature() {
    version = '0.1.0';
    name = 'secrets';
    active = true;
  }

  // Sync by feature contract (init cannot await): build the chain only,
  // never look anything up here.
  @override
  dynamic init(dynamic ctx, dynamic opts) {
    _client = ctx.client;
    _initctx = ctx;
    _declared = null != configOption(ctx, OPTION['auth']);
    final chosen = vs.getprop(declaredSet(ctx), 'scheme');
    final schemes = chosen is List ? chosen : const <dynamic>[];
    final target = schemes.firstWhere((s) => name == vs.getprop(s, 'feature'),
            orElse: () => null) ??
        schemes.firstWhere((s) => 'hmac' != vs.getprop(s, 'kind'),
            orElse: () => null);
    _schemes = schemes;
    _target = target;
    _lone = 1 == schemes.length;
    _tokenid = slotId(target);
    options = opts is Map ? Map<String, dynamic>.from(opts) : {};
    active = true == options['active'];

    if (!active) {
      return null;
    }

    // The provider chain is asked for each credential by its option's id, or
    // for the one of a set of one scheme by the name the caller gives.
    final rawname = options['name'];
    final named = rawname is String && rawname.isNotEmpty ? rawname : null;
    String nameOf(dynamic scheme, String id) =>
        _lone && null != named && id == slotId(scheme) ? named : id;
    _secretname = null == target || null == _tokenid
        ? named ?? ''
        : nameOf(target, _tokenid!);
    // A refresh token is asked for by its record's id, else the credential's name.
    final refreshid = name == vs.getprop(target, 'feature')
        ? vs.getpath(target, 'slot.refresh')
        : null;
    _refreshname = refreshid is! String
        ? _secretname
        : _lone && null != named
            ? named
            : refreshid;
    _cache = false != options['cache'];

    // Exchange config, normalised once. Null when off, so every later
    // decision is a null check rather than a repeated `true == ...active`.
    final xopts = options['exchange'];
    // A set with no scheme to place a refreshed token refreshes none.
    if (null != target && xopts is Map && true == xopts['active']) {
      _exchange = _Exchange(
        grant: GRANT_CLIENT == xopts['grant'] ? GRANT_CLIENT : 'refresh_token',
        path: _str(xopts['path'], 'auth/token'),
        url: _str(xopts['url'], ''),
        method: _str(xopts['method'], 'POST'),
        request: _str(xopts['request'], 'refresh_token'),
        response: _str(xopts['response'], 'access_token'),
        scope: _str(xopts['scope'], ''),
        statuses: _ints(xopts['statuses'], const [401]),
        retries: xopts['retries'] is num ? (xopts['retries'] as num).toInt() : 1,
        redirect: _str(xopts['redirect'], 'refuse'),
      );
    }

    // The explicit credentials, when set, are the first store in the chain.
    // A scheme that refreshes its token is asked for that token alone, and with
    // the exchange on, the seat belongs to what refreshes it.
    final given = <String, String>{};
    void give(String name, dynamic value) {
      if (value is String && value.isNotEmpty) {
        _register(value);
        if (name.isNotEmpty) {
          given[name] = value;
        }
      }
    }

    final providers = <Object?>[];

    dynamic value(dynamic id) => id is String ? option(ctx, OPTION[id]) : null;

    for (final scheme in schemes) {
      if (null != _exchange && identical(scheme, target)) {
        continue;
      }
      final slot = vs.getprop(scheme, 'slot');
      final ids = name == vs.getprop(scheme, 'feature')
          ? [slotId(scheme)]
          : (slot is Map ? slot.values.toList() : const []);
      for (final id in ids) {
        if (id is String && !_names.containsKey(id)) {
          _names[id] = nameOf(scheme, id);
          give(nameOf(scheme, id), value(id));
          if (id == slotId(scheme)) {
            _sends.add(id);
          }
        }
      }
    }

    // The exchange reads the records of the scheme it refreshes for, where the
    // set has one, else the feature's own options.
    final records = name == vs.getprop(target, 'feature')
        ? vs.getprop(target, 'slot')
        : null;
    final slot = records is Map ? records : const {};
    if (null != _exchange && GRANT_CLIENT == _exchange!.grant) {
      _clientnames = [
        '${slot['id'] ?? CLIENT_ID}',
        '${slot['secret'] ?? CLIENT_SECRET}'
      ];
      give(_clientnames[0],
          null != slot['id'] ? value(slot['id']) : (xopts as Map)['clientid']);
      give(_clientnames[1],
          null != slot['secret'] ? value(slot['secret']) : (xopts as Map)['clientsecret']);
      if (null != slot['scope']) {
        _exchange!.scope = '${value(slot['scope']) ?? ''}';
      }
    } else if (null != _exchange) {
      give(_refreshname,
          null != slot['refresh'] ? value(slot['refresh']) : (xopts as Map)['refresh']);
    }
    if (given.isNotEmpty) {
      providers.add(_Given(given));
    }

    final listed = options['providers'];
    if (listed is List) {
      for (final p in listed) {
        // A live Provider or a built ProviderSpec joins the chain as it is.
        // A declarative MAP - `{ kind: 'env', prefix: 'X' }`, the shape a
        // config file and the docs use - goes through sekreto's own
        // converter, because the Sekreto constructor accepts nothing else
        // ("sekreto: not a provider or a provider spec").
        if (p is ProviderSpec || p is Provider) {
          providers.add(p);
        } else if (p is Map) {
          try {
            providers.add(specof(Map<String, dynamic>.from(
                p.map((k, v) => MapEntry('$k', v)))));
          } catch (err) {
            _initerr = err;
          }
        } else {
          _initerr = SekretoError(
              'secrets: not a provider or a provider spec: ${p ?? ''}');
        }
      }
    }

    try {
      _sekreto = Sekreto(
        providers: providers,
        plugins: FEATURE_PLUGINS[name] ?? const <Object?>[],
        cache: _cache,
        // A vault provider's own requests meet the GET-only guard too.
        refuse: (method, url) =>
            getOnlyRefusal(ctx, url, <String, dynamic>{'method': method}),
      );
    } catch (err) {
      _initerr = err;
    }

    // NO `client._secrets = this` HERE, and the omission is load-bearing.
    // The ts and js ports plant that field for their `secrets()` accessor
    // to read; in Dart a leading underscore is LIBRARY-private, and this
    // file is a different library from ProjectNameSDK.dart - so a dynamic
    // `_client._secrets = this` would create/seek a distinct private symbol
    // and throw NoSuchMethodError at construction. The generated accessor
    // finds this feature by name in `client.features` instead, which is
    // public and needs no seam at all.

    // Wrap the transport. Unlike the ts reference - which wraps only when
    // exchanging, because its PreSpec hook covers the ordinary case - the
    // wrapper is the fail-closed gate AND the credential injector here, so
    // it is installed whenever the feature is active.
    final self = this;
    final utility = ctx.utility;
    final inner = utility.fetcher;

    utility.fetcher = (dynamic ctx2, dynamic url, dynamic fetchdef) async {
      return self._transport(ctx2, url, fetchdef, inner);
    };

    return null;
  }

  // The LIVE Sekreto instance, for the SDK's secrets() accessor and for
  // callers who want arbitrary secrets or redaction:
  //
  //   await sdk.secrets().get('db.password')
  //   sdk.secrets().redact(logline)
  //
  // Never a clone: sekreto holds provider state (caches, vault leases) that
  // has to stay live to be worth anything.
  Sekreto? sekreto() => _sekreto;

  // What the chain resolved for a record, or the token the exchange holds
  // (empty when none) - the state the transport injects. The dart peer of
  // go's Credential(): tests and callers read it here rather than from the
  // options map, which this feature never writes.
  String? credential([String? id]) =>
      null == id || id == _tokenid ? _cred : _held[id];

  // Resolve the secret. Concurrent operations share the one IN-FLIGHT
  // future; a settled HIT is kept only when caching is on (`cache: false`
  // means every resolve asks the chain again). A FAILURE is always cleared,
  // so a transient vault outage never poisons the client permanently - the
  // next operation asks the chain again.
  //
  // A MISS is cleared too, however caching is set. That rule is sekreto's,
  // not this feature's: `A miss is never cached: the next read asks again`,
  // in sekreto's own source (sekreto/src/sekreto.dart). Keeping a settled
  // miss here would override that from the layer above, and a secret
  // provisioned after startup - a mounted file, a policy granted a minute
  // late - would never be picked up for the life of the client. `cache` is
  // about caching a HIT; it was never a promise to keep saying no.
  Future<void> resolve() {
    final err = _initerr;
    if (null != err) {
      return Future<void>.error(err);
    }

    var resolving = _resolving;
    if (null == resolving) {
      resolving = _resolveonce().then((bool hit) {
        if (!_cache || !hit) {
          _resolving = null;
        }
      }, onError: (Object e) {
        _resolving = null;
        throw e;
      });

      _resolving = resolving;
    }

    return _expired() ? resolving.then((_) => _renew()) : resolving;
  }

  // Resolve once, reporting whether a credential came out of it. That bool
  // is the whole of what resolve() needs to tell a cacheable HIT from a miss
  // it must not keep.
  Future<bool> _resolveonce() async {
    final sek = _sekreto;
    if (null == sek || !_authon()) {
      return false;
    }

    // A miss after a hit, with caching off, withdraws the credential. A
    // credential each scheme sends decides the hit.
    //
    // `tryget` is FutureOr: a chain of purely local stores answers without
    // yielding. `await` reads either, and this function being async is what
    // turns a SYNCHRONOUS provider throw into a failed future rather than
    // an exception escaping resolve()'s caller.
    var hit = true;
    for (final entry in _names.entries) {
      final found = await sek.tryget(entry.value);
      _register(found);
      _held[entry.key] = found;
      if (_sends.contains(entry.key) && null == found) {
        hit = false;
      }
    }

    if (null != _exchange && GRANT_CLIENT == _exchange!.grant) {
      final id = await _secret(_clientnames[0]);
      final secret = await _secret(_clientnames[1]);
      _clientid = id;
      _clientsecret = secret;
      return (await _hold()) && hit;
    }

    if (null == _exchange) {
      _cred = (null == _tokenid ? null : _held[_tokenid]) ?? '';
      return hit;
    }

    var found = await sek.tryget(_refreshname);
    if (null == found && '' != _secretname && _secretname != _refreshname) {
      found = await sek.tryget(_secretname);
    }
    _register(found);

    // Exchanging: the chain resolves the REFRESH token. A miss is not fatal:
    // the credential the caller set may be a usable access token. A chain that
    // answers as before leaves the token an exchange gave in place of it.
    final stored = found ?? '';
    if (stored != _stored) {
      _stored = stored;
      _refresh = stored;
    }

    return (await _hold()) && hit;
  }

  Future<String> _secret(String name) async {
    final found = await _sekreto!.tryget(name);
    _register(found);
    return found ?? '';
  }

  // A starting access token is used before one is refreshed: if it is stale
  // the API answers 401 and the transport wrapper refreshes it.
  Future<bool> _hold() async {
    if (_cred.isEmpty) {
      final given = null == _tokenid ? null : option(_initctx, OPTION[_tokenid]);
      if (given is String && given.isNotEmpty) {
        _cred = given;
      } else {
        await _refreshNow();
      }
    }
    return true;
  }

  bool _expired() =>
      0 != _renewat && DateTime.now().millisecondsSinceEpoch >= _renewat;

  // A failed renewal leaves the token held for the API to judge, as a failed
  // refresh on a refusal does.
  Future<void> _renew() async {
    if (!_expired()) {
      return;
    }
    try {
      await _refreshNow();
    } catch (_err) {}
  }

  // PrepareAuth's decision: auth the config declares, not switched off by the caller.
  bool _authon() =>
      _declared && false != option(_initctx, OPTION['auth.active']);

  // The transport wrapper: the ONE seam every wire path crosses.
  //
  // Entity ops, prepare()/direct()/graphql() and the exchange retries all
  // come through here, so resolving HERE is what gives the raw paths -
  // which run no feature hooks at all - the same credential the entity
  // pipeline gets. resolve() is shared and cached: concurrent callers join
  // the in-flight attempt, a cached success is free, and with `cache:
  // false` the chain is asked once per REQUEST, which is that option's
  // meaning.
  Future<dynamic> _transport(
      dynamic ctx, dynamic url, dynamic fetchdef, dynamic inner) async {
    // A call that passes the client's one credential itself needs none
    // resolved or refreshed. A chain that would not build refuses it all the
    // same.
    final own = ownNames(ctx);
    final owned = _owns(own, _target);
    if (null == _initerr && _lone && owned) {
      registerQuery(_initctx, url);
      return Future.value(inner(ctx, url, fetchdef));
    }

    // FAIL CLOSED. A provider ERROR refuses the request, carrying the
    // provider's own message - never an unauthenticated send. Returned as
    // an error VALUE rather than thrown, which is this pipeline's shape for
    // a transport failure (netsim does the same): _rawRequest reports it as
    // `{ok: false, err: ...}` and an entity op fails on it.
    try {
      await untilAbort(resolve(), fetchdef);
    } catch (err) {
      // What the SDK's own transport answered the refresh with, a refusal
      // or a failure, is the operation's error as it stands.
      if (err is ProjectNameError) {
        return err;
      }
      return ctx.error('secrets_provider', _why(err));
    }

    url = _place(own, url, fetchdef);
    registerQuery(_initctx, url);

    // A refusal of the call's own credential is not one of an expired token.
    if (null == _exchange || owned) {
      return Future.value(inner(ctx, url, fetchdef));
    }

    return _withRefresh(ctx, url, fetchdef, inner);
  }

  // Whether what a call passes itself holds a scheme's credential.
  bool _owns(List<String> own, dynamic scheme) =>
      null != scheme &&
      schemeNames(_initctx, [scheme], _lone).any(own.contains);

  // Writes what the chain resolved where prepareAuth places each scheme's
  // credential, over what the caller set under a scheme's name and beside
  // the call's own. The hmac feature reads a signing scheme's records itself.
  dynamic _place(List<String> own, dynamic url, dynamic fetchdef) {
    final signing = true == featureOption(_initctx, 'hmac', 'active');
    final sends = <({dynamic scheme, String token})>[];
    final lacking = <dynamic>[];
    for (final scheme in _schemes) {
      final signs = 'hmac' == vs.getprop(scheme, 'kind');
      if ((signs && signing) || _owns(own, scheme)) {
        continue;
      }
      final token = signs
          ? null
          : identical(scheme, _target)
              ? _cred
              : _held[slotId(scheme)];
      if (null == token || token.isEmpty) {
        lacking.add(scheme);
      } else {
        sends.add((scheme: scheme, token: token));
      }
    }

    if (sends.isNotEmpty && _authon()) {
      for (final name in dropCaller(
          _initctx, vs.getprop(fetchdef, 'headers'), own, lacking)) {
        url = _requery('$url', name, null);
      }
    }
    for (final send in sends) {
      url = _reauth(url, fetchdef, send.token, send.scheme);
    }
    return url;
  }

  // Refresh the token and try the request again when the API says the
  // current one is spent.
  //
  // The retry rewrites the credential where the scheme places it, IN PLACE
  // on the fetchdef's headers or in the URL sent again, because prepareAuth
  // placed it before this request left, and it carries the token that just
  // failed. Rebuilt the way prepareAuth builds it, from the same options
  // auth.prefix, so the two cannot drift.
  Future<dynamic> _withRefresh(
      dynamic ctx, dynamic url, dynamic fetchdef, dynamic inner) async {
    // `auth.active: false` is the documented way to send NO credential, and
    // prepareAuth honours it by removing the header. A refusal of a
    // deliberately unauthenticated request is not an expired token and
    // cannot be fixed by refreshing it - retrying would transmit exactly the
    // credential the caller withheld.
    if (!_authon()) {
      return Future.value(inner(ctx, url, fetchdef));
    }

    final max = _exchange!.retries;
    var attempt = 0;

    // The token THIS attempt carries, which `_place` has just written: it is
    // what tells a stale refusal apart from a fresh one.
    var used = _cred;

    for (;;) {
      final res = await Future.value(inner(ctx, url, fetchdef));

      if (attempt >= max || !_spent(res)) {
        return res;
      }

      // Another request may have refreshed a token while this one was in
      // flight. Concurrent expiries share the in-flight refresh, but
      // STAGGERED ones do not - so use what is current before refreshing: a
      // second exchange for a token that is already fresh is wasted, and on
      // a provider that invalidates the previous credential on issuance it
      // breaks the first request's own retry.
      final current = _cred;
      String token;

      if (current.isNotEmpty && current != used) {
        token = current;
      } else {
        try {
          token = await untilAbort(_refreshNow(), fetchdef);
        } catch (_err) {
          // The refresh failed: answer with the API's own refusal rather
          // than this one. The caller asked for data, and the refusal is
          // the more useful of the two - the exchange error is a symptom.
          return res;
        }
      }

      url = _reauth(url, fetchdef, token, _target);
      used = token;

      attempt++;
    }
  }

  bool _spent(dynamic res) {
    if (null == res || res is Error || res is Exception || res is! Map) {
      return false;
    }
    final status = res['status'];
    if (status is! num) {
      return false;
    }
    return _exchange!.statuses.contains(status.toInt());
  }

  // Refresh an access token with the refresh token. Concurrent callers share
  // the ONE in-flight refresh: a client running four operations at once
  // must not open four token requests. The slot is cleared once settled, so
  // the next expiry refreshes the token rather than replaying this result.
  Future<String> _refreshNow() {
    // TEST MODE REFRESHES NOTHING. The test feature replaces the transport so
    // no request leaves the process; an exchange here would be the one HTTP
    // call it could not stop, and it would need a live token endpoint for a
    // suite whose whole point is not needing one. A deterministic,
    // obviously-fake token instead - the same answer makeOptions gives a
    // required server variable, for the same reason.
    if ('live' != _client.mode) {
      _cred = 'test-' + _exchange!.response;
      return Future.value(_cred);
    }

    final current = _refreshing;
    if (null != current) {
      return current;
    }

    final refreshing = _refreshOnce().then((String token) {
      _refreshing = null;
      return token;
    }, onError: (Object err) {
      _refreshing = null;
      throw err;
    });

    _refreshing = refreshing;

    return refreshing;
  }

  Future<String> _refreshOnce() async {
    final x = _exchange!;
    final client = GRANT_CLIENT == x.grant;
    final refresh = _refresh;

    // Each named by the option the caller sets it with.
    final records = name == vs.getprop(_target, 'feature')
        ? vs.getprop(_target, 'slot')
        : null;
    final slot = records is Map ? records : const {};
    String path(dynamic id, String key) => id is String && null != OPTION[id]
        ? optionPath(id)
        : featurePath('secrets', key);
    if (client) {
      for (final held in [
        [_clientid, _clientnames[0], path(slot['id'], 'exchange.clientid')],
        [_clientsecret, _clientnames[1], path(slot['secret'], 'exchange.clientsecret')],
      ]) {
        if ('' == held[0]) {
          throw SekretoError(
              "secrets: no client credentials: the provider chain has no '"
              "${held[1]}', and ${held[2]} is unset");
        }
      }
    } else if (refresh.isEmpty) {
      throw SekretoError(
          "secrets: no refresh token: the provider chain has no '"
          "$_refreshname" +
          ('' != _secretname && _secretname != _refreshname
              ? "' or '$_secretname"
              : '') +
          "', and ${path(slot['refresh'], 'exchange.refresh')} is unset");
    }

    // Relative to the base, which carries any account or tenant segment the
    // server URL declares, unless `exchange.url` names the endpoint whole.
    var url = x.url;
    if (url.isEmpty) {
      var base = _optstr(OPTION['base']);
      while (base.endsWith('/')) {
        base = base.substring(0, base.length - 1);
      }
      var path = x.path;
      while (path.startsWith('/')) {
        path = path.substring(1);
      }
      url = '$base/$path';
    }

    final fetchdef = <String, dynamic>{
      'method': x.method,
      'headers': client
          ? <String, dynamic>{
              'content-type': 'application/x-www-form-urlencoded',
              'authorization': 'Basic ' + _clientpair(),
            }
          : <String, dynamic>{'content-type': 'application/json'},
      // MARSHALLED, never concatenated: a refresh token carrying a quote,
      // backslash or newline must arrive as that literal value.
      'body': client
          ? _grantbody()
          : jsonEncode(<String, String>{x.request: refresh}),
      // Never followed by the client: a redirect would carry the refresh
      // token on.
      'redirect': 'manual',
      // Its own bound: the timeout feature's wrapper is above this call.
      'timeout': EXCHANGE_TIMEOUT,
    };

    // The SDK's own transport beneath every wrapper, so the mode check, the
    // test feature's block and the GET-only guard all hold; a refusal is the
    // operation's error.
    Future<dynamic> send(String at) async {
      dynamic sent;
      try {
        sent = await Future.value(fetcher(_initctx, at, fetchdef));
      } catch (err) {
        throw sdkerror(err, _initctx);
      }
      if (iserr(sent)) {
        throw sdkerror(sent, _initctx);
      }
      return sent;
    }

    var res = await send(url);

    // By option alone, and only while the exchange stays on its own origin.
    var at = url;
    for (var hops = 0;
        'same-origin' == x.redirect && hops < REDIRECT_MAX;
        hops++) {
      final next = _moved(url, at, res);
      if (null == next) {
        break;
      }
      at = next;
      res = await send(at);
    }

    final rawstatus = (res is Map) ? res['status'] : null;
    final status = rawstatus is num ? rawstatus.toInt() : 0;

    if (200 > status || 300 <= status) {
      throw SekretoError(
          'secrets: token exchange failed: $status from $url');
    }

    dynamic decoded;
    if (res is Map) {
      final jsonfn = res['json'];
      decoded = jsonfn is Function ? await Future.value(jsonfn()) : res['body'];
    }

    final token = decoded is Map ? decoded[x.response] : null;

    if (token is! String || token.isEmpty) {
      throw SekretoError("secrets: token exchange returned no '"
          "${x.response}' field from $url");
    }

    _register(token);

    // The endpoint may refuse the token sent from now on, or revoke both.
    final answer = decoded as Map;
    final next = client ? null : _reissued(x, answer);
    if (null != next) {
      _register(next);
      if (refresh == _refresh) {
        _refresh = next;
      }
    }

    // Written before the refresh ends, so a request refused meanwhile takes it.
    _cred = token;
    _renewat = _expiry(answer['expires_in']);

    return token;
  }

  // RFC 6749 section 2.3.1: each half form-encoded before the pair is joined.
  String _clientpair() {
    final pair = base64Encode(
        utf8.encode(_formPart(_clientid) + ':' + _formPart(_clientsecret)));
    _register(pair);
    return pair;
  }

  String _grantbody() {
    final scope = _exchange!.scope;
    return 'grant_type=$GRANT_CLIENT' +
        ('' == scope ? '' : '&scope=' + _formPart(scope));
  }

  // Every value this feature resolves or refreshes is a secret the SDK handles:
  // registered so no diagnostic can carry it.
  void _register(dynamic value) {
    final ctx = _initctx;
    try {
      if (null != ctx && null != ctx.utility) {
        ctx.utility.cleanAdd(ctx, value);
      }
    } catch (_e) {}
  }

  // Where prepareAuth places a scheme's credential: a header, the query of
  // the URL sent, or the cookie. The URL comes back, holding the token in its
  // query where the scheme places it there. A set of one scheme takes the
  // client's auth.name and auth.prefix, a set of several its declared ones.
  dynamic _reauth(dynamic url, dynamic fetchdef, String token, dynamic scheme) {
    final headers = fetchdef is Map ? fetchdef['headers'] : null;

    // Auth switched off means NO credential, the same answer prepareAuth
    // gives. Reached defensively for the exchange path - _withRefresh does
    // not retry at all when auth is off - but this is the function that
    // writes the credential, so it is where the rule has to hold.
    if (!_authon()) {
      return url;
    }

    final placed = vs.getpath(scheme, 'auth.in');
    final where = 'query' == placed || 'cookie' == placed ? placed : 'header';
    final declared = vs.getpath(scheme, 'auth.name');
    final given = _lone ? option(_initctx, OPTION['auth.name']) : null;
    final name = given is String && given.isNotEmpty
        ? given
        : declared is String && declared.isNotEmpty
            ? declared
            : 'Authorization';

    if ('query' == where) {
      return _requery('$url', name, token);
    }

    if (headers is! Map) {
      return url;
    }

    if ('cookie' == where) {
      setCookies(
          headers, [...sentCookies(headers, [name]), name + '=' + token]);
      return url;
    }

    // prepareAuth's Basic: a header scheme.
    final value = 'basic' == vs.getprop(scheme, 'kind') ? _pair(scheme, token) : token;
    final prefix = _lone
        ? option(_initctx, OPTION['auth.prefix'])
        : vs.getpath(scheme, 'auth.prefix');
    final lower = name.toLowerCase();
    dropHeaders(headers, [lower]);
    headers[lower] =
        (prefix is String && prefix.isNotEmpty) ? '$prefix $value' : value;
    return url;
  }

  // Under Basic the token is the user half: prepareAuth's pair.
  String _pair(dynamic scheme, String token) {
    final pass = heldOption(_initctx, slotId(scheme, 'pass'));
    final pair = base64Encode(
        utf8.encode(token + ':' + (pass is String ? pass : '')));
    _register(pair);
    return pair;
  }

  String _optstr(OptionEntry? entry) {
    final value = option(_initctx, entry);
    return value is String ? value : '';
  }

  static String _str(dynamic value, String dflt) =>
      (value is String && value.isNotEmpty) ? value : dflt;

  static List<int> _ints(dynamic value, List<int> dflt) {
    if (value is! List) {
      return dflt;
    }
    final out = <int>[];
    for (final one in value) {
      if (one is num) {
        out.add(one.toInt());
      }
    }
    return out.isEmpty ? dflt : out;
  }

  // What a failure has to say for itself. A SekretoError's whole contract
  // is its message (the shared spec pins every one of them byte for byte),
  // so it is passed through rather than decorated - a test that asserts on
  // the PROVIDER's own words is asserting on what the operator will read.
  static String _why(Object err) {
    if (err is SekretoError) {
      return err.message;
    }
    return '$err';
  }
}


class _Exchange {
  final String grant;
  final String path;
  final String url;
  final String method;
  final String request;
  final String response;
  String scope;
  final List<int> statuses;
  final int retries;
  final String redirect;

  _Exchange({
    required this.grant,
    required this.path,
    required this.url,
    required this.method,
    required this.request,
    required this.response,
    required this.scope,
    required this.statuses,
    required this.retries,
    required this.redirect,
  });
}

const EXCHANGE_TIMEOUT = 30000;

const REDIRECT_MAX = 5;

const GRANT_CLIENT = 'client_credentials';

// An env store holds these as CLIENT_ID and CLIENT_SECRET.
const CLIENT_ID = 'client.id';
const CLIENT_SECRET = 'client.secret';

// Renewed a minute early, as sekreto renews its own tokens, and never within
// a second of the refresh. A response without expires_in sets no expiry.
int _expiry(dynamic expires) {
  final seconds = expires is num
      ? expires.toInt()
      : (expires is String ? int.tryParse(expires.trim()) ?? 0 : 0);
  return 0 < seconds
      ? DateTime.now().millisecondsSinceEpoch + max(seconds - 60, 1) * 1000
      : 0;
}

// The refresh token an answer gives in place of the one sent, by the name that
// one had, else `refresh_token`. An exchange can also send a key or a password,
// which it is asked with again whatever the answer holds.
String? _reissued(_Exchange x, Map body) {
  if (!x.request.toLowerCase().contains('refresh')) {
    return null;
  }
  for (final name in [x.request, 'refresh_token']) {
    final value = x.response == name ? null : body[name];
    if (value is String && value.isNotEmpty) {
      return value;
    }
  }
  return null;
}

// The form codec ships only with a model whose points send a form body, and
// the grant is chosen at run time, so its serialisation is repeated here.
String _formPart(String value) {
  final out = StringBuffer();
  for (final byte in utf8.encode(value)) {
    if ((0x30 <= byte && byte <= 0x39) ||
        (0x41 <= byte && byte <= 0x5a) ||
        (0x61 <= byte && byte <= 0x7a) ||
        0x2a == byte || 0x2d == byte || 0x2e == byte || 0x5f == byte) {
      out.writeCharCode(byte);
    } else if (0x20 == byte) {
      out.write('+');
    } else {
      out.write('%' + byte.toRadixString(16).toUpperCase().padLeft(2, '0'));
    }
  }
  return out.toString();
}

// A 307 or 308 that stays on the exchange's own origin: where to ask again.
// A 301, 302 or 303 would drop the token from the request, so none is.
String? _moved(String url, String at, dynamic res) {
  final status = res is Map ? res['status'] : null;
  if (307 != status && 308 != status) {
    return null;
  }
  final headers = res['headers'];
  dynamic location;
  if (headers is Map) {
    headers.forEach((k, v) {
      if ('location' == k.toString().toLowerCase()) {
        location = v;
      }
    });
  }
  if (location is! String || '' == location) {
    return null;
  }
  try {
    final next = Uri.parse(at).resolve(location as String);
    return next.origin == Uri.parse(url).origin ? next.toString() : null;
  } catch (_e) {
    return null;
  }
}
