// Behavioural tests for the secrets feature (vendored @voxgig/sekreto).
//
// The contract under test: the credential OPTION keeps its exact old meaning
// and always wins, because SecretsFeature places it FIRST in the provider
// chain (a store named `options`) - explicit-beats-lookup falls
// out of sekreto's first-hit rule rather than from special-case logic. With
// the option unset, the chain (memory, env, dotenv, a vault) supplies the
// credential instead. And a broken store FAILS the operation rather than
// quietly sending it unauthenticated.
//
// WHERE THESE TESTS OBSERVE, AND WHY IT MATTERS.
//
// The dart port resolves at the TRANSPORT SEAM and holds the credential in
// feature state, so the only honest place to assert is the transport - what
// actually reached the wire, and how many times. Two seams are used, and
// each one is REAL in its leg:
//
//   * A LIVE ProjectNameSDK with `system.fetch` injected. Nothing replaces
//     that function, so a counter hung off it counts wire attempts. This is
//     the RAW path (direct/graphql), which runs no feature hooks at all.
//   * The offline feature harness, whose `server` is installed as
//     `utility.fetcher` BEFORE features initialise - so SecretsFeature
//     wraps it and the server is genuinely the inner transport. This is the
//     ENTITY path, through the hook pipeline.
//
// What is deliberately NOT used for a fail-closed assertion: `SDK.test()`
// with `prepare()`. Test mode REPLACES the transport with its own mock and
// prepare() never reaches one at all, so "no request was sent" holds for a
// healthy SDK carrying no secrets feature whatsoever - an assertion that
// cannot fail pins no rule. Every refusal below is therefore paired with a
// CONTROL leg: the same construction with a WORKING provider, which must
// reach the SAME transport exactly once, carrying the credential. Only then
// does a zero mean REFUSED rather than UNWIRED. And each failure is matched
// on the PROVIDER'S OWN message, so an unrelated error (a blocked op, a bad
// URL) cannot stand in for fail-closed.
//
// This file lives in the `feature/` container on purpose: `target add`
// trims it, along with the feature source and the vendored library, for a
// project whose model does not select `secrets`.

import 'dart:async';
import 'dart:convert';
import 'dart:io' show ContentType, HttpServer, InternetAddress, Platform, Process;

import '../../harness.dart';
import '../../utility.dart'
    show
        PLACING,
        UNKEYED,
        atHome,
        atPath,
        credential,
        keyed,
        live,
        pathOf,
        place,
        resolveTestPath,
        schemeOf,
        setIds,
        setOf,
        slotIds,
        spellings,
        valuesOf,
        walk;
import '../harness.dart' as fh;

import '../../../lib/ProjectNameSDK.dart' show ProjectNameSDK;
import '../../../lib/Config.dart' show FEATURE_PLUGINS, config;
import '../../../lib/utility/ErrUtility.dart' show errcode, errmsg, iserr;
import '../../../lib/utility/FetcherUtility.dart' show FetchSignal;
import '../../../lib/utility/OptionUtility.dart' show OPTION;
import '../../../lib/utility/voxgig_struct.dart' as vs;
import '../../../lib/feature/secrets/sekreto/src/provider.dart';
import '../../../lib/feature/secrets/sekreto/src/sekreto.dart' show SekretoError;


const String RAWBASE = 'http://raw.test/api';
const String EXBASE = 'http://exchange.test/api';
const String REFRESH = 'REFRESH01';


// Where the API's scheme signs, each client is pinned to one placing a key.
final String? _keyless = null == keyed(<String, dynamic>{}) ? UNKEYED : null;

dynamic keyedLive(Map<String, dynamic> opts) => keyed(live(opts));


// The scheme these clients use, the option it reads its credential from, and
// the name a store finds it under.
final dynamic SCHEME =
    null != _keyless ? null : schemeOf(keyed(<String, dynamic>{}));
final String CREDID = slotIds(SCHEME).firstOrNull ?? 'apikey';
final String CREDKEY = CREDID.split('.').join('_').toUpperCase();

// The credential at its option, for the scheme these clients use.
Map<String, dynamic> cred(dynamic value, [dynamic second]) =>
    credential(value, second, SCHEME);

dynamic credOption(dynamic sdk) => walk(sdk.options(), pathOf(CREDID));


// Where the credential travels, as the scheme places it, and under the
// default client's auth.name, a header's lower-cased.
final String CREDIN = '${vs.getpath(SCHEME, 'auth.in') ?? 'header'}';

final Map<String, dynamic> _DEFAULTAUTH = () {
  final auth = atHome(
      ProjectNameSDK.test({}, keyed(<String, dynamic>{})).options())['auth'];
  return auth is Map ? Map<String, dynamic>.from(auth) : <String, dynamic>{};
}();

final String CREDNAME = () {
  final name = _DEFAULTAUTH['name'];
  return name is! String || '' == name
      ? 'authorization'
      : 'header' == CREDIN
          ? name.toLowerCase()
          : name;
}();


// The credential a request carries where the scheme places it. A request
// carrying it more than once reads as every copy, joined, so one still
// holding the refused credential fails.
String? placed(dynamic url, dynamic headers) {
  final found = <String>[];
  if ('query' == CREDIN) {
    final text = '$url';
    final at = text.indexOf('?');
    for (final pair in at < 0 ? const <String>[] : text.substring(at + 1).split('&')) {
      final eq = pair.indexOf('=');
      final key = Uri.decodeComponent(eq < 0 ? pair : pair.substring(0, eq));
      if (CREDNAME == key) {
        found.add(Uri.decodeComponent(eq < 0 ? '' : pair.substring(eq + 1)));
      }
    }
  } else if ('cookie' == CREDIN) {
    final cookie = headers is Map ? headers['cookie'] : null;
    for (final piece in '${cookie ?? ''}'.split(';')) {
      final kv = piece.trim();
      final eq = kv.indexOf('=');
      if (0 < eq && CREDNAME == kv.substring(0, eq)) {
        found.add(kv.substring(eq + 1));
      }
    }
  } else if (headers is Map && null != headers[CREDNAME]) {
    found.add('${headers[CREDNAME]}');
  }
  return found.isEmpty ? null : found.join(', ');
}


// The form prepareAuth writes, from the default client's auth: under Basic
// the token is the key half of the encoded pair, and a prefix is
// space-joined. The query and the cookie take the key as it is.
final Map<String, dynamic> CREDFORM = () {
  final prefix = 'header' == CREDIN ? _DEFAULTAUTH['prefix'] : null;
  return <String, dynamic>{
    'prefix': prefix is String ? prefix : '',
    'basic': 'basic' == vs.getprop(SCHEME, 'kind'),
  };
}();


String credentialFor(String token, [String? secret]) {
  final value = true == CREDFORM['basic']
      ? base64Encode(utf8.encode('$token:${secret ?? ''}'))
      : token;
  return '' == CREDFORM['prefix'] ? value : '${CREDFORM['prefix']} $value';
}


void credentialIs(dynamic got, String token, [String? secret]) {
  ok(credentialFor(token, secret) == got,
      'expected the $CREDIN $CREDNAME to carry $token, got: "${got ?? ''}"');
}


// A store that HAS the secret. The chain's ordinary case.
class GoodProvider extends Provider {
  final String value;
  int asked = 0;
  final List<String> names = [];

  GoodProvider([this.value = 'RAWKEY01']);

  @override
  FutureOr<String?> lookup(String name) {
    asked++;
    names.add(name);
    return CREDID == name ? value : null;
  }

  @override
  String describe() => 'working:test';
}


// A store that could not ANSWER - the case that must never degrade into an
// unauthenticated request. Distinct from a store that simply lacks the
// secret, which is a MISS and lets the chain carry on.
class BrokenProvider extends Provider {
  int asked = 0;

  @override
  FutureOr<String?> lookup(String _name) {
    asked++;
    throw SekretoError('vault unreachable');
  }

  @override
  String describe() => 'broken:test';
}


// A store holding several secrets by name. An object rather than a memory
// spec, so the values it holds never appear in `options()`.
class NamedProvider extends Provider {
  final Map<String, String> values;
  int asked = 0;

  NamedProvider(this.values);

  @override
  FutureOr<String?> lookup(String name) {
    asked++;
    return values[name];
  }

  @override
  String describe() => 'named:test';
}


// A store that has nothing. Not an error.
class EmptyProvider extends Provider {
  @override
  FutureOr<String?> lookup(String _name) => null;

  @override
  String describe() => 'empty:test';
}


// Fails once, then recovers - a transient vault outage.
class FlakyProvider extends Provider {
  int asked = 0;

  @override
  FutureOr<String?> lookup(String name) {
    asked++;
    if (1 == asked) {
      throw SekretoError('vault unreachable');
    }
    return CREDID == name ? 'RECOVERED01' : null;
  }

  @override
  String describe() => 'flaky:test';
}


// Counts every lookup of the credential, answering with a different value
// each time, so `cache: false` can be told from `cache: true`.
class CountingProvider extends Provider {
  int asked = 0;

  @override
  FutureOr<String?> lookup(String name) =>
      CREDID == name ? 'KEY${++asked}' : null;

  @override
  String describe() => 'counting:test';
}


// A store whose answer for a name can be made to wait, and changed.
class WaitingProvider extends Provider {
  final Map<String, String> values;
  final Map<String, Future<void>> wait = {};

  WaitingProvider(this.values);

  @override
  Future<String?> lookup(String name) async {
    await wait[name];
    return values[name];
  }

  @override
  String describe() => 'waiting:test';
}


// A transport that records every call it is handed, so "sent" is a fact
// about the wire rather than about a mock. Doubles as the token endpoint
// for the exchange tests: `apiStatus` is a SCRIPT - one status per API
// call, the last repeating - so a case can say "401 then 200" without
// counting calls itself.
class Wire {
  final List<int> apiStatus;
  final List<String> tokens;
  final String tokenPath;
  final String responseField;
  final bool tokenFails;

  // The `expires_in` each token is refreshed with, and the number of refreshes
  // that succeed before the endpoint starts failing.
  final num? expires;
  final int? tokenOk;

  // What an answer of the endpoint holds beside the token.
  final Map<String, dynamic>? beside;

  final List<Map<String, dynamic>> calls = [];
  int _issued = 0;
  int _apicall = -1;

  Wire({
    List<int>? apiStatus,
    List<String>? tokens,
    String? tokenPath,
    String? responseField,
    bool? tokenFails,
    this.expires,
    this.tokenOk,
    this.beside,
  })  : apiStatus = apiStatus ?? const [200],
        tokens = tokens ?? const ['ACCESS01', 'ACCESS02', 'ACCESS03'],
        tokenPath = tokenPath ?? 'auth/token',
        responseField = responseField ?? 'access_token',
        tokenFails = tokenFails ?? false;

  Future<dynamic> fetch(dynamic url, dynamic fetchdef) async {
    final headers = fetchdef is Map ? fetchdef['headers'] : null;

    // The headers as they left: a retry rewrites the same map in place.
    calls.add(<String, dynamic>{
      'url': '$url',
      'fetchdef': fetchdef,
      'headers': headers is Map
          ? Map<String, dynamic>.from(headers)
          : <String, dynamic>{},
      'auth': placed(url, headers),
      'body': fetchdef is Map ? fetchdef['body'] : null,
    });

    if (_istoken('$url')) {
      if (tokenFails || (null != tokenOk && tokenOk! <= _issued)) {
        return <String, dynamic>{
          'status': 500,
          'json': () => <String, dynamic>{},
          'headers': <String, dynamic>{},
        };
      }
      final at = _issued < tokens.length ? _issued : tokens.length - 1;
      _issued++;
      final body = <String, dynamic>{responseField: tokens[at], ...?beside};
      if (null != expires) {
        body['expires_in'] = expires;
      }
      return <String, dynamic>{
        'status': 200,
        'json': () => body,
        'headers': <String, dynamic>{},
      };
    }

    _apicall++;
    final at = _apicall < apiStatus.length ? _apicall : apiStatus.length - 1;
    final status = apiStatus[at];
    return <String, dynamic>{
      'status': status,
      'json': () => <String, dynamic>{'ok': 400 > status},
      'headers': <String, dynamic>{},
    };
  }

  bool _istoken(String url) => url.endsWith('/$tokenPath');

  int get sent => calls.length;

  List<Map<String, dynamic>> api() =>
      calls.where((c) => !_istoken('${c['url']}')).toList();

  List<Map<String, dynamic>> token() =>
      calls.where((c) => _istoken('${c['url']}')).toList();

  // What went out, for a failure message that names the leak rather than
  // just its count.
  String leak() =>
      calls.map((c) => '${c['url']} auth=${c['auth']}').join(', ');
}


// A wire whose answers wait, and an API that refuses one token.
class HeldWire extends Wire {
  final String? stale;
  final Future<void> Function(HeldWire wire, String url) answer;

  HeldWire(this.answer, {this.stale, super.apiStatus});

  @override
  Future<dynamic> fetch(dynamic url, dynamic fetchdef) async {
    final refused = null != stale &&
        credentialFor(stale!) == placed(url, vs.getprop(fetchdef, 'headers'));
    final res = await super.fetch(url, fetchdef);
    await answer(this, '$url');
    return refused ? <String, dynamic>{...res, 'status': 401} : res;
  }
}


// An endpoint that takes each refresh token once, and answers with the next.
class RotatingWire extends Wire {
  final List<String> spent = [];
  String takes = REFRESH;

  RotatingWire() : super(apiStatus: [401, 200, 401, 200, 401, 200]);

  @override
  Future<dynamic> fetch(dynamic url, dynamic fetchdef) async {
    final res = await super.fetch(url, fetchdef);
    if (!_istoken('$url')) {
      return res;
    }
    final token = '${jsonDecode('${fetchdef['body']}')['refresh_token']}';
    spent.add(token);
    if (takes != token) {
      return <String, dynamic>{...res, 'status': 401};
    }
    takes = 'ROTATED0${spent.length}';
    final body = <String, dynamic>{...res['json'](), 'refresh_token': takes};
    return <String, dynamic>{...res, 'json': () => body};
  }
}


// A LIVE client on the raw path. `allow.op` is named explicitly: a project
// that narrows the default set would otherwise turn the control leg into a
// false RED (refused before it reached the transport), and the rule under
// test lives downstream of the allow gate either way. A client that would
// sign is pinned to a scheme placing a key.
ProjectNameSDK rawSdk(Wire wire, List<dynamic> providers,
    [Map<String, dynamic>? extra]) {
  final secrets = <String, dynamic>{'active': true, 'providers': providers};
  if (null != extra) {
    extra.forEach((k, v) => secrets[k] = v);
  }

  final opts = <String, dynamic>{
    'base': RAWBASE,
    'allow': _RAWOPS,
    'system': <String, dynamic>{'fetch': wire.fetch},
    'feature': <String, dynamic>{'secrets': secrets},
  };

  return ProjectNameSDK(keyedLive(opts));
}


// The feature instance itself, for the credential the transport injects -
// this feature never writes the options map, so there is nothing to read
// there.
dynamic secretsOf(dynamic sdk) {
  for (final f in sdk.features) {
    if ('secrets' == f.name) {
      return f;
    }
  }
  return null;
}


// The ENTITY path: the offline harness pipeline (PrePoint, PreSpec,
// makeSpec, makeRequest, the transport), with `server` as the real inner
// transport SecretsFeature wraps.
class Entity {
  final List<Map<String, dynamic>> calls = [];
  late fh.Harness harness;

  int get sent => calls.length;

  dynamic auth(int i) => placed(calls[i]['url'], calls[i]['fetchdef']['headers']);

  String leak() =>
      calls.map((c) => '${c['url']} auth=${c['fetchdef']['headers']}').join(', ');
}


Entity entitySdk(List<dynamic> providers, [Map<String, dynamic>? options]) {
  final out = Entity();

  // The auth a real client of these options gets from its scheme.
  final clientopts = <String, dynamic>{
    'auth': Map<String, dynamic>.from(_DEFAULTAUTH),
    ...?options,
  };

  // The harness runs no make-options, so the feature takes the first set of
  // the config it carries: the set a real client of these options chooses.
  final pipeconfig = config.toMap();
  final chosen = setOf(atPath(clientopts));
  if (null != chosen) {
    pipeconfig['sets'] = [
      chosen,
      ...config.sets.where((s) => !identical(s, chosen)),
    ];
  }

  out.harness = fh.makeClient(
    features: [
      <String, dynamic>{
        'name': 'secrets',
        'options': <String, dynamic>{'active': true, 'providers': providers},
      }
    ],
    options: clientopts,
    pipeconfig: pipeconfig,
    server: (dynamic _ctx, dynamic url, dynamic fetchdef) {
      out.calls.add(<String, dynamic>{'url': url, 'fetchdef': fetchdef});
      return fh.makeResponse(200, <String, dynamic>{'ok': true});
    },
  );

  return out;
}


// Read from the config, never from a probe: an SDK whose config declares no
// auth places no credential, and the auth-on suites assert on the one it
// places.
final String? _noauth = null == atHome(config.options)['auth']
    ? "this SDK's config declares no auth, so it places no credential"
    : null;


// The operations the raw paths take, named so a narrowed default refuses neither.
const Map<String, dynamic> _RAWOPS = {
  'op': ['direct', 'graphql']
};


// The sets of schemes this SDK chooses between, and the schemes of one.
final List<dynamic> _SETS = config.sets;

List<dynamic> _schemesOf(dynamic set) {
  final schemes = vs.getprop(set, 'scheme');
  return schemes is List ? schemes : const [];
}

const String GRANTBASE = 'http://grant.test/api';

// The kinds of scheme that send a key as given, and those that refresh a token.
const List<String> _RAWKINDS = ['apikey', 'bearer'];
const List<String> _REFRESHING = ['client', 'refresh'];

// The name a store keyed like the environment finds a record under.
String _envName(String id) => id.split('.').join('_').toUpperCase();

// What a request carries under one scheme of a set, where that scheme places it.
String? carried(Map<String, dynamic> call, dynamic scheme) {
  final where = '${vs.getpath(scheme, 'auth.in') ?? 'header'}';
  final name = '${vs.getpath(scheme, 'auth.name') ?? 'Authorization'}';
  final headers = call['headers'] is Map ? call['headers'] as Map : const {};
  final found = <String>[];
  if ('query' == where) {
    final url = '${call['url']}';
    final at = url.indexOf('?');
    for (final pair in at < 0 ? const <String>[] : url.substring(at + 1).split('&')) {
      final eq = pair.indexOf('=');
      if (name == Uri.decodeComponent(eq < 0 ? pair : pair.substring(0, eq))) {
        found.add(Uri.decodeComponent(eq < 0 ? '' : pair.substring(eq + 1)));
      }
    }
  } else if ('cookie' == where) {
    for (final piece in valuesOf(headers, 'cookie').join(';').split(';')) {
      final kv = piece.trim();
      final eq = kv.indexOf('=');
      if (0 < eq && name == kv.substring(0, eq)) {
        found.add(kv.substring(eq + 1));
      }
    }
  } else {
    found.addAll(valuesOf(headers, name));
  }
  return found.isEmpty ? null : found.join(', ');
}

// The options that set a value under a scheme's name for every call: a header
// or a cookie, in each spelling of the header, or a parameter's default.
List<Map<String, dynamic>> ways(dynamic scheme, String value) {
  final where = '${vs.getpath(scheme, 'auth.in') ?? 'header'}';
  final name = '${vs.getpath(scheme, 'auth.name') ?? 'Authorization'}';
  return [
    if ('query' == where)
      {
        'params': {name: value}
      }
    else
      for (final header in spellings('cookie' == where ? 'cookie' : name))
        {
          'headers': {
            header: 'cookie' == where ? 'theme=dark; $name=$value' : value
          }
        },
  ];
}

// Whether a value that went out as a credential is one the cleaned copies mask.
bool registered(ProjectNameSDK sdk, String value) =>
    !jsonEncode(sdk.utility().clean(sdk.rootctx, {'probe': value}))
        .contains(value);

// An operation that declares the scheme's name as an argument, which its match
// gives or not, through the steps it takes to its response.
Future<void> operate(ProjectNameSDK sdk, dynamic scheme,
    [Map<String, dynamic> match = const {}]) async {
  final where = '${vs.getpath(scheme, 'auth.in') ?? 'header'}';
  final name = '${vs.getpath(scheme, 'auth.name') ?? 'Authorization'}';
  final utility = sdk.utility();
  final ctx = utility.makeContext(<String, dynamic>{
    'opname': 'load',
    'point': <String, dynamic>{
      'parts': ['thing'],
      'args': {
        'params': [],
        where: [
          {'name': name, 'orig': name, 'kind': where}
        ],
      },
      'params': [],
      'alias': {},
      'transform': {},
    },
    'reqmatch': <String, dynamic>{...match},
  }, sdk.rootctx);
  for (final step in [utility.makeSpec, utility.makeRequest]) {
    final out = await Future.value(step(ctx));
    if (iserr(out)) {
      throw out;
    }
  }
}

String formed(dynamic scheme, String value) {
  final prefix = vs.getpath(scheme, 'auth.prefix');
  return 'header' == '${vs.getpath(scheme, 'auth.in') ?? 'header'}' &&
          prefix is String &&
          prefix.isNotEmpty
      ? '$prefix $value'
      : value;
}

// Options holding each value at its option's path.
Map<String, dynamic> holding(List<List<dynamic>> entries) {
  final opts = <String, dynamic>{};
  for (final entry in entries) {
    place(opts, OPTION['${entry[0]}']!.path!, entry[1]);
  }
  return opts;
}

// The path a stub answers refreshes at: the declared exchange's own, else the
// default.
String tokenPathOf(dynamic url) => url is String && url.isNotEmpty
    ? Uri.parse(url).path.replaceFirst(RegExp(r'^/+'), '')
    : 'auth/token';

// The first exchange a scheme of the set declares.
dynamic exchangeOf(dynamic set) => _schemesOf(set)
    .map((s) => vs.getprop(s, 'exchange'))
    .where((x) => x is Map)
    .firstOrNull;


void tests() {
  final skip = _noauth ?? _keyless;
  if (null == skip) {
    _authon();
  } else {
    describe('secrets', () {
      test('auth on', (t) {
        t.skip(skip);
      });
    });
  }
  _authoff();
}


void _authon() {
  describe('secrets', () {

    // THE SUITE IS NOT VACUOUS. Test_dart registers this file only when the
    // model selects the feature, so a run that gets here with no secrets
    // feature is a wiring failure, not a skip - and every assertion below
    // would otherwise pass for the wrong reason.
    test('the secrets feature is present in this SDK', (t) {
      equal(true, fh.hasFeature('secrets'),
          'the secrets suite ran against an SDK with no secrets feature');
    });


    // --- the chain --------------------------------------------------------

    test('an explicit credential option wins over the chain', (t) async {
      // The explicit option seats FIRST as a store named 'options', so it
      // wins by sekreto's own first-hit rule rather than by any special case
      // in this feature.
      final wire = Wire();
      final chain = GoodProvider('CHAINKEY01');
      // Every record of the set given, or the chain is asked for the rest.
      final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': RAWBASE,
        ...cred('OPTKEY01', 'OPTPASS01'),
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'providers': [chain],
          }
        },
      }));

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.sent, 'the request never reached the transport');
      credentialIs(wire.calls[0]['auth'], 'OPTKEY01', 'OPTPASS01');
      equal(0, chain.asked,
          'first-hit means the chain behind the explicit option is not '
          'even asked');

      // The explicit option is a real store, not a special case: a directed
      // read names it like any other.
      equal('OPTKEY01', await sdk.secrets().getfrom('options', CREDID));
    });


    test('an omitted credential defers to the chain', (t) async {
      final wire = Wire();
      final sdk = rawSdk(wire, [GoodProvider('CHAINKEY01')]);

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.sent);
      credentialIs(wire.calls[0]['auth'], 'CHAINKEY01');

      // The credential lives in FEATURE STATE, and the shared options map
      // is left exactly as makeOptions built it.
      equal('CHAINKEY01', secretsOf(sdk).credential());
      ok([null, ''].contains(credOption(sdk)),
          'the feature wrote the shared options map');
    });


    test('a declarative provider MAP is accepted, not only an object',
        (t) async {
      // The shape a config file and the docs use. sekreto's dart
      // constructor takes only a ProviderSpec or a Provider, so the feature
      // has to convert - and a silent failure here means an SDK with an
      // EMPTY chain that quietly sends nothing.
      final wire = Wire();
      final sdk = rawSdk(wire, [
        <String, dynamic>{
          'kind': 'memory',
          'values': <String, String>{CREDKEY: 'MAPKEY01'},
        }
      ]);

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.sent);
      credentialIs(wire.calls[0]['auth'], 'MAPKEY01');
    });


    test('a custom provider object is used verbatim', (t) async {
      final wire = Wire();
      final provider = GoodProvider('CUSTOM01');
      final sdk = rawSdk(wire, [provider]);

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      credentialIs(wire.calls[0]['auth'], 'CUSTOM01');
      deepEqual(slotIds(SCHEME), provider.names,
          'the chain asked for something other than the configured name');
    });


    test('the secret name is configurable', (t) async {
      final wire = Wire();
      final sdk = rawSdk(wire, [
        <String, dynamic>{
          'kind': 'memory',
          'values': <String, String>{'API_TOKEN': 'TOKKEY01'},
        }
      ], <String, dynamic>{'name': 'api.token'});

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      credentialIs(wire.calls[0]['auth'], 'TOKKEY01');
    });


    test('a miss everywhere sends the request with NO credential', (t) async {
      // A store that does not hold the secret is a MISS, and the operation
      // proceeds - unauthenticated. That is the whole difference from the
      // error case below.
      final wire = Wire();
      final sdk = rawSdk(wire, [EmptyProvider()]);

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.sent, 'a miss must not block the request');
      equal(null, wire.calls[0]['auth']);
      equal(true, res['ok']);
    });


    test('sekreto is live for arbitrary secrets and redaction', (t) async {
      final wire = Wire();
      final sdk = rawSdk(wire, [
        <String, dynamic>{
          'kind': 'memory',
          'values': <String, String>{'DB_PASSWORD': 'dbpass01'},
        }
      ]);

      final secrets = sdk.secrets();
      equal('dbpass01', await secrets.get('db.password'));
      equal('the password is [redacted], keep it safe',
          secrets.redact('the password is dbpass01, keep it safe'));
    });


    // THE PROVIDER VOCABULARY. Upstream sekreto has no registry any more: a
    // kind not handed in through `plugins` is unknown to that Sekreto. So
    // the model's active plugin groups have to arrive as real Definitions,
    // and a Config that emitted the map but not the imports (or the other
    // way round) leaves an SDK that refuses every plugin kind at runtime
    // while every builtin-only test stays green.
    test('the model\'s plugin definitions reach the feature', (t) {
      final defs = FEATURE_PLUGINS['secrets'];

      if (null == defs || defs.isEmpty) {
        // This project selects no plugin group. Nothing to check.
        t.skip('no plugin group active in this model');
        return;
      }

      for (final one in defs) {
        ok(one is Map && one['name'] is String,
            'FEATURE_PLUGINS carries something that is not a voxgig/plugin '
            'Definition: $one');
      }
    });


    // --- auth suppression -------------------------------------------------

    test('auth switched off places nothing, and asks the chain for nothing',
        (t) async {
      final wire = Wire();
      final chain = GoodProvider('CHAINKEY01');
      final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': RAWBASE,
        'auth': <String, dynamic>{'active': false},
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'providers': [chain],
          }
        },
      }));

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.sent);
      equal(null, wire.calls[0]['auth'],
          'a credential went out with auth switched off');

      // The switch survives option validation.
      equal(false, walk(sdk.options(), pathOf('auth.active')));

      // A credential nothing will place is not looked up.
      equal(0, chain.asked, 'the chain was asked with auth off');
      equal('', secretsOf(sdk).credential());
    });


    test('auth switched off suppresses an EXPLICIT credential too', (t) async {
      final wire = Wire();
      final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': RAWBASE,
        ...cred('OPTKEY01'),
        'auth': <String, dynamic>{'active': false},
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'providers': <dynamic>[],
          }
        },
      }));

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.sent);
      equal(null, wire.calls[0]['auth']);
    });


    // --- FAIL CLOSED: the raw paths ---------------------------------------
    //
    // direct() and graphql() run NO feature hooks at all. If resolution
    // lived only in a PreSpec hook these would send an unauthenticated
    // request and never notice. They are covered because the feature
    // resolves at the transport, which is the one seam both cross.

    test('a provider ERROR fails direct() rather than sending', (t) async {
      // THE RULE, asserted first so a regression reports the leak itself.
      final wire = Wire();
      final broken = BrokenProvider();
      final res =
          await rawSdk(wire, [broken]).direct(<String, dynamic>{'path': '/thing'});

      equal(0, wire.sent,
          'a request must not go out unauthenticated because a provider '
          'broke, but one reached the transport: ${wire.leak()}');
      equal(false, res['ok'], 'expected a failure, got: $res');
      ok('${res['err']}'.contains('vault unreachable'),
          'the failure must carry the provider\'s own message, got: '
          '${res['err']}');
      equal(1, broken.asked, 'the chain was never asked at all');

      // CONTROL, which makes that zero mean REFUSED rather than UNWIRED:
      // the same construction with a WORKING provider must reach the same
      // transport, once, carrying the credential.
      final control = Wire();
      final ok2 = await rawSdk(control, [GoodProvider()])
          .direct(<String, dynamic>{'path': '/thing'});

      equal(true, ok2['ok'], 'the control request failed: $ok2');
      equal(1, control.sent,
          'the control request never reached system.fetch, so this test '
          'cannot observe a request going out at all');
      credentialIs(control.calls[0]['auth'], 'RAWKEY01');
    });


    test('a provider ERROR fails graphql() rather than sending', (t) async {
      final wire = Wire();
      final res =
          await rawSdk(wire, [BrokenProvider()]).graphql('{ thing }', {});

      equal(0, wire.sent,
          'a graphql request must not go out unauthenticated, but one '
          'reached the transport: ${wire.leak()}');
      equal(false, res['ok'], 'expected a failure, got: $res');
      ok('${res['err']}'.contains('vault unreachable'),
          'the failure must carry the provider\'s own message, got: '
          '${res['err']}');

      final control = Wire();
      final ok2 =
          await rawSdk(control, [GoodProvider()]).graphql('{ thing }', {});

      equal(true, ok2['ok'], 'the control request failed: $ok2');
      equal(1, control.sent,
          'the control request never reached system.fetch, so this test '
          'cannot observe a request going out at all');
      credentialIs(control.calls[0]['auth'], 'RAWKEY01');
    });


    test('a BROKEN store does not fall through to a weaker one', (t) async {
      // sekreto's miss-vs-error invariant at its sharpest: a store sitting
      // BEHIND the broken one holds a usable value, and reaching it would
      // look like success while silently downgrading the credential.
      final wire = Wire();
      final res = await rawSdk(wire, [
        BrokenProvider(),
        <String, dynamic>{
          'kind': 'memory',
          'values': <String, String>{CREDKEY: 'WEAKER01'},
        }
      ]).direct(<String, dynamic>{'path': '/thing'});

      equal(0, wire.sent,
          'the chain fell through a broken store to a weaker one: '
          '${wire.leak()}');
      equal(false, res['ok']);
      ok('${res['err']}'.contains('vault unreachable'),
          'expected the provider error, got: ${res['err']}');
    });


    // --- FAIL CLOSED: the entity path -------------------------------------
    //
    // The hook pipeline, through the offline harness. Its `server` is
    // installed as utility.fetcher BEFORE features initialise, so
    // SecretsFeature wraps it and the server IS the inner transport - the
    // same counter argument as the raw legs above.

    test('a provider ERROR fails an entity op rather than sending', (t) async {
      final broken = BrokenProvider();
      final ent = entitySdk([broken]);

      final res = await ent.harness.op(<String, dynamic>{'op': 'load'});

      equal(0, ent.sent,
          'an entity op must not go out unauthenticated because a provider '
          'broke, but one reached the transport: ${ent.leak()}');
      equal(false, res['ok'], 'expected the op to fail, got: $res');
      ok('${res['error']}'.contains('vault unreachable'),
          'the failure must carry the provider\'s own message, got: '
          '${res['error']}');
      equal(1, broken.asked, 'the chain was never asked at all');

      // CONTROL: the same pipeline with a WORKING provider reaches the same
      // transport exactly once, carrying the credential.
      final control = entitySdk([GoodProvider()]);
      final ok2 = await control.harness.op(<String, dynamic>{'op': 'load'});

      equal(true, ok2['ok'], 'the control op failed: ${ok2['error']}');
      equal(1, control.sent,
          'the control op never reached the transport, so this test cannot '
          'observe a request going out at all');
      credentialIs(control.auth(0), 'RAWKEY01');
    });


    test('auth switched off suppresses the credential on the entity path too',
        (t) async {
      final ent = entitySdk([GoodProvider()], <String, dynamic>{
        'auth': <String, dynamic>{'active': false}
      });

      final res = await ent.harness.op(<String, dynamic>{'op': 'load'});

      equal(true, res['ok']);
      equal(1, ent.sent);
      equal(null, ent.auth(0),
          'a credential went out on the entity path with auth switched off');
    });


    // --- resolution lifecycle ---------------------------------------------

    test('a provider recovers after a transient failure', (t) async {
      // A settled FAILURE must not be held forever: keeping it meant a
      // transient vault outage poisoned the client permanently, every later
      // operation failing with the original error long after the vault
      // recovered.
      final wire = Wire();
      final sdk = rawSdk(wire, [FlakyProvider()]);

      final first = await sdk.direct(<String, dynamic>{'path': '/one'});
      equal(false, first['ok'], 'the first attempt should surface the outage');
      equal(0, wire.sent);

      final second = await sdk.direct(<String, dynamic>{'path': '/two'});
      equal(true, second['ok'], 'the second attempt should recover: $second');
      equal(1, wire.sent);
      credentialIs(wire.calls[0]['auth'], 'RECOVERED01');
    });


    test('cache true asks the chain once', (t) async {
      final wire = Wire();
      final counting = CountingProvider();
      final sdk = rawSdk(wire, [counting]);

      await sdk.direct(<String, dynamic>{'path': '/one'});
      await sdk.direct(<String, dynamic>{'path': '/two'});

      equal(1, counting.asked, 'a cached resolution asked the chain twice');
      credentialIs(wire.calls[1]['auth'], 'KEY1');
    });


    // A MISS IS NOT A CACHEABLE ANSWER - sekreto's own rule, which this
    // feature used to override from the layer above.
    //
    // DEFAULT caching here, which is the whole point: `cache: true` is
    // about holding a HIT (the test above pins that half), and keeping the
    // settled future after a miss meant the chain was never asked again for
    // the life of the client. A secret provisioned after startup (a mounted
    // file, a vault policy granted a minute late) was invisible forever,
    // and the only workaround was giving up hit caching entirely.
    test('cache true re-asks after a MISS, so a late secret is picked up',
        (t) async {
      final wire = Wire();
      final late = LateProvider();
      final sdk = rawSdk(wire, [late]);

      await sdk.direct(<String, dynamic>{'path': '/one'});
      equal(null, wire.calls[0]['auth'],
          'the chain has nothing yet, so no credential should go out');

      final asked = late.asked;
      ok(0 < asked, 'the chain was never asked');

      // The secret is provisioned while the client is live.
      late.present = true;

      await sdk.direct(<String, dynamic>{'path': '/two'});

      ok(asked < late.asked,
          'the MISS was cached: a secret that appears later can never be '
          'picked up');
      credentialIs(wire.calls[1]['auth'], 'LATEKEY01');
    });


    test('cache false asks the chain on every request', (t) async {
      // `cache: false` is documented as "every resolve asks the chain
      // again". Caching the settled future made that a lie.
      final wire = Wire();
      final counting = CountingProvider();
      final sdk = rawSdk(wire, [counting], <String, dynamic>{'cache': false});

      await sdk.direct(<String, dynamic>{'path': '/one'});
      await sdk.direct(<String, dynamic>{'path': '/two'});

      ok(1 < counting.asked,
          'the chain was asked once and cached, despite cache: false');
      credentialIs(wire.calls[1]['auth'], 'KEY2');
    });


    test('an UNCACHED miss after a hit retracts the credential', (t) async {
      // A revocation must stop going out on the wire.
      final store = RetractingProvider();
      final wire = Wire();
      final sdk = rawSdk(wire, [store], <String, dynamic>{'cache': false});

      await sdk.direct(<String, dynamic>{'path': '/one'});
      credentialIs(wire.calls[0]['auth'], 'LIVEKEY01');

      store.revoked = true;
      await sdk.direct(<String, dynamic>{'path': '/two'});

      equal(2, wire.sent);
      equal(null, wire.calls[1]['auth'],
          'a revoked credential kept going out on the wire');
    });

  });


  // ACCESS-TOKEN EXCHANGE.
  //
  // What the chain resolves is a REFRESH token, which is POSTed to a token
  // endpoint for a short-lived ACCESS token; the access token is what the
  // Authorization header carries; and when the API answers 401 the client
  // refreshes it and tries the same request again, once.
  describe('secrets exchange', () {

    ProjectNameSDK exchangeSdk(Wire wire,
        [Map<String, dynamic>? extra, Map<String, dynamic>? sdkopts]) {
      final secrets = <String, dynamic>{
        'active': true,
        'name': 'refresh_token',
        'providers': [
          <String, dynamic>{
            'kind': 'memory',
            'values': <String, String>{'REFRESH_TOKEN': REFRESH},
          }
        ],
        'exchange': <String, dynamic>{'active': true},
      };
      if (null != extra) {
        extra.forEach((k, v) => secrets[k] = v);
      }

      return ProjectNameSDK(keyedLive(<String, dynamic>{
        ...?sdkopts,
        'base': EXBASE,
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{'secrets': secrets},
      }));
    }


    test('the refresh token refreshes an access token the request carries',
        (t) async {
      final wire = Wire();
      final sdk = exchangeSdk(wire);

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.token().length, 'expected exactly one token refresh');
      // MARSHALLED, not concatenated: a refresh token carrying a quote or a
      // newline must arrive as that literal value.
      equal('{"refresh_token":"$REFRESH"}', wire.token()[0]['body']);

      equal(1, wire.api().length);
      credentialIs(wire.api()[0]['auth'], 'ACCESS01');
    });


    test('one refresh serves many requests', (t) async {
      final wire = Wire();
      final sdk = exchangeSdk(wire);

      await sdk.direct(<String, dynamic>{'path': '/one'});
      await sdk.direct(<String, dynamic>{'path': '/two'});
      await sdk.direct(<String, dynamic>{'path': '/three'});

      equal(1, wire.token().length,
          'a token still working must not be refreshed');
      equal(3, wire.api().length);
    });


    test('concurrent first requests share ONE refresh', (t) async {
      final wire = Wire();
      final sdk = exchangeSdk(wire);

      await Future.wait(<Future<dynamic>>[
        sdk.direct(<String, dynamic>{'path': '/a'}),
        sdk.direct(<String, dynamic>{'path': '/b'}),
        sdk.direct(<String, dynamic>{'path': '/c'}),
      ]);

      equal(1, wire.token().length,
          'three operations at once must not open three token requests');
    });


    test('a 401 refreshes the token and retries the SAME request', (t) async {
      final wire = Wire(apiStatus: [401, 200]);
      final sdk = exchangeSdk(wire);

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(2, wire.token().length, 'expected a second token refresh');
      equal(2, wire.api().length, 'expected the request to be retried');
      credentialIs(wire.api()[0]['auth'], 'ACCESS01');
      // The retry must carry the NEW token, not the spent one.
      credentialIs(wire.api()[1]['auth'], 'ACCESS02');
      equal(true, res['ok'], 'the caller sees the successful retry');
    });


    test('the retry happens once, not in a loop', (t) async {
      // Every API call is refused: a second 401 on a token refreshed moments
      // ago is a real failure, and spinning on it would hang.
      final wire = Wire(apiStatus: [401]);
      final sdk = exchangeSdk(wire);

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(2, wire.api().length, 'exactly one retry');
      equal(2, wire.token().length);
    });


    test('a status outside exchange.statuses is not an expiry', (t) async {
      final wire = Wire(apiStatus: [403]);
      final sdk = exchangeSdk(wire);

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.api().length, '403 is not in the default statuses');
      equal(1, wire.token().length);
    });


    test('exchange.statuses is configurable', (t) async {
      final wire = Wire(apiStatus: [403, 200]);
      final sdk = exchangeSdk(wire, <String, dynamic>{
        'exchange': <String, dynamic>{
          'active': true,
          'statuses': [403],
        }
      });

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(2, wire.api().length, '403 was declared an expiry');
    });


    test('the endpoint and field names are configurable', (t) async {
      final wire =
          Wire(tokenPath: 'oauth/grant', responseField: 'token');
      final sdk = exchangeSdk(wire, <String, dynamic>{
        'exchange': <String, dynamic>{
          'active': true,
          'path': 'oauth/grant',
          'request': 'grant',
          'response': 'token',
        }
      });

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.token().length);
      ok('${wire.token()[0]['url']}'.endsWith('/oauth/grant'),
          'the token endpoint is relative to base: ${wire.token()[0]['url']}');
      equal('{"grant":"$REFRESH"}', wire.token()[0]['body']);
      credentialIs(wire.api()[0]['auth'], 'ACCESS01');
    });


    test('an explicit refresh option wins over the chain', (t) async {
      final wire = Wire();
      // Pinned, since a scheme holding `refresh` is exchanged where its definition says.
      final sdk = exchangeSdk(
          wire,
          <String, dynamic>{
            'exchange': <String, dynamic>{
              'active': true,
              'url': '$EXBASE/auth/token',
            }
          },
          <String, dynamic>{'refresh': 'EXPLICIT01'});

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal('{"refresh_token":"EXPLICIT01"}', wire.token()[0]['body']);
    });


    test('an explicit credential is used before anything is refreshed', (t) async {
      // A caller who already holds an access token should use it; expiry is
      // what moves them onto the exchange, and the API says when.
      final wire = Wire();
      final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': EXBASE,
        ...cred('HELDTOKEN01'),
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'name': 'refresh_token',
            'providers': [
              <String, dynamic>{
                'kind': 'memory',
                'values': <String, String>{'REFRESH_TOKEN': REFRESH},
              }
            ],
            'exchange': <String, dynamic>{'active': true},
          }
        },
      }));

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(0, wire.token().length, 'nothing needed refreshing');
      credentialIs(wire.api()[0]['auth'], 'HELDTOKEN01');
    });


    test('no refresh token anywhere is an error, not an unauthenticated call',
        (t) async {
      final wire = Wire();
      final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': EXBASE,
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'name': 'refresh_token',
            'providers': [EmptyProvider()],
            'exchange': <String, dynamic>{'active': true},
          }
        },
      }));

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(false, res['ok'], 'expected a failure, got: $res');
      equal(0, wire.api().length,
          'a request must not go out unauthenticated because the chain was '
          'empty: ${wire.leak()}');
      ok('${res['err']}'.contains('no refresh token'),
          'expected the missing-refresh-token error, got: ${res['err']}');
    });


    test('a failing token endpoint fails the request rather than sending',
        (t) async {
      final wire = Wire(apiStatus: [401], tokenFails: true);
      final sdk = exchangeSdk(wire);

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      ok(null != res, 'the caller got an answer rather than a hang');
      equal(0, wire.api().length,
          'nothing may go out when the first refresh failed');
    });


    test('auth switched off suppresses the credential, refusal or not',
        (t) async {
      // A refusal of a deliberately unauthenticated request is not an
      // expired token: refreshing it and retrying would transmit exactly the
      // credential the caller suppressed.
      final wire = Wire(apiStatus: [401]);
      final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': EXBASE,
        'auth': <String, dynamic>{'active': false},
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'name': 'refresh_token',
            'providers': [
              <String, dynamic>{
                'kind': 'memory',
                'values': <String, String>{'REFRESH_TOKEN': REFRESH},
              }
            ],
            'exchange': <String, dynamic>{'active': true},
          }
        },
      }));

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.api().length, 'a suppressed request must not be retried');
      equal(null, wire.api()[0]['auth'],
          'no credential may be sent when auth is suppressed');

      // AND NO REFRESH. resolve() runs before _withRefresh's suppression
      // check, so the refresh token used to go to the token endpoint in a
      // request body even here. Stopping the retry does not unsend it, and
      // only the token endpoint can see this.
      equal(0, wire.token().length,
          'auth off suppressed the credential but the refresh token was '
          'still POSTed to the exchange endpoint');
    });


    test('a token past its expires_in is renewed before it is sent, and one '
        'in its life is not', (t) async {
      final lasting = Wire(expires: 3600);
      final held = exchangeSdk(lasting);
      await held.direct(<String, dynamic>{'path': '/one'});
      await held.direct(<String, dynamic>{'path': '/two'});
      equal(1, lasting.token().length, 'a token still in its life was refreshed');

      final wire = Wire(expires: 1);
      final sdk = exchangeSdk(wire);

      await sdk.direct(<String, dynamic>{'path': '/one'});
      final before = wire.token().length;

      await Future<void>.delayed(const Duration(milliseconds: 1100));
      await sdk.direct(<String, dynamic>{'path': '/two'});

      final renewed = wire.token().length - before;
      ok(0 < renewed, 'an expired token went out instead of a new one');
      for (final call in wire.token()) {
        equal('{"refresh_token":"$REFRESH"}', call['body']);
      }
      equal(2, wire.api().length, 'the renewal waited for a refusal');
      credentialIs(wire.api()[1]['auth'], 'ACCESS0${wire.token().length}');

      print('secrets: refresh grant renewed $renewed token(s) on expiry');
    });


    test('exchange.url is the token endpoint and path is not read, and '
        'construction refuses a url that is not absolute http(s)', (t) async {
      const url = 'https://auth.example.com/auth/token';
      final wire = Wire();
      final sdk = exchangeSdk(wire, <String, dynamic>{
        'exchange': <String, dynamic>{
          'active': true,
          'url': url,
          'path': 'not/here',
        }
      });

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      deepEqual([url], wire.token().map((c) => c['url']).toList());
      equal(1, wire.api().length);
      ok('${wire.api()[0]['url']}'.startsWith('$EXBASE/'),
          'the API left the base: ${wire.api()[0]['url']}');
      credentialIs(wire.api()[0]['auth'], 'ACCESS01');

      var refused = 0;
      for (final bad in [
        'auth/token',
        '/auth/token',
        'ftp://auth.example.com/token',
        'https://',
        'auth.example.com/token',
        'http://?x',
      ]) {
        var message = '';
        try {
          exchangeSdk(Wire(), <String, dynamic>{
            'exchange': <String, dynamic>{'active': true, 'url': bad}
          });
        } catch (err) {
          message = '$err';
        }
        ok(message.contains('feature.secrets') && message.contains('url:$bad'),
            'exchange.url "$bad" was not refused at construction: $message');
        refused++;
      }

      print('secrets: exchange.url refreshed ${wire.token().length} token(s) at '
          'its endpoint, and construction refused $refused url(s)');
    });


    test('a token refreshed on a refusal is placed as prepareAuth places it, '
        'the secret kept', (t) async {
      final wire = Wire(apiStatus: [401, 200]);
      final sdk = exchangeSdk(wire, null, cred(null, 'PASS01'));

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(2, wire.api().length, 'expected the request to be retried');
      credentialIs(wire.api()[0]['auth'], 'ACCESS01', 'PASS01');
      credentialIs(wire.api()[1]['auth'], 'ACCESS02', 'PASS01');
    });


    // Whichever scheme the client chose, the re-placed token is what
    // prepareAuth places with it as the credential.
    test('a token refreshed on a refusal is re-placed as prepareAuth places it '
        'for the same options', (t) async {
      String where(dynamic s) => '${vs.getpath(s, 'auth.in') ?? 'header'}';
      final schemes = config.schemes;
      final auths = <Map<String, dynamic>>[
        <String, dynamic>{},
        for (final s in schemes)
          if ('' != s['name'] &&
              !identical(SCHEME, s) &&
              PLACING.contains(s['kind']) &&
              where(s) == where(schemes[0]))
            <String, dynamic>{'scheme': s['name']},
      ];
      for (final auth in auths) {
        final chosen =
            schemes.where((s) => auth['scheme'] == s['name']).firstOrNull ??
                SCHEME;
        final sdkopts = <String, dynamic>{
          ...credential(null, 'PASS01', chosen),
          'auth': auth,
        };
        final wire = Wire(apiStatus: [401, 200]);
        await exchangeSdk(wire, null, sdkopts)
            .direct(<String, dynamic>{'path': '/thing'});

        final fetchdef = await ProjectNameSDK.test(
            {},
            keyed(atPath(<String, dynamic>{
              ...sdkopts,
              ...credential('ACCESS02', 'PASS01', chosen),
            }))).prepare(<String, dynamic>{'path': '/'});
        ok(fetchdef is Map, '$fetchdef');
        equal(placed(fetchdef['url'], fetchdef['headers']),
            1 < wire.api().length ? wire.api()[1]['auth'] : null,
            'auth $auth: the re-placed token differs from prepareAuth\'s');
      }
      print('secrets: re-placed ${auths.length} refreshed token(s) in the '
          '$CREDIN as prepareAuth places one');
    });


    // A client holding a token the API refuses.
    // Pinned, since a scheme holding `refresh` is exchanged where its definition says.
    ProjectNameSDK staleSdk(HeldWire wire) => exchangeSdk(
        wire,
        <String, dynamic>{
          'exchange': <String, dynamic>{
            'active': true,
            'url': '$EXBASE/auth/token',
          }
        },
        cred('STALE01'));


    // Another request's refresh ends while this request, sent with the token
    // before it, waits for its answer: the API refuses the token it carried.
    test('a refusal is about the token the request carried, not one another '
        'request refreshed since', (t) async {
      late final ProjectNameSDK sdk;
      final wire = HeldWire(stale: 'STALE01', (wire, url) async {
        if (url.contains('/held') && wire.token().isEmpty) {
          await sdk.direct(<String, dynamic>{'path': '/other'});
        }
      });
      sdk = staleSdk(wire);

      final res = await sdk.direct(<String, dynamic>{'path': '/held'});

      equal(true, res['ok'], 'the held request failed: ${res['err'] ?? res}');
      final held =
          wire.api().where((c) => '${c['url']}'.contains('/held')).toList();
      equal(2, held.length, 'the held request was not retried once');
      credentialIs(held[0]['auth'], 'STALE01');
      credentialIs(held[1]['auth'], 'ACCESS01');
      equal(1, wire.token().length,
          'the refusal of the token the held request carried refreshed another');

      print('secrets: a request refused on the token it carried took the one '
          'refreshed since: ${wire.token().length} exchange(s)');
    });


    // While one refused request refreshes the token, another is refused at
    // each step around the end of that refresh. Each carries a signal, as the
    // timeout feature gives one, and so waits a step longer than the refresh.
    test('a refusal that arrives as a refresh ends takes its token', (t) async {
      const steps = 24;
      for (var step = 0; step < steps; step++) {
        final ended = Completer<void>();
        final wire = HeldWire(stale: 'STALE01', (wire, url) async {
          if (wire._istoken(url)) {
            if (!ended.isCompleted) {
              ended.complete();
            }
          } else if (url.contains('/late') && wire.token().isEmpty) {
            await ended.future;
            for (var i = 0; i < step; i++) {
              await null;
            }
          }
        });
        final sdk = staleSdk(wire);
        final utility = sdk.utility();
        final send = utility.fetcher;
        utility.fetcher = (dynamic ctx, dynamic url, dynamic fetchdef) => send(
            ctx, url, <String, dynamic>{...fetchdef, 'signal': FetchSignal()});

        final all = await Future.wait(<Future<dynamic>>[
          sdk.direct(<String, dynamic>{'path': '/late'}),
          sdk.direct(<String, dynamic>{'path': '/first'}),
        ]);

        ok(all.every((res) => true == res['ok']), 'step $step: $all');
        equal(1, wire.token().length,
            'a refusal $step step(s) after the answer refreshed another token');
      }

      print('secrets: a refusal at $steps step(s) around the end of a refresh '
          'took its token');
    });


    test('a new refresh token an answer gives is the one sent next, until the '
        'store changes its own', (t) async {
      final seen = <String, int>{
        'held': 0,
        'uncached': 0,
        'changed': 0,
        'kept': 0,
      };

      for (final cache in [true, false]) {
        final store = <String, String>{'refresh_token': REFRESH};
        final wire = RotatingWire();
        final sdk = exchangeSdk(wire, <String, dynamic>{
          'cache': cache,
          'providers': [NamedProvider(store)],
        });

        for (final path in ['/one', '/two']) {
          final res = await sdk.direct(<String, dynamic>{'path': path});
          equal(true, res['ok'], '$path, cache $cache: sent ${wire.spent}');
        }
        deepEqual([REFRESH, 'ROTATED01', 'ROTATED02'], wire.spent,
            'cache $cache');
        final count = cache ? 'held' : 'uncached';
        seen[count] = seen[count]! + 2;

        final said = '${sdk.utility().clean(sdk.rootctx, 'sent ROTATED01, then ROTATED02')}';
        ok(!said.contains('ROTATED0'),
            'the clean registry lacks a new refresh token: $said');

        if (!cache) {
          store['refresh_token'] = wire.takes = 'REFRESH02';
          final res = await sdk.direct(<String, dynamic>{'path': '/three'});
          equal(true, res['ok'], 'a changed store: sent ${wire.spent}');
          equal('REFRESH02', wire.spent[3]);
          seen['changed'] = seen['changed']! + 1;
        }
      }

      // What each kind of request sends next, by what the answer holds.
      final kinds = <(String, Map<String, dynamic>, String)>[
        ('refresh', {'refresh': 'NEXT01'}, 'NEXT01'),
        ('refreshToken', {'refreshToken': 'NEXT01', 'refresh_token': 'OTHER01'}, 'NEXT01'),
        ('refreshToken', {'refresh_token': 'NEXT01'}, 'NEXT01'),
        ('refresh_token', {'refresh_token': ''}, REFRESH),
        ('api_key', {'api_key': 'OTHER01', 'refresh_token': 'OTHER01'}, REFRESH),
      ];
      for (final (request, answer, next) in kinds) {
        final wire = Wire(apiStatus: [401, 200], beside: answer);
        await exchangeSdk(wire, <String, dynamic>{
          'exchange': <String, dynamic>{'active': true, 'request': request},
        }).direct(<String, dynamic>{'path': '/thing'});
        deepEqual([
          {request: REFRESH},
          {request: next}
        ], wire.token().map((c) => jsonDecode('${c['body']}')).toList(),
            '$request answered $answer');
        seen['kept'] = seen['kept']! + (REFRESH == next ? 1 : 0);
      }

      print("secrets: rotated refresh tokens: sent next ${seen['held']} of 2, "
          "with cache off ${seen['uncached']} of 2, a changed store's "
          "${seen['changed']} of 1, another kind's kept ${seen['kept']} of 2");
    });


    test('a refreshed token is held by the feature, never written into the '
        'options', (t) async {
      final wire = Wire(apiStatus: [401, 200]);
      final sdk = exchangeSdk(wire, <String, dynamic>{
        'providers': [NamedProvider(<String, String>{'refresh_token': REFRESH})],
      });

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      credentialIs(wire.api()[1]['auth'], 'ACCESS02');
      equal('ACCESS02', secretsOf(sdk).credential());

      final held = '${sdk.options()}';
      for (final secret in [REFRESH, 'ACCESS01', 'ACCESS02']) {
        ok(!held.contains(secret), 'options() carries $secret: $held');
      }

      final said = '${sdk.utility().clean(sdk.rootctx, 'refreshed ACCESS01, then ACCESS02')}';
      ok(!RegExp(r'ACCESS0[12]').hasMatch(said),
          'the clean registry lost a refreshed token: $said');
    });


    test('test mode refreshes nothing and needs no token endpoint', (t) async {
      final wire = Wire();
      final sdk = ProjectNameSDK.test(<String, dynamic>{}, keyed(atPath(<String, dynamic>{
        'base': EXBASE,
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'name': 'refresh_token',
            'providers': [
              <String, dynamic>{
                'kind': 'memory',
                'values': <String, String>{'REFRESH_TOKEN': REFRESH},
              }
            ],
            'exchange': <String, dynamic>{'active': true},
          }
        },
      })));

      await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(0, wire.sent, 'test mode must not do IO');
      // A deterministic placeholder, so offline suites need no
      // configuration.
      equal('test-access_token', secretsOf(sdk).credential());
    });


    ProjectNameSDK redirectSdk(Origins o, [Map<String, dynamic>? exchange]) {
      // Pinned, since a scheme holding `refresh` is exchanged where its definition says.
      final x = <String, dynamic>{'active': true, 'url': '${o.base}/auth/token'};
      exchange?.forEach((k, v) => x[k] = v);
      return ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': o.base,
        'refresh': REFRESH,
        'allow': _RAWOPS,
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'name': 'refresh_token',
            'exchange': x,
          }
        },
      }));
    }


    test('a redirect answering the exchange is a failure, and nothing '
        'follows it', (t) async {
      await withOrigins((o) async {
        final answers = [
          [307, o.away],
          [308, o.away],
          [302, o.away],
          [307, '/api/moved/token'],
        ];

        final allowed = <String>[];
        var refused = 0;

        for (final answer in answers) {
          o.answer = answer;

          final res =
              await redirectSdk(o).direct(<String, dynamic>{'path': '/thing'});
          final message = '${res['err'] ?? res}';

          if (message.contains('token exchange failed: ${answer[0]} from '
              '${o.base}/auth/token')) {
            refused++;
          } else {
            allowed.add('${answer[0]} to ${answer[1]}: $message');
          }
        }

        print('secrets: exchange refused $refused redirect(s), '
            '${o.elsewhere.length + o.followed.length} followed');

        deepEqual([], o.elsewhere, 'the exchange reached another origin');
        deepEqual([], o.followed, 'a request followed a refused exchange');
        deepEqual([], allowed, 'a redirect was not a failed exchange');
        equal(answers.length, refused);
      });
    });


    test('with the option, a redirect on the exchange\'s own origin is '
        'followed, and no other', (t) async {
      await withOrigins((o) async {
        const sent = ' {"refresh_token":"$REFRESH"}';
        // Each case: the status, the Location, and the path the exchange is
        // asked again at, or null where the redirect is refused.
        final cases = [
          [307, '/api/moved/token', '/api/moved/token'],
          [308, '${o.origin}/api/moved/token', '/api/moved/token'],
          // A Location of a query alone keeps the path that answered.
          [307, '?step=2', '/api/auth/token?step=2'],
          [307, o.away, null],
          [302, '/api/moved/token', null],
          [307, '/api/auth/token', null],
        ];

        final wrong = <String>[];
        var followed = 0;
        var refused = 0;
        var looped = 0;

        for (final one in cases) {
          final status = one[0];
          final location = one[1];
          final path = one[2];
          o.answer = [status, location];
          o.followed.clear();
          o.exchanged = 0;

          final res = await redirectSdk(o, <String, dynamic>{
            'redirect': 'same-origin'
          }).direct(<String, dynamic>{'path': '/thing'});
          final message = '${res['err'] ?? res}';
          final seen = '$status to $location: $message ${o.followed}';

          if (null != path) {
            if (true == res['ok'] &&
                'POST $path$sent' == o.followed[0] &&
                2 == o.followed.length) {
              followed++;
            } else {
              wrong.add(seen);
            }
          } else if (o.followed.isEmpty &&
              message.contains(
                  'token exchange failed: $status from ${o.base}/auth/token')) {
            refused++;
          } else {
            wrong.add(seen);
          }

          if ('/api/auth/token' == location) {
            looped = o.exchanged;
          }
        }

        print('secrets: exchange opt-in followed $followed redirect(s) on its '
            'own origin, refused $refused, ${o.elsewhere.length} elsewhere');

        deepEqual([], o.elsewhere, 'the exchange reached another origin');
        deepEqual([], wrong);
        equal(3, followed);
        equal(3, refused);
        // A redirect to itself stops at the hop limit.
        equal(6, looped);
      });
    });


    test('with exchange.url, the own origin is that url\'s, not the base\'s',
        (t) async {
      await withOrigins((o) async {
        final url = '${o.base}/auth/token';
        ProjectNameSDK sdk() => ProjectNameSDK(keyedLive(<String, dynamic>{
              'base': o.away.replaceFirst(RegExp(r'/auth/token$'), ''),
              'refresh': REFRESH,
              'allow': _RAWOPS,
              'feature': <String, dynamic>{
                'secrets': <String, dynamic>{
                  'active': true,
                  'name': 'refresh_token',
                  'exchange': <String, dynamic>{
                    'active': true,
                    'url': url,
                    'redirect': 'same-origin',
                  },
                }
              },
            }));

        o.answer = [307, '/api/moved/token'];
        final res = await sdk().direct(<String, dynamic>{'path': '/thing'});
        equal(true, res['ok'], '${res['err']}');
        deepEqual(['POST /api/moved/token {"refresh_token":"$REFRESH"}'],
            o.followed);
        deepEqual(['/api/thing'],
            o.elsewhere.map((r) => '${r['url']}'.split('?')[0]).toList());

        o.followed.clear();
        o.elsewhere.clear();
        o.answer = [307, o.away];
        final away = await sdk().direct(<String, dynamic>{'path': '/thing'});
        final message = '${away['err'] ?? away}';
        ok(message.contains('token exchange failed: 307 from $url'), message);
        deepEqual([], o.followed);
        deepEqual([], o.elsewhere, 'the base\'s origin is not the exchange\'s');
      });
    });

  });


  describe('secrets client credentials', () {
    const CLIENTID = 'CLIENT01';
    // Each half is form-encoded before the pair is joined: the colon, the
    // slash and the space below must not reach the Basic value as they are.
    const CLIENTSECRET = 'S3CR:ET/01 x';
    final PAIR = base64Encode(utf8.encode('CLIENT01:S3CR%3AET%2F01+x'));
    const GRANT = 'grant_type=client_credentials';

    // What the cases saw, for the line the report prints.
    final seen = <String, int>{
      'refreshed': 0,
      'refusal': 0,
      'expiry': 0,
      'getonly': 0,
      'leaks': 0,
    };

    NamedProvider clients() => NamedProvider(<String, String>{
          'client.id': CLIENTID,
          'client.secret': CLIENTSECRET,
        });

    ProjectNameSDK grantSdk(Wire wire,
        [Map<String, dynamic>? sdkopts, List<dynamic>? providers]) {
      return ProjectNameSDK(keyedLive(<String, dynamic>{
        ...?sdkopts,
        'base': GRANTBASE,
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'providers': providers ?? [clients()],
            'exchange': <String, dynamic>{
              'active': true,
              'grant': 'client_credentials',
            },
          }
        },
      }));
    }

    // Every refresh was the grant: this form body, and the client's own
    // Basic credentials.
    void granted(Wire wire, String body, [String? pair]) {
      for (final call in wire.token()) {
        final headers = call['headers'];
        equal('POST', call['fetchdef']['method']);
        equal('application/x-www-form-urlencoded', headers['content-type']);
        equal('Basic ${pair ?? PAIR}', headers['authorization']);
        equal(body, call['body']);
        equal('manual', call['fetchdef']['redirect']);
      }
      seen['refreshed'] = seen['refreshed']! + wire.token().length;
    }


    test('the grant posts a form body with Basic client authentication, and '
        'the request carries the token', (t) async {
      final wire = Wire();
      await grantSdk(wire, <String, dynamic>{
        'client': <String, dynamic>{'scope': 'payments:read accounts'}
      }).direct(<String, dynamic>{'path': '/thing'});

      equal(1, wire.token().length);
      granted(wire, '$GRANT&scope=payments%3Aread+accounts');
      equal(1, wire.api().length);
      credentialIs(wire.api()[0]['auth'], 'ACCESS01');
    });


    test('without a scope the body is the grant alone, and a token with a '
        'life serves the next request', (t) async {
      final wire = Wire(expires: 3600);
      final sdk = grantSdk(wire);

      await sdk.direct(<String, dynamic>{'path': '/one'});
      await sdk.direct(<String, dynamic>{'path': '/two'});

      equal(1, wire.token().length);
      granted(wire, GRANT);
      credentialIs(wire.api()[1]['auth'], 'ACCESS01');
    });


    test('an explicit client id and secret win over the chain', (t) async {
      final explicit = <String, dynamic>{
        'client': <String, dynamic>{
          'id': 'EXPLICITID01',
          'secret': 'EXPLICITSECRET01',
        },
      };
      // The set the pair meets refreshes where its scheme declares, if it does.
      final exchange = exchangeOf(
          setOf(atPath(<String, dynamic>{...explicit, 'base': GRANTBASE})));
      final url = vs.getprop(exchange, 'url');
      final wire = Wire(tokenPath: tokenPathOf(url));
      final chain = clients();
      final sdk = grantSdk(wire, explicit, [chain]);

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(true, res['ok'], '${res['err'] ?? res}');
      equal(1, wire.token().length, 'expected one refresh');
      if (url is String) {
        equal(url, wire.token()[0]['url']);
      }
      final scope = vs.getprop(exchange, 'scope');
      granted(
          wire,
          GRANT +
              (scope is String
                  ? '&scope=${Uri.encodeQueryComponent(scope)}'
                  : ''),
          base64Encode(utf8.encode('EXPLICITID01:EXPLICITSECRET01')));
      equal(0, chain.asked, 'the chain behind the explicit pair was asked');
      equal('EXPLICITID01', await sdk.secrets().getfrom('options', 'client.id'));
    });


    test('a 401 refreshes the token with the grant and retries the request',
        (t) async {
      final wire = Wire(apiStatus: [401, 200]);

      final res =
          await grantSdk(wire).direct(<String, dynamic>{'path': '/thing'});

      equal(2, wire.token().length, 'expected a second refresh');
      granted(wire, GRANT);
      equal(2, wire.api().length, 'expected the request to be retried');
      credentialIs(wire.api()[1]['auth'], 'ACCESS02');
      equal(true, res['ok']);
      seen['refusal'] = seen['refusal']! + 1;
    });


    // With caching off a store can answer with a new pair, one half at a time.
    test('a refresh between the two halves of a changed pair sends the pair it '
        'held', (t) async {
      final store = WaitingProvider(<String, String>{
        'client.id': 'ID01',
        'client.secret': 'SECRET01',
      });
      final out = Completer<void>();
      final answered = Completer<void>();
      final wire = HeldWire(apiStatus: [200, 401, 200, 401, 200],
          (wire, url) async {
        if (url.contains('/held') && 1 == wire.token().length) {
          out.complete();
          await answered.future;
        }
      });
      final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': GRANTBASE,
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{
            'active': true,
            'cache': false,
            'providers': [store],
            'exchange': <String, dynamic>{
              'active': true,
              'grant': 'client_credentials',
            },
          }
        },
      }));
      await sdk.direct(<String, dynamic>{'path': '/one'});

      final held = sdk.direct(<String, dynamic>{'path': '/held'});
      await out.future;

      final secret = Completer<void>();
      store.wait['client.secret'] = secret.future;
      store.values['client.id'] = 'ID02';
      store.values['client.secret'] = 'SECRET02';
      final Future<void> resolving = secretsOf(sdk).resolve();
      await Future<void>.delayed(const Duration(milliseconds: 5));
      answered.complete();
      await held;
      secret.complete();
      await resolving;
      await sdk.direct(<String, dynamic>{'path': '/two'});

      deepEqual([
        'ID01:SECRET01',
        'ID01:SECRET01',
        'ID02:SECRET02',
      ], wire.token().map((c) => utf8.decode(base64Decode(
          '${c['headers']['authorization']}'.substring('Basic '.length)))).toList());
    });


    test('a token past its expires_in is renewed before it is sent',
        (t) async {
      final wire = Wire(expires: 1);
      final sdk = grantSdk(wire);

      await sdk.direct(<String, dynamic>{'path': '/one'});
      final before = wire.token().length;

      await Future<void>.delayed(const Duration(milliseconds: 1100));
      await sdk.direct(<String, dynamic>{'path': '/two'});

      ok(wire.token().length > before,
          'an expired token went out instead of a new one');
      granted(wire, GRANT);
      equal(2, wire.api().length, 'the renewal waited for a refusal');
      credentialIs(wire.api()[1]['auth'], 'ACCESS0${wire.token().length}');
      seen['expiry'] = seen['expiry']! + 1;
    });


    test('no client credentials anywhere is an error, not an '
        'unauthenticated call', (t) async {
      final wire = Wire();
      final res = await grantSdk(wire, null, [
        NamedProvider(<String, String>{'client.id': CLIENTID})
      ]).direct(<String, dynamic>{'path': '/thing'});

      equal(false, res['ok'], 'expected a failure, got: $res');
      ok(
          '${res['err']}'.contains("no client credentials: the provider chain "
              "has no 'client.secret'"),
          'expected the missing-client-credentials error, got: ${res['err']}');
      equal(0, wire.sent,
          'a request went out without the client credentials: ${wire.leak()}');
    });


    test('a GET-only run refuses the refresh before anything is sent',
        (t) async {
      // The guard reads the process environment, so the run is a child
      // process: see test/getonly_probe.dart.
      final run = await Process.run(Platform.resolvedExecutable,
          ['run', resolveTestPath('test/getonly_probe.dart')],
          environment: {'VOXGIG_GETONLY_GUARD': 'TRUE'});
      final line = run.stdout.toString().trim().split('\n').last;
      final out = jsonDecode(line);

      equal('fetch_getonly_block', out['grant']['code'],
          'the refresh was not refused: $line ${run.stderr}');
      ok('${out['grant']['message']}'.contains('blocked POST /api/auth/token'),
          line);
      seen['getonly'] = seen['getonly']! + 1;
    });


    test('the client credentials stay in the feature: options() and an error '
        'hold none of them', (t) async {
      // Refreshed, refused, and the second refresh fails: the refusal is the
      // answer.
      final refused = Wire(apiStatus: [401], tokenOk: 1);
      final sdk = grantSdk(refused);
      final failed = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(2, refused.token().length);
      equal(false, failed['ok']);

      // The first refresh fails: that error is the answer.
      final broken = await grantSdk(Wire(tokenOk: 0))
          .direct(<String, dynamic>{'path': '/thing'});
      ok(false == broken['ok'] && null != broken['err']);
      ok('${broken['err']}'.contains('token exchange failed: 500'),
          '${broken['err']}');

      final surfaces = <String>[
        '${sdk.options()}',
        '$failed',
        '$broken',
        '${broken['err']}',
        '${sdk.utility().clean(sdk.rootctx, 'id $CLIENTID, secret $CLIENTSECRET, basic $PAIR')}',
      ];

      final held = [CLIENTID, CLIENTSECRET, PAIR];
      final leaked =
          surfaces.where((s) => held.any((v) => s.contains(v))).toList();
      seen['leaks'] = seen['leaks']! + leaked.length;

      deepEqual([], leaked, 'a client credential was carried out');
    });


    test('reports what the grant did', (t) async {
      print('secrets: client credentials grant refreshed ${seen['refreshed']} '
          'token(s), renewed ${seen['refusal']} on a refusal and '
          '${seen['expiry']} on expiry, refused ${seen['getonly']} under '
          'GET-only, ${seen['leaks']} leak(s)');
      ok(0 < seen['refreshed']! && 0 < seen['refusal']! && 0 < seen['expiry']! &&
          0 < seen['getonly']! && 0 == seen['leaks']!);
    });
  });


  // With the feature active the auth step leaves no mark, since the
  // credential is placed later, at the transport: a refusal reads as the
  // server sent it.
  describe('secrets refusal reads bare', () {
    final seen = <String, int>{'resolved': 0, 'refreshed': 0, 'none': 0};
    final bare = RegExp(r'request: 401: [^:]*$');

    // The message of a request refused 401, through the steps an operation
    // takes from its point to its response.
    Future<String> refused(Wire wire, Map<String, dynamic> secrets) async {
      final client = ProjectNameSDK(keyedLive(<String, dynamic>{
        'base': 'http://bare.test/api',
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{'active': true, ...secrets},
        },
      }));
      final utility = client.utility();
      final ctx = utility.makeContext(<String, dynamic>{
        'opname': 'list',
        'point': <String, dynamic>{
          'parts': [],
          'args': {'params': []},
          'params': [],
          'alias': {},
          'transform': {},
        },
      }, client.rootctx);
      for (final step in [
        utility.makeSpec,
        utility.makeRequest,
        utility.makeResponse
      ]) {
        final out = await Future.value(step(ctx));
        if (iserr(out)) {
          throw out;
        }
      }
      final err = ctx.result.err;
      equal('request_status', errcode(err), errmsg(err));
      ok(bare.hasMatch(errmsg(err)), errmsg(err));
      return errmsg(err);
    }

    Map<String, dynamic> memory(Map<String, String> values) => {
          'providers': [
            <String, dynamic>{'kind': 'memory', 'values': values}
          ],
        };

    test('a credential the chain resolved', (t) async {
      final wire = Wire(apiStatus: [401]);
      await refused(wire, memory({CREDKEY: 'BAREKEY01'}));
      credentialIs(wire.api()[0]['auth'], 'BAREKEY01');
      seen['resolved'] = seen['resolved']! + 1;
    });

    test('a token the exchange refreshed', (t) async {
      final wire = Wire(apiStatus: [401, 401]);
      await refused(wire, {
        ...memory({'REFRESH_TOKEN': 'BAREREFRESH01'}),
        'name': 'refresh_token',
        'exchange': <String, dynamic>{'active': true},
      });
      equal(2, wire.token().length,
          'expected the first refresh and one on the refusal');
      equal(2, wire.api().length, 'expected the request to be retried once');
      credentialIs(wire.api()[1]['auth'], 'ACCESS02');
      seen['refreshed'] = seen['refreshed']! + 1;
    });

    test('a chain that resolves nothing', (t) async {
      final wire = Wire(apiStatus: [401]);
      await refused(wire, memory({}));
      equal(null, wire.api()[0]['auth'],
          'nothing resolved, yet a credential went out');
      seen['none'] = seen['none']! + 1;
    });

    test('reports what the refusals read', (t) async {
      print('secrets: 401 bare with a resolved credential: ${seen['resolved']}'
          ', after a refresh: ${seen['refreshed']}, with none: ${seen['none']}');
      ok(1 == seen['resolved'] && 1 == seen['refreshed'] && 1 == seen['none']);
    });
  });


  // A value the caller sets under the credential's name. One that a call
  // passes is kept, and one of the client's options gives way to a credential
  // the client holds, as an argument sent as a query parameter does.
  describe('secrets beside a credential the caller set', () {
    const OWNBASE = 'http://own.test/api';
    final owned = {
      'auth': {'in': CREDIN, 'name': CREDNAME}
    };
    final seen = <String, int>{'own': 0, 'kept': 0, 'sent': 0, 'replaced': 0};

    // The key as the client's option with the feature off, or the feature on
    // with a chain that resolves nothing, the key, or a refresh token that gets
    // one.
    ProjectNameSDK ownSdk(Wire wire, String state, Map<String, dynamic> extra) =>
        ProjectNameSDK(keyedLive(<String, dynamic>{
          ...extra,
          if ('option' == state) ...cred('HELDKEY01', 'PASS01'),
          'base': OWNBASE,
          'allow': _RAWOPS,
          'system': <String, dynamic>{'fetch': wire.fetch},
          'feature': <String, dynamic>{
            'secrets': <String, dynamic>{
              'active': 'option' != state,
              'providers': [
                NamedProvider(<String, String>{
                  if ('key' == state) CREDID: 'HELDKEY01',
                  if ('token' == state) 'refresh_token': 'REFRESH01',
                })
              ],
              if ('token' == state) ...{
                'name': 'refresh_token',
                'exchange': <String, dynamic>{'active': true},
              },
            },
          },
        }));

    test('what a call passes itself goes out as passed, and its refusal refreshes '
        'nothing', (t) async {
      for (final state in ['option', 'empty', 'key', 'token']) {
        for (final way in ways(owned, 'OWN01')) {
          final wire = Wire(apiStatus: [401]);
          final sdk = ownSdk(wire, state, <String, dynamic>{});
          final calls = 'query' == CREDIN
              ? <Map<String, dynamic>>[
                  {
                    'query': {CREDNAME: 'OWN01'}
                  },
                  {'path': '/thing?$CREDNAME=OWN01'},
                ]
              : <Map<String, dynamic>>[
                  {'ctrl': way},
                  way
                ];
          for (final call in calls) {
            await sdk.direct(<String, dynamic>{'path': '/thing', ...call});
          }
          // A query argument is not the call's own.
          if ('query' != CREDIN) {
            await operate(sdk, owned, {CREDNAME: 'OWN01'});
          }

          final want = 'query' == CREDIN ? 2 : 3;
          equal(0, wire.token().length, '$state: a token was refreshed');
          equal(want, wire.api().length, '$state: a refusal was retried');
          seen['own'] = seen['own']! + wire.api().length;
          for (final call in wire.api()) {
            equal('OWN01', carried(call, owned), '$state: $way');
            seen['kept'] = seen['kept']! + 1;
          }
        }
      }
    });


    test('what the client sets gives way to a credential the client holds, and '
        'to nothing else', (t) async {
      for (final on in [true, false]) {
        for (final state in ['option', 'empty', 'key', 'token']) {
          for (final (way, match) in <(Map<String, dynamic>, Map<String, dynamic>)>[
            for (final way in ways(owned, 'OWN01')) (way, {}),
            if ('query' == CREDIN) ({}, {CREDNAME: 'OWN01'}),
          ]) {
            final wire = Wire(apiStatus: [401]);
            final sdk = ownSdk(wire, state, <String, dynamic>{
              ...way,
              if (!on) 'auth': <String, dynamic>{'active': false},
            });
            await operate(sdk, owned, match);

            final held = on && 'empty' != state;
            final refused = held && 'token' == state;
            final which = '${on ? 'on' : 'off'} $state: $way $match';
            equal(refused ? 2 : 0, wire.token().length, which);
            equal(refused ? 2 : 1, wire.api().length, which);
            for (final (i, call) in wire.api().indexed) {
              final value = carried(call, owned);
              if (held) {
                credentialIs(
                    value,
                    refused ? 'ACCESS0${1 + i}' : 'HELDKEY01',
                    'option' == state ? 'PASS01' : '');
                seen['replaced'] = seen['replaced']! + 1;
              } else {
                equal('OWN01', value, which);
                seen['sent'] = seen['sent']! + 1;
              }
            }
            if (match.isNotEmpty) {
              equal(!held, registered(sdk, 'OWN01'), which);
            }
          }
        }
      }
    });


    test('what the client sets goes out where an uncached chain stops '
        'answering', (t) async {
      for (final way in ways(owned, 'OWN01')) {
        final store = NamedProvider(<String, String>{CREDID: 'REVOCABLE01'});
        final wire = Wire();
        final sdk = ProjectNameSDK(keyedLive(<String, dynamic>{
          ...way,
          'base': OWNBASE,
          'system': <String, dynamic>{'fetch': wire.fetch},
          'feature': <String, dynamic>{
            'secrets': <String, dynamic>{
              'active': true,
              'cache': false,
              'providers': [store],
            },
          },
        }));
        await operate(sdk, owned);
        store.values.clear();
        await operate(sdk, owned);
        await operate(sdk, owned);

        final values = [for (final call in wire.api()) carried(call, owned)];
        credentialIs(values[0], 'REVOCABLE01');
        deepEqual(['OWN01', 'OWN01'], values.sublist(1), '$way');
        ok(registered(sdk, 'OWN01'), '$way went out unregistered');
      }
    });


    test('reports what became of what the caller set', (t) {
      print("secrets: the call's own $CREDIN kept on ${seen['kept']} of "
          '${seen['own']} request(s)');
      print("secrets: the client's $CREDIN sent on ${seen['sent']} request(s), "
          "replaced on ${seen['replaced']}");
    });
  });


  describe('secrets sets', () {
    final seen = <String, int>{
      'records': 0,
      'several': 0,
      'basic': 0,
      'signing': 0,
      'first': 0,
      'refresh': 0,
      'credname': 0,
      'given': 0,
      'scope': 0,
      'again': 0,
      'beside': 0,
      'gave': 0,
      'alone': 0,
    };

    // A live client of the set, its credentials in a store the chain asks. A
    // lone scheme can have no name to choose it by.
    ProjectNameSDK setSdk(Wire wire, dynamic set, Map<String, dynamic> extra,
        Map<String, dynamic> secrets) {
      return ProjectNameSDK(live(<String, dynamic>{
        ...extra,
        'base': GRANTBASE,
        'allow': _RAWOPS,
        if ('' != (set['name'] ?? ''))
          'auth': <String, dynamic>{'scheme': set['name']},
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{'active': true, ...secrets},
        },
      }));
    }


    test('each record of a set of several schemes is asked of the chain by '
        'its own id', (t) async {
      // Records that meet as environment names are one variable there.
      final set = _SETS
          .where((s) =>
              1 < _schemesOf(s).length &&
              _schemesOf(s)
                  .every((x) => _RAWKINDS.contains(vs.getprop(x, 'kind'))) &&
              setIds(s).map(_envName).toSet().length == setIds(s).length)
          .firstOrNull;
      if (null == set) {
        t.skip(
            'no set of this SDK sends several schemes that each place a key');
        return;
      }
      final ids = setIds(set);
      final wire = Wire();
      final sdk = setSdk(wire, set, <String, dynamic>{}, <String, dynamic>{
        'providers': [
          NamedProvider(<String, String>{
            for (var i = 0; i < ids.length; i++) ids[i]: 'CHAINED0$i'
          })
        ],
      });

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(true, res['ok'], '${res['err'] ?? res}');
      for (final scheme in _schemesOf(set)) {
        final id = slotIds(scheme)[0];
        equal(formed(scheme, 'CHAINED0${ids.indexOf(id)}'),
            carried(wire.api()[0], scheme), '${vs.getprop(scheme, 'name')}');
      }
      seen['records'] = seen['records']! + ids.length;
      seen['several'] = seen['several']! + 1;
    });


    test('feature.secrets.name is refused where the chosen set asks for '
        'several records', (t) {
      final set = _SETS.where((s) => 1 < _schemesOf(s).length).firstOrNull;
      if (null == set) {
        t.skip('every set of this SDK holds one scheme');
        return;
      }
      dynamic thrown;
      try {
        ProjectNameSDK.test({}, atPath(<String, dynamic>{
          'auth': <String, dynamic>{'scheme': set['name']},
          'feature': <String, dynamic>{
            'secrets': <String, dynamic>{
              'active': true,
              'name': 'zzname',
              'providers': [],
            },
          },
        }));
      } catch (err) {
        thrown = err;
      }
      ok(null != thrown, 'a client naming one secret for a set of several was built');
      equal('secrets_name', errcode(thrown), errmsg(thrown));
      ok(errmsg(thrown).contains("'${set['name']}'"), errmsg(thrown));
    });


    test('a Basic set asks the chain for its user and its password by their '
        'ids', (t) async {
      final set = _SETS
          .where((s) =>
              1 == _schemesOf(s).length &&
              'basic' == vs.getprop(_schemesOf(s)[0], 'kind'))
          .firstOrNull;
      if (null == set) {
        t.skip('no set of this SDK sends HTTP Basic alone');
        return;
      }
      final scheme = _schemesOf(set)[0];
      final ids = slotIds(scheme);
      final wire = Wire();
      final sdk = setSdk(wire, set, <String, dynamic>{}, <String, dynamic>{
        'providers': [
          NamedProvider(<String, String>{
            ids[0]: 'CHAINUSER01',
            ids[1]: 'CHAINPASS01',
          })
        ],
      });

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(true, res['ok'], '${res['err'] ?? res}');
      equal(
          formed(scheme, base64Encode(utf8.encode('CHAINUSER01:CHAINPASS01'))),
          carried(wire.api()[0], scheme));
      seen['records'] = seen['records']! + 2;
      seen['basic'] = seen['basic']! + 1;
    });


    test("the signer asks the chain for its key by each record's id", (t) {
      final set = _SETS
          .where((s) =>
              1 == _schemesOf(s).length &&
              'hmac' == vs.getprop(_schemesOf(s)[0], 'kind'))
          .firstOrNull;
      if (null == set || null == vs.getprop(config.feature, 'hmac')) {
        t.skip('no set of this SDK signs alone with the hmac feature '
            'generated');
        return;
      }
      fail('this SDK carries an hmac feature, which no dart secrets case drives');
    });


    // As the auth step has it for the options' own credentials: what the caller
    // sets stands in for the scheme it names, and under the first set's name
    // gives way to another set the chain resolves.
    test('what the caller sets goes out beside a set the chain resolves in '
        'part, and not beside another', (t) async {
      bool raw(dynamic set) => _schemesOf(set)
          .every((x) => _RAWKINDS.contains(vs.getprop(x, 'kind')));
      // Where a scheme sends, and under what name, whatever a header's case.
      String named(dynamic scheme) {
        final where = '${vs.getpath(scheme, 'auth.in') ?? 'header'}';
        final name = '${vs.getpath(scheme, 'auth.name') ?? 'Authorization'}';
        return '$where ${'header' == where ? name.toLowerCase() : name}';
      }

      final several =
          _SETS.where((s) => 1 < _schemesOf(s).length && raw(s)).toList();
      final first = [
        for (final scheme in _schemesOf(_SETS.firstOrNull))
          if ('hmac' != vs.getprop(scheme, 'kind')) scheme
      ];
      final taken = first.map(named).toSet();
      final others = _SETS
          .skip(1)
          .where((s) =>
              raw(s) &&
              first.isNotEmpty &&
              !_schemesOf(s).any((x) => taken.contains(named(x))))
          .toList();
      if (several.isEmpty && others.isEmpty) {
        t.skip('no set of this SDK leaves a name for the caller to set');
        return;
      }
      Future<Map<String, dynamic>> send(dynamic set, dynamic scheme,
          Map<String, dynamic> way, List<String> ids) async {
        final wire = Wire();
        final sdk = setSdk(wire, set, way, <String, dynamic>{
          'providers': [
            NamedProvider(
                <String, String>{for (final id in ids) id: 'CHAINED01'})
          ],
        });
        await operate(sdk, scheme);
        equal(1, wire.api().length, '${set['name']}');
        return wire.api()[0];
      }

      for (final set in several) {
        for (final scheme in _schemesOf(set)) {
          final rest =
              _schemesOf(set).where((x) => !identical(scheme, x)).toList();
          for (final way in ways(scheme, 'CALLER01')) {
            final call = await send(set, scheme, way,
                [for (final other in rest) ...slotIds(other)]);
            equal('CALLER01', carried(call, scheme),
                '${set['name']}: ${call['url']} ${call['headers']}');
            for (final other in rest) {
              equal(formed(other, 'CHAINED01'), carried(call, other),
                  '${set['name']}: ${vs.getprop(other, 'name')}');
            }
            seen['beside'] = seen['beside']! + 1;
          }
        }
      }
      for (final set in others) {
        for (final scheme in first) {
          for (final way in ways(scheme, 'CALLER01')) {
            final which = '${set['name']}: $way';
            equal(null,
                carried(await send(set, scheme, way, setIds(set)), scheme), which);
            seen['gave'] = seen['gave']! + 1;
            equal('CALLER01',
                carried(await send(set, scheme, way, <String>[]), scheme), which);
            seen['alone'] = seen['alone']! + 1;
          }
        }
      }
    });


    test("a client scheme spends the caller's token first, then refreshes with its "
        'declared exchange', (t) async {
      final set = _SETS
          .where((s) =>
              1 == _schemesOf(s).length &&
              'client' == vs.getprop(_schemesOf(s)[0], 'kind') &&
              null != vs.getprop(_schemesOf(s)[0], 'exchange'))
          .firstOrNull;
      if (null == set) {
        t.skip('no set of this SDK sends a client credentials scheme '
            'with a declared exchange');
        return;
      }
      final scheme = _schemesOf(set)[0];
      final exchange = vs.getprop(scheme, 'exchange');
      final url = vs.getprop(exchange, 'url');
      final slot = vs.getprop(scheme, 'slot');
      final wire = Wire(apiStatus: [401, 200], tokenPath: tokenPathOf(url));
      final sdk = setSdk(
          wire,
          set,
          holding([
            [slot['token'], 'CALLER01'],
            [slot['id'], 'CLIENT01'],
            [slot['secret'], 'SECRET01'],
          ]),
          <String, dynamic>{
            'providers': [],
            'exchange': <String, dynamic>{'active': true},
          });

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(true, res['ok'], '${res['err'] ?? res}');
      final api = wire.api();
      equal(2, api.length, 'expected the refused request and its retry');
      equal(formed(scheme, 'CALLER01'), carried(api[0], scheme));
      equal(formed(scheme, 'ACCESS01'), carried(api[1], scheme));
      final refreshed = wire.token();
      equal(1, refreshed.length, 'expected one refresh, on the refusal');
      if (url is String) {
        equal(url, refreshed[0]['url']);
      }
      ok('${refreshed[0]['body']}'.startsWith('grant_type=client_credentials'),
          '${refreshed[0]['body']}');
      equal('Basic ${base64Encode(utf8.encode('CLIENT01:SECRET01'))}',
          refreshed[0]['headers']['authorization']);
      seen['first'] = seen['first']! + 1;
    });


    test("a refresh scheme asks the chain for its refresh token by that "
        "record's id", (t) async {
      final set = _SETS
          .where((s) =>
              1 == _schemesOf(s).length &&
              'refresh' == vs.getprop(_schemesOf(s)[0], 'kind') &&
              null != vs.getprop(_schemesOf(s)[0], 'exchange') &&
              vs.getpath(_schemesOf(s)[0], 'slot.refresh') is String)
          .firstOrNull;
      if (null == set) {
        t.skip('no set of this SDK sends a refresh scheme with a '
            'declared exchange');
        return;
      }
      final scheme = _schemesOf(set)[0];
      final exchange = vs.getprop(scheme, 'exchange');
      final url = vs.getprop(exchange, 'url');
      final slot = vs.getprop(scheme, 'slot');
      final request = vs.getprop(exchange, 'request');
      final field = request is String ? request : 'refresh_token';

      // The refresh token the one refresh sent, the chain holding these.
      Future<dynamic> sent(Map<String, String> held) async {
        final wire = Wire(apiStatus: [401, 200], tokenPath: tokenPathOf(url));
        final sdk = setSdk(
            wire,
            set,
            holding([
              [slot['token'], 'CALLER01']
            ]),
            <String, dynamic>{
              'providers': [NamedProvider(held)],
              'exchange': <String, dynamic>{'active': true},
            });

        final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

        equal(true, res['ok'], '${res['err'] ?? res}');
        final api = wire.api();
        equal(2, api.length, 'expected the refused request and its retry');
        equal(formed(scheme, 'CALLER01'), carried(api[0], scheme));
        equal(formed(scheme, 'ACCESS01'), carried(api[1], scheme));
        final refreshed = wire.token();
        equal(1, refreshed.length, 'expected one refresh, on the refusal');
        return jsonDecode('${refreshed[0]['body']}')[field];
      }

      equal(
          'CHAINREFRESH01',
          await sent(<String, String>{
            slot['refresh']: 'CHAINREFRESH01',
            slot['token']: 'WRONGREFRESH01',
          }));
      seen['refresh'] = seen['refresh']! + 1;

      // Where the chain holds it under the credential's name alone, as 5.1.0
      // asked for it, the exchange still finds it.
      equal('OLDREFRESH01',
          await sent(<String, String>{slot['token']: 'OLDREFRESH01'}));
      seen['credname'] = seen['credname']! + 1;
    });


    test('a set with no scheme to place a refreshed token refreshes none', (t) async {
      final set = _SETS
          .where((s) =>
              _schemesOf(s).isNotEmpty &&
              _schemesOf(s).every((x) => 'hmac' == vs.getprop(x, 'kind')))
          .firstOrNull;
      if (null == set) {
        t.skip('no set of this SDK signs alone');
        return;
      }
      final credential = vs.getprop(set, 'credential');
      if (credential is List && credential.isNotEmpty) {
        t.skip('no set of this SDK signs alone without requiring the hmac '
            'feature');
        return;
      }
      final wire = Wire();
      final sdk = setSdk(
          wire,
          set,
          holding([
            ['refresh', 'REFRESH01'],
            for (final scheme in _schemesOf(set))
              for (final (i, id) in slotIds(scheme).indexed)
                [id, 0 == i ? 'SIGNID01' : 'SIGNSECRET01'],
          ]),
          <String, dynamic>{
            'providers': [],
            'exchange': <String, dynamic>{'active': true},
          });

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      // With the exchange on, its request goes out as without it.
      equal(true, res['ok'], '${res['err'] ?? res}');
      final sent = wire.api().length;
      final refreshed = wire.token().length;
      equal(1, sent, 'expected the request to go out');
      equal(0, refreshed, 'expected no refresh');
      print('secrets: a set with no scheme to place a refreshed token sent $sent '
          'request(s) with the exchange on and refreshed $refreshed token(s)');
    });


    test('each value given in code reaches its own scheme where two records '
        'meet as environment names', (t) async {
      final set = _SETS
          .where((s) =>
              1 < _schemesOf(s).length &&
              _schemesOf(s)
                  .every((x) => _RAWKINDS.contains(vs.getprop(x, 'kind'))) &&
              setIds(s).map(_envName).toSet().length < setIds(s).length)
          .firstOrNull;
      if (null == set) {
        t.skip('no set of this SDK sends two keys whose records meet as '
            'environment names');
        return;
      }
      final ids = setIds(set);
      final wire = Wire();
      final sdk = setSdk(
          wire,
          set,
          holding([
            for (var i = 0; i < ids.length; i++) [ids[i], 'GIVEN0$i']
          ]),
          <String, dynamic>{'providers': []});

      final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

      equal(true, res['ok'], '${res['err'] ?? res}');
      for (final scheme in _schemesOf(set)) {
        equal(formed(scheme, 'GIVEN0${ids.indexOf(slotIds(scheme)[0])}'),
            carried(wire.api()[0], scheme), '${vs.getprop(scheme, 'name')}');
      }
      seen['given'] = seen['given']! + ids.length;
    });


    test('each client scheme asks for its token with the scope its own '
        'exchange declares', (t) async {
      final sets = _SETS.where((s) {
        final scope = vs.getpath(_schemesOf(s).firstOrNull, 'exchange.scope');
        return 1 == _schemesOf(s).length &&
            'client' == vs.getprop(_schemesOf(s)[0], 'kind') &&
            scope is String &&
            scope.isNotEmpty;
      }).toList();
      if (sets.isEmpty) {
        t.skip('no set of this SDK sends a client scheme whose exchange '
            'declares a scope');
        return;
      }
      for (final set in sets) {
        final scheme = _schemesOf(set)[0];
        final exchange = vs.getprop(scheme, 'exchange');
        final slot = vs.getprop(scheme, 'slot');
        final wire = Wire(tokenPath: tokenPathOf(vs.getprop(exchange, 'url')));
        final sdk = setSdk(
            wire,
            set,
            holding([
              [slot['id'], 'CLIENT01'],
              [slot['secret'], 'SECRET01'],
            ]),
            <String, dynamic>{
              'providers': [],
              'exchange': <String, dynamic>{'active': true},
            });

        final res = await sdk.direct(<String, dynamic>{'path': '/thing'});

        equal(true, res['ok'], '${set['name']}: ${res['err'] ?? res}');
        final refreshed = wire.token();
        equal(1, refreshed.length, '${set['name']}: expected one refresh');
        equal(vs.getprop(exchange, 'scope'),
            Uri.splitQueryString('${refreshed[0]['body']}')['scope'],
            '${set['name']}: ${refreshed[0]['body']}');
        seen['scope'] = seen['scope']! + 1;
      }
    });


    test('a set the chain resolves in part is asked again on the next '
        'request', (t) async {
      final sets = _SETS
          .where((s) =>
              2 == _schemesOf(s).length &&
              _schemesOf(s).any((x) =>
                  _REFRESHING.contains(vs.getprop(x, 'kind')) &&
                  null != vs.getprop(x, 'exchange')) &&
              _schemesOf(s)
                  .any((x) => _RAWKINDS.contains(vs.getprop(x, 'kind'))))
          .toList();
      if (sets.isEmpty) {
        t.skip('no set of this SDK sends a key beside a scheme that refreshes its '
            'token');
        return;
      }
      for (final set in sets) {
        final refresher = _schemesOf(set)
            .firstWhere((x) => _REFRESHING.contains(vs.getprop(x, 'kind')));
        final key = _schemesOf(set)
            .firstWhere((x) => _RAWKINDS.contains(vs.getprop(x, 'kind')));
        final slot = vs.getprop(refresher, 'slot');
        // The key is missing from the chain at first, and held after.
        final store = NamedProvider(<String, String>{});
        final wire =
            Wire(tokenPath: tokenPathOf(vs.getpath(refresher, 'exchange.url')));
        final sdk = setSdk(
            wire,
            set,
            holding('client' == vs.getprop(refresher, 'kind')
                ? [
                    [slot['id'], 'CLIENT01'],
                    [slot['secret'], 'SECRET01'],
                  ]
                : [
                    [slot['refresh'], 'REFRESH01'],
                  ]),
            <String, dynamic>{
              'providers': [store],
              'exchange': <String, dynamic>{'active': true},
            });

        final first = await sdk.direct(<String, dynamic>{'path': '/one'});
        store.values[slotIds(key)[0]] = 'LATEKEY01';
        final second = await sdk.direct(<String, dynamic>{'path': '/two'});

        equal(true, first['ok'], '${set['name']}: ${first['err'] ?? first}');
        equal(
            true, second['ok'], '${set['name']}: ${second['err'] ?? second}');
        final api = wire.api();
        equal(2, api.length, '${set['name']}: expected two requests');
        equal(null, carried(api[0], key), '${set['name']}');
        equal(formed(key, 'LATEKEY01'), carried(api[1], key),
            '${set['name']}: the second request');
        equal(formed(refresher, 'ACCESS01'), carried(api[1], refresher),
            '${set['name']}');
        seen['again'] = seen['again']! + 1;
      }
    });


    test('reports what the sets asked the chain', (t) {
      print('secrets: sets asked the chain for ${seen['records']} record(s) of '
          '${seen['several']} set(s) of several schemes, ${seen['basic']} Basic '
          'set(s) and ${seen['signing']} signing set(s), and spent the '
          "caller's token first in ${seen['first']} client set(s)");
      print('secrets: refresh sets asked the chain for the refresh token by its '
          'own id in ${seen['refresh']} set(s), and by the credential\'s name '
          'where that held none in ${seen['credname']}');
      print('secrets: ${seen['given']} value(s) given in code reached their '
          "own scheme, ${seen['scope']} token request(s) carried their "
          "scheme's scope, and ${seen['again']} set(s) resolved in part were "
          'asked again');
      print("secrets: the caller's credential went out beside ${seen['beside']} "
          "set(s) resolved in part, gave way to ${seen['gave']} other set(s), "
          "and went out for ${seen['alone']} that resolved none");
    });
  });
}


// Off by the config where it declares no auth, else by the auth.active option:
// either way the feature places no credential, refreshes no token and retries
// nothing.
void _authoff() {
  describe('secrets with auth off', () {
    const OFFBASE = 'http://authoff.test/api';
    const SECRETS = ['OFFKEY01', 'OFFKEY02', 'OFFREFRESH01', 'ACCESS01'];
    final sent = <Map<String, dynamic>>[];
    var refreshed = 0;
    var unnamed = 0;

    // The credential prepareAuth places, or a header or URL holding one of
    // the secrets.
    bool carries(Map<String, dynamic> call) {
      final headers = call['headers'] as Map<String, dynamic>;
      return null != placed(call['url'], headers) ||
          [call['url'], ...headers.values]
              .any((v) => SECRETS.any((s) => '$v'.contains(s)));
    }

    Future<ProjectNameSDK> offsdk(Wire wire, Map<String, dynamic> sdkopts,
        Map<String, dynamic> fopts) async {
      final sdk = ProjectNameSDK(live(<String, dynamic>{
        ...sdkopts,
        if (null == _noauth) 'auth': <String, dynamic>{'active': false},
        'base': OFFBASE,
        'allow': _RAWOPS,
        'system': <String, dynamic>{'fetch': wire.fetch},
        'feature': <String, dynamic>{
          'secrets': <String, dynamic>{'active': true, ...fopts},
        },
      }));
      await sdk.direct(<String, dynamic>{'path': '/thing'});
      sent.addAll(wire.api());
      refreshed += wire.token().length;
      return sdk;
    }


    test('a key the chain resolves is not placed', (t) async {
      final wire = Wire();
      final sdk = await offsdk(wire, <String, dynamic>{}, <String, dynamic>{
        'providers': [NamedProvider(<String, String>{CREDID: 'OFFKEY01'})],
      });

      equal(1, wire.api().length);
      ok(!carries(wire.api()[0]), 'a credential was sent with auth off');
      equal('', secretsOf(sdk).credential(),
          'the resolved key was held for the transport to place');
    });


    test('an explicit credential is not placed', (t) async {
      final wire = Wire();
      await offsdk(wire, credential('OFFKEY02'), <String, dynamic>{});

      equal(1, wire.api().length);
      ok(!carries(wire.api()[0]), 'a credential was sent with auth off');
    });


    test('a refusal refreshes no token and is not retried', (t) async {
      final wire = Wire(apiStatus: [401]);
      await offsdk(wire, <String, dynamic>{}, <String, dynamic>{
        'name': 'refresh_token',
        'providers': [
          NamedProvider(<String, String>{'refresh_token': 'OFFREFRESH01'})
        ],
        'exchange': <String, dynamic>{'active': true},
      });

      equal(0, wire.token().length, 'a token was refreshed with auth off');
      equal(1, wire.api().length, 'a refusal was retried with auth off');
      ok(!carries(wire.api()[0]), 'a credential was sent with auth off');
    });


    // The secret is named as with auth on, by the scheme's credential option,
    // or not at all where the API declares no scheme: either way the client
    // is built.
    test('an unnamed exchange builds a client that sends no credential',
        (t) async {
      for (final given in [
        [
          <String, dynamic>{'refresh': 'OFFREFRESH01'},
          <String, dynamic>{'active': true},
        ],
        [
          <String, dynamic>{
            'client': <String, dynamic>{'id': 'OFFKEY01', 'secret': 'OFFKEY02'},
          },
          <String, dynamic>{'active': true, 'grant': 'client_credentials'},
        ],
      ]) {
        final wire = Wire(apiStatus: [401]);
        await offsdk(wire, given[0], <String, dynamic>{'exchange': given[1]});
        unnamed++;

        equal(0, wire.token().length, 'a token was refreshed with auth off');
        equal(1, wire.api().length, 'a refusal was retried with auth off');
        ok(!carries(wire.api()[0]), 'a credential was sent with auth off');
      }
    });


    test('reports what auth off sent', (t) async {
      print('secrets: auth off by ${null == _noauth ? 'option' : 'config'}: '
          '${sent.length} request(s), '
          '${sent.where(carries).length} credential(s), $refreshed token(s)');
      print('secrets: auth off with an unnamed exchange: $unnamed client(s) '
          'built');
      ok(0 < sent.length && 0 == sent.where(carries).length && 0 == refreshed);
    });
  });
}


// Two real listeners and the SDK's own transport: a stub follows nothing.
// The origin answers the exchange as `answer` says and records what else it
// gets.
class Origins {
  final List<Map<String, dynamic>> elsewhere = [];
  final List<String> followed = [];
  int exchanged = 0;
  List<dynamic> answer = [307, ''];
  String origin = '';
  String base = '';
  String away = '';
}

Future<void> withOrigins(Future<void> Function(Origins o) run) async {
  final o = Origins();

  final other = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
  other.listen((req) async {
    final body = await utf8.decoder.bind(req).join();
    o.elsewhere.add(<String, dynamic>{
      'method': req.method,
      'url': req.uri.toString(),
      'body': body,
    });
    req.response.headers.contentType = ContentType.json;
    req.response.write('{"access_token":"ELSEWHERE01"}');
    await req.response.close();
  });

  final origin = await HttpServer.bind(InternetAddress.loopbackIPv4, 0);
  origin.listen((req) async {
    final body = await utf8.decoder.bind(req).join();
    if ('/api/auth/token' == req.uri.toString()) {
      o.exchanged++;
      req.response.statusCode = o.answer[0] as int;
      req.response.headers.set('location', o.answer[1]);
      await req.response.close();
      return;
    }
    o.followed.add('${req.method} ${req.uri} $body'.trim());
    req.response.headers.contentType = ContentType.json;
    req.response.write('{"access_token":"MOVED01"}');
    await req.response.close();
  });

  o.origin = 'http://127.0.0.1:${origin.port}';
  o.base = '${o.origin}/api';
  o.away = 'http://127.0.0.1:${other.port}/api/auth/token';

  try {
    await run(o);
  } finally {
    await origin.close(force: true);
    await other.close(force: true);
  }
}


// A store whose secret is REVOKED partway through the run.
// Absent until `present` is set, then answers: a secret provisioned while
// the client is already live.
class LateProvider extends Provider {
  bool present = false;
  int asked = 0;

  @override
  FutureOr<String?> lookup(String name) {
    if (CREDID != name) {
      return null;
    }
    asked++;
    return present ? 'LATEKEY01' : null;
  }

  @override
  String describe() => 'late:test';
}

class RetractingProvider extends Provider {
  bool revoked = false;

  @override
  FutureOr<String?> lookup(String name) =>
      revoked || CREDID != name ? null : 'LIVEKEY01';

  @override
  String describe() => 'retracting:test';
}
