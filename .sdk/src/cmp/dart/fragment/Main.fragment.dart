
// ignore_for_file: non_constant_identifier_names

import 'dart:async';

import 'Config.dart';
import 'Spec.dart';
// ProjectNameEntityBase / ProjectNameError / BaseFeature are re-exported below;
// a Dart `export` needs no matching `import`, so importing them here too is an
// unused_import. Keep only the imports actually referenced in this file.
import 'utility/ErrUtility.dart';
import 'utility/FetcherUtility.dart' show closeConnections;
import 'utility/GraphqlUtility.dart' show graphqlErrorCode;
import 'utility/MediaUtility.dart'
    show hasBody, headerValue, holdBody, isBinaryResponse, isEventStream, noBody;
import 'utility/OptionUtility.dart'
    show
        DERIVED,
        OPTION,
        allowText,
        allows,
        featureOption,
        featurePath,
        option,
        optionPath;
import 'utility/ParamUtility.dart' show directParams;
import 'utility/PlainUtility.dart' show directArgs;
import 'utility/PrepareHeadersUtility.dart' show directCtrl;
import 'utility/ResultBodyUtility.dart' show bodyError, unreadableBody;
// PREFIXED, and deliberately not re-exported. The runtime helper class is
// named `Utility`, and so is the generated data class for an entity named
// `utility` (ProjectNameTypes.dart) — exporting both from this library makes
// the name ambiguous and NO dart SDK for such an API compiles:
//
//   Error: 'Utility' is exported from both 'lib/ProjectNameTypes.dart'
//          and 'lib/utility/Utility.dart'
//
// The entity type is the user-facing name, so it keeps the plain one; the
// runtime helper is internal plumbing and is reached through the prefix. Any
// entity name can collide with an internal class, so the prefix — not a
// rename — is what makes this safe for every API.
import 'utility/Utility.dart' as sdkutil;

export 'Config.dart' show Config, config;
export 'ProjectNameEntityBase.dart' show ProjectNameEntityBase;
export 'ProjectNameError.dart' show ProjectNameError;
export 'feature/base/BaseFeature.dart' show BaseFeature;

final sdkutil.Utility stdutil = sdkutil.Utility();

class ProjectNameSDK {
  String mode = 'live';
  dynamic _options;
  final sdkutil.Utility _utility = sdkutil.Utility();
  List<dynamic> features = [];
  dynamic rootctx;

  // Feature activity tracking store: each feature records under its own name.
  final Map<String, dynamic> track = {};

  ProjectNameSDK([dynamic options]) {
    rootctx = _utility.makeContext({
      'client': this,
      'utility': _utility,
      'config': config.toMap(),
      'options': options,
      'shared': {},
    });

    _options = _utility.makeOptions(rootctx);

    final struct = _utility.struct;

    if (true == featureOption(rootctx, 'test', 'active')) {
      mode = 'test';
    }

    // A copy: the client reads the map it keeps, which no caller can reach.
    rootctx.options = struct.clone(_options);

    features = [];

    final featureAdd = _utility.featureAdd;
    final featureInit = _utility.featureInit;

    // Add features in the resolved order (makeOptions puts an explicit List
    // order first, else defaults to test-first). Ordering matters: the
    // `test` feature installs the base mock transport and the features whose
    // model declares `transport: 'wrap'` wrap whatever is current, so `test`
    // must be added before them to sit at the base of the chain.
    final extend = option(rootctx, OPTION['extend']);
    final List extendList = extend is List ? extend : [];

    final featureorder = option(rootctx, DERIVED['featureorder']) ?? [];
    final placed = <dynamic>{};
    for (final fname in featureorder) {
      if (true == featureOption(rootctx, fname.toString(), 'active')) {
        // An active name with no generated class is legal when an
        // extend-supplied instance carries that name (station's adopt
        // path): the instance takes the slot the order gives its name.
        if (!config.hasFeature(fname.toString())) {
          final carried = extendList
              .where((f) => fname.toString() == f.name.toString())
              .toList();
          if (carried.isNotEmpty) {
            placed.add(carried.first);
            featureAdd(rootctx, carried.first);
            continue;
          }
        }
        featureAdd(rootctx, config.makeFeature(fname.toString()));
      }
    }

    // An extend feature is active by its option, else by its own flag.
    for (final f in extendList) {
      final fa = featureOption(rootctx, f.name.toString(), 'active');
      if (!placed.contains(f) &&
          (true == fa || (null == fa && true == f.active))) {
        featureAdd(rootctx, f);
      }
    }

    for (final f in features) {
      featureInit(rootctx, f);
    }

    final featureHook = _utility.featureHook;
    featureHook(rootctx, 'PostConstruct');
  }

  dynamic options() {
    return _utility.struct.clone(_options);
  }

  sdkutil.Utility utility() {
    return _utility;
  }

  // Ends the connections this client keeps between requests: idle ones at
  // once, and one carrying a request when its response ends, or at once with
  // `force`. A later request opens new ones.
  void close({bool force = false}) {
    closeConnections(this, force: force);
  }

// #SecretsAccessor
  Future<dynamic> prepare([dynamic args]) async {
    final utility = _utility;

    final makeContext = utility.makeContext;
    final makeFetchDef = utility.makeFetchDef;
    final prepareHeaders = utility.prepareHeaders;
    final prepareAuth = utility.prepareAuth;

    final Map<String, dynamic> fetchargs;
    try {
      fetchargs = directArgs(args);
    } on FormatException catch (err) {
      return makeContext({'opname': 'prepare'}, rootctx)
          .error('request_args_invalid', err.message);
    }

    final ctx = makeContext({
      'opname': 'prepare',
      'ctrl': directCtrl(fetchargs),
    }, rootctx);
    ctx.out['direct'] = {
      'query': fetchargs['query'],
      'path': fetchargs['path'],
    };

    final given = fetchargs['method'] ?? '';
    final method = ('' == given ? 'GET' : '$given').toUpperCase();
    if (!allows(option(ctx, DERIVED['allowmethod']), method)) {
      return ctx.error(
          'spec_method_allow',
          'Method "$method" not allowed by SDK option ' +
              optionPath('allow.method') +
              ' value: "${allowText(option(ctx, OPTION['allow.method']))}"');
    }

    // Build spec directly from SDK options + user-provided fetch args, with a
    // query of its own: the caller's map never holds the credential.
    final spec = Spec({
      'base': option(ctx, OPTION['base']),
      'prefix': option(ctx, OPTION['path.prefix']),
      'suffix': option(ctx, OPTION['path.suffix']),
      'path': fetchargs['path'],
      'method': method,
      'params': directParams(ctx, fetchargs['path'], fetchargs['params']),
      'query': <String, dynamic>{...?fetchargs['query']},
      'body': fetchargs['body'],
      'step': 'start',
    });

    ctx.spec = spec;

    spec.headers = prepareHeaders(ctx);

    // Apply SDK auth (apikey, auth prefix, etc.)
    final authResult = prepareAuth(ctx);
    if (iserr(authResult)) {
      return authResult;
    }

    return makeFetchDef(ctx);
  }

  // Raw endpoint access is operator-controllable, like every entity op.
  // Blocking it means denying BOTH the 'direct' and 'graphql' tokens, since
  // either one reaches the same endpoint.
  Future<dynamic> direct([dynamic fetchargs]) async {
    if (!_opAllowed('direct')) {
      return _opDenied('direct');
    }

    return _rawRequest(fetchargs);
  }

  // Is this raw-access op permitted by the SDK's allow.op option?
  bool _opAllowed(String op) {
    return allows(option(rootctx, DERIVED['allowop']), op);
  }

  dynamic _opDenied(String op) {
    final allow = option(rootctx, OPTION['allow.op']);
    return {
      'ok': false,
      'err': Exception('ProjectNameSDK: $op: operation not allowed by'
          ' SDK option ' + optionPath('allow.op') + ' value: "${allowText(allow)}"'),
    };
  }

  // Ungated request path shared by direct and graphql, each of which checks
  // its own allow.op token first. Private, rather than a flag on fetchargs:
  // a caller-supplied marker would let anyone opt straight back out of the
  // gate by passing it.
  Future<dynamic> _rawRequest([dynamic args]) async {
    final utility = _utility;
    final fetcher = utility.fetcher;
    final makeContext = utility.makeContext;

    final fetchdef = await prepare(args);
    if (iserr(fetchdef)) {
      return {'ok': false, 'err': fetchdef};
    }

    final fetchargs = directArgs(args);
    final ctx = makeContext({
      'opname': 'direct',
      'ctrl': directCtrl(fetchargs),
    }, rootctx);
    ctx.out['direct'] = {
      'query': fetchargs['query'],
      'path': fetchargs['path'],
    };

    try {
      await holdBody(fetchdef);
      final dynamic fetched =
          await Future.value(fetcher(ctx, fetchdef['url'], fetchdef));

      if (null == fetched) {
        return {
          'ok': false,
          'err': ctx.error('direct_no_response', 'response: undefined')
        };
      } else if (iserr(fetched)) {
        return {'ok': false, 'err': utility.clean(ctx, sdkerror(fetched, ctx))};
      }

      final status = fetched['status'];

      // No body responses (204 No Content, 304 Not Modified) and explicit
      // zero content-length must skip JSON parsing.
      final headers = fetched['headers'];
      final empty = noBody(status, headers);
      final text = empty ? '' : fetched['body'];
      final events = text is String && isEventStream(status, headers);
      final served = status is num && status >= 200 && status < 300;

      dynamic json;
      dynamic bodyErr;
      if (!empty) {
        final failed = served
            ? null
            : ctx.error('request_status',
                'request: $status: ${fetched['statusText'] ?? ''}');
        try {
          final jsonFn = fetched['json'];
          json = jsonFn is Function
              ? (hasBody(fetched) ? await Future.value(jsonFn()) : null)
              : jsonFn;
          if (true == fetched['unreadable'] && !events) {
            bodyErr = unreadableBody(
                ctx, status, headers, text, fetchdef['headers'], failed);
          }
        } catch (err) {
          if (!events || err is! FormatException) {
            bodyErr = bodyError(ctx, status, headers, text,
                fetchdef['headers'], failed, err);
          }
        }
      }

      if (null != bodyErr) {
        bodyErr.status = status is int ? status : -1;
      }

      // Bytes are not text: decoding them would invent characters.
      final verbatim = text is String &&
          !isBinaryResponse(null, headerValue(headers, 'content-type'));

      return {
        'ok': null == bodyErr && served,
        'status': status,
        'headers': fetched['headers'],
        'data': events && null == json ? text : json,
        if (verbatim) 'text': text,
        if (null != bodyErr) 'err': utility.clean(ctx, bodyErr),
      };
    } catch (err) {
      return {'ok': false, 'err': utility.clean(ctx, sdkerror(err, ctx))};
    }
  }

  // Raw GraphQL access: the pressure valve that makes the generated
  // surface's deliberate omissions (per-call selection sets, typed filter
  // builders, batching, subscriptions) livable — the whole schema stays
  // reachable.
  //
  // Thin wrapper over the same prepare/fetch path direct uses, with the one
  // thing raw direct cannot do for GraphQL: a GraphQL failure rides HTTP 200
  // as a top-level `errors` array, so status alone would report a failed
  // query as ok.
  //
  // NOTE: like direct, this bypasses the feature pipeline: no feature hook
  // runs on this path.
  Future<dynamic> graphql(String query,
      [dynamic variables, dynamic ctrl]) async {
    if (!_opAllowed('graphql')) {
      return _opDenied('graphql');
    }

    final dynamic res = await _rawRequest({
      'method': 'POST',
      'headers': {'content-type': 'application/json'},
      'body': {'query': query, 'variables': variables ?? {}},
      'ctrl': ctrl ?? {},
    });

    if (res is! Map) {
      return res;
    }

    // Errors are read BEFORE any status check: a GraphQL parse or validation
    // failure comes back as HTTP 400 carrying the standard { errors: [...] }
    // body, and the raw path represents a non-2xx as ok:false with no err —
    // so returning early on status would discard the server's own
    // diagnostics, which are the only useful part of that response.
    final errors = _utility.struct.getpath(res, 'data.errors');

    if (errors is List && 0 < errors.length) {
      final first = errors[0];
      final msg = (first is Map ? first['message'] : null);
      final err = rootctx.error(
          graphqlErrorCode(first),
          'ProjectNameSDK: graphql: '
          '${msg is String && msg.isNotEmpty ? msg : 'graphql error'}');
      err.status = res['status'] is int ? res['status'] : -1;
      res['ok'] = false;
      res['err'] = _utility.clean(rootctx, err);
      res['graphql'] = errors;
    }

    return res;
  }

  // <[SLOT]>

  static ProjectNameSDK test([dynamic testoptsarg, dynamic sdkoptsarg]) {
    final struct = stdutil.struct;
    final setpath = struct.setpath;
    final getdef = struct.getdef;
    final clone = struct.clone;
    final setprop = struct.setprop;
    final isnode = struct.isnode;

    final sdkopts = getdef(clone(sdkoptsarg), {});
    final testopts = getdef(clone(testoptsarg), {});
    setprop(testopts, 'active', true);
    setpath(sdkopts, optionPath('feature') + '.test',
        isnode(testopts) ? <String, dynamic>{} : testopts);
    for (final key in testopts is Map ? testopts.keys : const []) {
      setpath(sdkopts, featurePath('test', key.toString()), testopts[key]);
    }

    final testsdk = ProjectNameSDK(sdkopts);
    testsdk.mode = 'test';

    return testsdk;
  }

  ProjectNameSDK tester([dynamic testopts, dynamic sdkopts]) {
    return ProjectNameSDK.test(testopts, sdkopts);
  }

  Map<String, dynamic> toJSON() {
    return {'name': 'ProjectName'};
  }

  @override
  String toString() {
    return 'ProjectName ' + _utility.struct.jsonify(toJSON());
  }
}

typedef SDK = ProjectNameSDK;
