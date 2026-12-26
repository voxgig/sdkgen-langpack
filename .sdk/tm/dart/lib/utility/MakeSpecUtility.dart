import 'GraphqlUtility.dart';
import '../Spec.dart';

import 'ErrUtility.dart';
import 'OptionUtility.dart'
    show DERIVED, OPTION, allowText, allows, option, optionPath;
import 'PrepareHeadersUtility.dart' show credentialNames, placed;

// Create request specification.
dynamic makeSpec(dynamic ctx) {
  if (null != ctx.out['spec']) {
    return ctx.spec = ctx.out['spec'];
  }

  final point = ctx.point;
  final utility = ctx.utility;

  final prepareMethod = utility.prepareMethod;
  final prepareParams = utility.prepareParams;
  final prepareQuery = utility.prepareQuery;
  final prepareHeaders = utility.prepareHeaders;
  final prepareBody = utility.prepareBody;
  final preparePath = utility.preparePath;
  final prepareAuth = utility.prepareAuth;

  ctx.spec = Spec({
    'base': option(ctx, OPTION['base']), // string, URL endpoint base prefix,
    'prefix': option(ctx, OPTION['path.prefix']),
    'parts': point.parts,
    'suffix': option(ctx, OPTION['path.suffix']),
    'step': 'start',
  });

  ctx.spec.method = prepareMethod(ctx);

  if (!allows(option(ctx, DERIVED['allowmethod']), ctx.spec.method)) {
    return ctx.error(
        'spec_method_allow',
        'Method "' +
            ctx.spec.method.toString() +
            '" not allowed by SDK option ' +
            optionPath('allow.method') +
            ' value: "' +
            allowText(option(ctx, OPTION['allow.method'])) +
            '"');
  }

  ctx.spec.params = prepareParams(ctx);
  ctx.spec.query = prepareQuery(ctx);
  ctx.spec.headers = prepareHeaders(ctx);

  if ('graphql' == point.kind) {
    // GraphQL addresses one endpoint: no path parts, no query string, and
    // the body carries the operation. prepareBody is skipped deliberately
    // — it only emits a body for data-input ops, whereas every GraphQL op
    // posts one, including load/list/remove.
    ctx.spec.body = utility.graphqlBody(ctx);
    ctx.spec.path = '';
    // prepareQuery already copied the op's match arguments into the query
    // string. Those same values are bound as operation variables, so
    // leaving them would send /graphql?id=i1.
    ctx.spec.query = <String, dynamic>{};
    ctx.spec.headers['content-type'] = graphqlContentType;
  } else {
    ctx.spec.body = prepareBody(ctx);
    ctx.spec.path = preparePath(ctx);
  }

  if (null != ctx.ctrl['explain']) {
    ctx.ctrl['explain']['spec'] = ctx.spec;
  }

  // Whatever prepareAuth sets in the query, under whichever name, is a
  // credential, and so is what the caller sends under a scheme's name.
  final query = Map.of((ctx.spec.query ?? {}) as Map);

  final spec = prepareAuth(ctx);

  if (!iserr(spec)) {
    final sent = spec.query is Map ? spec.query as Map : {};
    final names = credentialNames(ctx);
    spec.authquery = sent.keys
        .where((key) =>
            sent[key] != query[key] || names.contains(placed('query', '$key')))
        .map((key) => key.toString())
        .toList();
    ctx.spec = spec;
  }

  return spec;
}
