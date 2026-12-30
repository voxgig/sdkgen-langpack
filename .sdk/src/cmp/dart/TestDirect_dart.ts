
import {
  KIT,
  Model,
  ModelEntity,
  ModelPoint,
  nom,
  depluralize,
} from '@voxgig/apidef'


import {
  Content,
  File,
  Folder,
  Fragment,
  Slot,
  cmp,
  snakify,
  isAuthActive, envName, envToken,
  fact,
  liveQueryExamples,
  pointIsGraphql,
  serverVarEnv,
  serverVariables,
  pointParts,
} from '@voxgig/sdkgen'


import {
  projectPath,
  dartString, dartValue, dartStringLiteral} from './utility_dart'


const TestDirect = cmp(function TestDirect(props: any) {
  const ctx$ = props.ctx$
  const model: Model = ctx$.model
  const stdrep = ctx$.stdrep

  const entity: ModelEntity = props.entity

  const ff = projectPath('src/cmp/dart/fragment/')

  const PROJECTNAME = envName(model)
  const entidEnvVar = `${PROJECTNAME}_TEST_${envToken(entity.name)}_ENTID`

  const authActive = isAuthActive(model)
  const secret = fact(model.main[KIT], 'auth').secret
  const apikeyEnvEntry = authActive
    ? `\n    '${PROJECTNAME}_APIKEY': '',${secret ? `\n    '${PROJECTNAME}_SECRET': '',` : ''}`
    : ''
  const apikeyLiveField = authActive
    ? `
      ...credential(env['${PROJECTNAME}_APIKEY']${secret ? `, env['${PROJECTNAME}_SECRET']` : ''}),`
    : ''

  // A templated server URL (OpenAPI server variables) makes a LIVE client
  // impossible to construct without values: makeOptions raises rather than
  // request a URL with a literal `{account_id}` in it. So the live suite
  // takes them from the environment the same way it takes the apikey.
  const svars = serverVariables(model)
  const serverEnvEntry = svars
    .map((v: any) => `\n    '${serverVarEnv(PROJECTNAME, v.name)}': ${dartStringLiteral(v.dflt)},`).join('')
  const serverLiveField = 0 === svars.length ? '' : `
      'server': <String, dynamic>{
        'variable': <String, dynamic>{${svars
      .map((v: any) => `
          ${dartString(v.name)}: env['${serverVarEnv(PROJECTNAME, v.name)}'],`).join('')}
        },
      },`

  const opnames = Object.keys(entity.op || {})
  const hasLoad = opnames.includes('load')
  const hasList = opnames.includes('list')

  if (!hasLoad && !hasList) {
    return
  }

  Folder({ name: entity.name }, () => {

    File({ name: nom(entity, 'Name') + 'Direct_test.dart' }, () => {

      Fragment({
        from: ff + 'Direct.test.fragment.dart',
        replace: {
          SdkName: nom(model.const, 'Name'),
          EntityName: nom(entity, 'Name'),
          entityname: entity.name,
          PROJECTNAME,
          ...stdrep,
        }
      }, () => {


        Slot({ name: 'directSetup' }, () => {
          Content(`
Map<String, dynamic> directSetup([dynamic mockres]) {
  final calls = <Map<String, dynamic>>[];

  final env = envOverride({
    '${entidEnvVar}': <String, dynamic>{},
    '${PROJECTNAME}_TEST_LIVE': 'FALSE',${apikeyEnvEntry}${serverEnvEntry}
  });

  final liveMode = 'TRUE' == env['${PROJECTNAME}_TEST_LIVE'];

  if (liveMode) {
    // Spread FIRST, so the generated fields below win: sdk-test-control.json's
    // test.client.options adds to the live client, it does not redirect it.
    final client = ${nom(model.const, 'Name')}SDK(atPath(<String, dynamic>{
      ...liveClientOptions(),${apikeyLiveField}${serverLiveField}
    }));

    dynamic idmap = env['${entidEnvVar}'];
    if (idmap is String && idmap.startsWith('{')) {
      idmap = jsonDecode(idmap);
    }

    return {'client': client, 'calls': calls, 'live': liveMode, 'idmap': idmap};
  }

  final sent = mockres ?? {'id': 'direct01'};
  final body = jsonEncode(sent);

  mockFetch(dynamic url, dynamic init) async {
    calls.add({'url': url, 'init': init});
    return {
      'status': 200,
      'statusText': 'OK',
      'headers': <String, dynamic>{},
      'json': () => sent,
      'body': body,
    };
  }

  final client = ${nom(model.const, 'Name')}SDK(live({
    'auth': {'active': false},
    'base': 'http://localhost:8080',
    'system': {'fetch': mockFetch},
  }));

  return {
    'client': client,
    'calls': calls,
    'live': liveMode,
    'idmap': <String, dynamic>{},
    'body': body,
  };
}

// direct() returns the raw response body. List endpoints often wrap the
// array in an envelope (e.g. { data: [...] }, { entities: [...] }). The
// test transforms the raw body to extract the first list — either the body
// itself or the first list property of an envelope map.
dynamic unwrapListData(dynamic data) {
  if (data is List) {
    return data;
  }
  if (data is Map) {
    for (final v in data.values) {
      if (v is List) {
        return v;
      }
    }
  }
  return null;
}
  `)
        })


        Slot({ name: 'direct' }, () => {

          if (hasLoad) {
            generateDirectLoad(model, entity)
          }

          if (hasList) {
            generateDirectList(model, entity)
          }
        })

      })
    })
  })
})


// The document of a GraphQL operation, sent as a caller sends one of its own. A
// live call gives only the variables that the document cannot run without.
function generateDirectGraphql(opname: string, entity: ModelEntity, point: any) {
  const { doc, vars = [] } = point.gq
  const name = dartString('direct-' + opname + '-' + entity.name)
  const put = (v: any, val: string) => `        variables[${dartString(v.name)}] = ${val};`

  const live = vars.filter((v: any) => String(v.gqltype ?? '').endsWith('!')).map((v: any) => {
    const arg = String(v.from || v.name)
    return { v, key: dartString(('id' === arg ? entity.name : arg.replace(/_id$/, '')) + '01') }
  })
  const mock = vars.map((v: any, i: number) => ({ v, val: `'direct0${i + 1}'` }))

  Content(`
    test(${name}, (t) async {
      final setup = directSetup();
      if (maybeSkipControl(t, 'direct', ${name}, true == setup['live'])) {
        return;
      }
${0 === live.length ? '' : `      if (skipIfMissingIds(t, setup, [${live.map((l: any) => l.key).join(', ')}])) {
        return;
      }
`}      final client = setup['client'];
      final calls = setup['calls'];

      const document =
          ${dartString(doc)};
      final variables = <String, dynamic>{};
${0 === vars.length ? '' : `      if (true ${0 === live.length ? '!' : '='}= setup['live']) {
${0 === live.length ? '' : live.map((l: any) => put(l.v, `setup['idmap'][${l.key}]`)).join('\n') + `
      } else {
`}${mock.map((m: any) => put(m.v, m.val)).join('\n')}
      }
`}
      final result = await client.graphql(document, variables);

      if (true == setup['live']) {
        return; // Live mode is lenient: a server refuses synthetic ids.
      }
      ok(true == result['ok']);
      ok(200 == result['status']);
      ok(null != result['data']);
      ok(1 == calls.length);
      ok('POST' == calls[0]['init']['method']);
      final sent = jsonDecode(calls[0]['init']['body']);
      ok(document == sent['query']);
${mock.map((m: any) => `      ok(${m.val} == sent['variables'][${dartString(m.v.name)}]);`).join('\n')}
    });
`)
}


function generateDirectLoad(model: Model, entity: ModelEntity) {
  const loadOp = entity.op?.load
  const loadPoint: ModelPoint | undefined = loadOp?.points?.[0]

  if (null == loadPoint) {
    return
  }
  if (pointIsGraphql(loadPoint)) {
    return generateDirectGraphql('load', entity, loadPoint)
  }

  const allLoadParams = loadPoint.g?.params || []
  const loadPath = normalizePathParams(pointParts(loadPoint), allLoadParams, loadPoint.r?.param)

  // Only path params that actually appear in the URL template drive the
  // direct-test path-param setup and URL-substitution asserts.
  const pathPlaceholders = new Set<string>()
  for (const part of pointParts(loadPoint)) {
    if (typeof part === 'string' && part.startsWith('{') && part.endsWith('}')) {
      pathPlaceholders.add(part.slice(1, -1))
    }
  }
  const renameMap = (loadPoint.r?.param || {}) as Record<string, string>
  const renamedPlaceholders = new Set<string>()
  for (const ph of pathPlaceholders) {
    renamedPlaceholders.add(ph)
    for (const [orig, renamed] of Object.entries(renameMap)) {
      if (renamed === ph) renamedPlaceholders.add(orig)
    }
  }
  const loadParams = allLoadParams.filter((p: any) =>
    renamedPlaceholders.has(p.n) || renamedPlaceholders.has(p.or))

  // Required query params with spec-provided examples — needed to satisfy
  // the API contract in live mode; mock mode ignores them.
  const liveQueryLines = liveQueryLinesDart(loadPoint)
  const hasLiveQuery = '' !== liveQueryLines

  // Get list info for live mode bootstrapping
  const listOp = entity.op?.list
  const listPoint = listOp?.points?.[0]
  const listParams = listPoint?.g?.params || []
  const listPath = listPoint ? normalizePathParams(pointParts(listPoint), listParams, listPoint.r?.param) : ''
  const hasList = null != listPoint

  // Ancestor params (not 'id') for live mode
  const ancestorParams = loadParams.filter((p: any) => p.n !== 'id')

  const paramAsserts = loadParams.map((p: any, i: number) =>
    `        ok(calls[0]['url'].toString().contains('direct0${i + 1}'));\n`).join('')

  // Build live list params
  const liveListParams = listParams.map((p: any) => {
    const key = p.n === 'id'
      ? entity.name + '01'
      : p.n.replace(/_id$/, '') + '01'
    return { name: p.n, key }
  })

  // Build live ancestor params for load
  const liveAncestorParams = ancestorParams.map((p: any) => {
    const key = p.n.replace(/_id$/, '') + '01'
    return { name: p.n, key }
  })

  const liveQueryPrefix = liveQueryLines ? liveQueryLines + '\n' : ''

  // Path params with spec-provided examples — when present, prefer them
  // over list-bootstrap.
  const liveExampleParams = loadParams.filter(
    (p: any) => undefined !== p.ex && null !== p.ex
  )
  const allLoadParamsHaveExamples =
    loadParams.length > 0 && liveExampleParams.length === loadParams.length

  let liveIdKeys: string[] = []

  const mockParamLines = loadParams.map((p: any, i: number) =>
    `        params[${dartString(p.n)}] = 'direct0${i + 1}';`).join('\n')

  let liveParamsBlock = ''
  if (allLoadParamsHaveExamples) {
    const exampleLines = loadParams.map(
      (p: any) => `        params[${dartString(p.n)}] = ${dartValue(p.ex)};`
    ).join('\n')
    liveParamsBlock = `      if (true == setup['live']) {
${liveQueryPrefix}${exampleLines}
      } else {
${mockParamLines}
      }`
  }
  else if (hasList) {
    // List-bootstrap pattern picks the load id from a list call's response.
    liveIdKeys = liveAncestorParams.map((lp: any) => lp.key)
    const listParamLines = liveListParams.map((lp: any) =>
      `            ${dartString(lp.name)}: setup['idmap'][${dartString(lp.key)}],`).join('\n')
    const ancestorParamLines = liveAncestorParams.map((lp: any) =>
      `        params[${dartString(lp.name)}] = setup['idmap'][${dartString(lp.key)}];`).join('\n')
    const idParamName = loadParams.find((p: any) => p.n === 'id')
      ? 'id'
      : (loadParams[0]?.n ?? 'id')

    liveParamsBlock = `      if (true == setup['live']) {
${liveQueryPrefix}        final listResult = await client.direct({
          'path': ${dartString(listPath)},
          'method': 'GET',
          'params': {
${listParamLines}
          },
        });
        if (true != listResult['ok']) {
          return; // skip: list call failed (likely synthetic IDs against live API)
        }
        final listArr = unwrapListData(listResult['data']);
        if (null == listArr || 0 == listArr.length) {
          return; // skip: no entities to load in live mode
        }
        final candidateId =
            (listArr[0] is Map ? listArr[0][${dartString(idParamName)}] : null) ??
                (listArr[0] is Map ? listArr[0]['id'] : null);
        if (null == candidateId) {
          return; // skip: list response shape does not expose load identifier
        }
        params[${dartString(idParamName)}] = candidateId;
${ancestorParamLines}
      } else {
${mockParamLines}
      }`
  } else if (hasLiveQuery || loadParams.length > 0) {
    // Synthetic-only fallback: skip live when ENTID overrides are missing.
    if (loadParams.length > 0) {
      liveIdKeys = loadParams.map((p: any) => p.n + '01')
    }
    liveParamsBlock = `      if (true == setup['live']) {
${liveQueryPrefix.replace(/\n$/, '')}
      } else {
${mockParamLines}
      }`
  } else {
    liveParamsBlock = ''
  }

  const skipMissingLine = liveIdKeys.length > 0
    ? `      if (skipIfMissingIds(t, setup, [${liveIdKeys.map(dartString).join(', ')}])) {
        return;
      }\n`
    : ''

  Content(`
    test(${dartString('direct-load-' + entity.name)}, (t) async {
      final setup = directSetup({'id': 'direct01'});
      if (maybeSkipControl(
          t, 'direct', ${dartString('direct-load-' + entity.name)}, true == setup['live'])) {
        return;
      }
${skipMissingLine}      final client = setup['client'];
      final calls = setup['calls'];

      final params = <String, dynamic>{};
      final query = <String, dynamic>{};
${liveParamsBlock}

      final result = await client.direct({
        'path': ${dartString(loadPath)},
        'method': 'GET',
        'params': params,
        'query': query,
      });

      if (true == setup['live']) {
        // Live mode is lenient: synthetic IDs frequently 4xx. Skip rather
        // than fail when the load endpoint isn't reachable.
        if (true != result['ok'] ||
            result['status'] < 200 ||
            result['status'] >= 300) {
          return;
        }
      } else {
        ok(true == result['ok']);
        ok(200 == result['status']);
        ok(null != result['data']);
        ok('direct01' == result['data']['id']);
        ok(setup['body'] == result['text']);
        ok(1 == calls.length);
        ok('GET' == calls[0]['init']['method']);
${paramAsserts}      }
    });
`)
}


function generateDirectList(model: Model, entity: ModelEntity) {
  const listOp = entity.op?.list
  const listPoint: ModelPoint | undefined = listOp?.points?.[0]

  if (null == listPoint) {
    return
  }
  if (pointIsGraphql(listPoint)) {
    return generateDirectGraphql('list', entity, listPoint)
  }

  const listParams = listPoint.g?.params || []
  const listPath = normalizePathParams(pointParts(listPoint), listParams, listPoint.r?.param)

  const liveQueryLines = liveQueryLinesDart(listPoint)

  const liveParams = listParams.map((p: any) => {
    const key = p.n === 'id'
      ? entity.name + '01'
      : p.n.replace(/_id$/, '') + '01'
    return { name: p.n, key }
  })

  const paramAsserts = listParams.map((p: any, i: number) =>
    `        ok(calls[0]['url'].toString().contains('direct0${i + 1}'));\n`).join('')

  let paramsBlock = ''
  if (listParams.length > 0 || liveQueryLines) {
    const liveLines = [
      liveQueryLines,
      liveParams.map((lp: any) =>
        `        params[${dartString(lp.name)}] = setup['idmap'][${dartString(lp.key)}];`).join('\n'),
    ].filter(Boolean).join('\n')
    const mockLines = listParams.map((p: any, i: number) =>
      `        params[${dartString(p.n)}] = 'direct0${i + 1}';`).join('\n')

    paramsBlock = `      if (true == setup['live']) {
${liveLines}
      }${mockLines ? ` else {
${mockLines}
      }` : ''}
`
  } else {
    paramsBlock = ''
  }

  const liveIdKeys: string[] = listParams.length > 0
    ? liveParams.map((lp: any) => lp.key)
    : []
  const skipMissingLine = liveIdKeys.length > 0
    ? `      if (skipIfMissingIds(t, setup, [${liveIdKeys.map(dartString).join(', ')}])) {
        return;
      }\n`
    : ''

  Content(`
    test(${dartString('direct-list-' + entity.name)}, (t) async {
      final setup = directSetup([
        {'id': 'direct01'},
        {'id': 'direct02'}
      ]);
      if (maybeSkipControl(
          t, 'direct', ${dartString('direct-list-' + entity.name)}, true == setup['live'])) {
        return;
      }
${skipMissingLine}      final client = setup['client'];
      final calls = setup['calls'];

      final params = <String, dynamic>{};
      final query = <String, dynamic>{};
${paramsBlock}
      final result = await client.direct({
        'path': ${dartString(listPath)},
        'method': 'GET',
        'params': params,
        'query': query,
      });

      if (true == setup['live']) {
        // Live mode is lenient: synthetic IDs frequently 4xx and the list-
        // response shape varies wildly across public APIs. Skip rather than
        // fail when the call doesn't return a usable list.
        if (true != result['ok'] ||
            result['status'] < 200 ||
            result['status'] >= 300) {
          return;
        }
        final listArr = unwrapListData(result['data']);
        if (listArr is! List) {
          return;
        }
      } else {
        ok(true == result['ok']);
        ok(200 == result['status']);
        ok(null != result['data']);
        final listArr = unwrapListData(result['data']);
        ok(listArr is List);
        ok(2 == listArr.length);
        ok(setup['body'] == result['text']);
        ok(1 == calls.length);
        ok('GET' == calls[0]['init']['method']);
${paramAsserts}      }
    });
`)
}


function liveQueryLinesDart(point: any): string {
  return liveQueryExamples(point)
    .map(([name, ex]) => `        query[${dartString(name)}] = ${dartValue(ex)};`)
    .join('\n')
}


// Replace raw OpenAPI parameter names in path parts with model parameter
// names (see TestDirect_ts.ts for the full rationale).
function normalizePathParams(
  parts: string[],
  params: any[],
  rename?: Record<string, string>
): string {
  return parts.map((part: string) => {
    return part.replace(/\{([^}]+)\}/g, (match: string, rawName: string) => {
      const snaked = snakify(rawName)
      const depluralized = depluralize(snaked)
      const param = params.find((p: any) =>
          p.n === snaked || p.n === depluralized) ||
        params.find((p: any) =>
          p.or === snaked || p.or === depluralized)
      if (param) return '{' + param.n + '}'

      if (rename) {
        for (const [origCamel, renamedTo] of Object.entries(rename)) {
          if (renamedTo === rawName) {
            const origSnaked = snakify(origCamel)
            const origDepluralized = depluralize(origSnaked)
            const renamedParam = params.find(
              (p: any) => p.or === origSnaked || p.n === origSnaked ||
                p.or === origDepluralized || p.n === origDepluralized
            )
            if (renamedParam) return '{' + renamedParam.n + '}'
          }
        }
      }

      return match
    })
  }).join('/')
}


export {
  TestDirect
}
