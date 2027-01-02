
import {
  Content, File, cmp,
  directPoint, fact, liveDirectDiscovery, liveDirectGetOnly, liveEntity, liveExampleIds,
  liveExcludedLines, liveExcludedSummary, liveGetOnlyReason, liveIdKey, liveQueryExamples,
  pointIsGraphql, pointParts, pointPlaceholders, pointSlash, snakify,
} from '@voxgig/sdkgen'

import { KIT, depluralize, nom } from '@voxgig/apidef'

import { fsCall, fsList, fsString, fsValue, indent } from './utility_fsharp'


// The route of an operation as a direct call writes it: the parameters that its path
// holds, and the path with each by the model's name.
function routeOf(point: any): { params: any[], path: string } {
  const declared: any[] = point.g?.params || []
  const renamed: [string, string][] = Object.entries(point.r?.param || {})
  const inPath = new Set<string>(pointPlaceholders(point).flatMap((name: string) =>
    [name, ...renamed.filter(([, to]) => name === to).map(([from]) => from)]))
  const forms = (name: string) => [snakify(name), depluralize(snakify(name))]

  const paramOf = (name: string) =>
    declared.find((param) => forms(name).includes(param.n)) ??
    declared.find((param) => forms(name).includes(param.or)) ??
    renamed.filter(([, to]) => name === to).map(([from]) => declared.find((param) =>
      forms(from).includes(param.or) || forms(from).includes(param.n)))
      .find((param) => null != param)

  const path = pointParts(point).join('/')
    .replace(/\{([^}]+)\}/g, (held: string, name: string) => {
      const param = paramOf(name)
      return null == param ? held : '{' + param.n + '}'
    })
  return { params: declared.filter((param) => inPath.has(param.n) || inPath.has(param.or)), path: path + pointSlash(point) }
}


const pairs = (given: [string, any][], column = 0): string =>
  fsList(given.map(([name, value]) => `${fsString(name)}, ${fsValue(value)}`), column)


const TestDirect = cmp(function TestDirect(props: any) {
  const { target } = props
  const { model } = props.ctx$
  const Name = model.const.Name
  const entity: any = liveEntity(props.ctx$, props.entity)
  const Entity = nom(entity, 'Name')
  const key = (param: any) => liveIdKey(entity.name, param.n)

  const points: [string, any][] = ['list', 'load'].map((op): [string, any] => [op, directPoint(entity, op)])
    .filter(([, point]) => null != point)
  const routes = points.filter(([, point]) => !pointIsGraphql(point))
  const [list, load] = ['list', 'load'].map((op) => routes.find(([name]) => op === name)?.[1])

  const values = routes.map(([op, point]) => {
    const { params, path } = routeOf(point)
    return `let private ${op}: DirectRoute =
    { Path = ${fsString(path)}
      Params = ${pairs(params.map((param) => [param.n, key(param)]), 15)}
      Query = ${pairs(liveQueryExamples(point), 14)} }
`
  })

  // An id that only a write gives, which a GET-only run sends none of.
  const writeOnly = (op: string, ids: string[]) => {
    const missing = liveDirectGetOnly(model, entity, `direct-${op}-${entity.name}`, [...new Set(ids)])
    return fsList(missing.map((miss) => `{ Id = ${fsString(miss.key)}
  Line = ${fsString(liveExcludedLines({ excluded: [miss] })[0])}
  Reason = ${fsString(liveExcludedSummary({ excluded: [miss] }))} }`), 0)
  }

  const graphql = (op: string, point: any) => {
    const variables: any[] = point.gq.vars || []
    return fsCall('directGraphql', [
      fsString(op), 'facts', fsString(liveGetOnlyReason(point) ?? ''), fsString(point.gq.doc),
      pairs(variables.map((one) => [one.name, liveIdKey(entity.name, one.from || one.name)])),
      fsList(variables.filter((one) => String(one.gqltype || '').endsWith('!')).map((one) => fsString(one.name)), 0),
    ])
  }

  const tests = points.map(([op, point]) => {
    if (pointIsGraphql(point)) return graphql(op, point)
    const { params } = routeOf(point)
    if ('list' === op) return fsCall('directList', ['facts', writeOnly(op, params.map(key)), 'list'])

    const given = params.every((param) => null != param.ex)
    const found: any = 0 === params.length || given ? null : liveDirectDiscovery(entity, params, list)
    const ids = given ? [] : null == found ? params.map(key) :
      [...routeOf(list).params, ...params.filter((param) => param.n !== found.param)].map(key)
    const source = 0 < params.length && given ?
      `(Examples ${pairs(params.map((param) => [param.n, param.ex]), 10)})` :
      null == found ? 'Ids' : `(Listed(list, ${fsString(found.param)}, ${fsString(found.field)}))`
    return fsCall('directLoad', ['facts', writeOnly(op, ids), 'load', source])
  })

  File({ name: Entity + 'DirectTest.' + target.ext }, () => Content(`// ${Name} SDK test: the routes of the ${entity.name} entity, by direct calls.

module ${Name}Sdk.Test.${Entity}DirectTest

open ${Name}Sdk

let private facts: DirectFacts =
    { Name = ${fsString(entity.name)}
      Entid = ${fsString(fact(model.main[KIT], 'env').entid[entity.name])}
      Examples = ${pairs(liveExampleIds(entity), 17)} }

${values.map((text) => text + '\n').join('')}let tests =
    suite
        ${fsString(entity.name + ' direct')}
        [ ${indent(tests.join('\n\n'), 10).trim()} ]
`))
})


// An entity that neither lists nor loads has no route to ask directly.
function isAsked(entity: any): boolean {
  return null != entity.op?.list || null != entity.op?.load
}


export {
  TestDirect,
  isAsked,
}
