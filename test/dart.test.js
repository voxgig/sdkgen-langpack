// The dart target's typed models, against the bundled ts target's for the
// same model.

const { test, describe, before, after } = require('node:test')
const { ok, deepStrictEqual } = require('node:assert')

const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')

const { PKG, compile, consumerModel } = require('./stage')


// A list with two routes on different paths and no parameter both require:
// the request shape takes the shallower route's parameters, the type every
// route's.
const COMET = `
main: kit: entity: comet: {
  alias: field: {}
  name: "comet"
  id: { field: "id", name: "id" }
  field: { id: { name: "id", kind: "field", type: "\`$STRING\`", required: true } }
  fields: { "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" } }
  op: {
    list: {
      name: "list"
      points: [ {
        g: { query: [ { k: "query", n: "size", or: "size", r: false, t: "\`$STRING\`" } ] }
        m: "GET", o: "/comet", s: [{ lit: "comet" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      }, {
        g: { query: [ { k: "query", n: "label", or: "label", r: false, t: "\`$STRING\`" } ] }
        m: "GET", o: "/comet/bright", s: [{ lit: "comet" }, { lit: "bright" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}
main: kit: flow: BasicCometFlow: {
  entity: "comet", kind: "basic", name: "BasicCometFlow"
  step: [ { o: "list" } ]
}
`


function fileEnding(files, suffix) {
  const path = Object.keys(files).find((p) => p.endsWith(suffix))
  return null == path ? null : String(files[path])
}


// The members a declaration of the type names, in order.
function members(src, open, member) {
  const start = src.indexOf(open)
  if (start < 0) return null
  const body = src.slice(start + open.length, src.indexOf('\n}', start))
  return [...body.matchAll(member)].map((m) => m[1])
}


describe('sdkgen-langpack: dart', () => {

  let consumer
  let files

  before(async () => {
    consumer = stageConsumer({ recordLog: false })
    await consumer.addPackage(PKG)
    await consumer.add('target', consumer.bundledRef('target', 'ts'))
    compile(consumer)
    files = (await generateInto(consumer, { model: consumerModel(consumer.sdk, COMET) })).files
  })

  after(() => {
    if (null != consumer) consumer.cleanup()
  })


  test('a request type names what the ts target\'s names, in its order', () => {
    const dart = fileEnding(files, 'Types.dart')
    const ts = fileEnding(files, 'Types.ts')
    ok(null != dart && null != ts, 'no typed models generated: ' + Object.keys(files)
      .filter((p) => /Types\.(dart|ts)$/.test(p)).join(', '))

    const expected = members(ts, 'export interface CometListMatch {', /^  (\w+)\??: /gm)
    ok(null != expected && 0 < expected.length, 'ts: no CometListMatch:\n' + ts.slice(0, 600))
    deepStrictEqual(expected, ['size', 'label'], 'ts: CometListMatch is not every route\'s')
    deepStrictEqual(members(dart, 'class CometListMatch {', /^  \S+ (\w+);$/gm), expected,
      'dart: CometListMatch differs from the ts target\'s')
  })
})
