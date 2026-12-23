// What the dart target generates: its typed models, against the bundled ts
// target's for the same model, and its flow tests' remove step.

const { test, describe, before, after } = require('node:test')
const { ok, strictEqual, deepStrictEqual } = require('node:assert')

const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')

const { PKG, CHILD, SHAPES, compile, consumerModel } = require('./stage')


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
    files = (await generateInto(consumer, {
      model: consumerModel(consumer.sdk, COMET + CHILD + SHAPES),
    })).files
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


  // The flow's remove step, from its REMOVE comment to the step after it.
  function removeStep(entity) {
    const src = fileEnding(files, '/' + entity + '/' + entity.charAt(0).toUpperCase() +
      entity.slice(1) + 'Entity_test.dart')
    ok(null != src, 'dart: no entity test for ' + entity)
    const start = src.indexOf('// REMOVE')
    ok(-1 < start, 'dart: the ' + entity + ' flow has no remove step')
    return src.slice(start, src.indexOf('\n\n\n', start))
  }


  test('a checked remove loads the record before and finds it gone after', () => {
    const step = removeStep('moon')
    const load = step.indexOf('equal((await moon_ref01_ent.load(moon_ref01_match_rm0)).data()[\'id\'], ' +
      'moon_ref01_data[\'id\']);')
    const remove = step.indexOf('await moon_ref01_ent.remove(moon_ref01_match_rm0);')
    const after = step.indexOf('ok(true == gone?.notFound,')
    ok(-1 < load && load < remove && remove < after,
      'dart: the moon remove is not loaded before and found gone after:\n' + step)
    ok(step.includes("moon_ref01_match_rm0['planet_id'] = moon_ref01_data['planet_id'] ?? " +
      "setup['idmap']['planet_id'] ?? setup['idmap']['planet01'];"),
      'dart: the moon remove does not take its parent from the record:\n' + step)
    strictEqual((step.match(/if \(!live\) \{/g) || []).length, 2,
      'dart: the moon remove checks outside the offline run:\n' + step)
  })


  test('a remove whose load the match cannot reach is not checked', () => {
    const step = removeStep('star')
    ok(step.includes('.remove(') && !step.includes('.load(') && !step.includes('notFound'),
      'dart: the star remove loads although its only load is an action:\n' + step)
  })
})
