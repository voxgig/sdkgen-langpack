// What the dart target generates: its typed models, against the bundled ts
// target's for the same model, and its flow tests' remove step.

const { test, describe, before, after } = require('node:test')
const { ok, strictEqual, deepStrictEqual } = require('node:assert')

const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')

const { PKG, CHILD, SHAPES, compile, consumerModel, named } = require('./stage')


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


// The capitalised names that Dart source uses bare, outside comments and strings.
function bare(src) {
  const code = src.replace(/\/\/[^\n]*/g, '').replace(/'(?:\\.|[^'\\\n])*'/g, "''")
  return new Set([...code.matchAll(/(?<![.\w$])([A-Z]\w*[a-z]\w*)/g)].map((m) => m[1]))
}


const snake = (Name) => Name.replace(/([a-z0-9])([A-Z])/g, '$1_$2').toLowerCase()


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


  test('the reference names each type of Dart\'s own that a call takes', () => {
    const section = /^### Values a call takes\n([\s\S]*?)^#/m.exec(String(files['dart/REFERENCE.md']))?.[1]
    ok(null != section, 'dart: REFERENCE.md has no such section')
    for (const name of ['`DateTime`', '`Duration`', 'an enum', '`Uri`', '`BigInt`', '`Set`', '`toJson`',
      '`toString`', 'an entity', '`request_body_encode`', '`request_args_invalid`', '`direct()`']) {
      ok(section.includes(name), 'dart: ' + name + ' is not named:\n' + section)
    }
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


  test('an entity named like a part of the SDK takes the place of none', async () => {
    const clientOf = (src) => src.slice(src.indexOf('\nclass DemoSDK {'))
    const accessors = (src) => [...clientOf(src).matchAll(/^ {2}\w+Entity (\w+)\(\[dynamic entopts\]\) \{$/gm)]
      .map((m) => m[1])
    const declared = (src) => [...src.matchAll(/^class (\w+) \{$/gm)].map((m) => m[1])

    const sdk = fileEnding(files, 'DemoSDK.dart')
    const types = fileEnding(files, 'Types.dart')
    const own = [...accessors(sdk), ...accessors(sdk).map((name) => name + 'Entity'), ...declared(types), 'DemoSDK']
    const used = [...bare(clientOf(sdk))].filter((name) => !own.includes(name))
    const exported = [...sdk.matchAll(/^export '[^']+' show ([^;]+);$/gm)]
      .flatMap((m) => m[1].split(', ')).filter((name) => /^[A-Z]/.test(name))
    const typed = [...bare(types)].filter((name) => !own.includes(name))
    ok(['Future', 'Spec', 'String'].every((name) => used.includes(name)) && 2 < exported.length &&
      ['Map', 'String'].every((name) => typed.includes(name)),
      'dart: names used ' + used + '; exported ' + exported + '; typed ' + typed)

    const names = [...new Set([...used, ...exported, ...typed, 'Error', 'File'])]
    const taking = (await generateInto(consumer, {
      model: consumerModel(consumer.sdk, names.map((name) => named(snake(name))).join('')),
    })).files
    const client = fileEnding(taking, 'DemoSDK.dart')
    const given = accessors(client)
    const classes = declared(fileEnding(taking, 'Types.dart'))
    deepStrictEqual(given.filter((name) => used.includes(name)), [])
    deepStrictEqual(classes.filter((name) => [...exported, ...typed].includes(name)), [])
    // A name that nothing uses stays, and a taken one is still to be found.
    for (const name of ['Error', 'File']) {
      ok(given.includes(name) && classes.includes(name), 'dart: ' + name + ' is not kept: ' + given + '; ' + classes)
    }
    for (const name of used) {
      ok(given.includes(name + '_'), 'dart: no accessor ' + name + '_ in ' + given)
    }
    for (const name of [...exported, ...typed]) {
      ok(classes.includes(name + 'Type'), 'dart: no type ' + name + 'Type in ' + classes)
    }

    // The documents and the tests call what the client has.
    const calls = Object.entries(taking).filter(([path]) => path.startsWith('dart/') || !path.includes('/'))
      .flatMap(([, text]) => [...String(text).matchAll(/\b(?:client|testsdk|plainsdk|sdk)\.([A-Z]\w*)\(/g)].map((m) => m[1]))
    ok(names.length < new Set(calls).size + 1, 'dart: the documents and tests call ' + new Set(calls).size + ' accessors')
    deepStrictEqual([...new Set(calls)].filter((name) => !given.includes(name)), [])
  })


  test('a remove whose load the match cannot reach is not checked', () => {
    const step = removeStep('star')
    ok(step.includes('.remove(') && !step.includes('.load(') && !step.includes('notFound'),
      'dart: the star remove loads although its only load is an action:\n' + step)
  })
})
