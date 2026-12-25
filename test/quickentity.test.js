// Which entity the root README's quick starts call, and with which operation:
// the entity the generator names in `quick.top.entity`, else the first active
// one.

const { test, describe, before, after } = require('node:test')
const { deepStrictEqual, ok, strictEqual } = require('node:assert')

const { cmp, names, fact, Project, ReadmeTop } = require('@voxgig/sdkgen')
const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')

const { PKG, TARGETS, compile, consumerModel } = require('./stage')


const ROUTES = {
  list: ['GET', false], load: ['GET', true], create: ['POST', false],
  update: ['PUT', true], patch: ['PATCH', true], remove: ['DELETE', true],
}

function entity(name, ops) {
  const op = ([method, one], opname) => `    ${opname}: { name: "${opname}", points: [ {
      g: { params: [${one ? '{ k: "param", n: "id", or: "id", r: true, t: "`$STRING`" }' : ''}] }
      m: "${method}", o: "/${name}${one ? '/{id}' : ''}"
      s: [{ lit: "${name}" }${one ? ', { var: "id" }' : ''}]
      t: { req: "\`reqdata\`", res: "\`body\`" }
    } ] }
`
  return `
main: kit: entity: ${name}: {
  alias: field: {}
  name: "${name}"
  id: { field: "id", name: "id" }
  fields: {
    "id": { h: 'Id', n: "id", r: false, t: "\`$STRING\`" }
    "title": { h: 'Title', n: "title", r: true, t: "\`$STRING\`" }
  }
  op: {
${ops.map((name) => op(ROUTES[name], name)).join('')}  }
}
`
}

// The operations a target's quick start calls, in order, and on which entity.
const CALLS = {
  dart: (code) => [...code.matchAll(/client\.(\w+)\(\)\.(\w+)\(/g)].map((m) => m[1] + '.' + m[2]),
  haskell: (code) => [...code.matchAll(/<- Sdk\.(\w+) sdk VNoval[\s\S]*?Sdk\.e([A-Z]\w+) ent/g)]
    .map((m) => m[1][0].toUpperCase() + m[1].slice(1) + '.' + m[2].toLowerCase()),
  lean: (code) => [...code.matchAll(/← (\w+)\.(\w+) sdk /g)].map((m) => m[1] + '.' + m[2]),
}


describe('sdkgen-langpack: the entity the root README calls', () => {

  let consumer

  before(async () => {
    consumer = stageConsumer({ recordLog: false })
    await consumer.addPackage(PKG)
    compile(consumer)
  })

  after(() => {
    if (null != consumer) consumer.cleanup()
  })

  // The root README from a generator that names `named`, or from one that
  // names no entity.
  async function rootReadme(extra, named) {
    const root = cmp(function Root({ model, ctx$ }) {
      const top = fact(model.main.kit, 'quick').top
      delete top.entity
      if (null != named) top.entity = named
      model.const = { name: model.name }
      names(model.const, model.name)
      names(model, model.name)
      ctx$.model = model
      ctx$.stdrep = {}
      names(ctx$.stdrep, model.Name, 'ProjectName')
      Project({}, () => ReadmeTop({}))
    })
    const model = consumerModel(consumer.sdk, extra)
    return String((await generateInto(consumer, { model, root })).files['README.md'])
  }

  // Each target's block under the quick start headings.
  async function quickStarts(extra, named) {
    const starts = (await rootReadme(extra, named)).split(/^(?=## )/m)
      .filter((part) => part.startsWith('## Quickstart')).join('')
    return Object.fromEntries(TARGETS.map((t) => {
      const code = new RegExp('^```' + t + '\\n([\\s\\S]*?)\\n```$', 'm').exec(starts)
      ok(null != code, t + ': the root README has no quick start')
      return [t, code[1]]
    }))
  }

  const calls = (starts) => Object.fromEntries(TARGETS.map((t) => [t, CALLS[t](starts[t])]))
  const all = (want) => Object.fromEntries(TARGETS.map((t) => [t, want]))
  const OFF = 'main: kit: entity: planet: active: false\n'


  test('the one the generator names, past the first', async () => {
    const extra = entity('acid', ['create']) + entity('base', ['load']) + entity('cell', ['list', 'load'])
    deepStrictEqual(calls(await quickStarts(extra, 'cell')), all(['Cell.list', 'Cell.load']))
    deepStrictEqual(calls(await quickStarts(extra, 'base')), all(['Base.load']))
  })


  for (const op of ['create', 'update', 'patch', 'remove']) {
    test('its ' + op + ', where it neither lists nor loads', async () => {
      const starts = await quickStarts(OFF + entity('acid', [op]), 'acid')
      deepStrictEqual(calls(starts), all(['Acid.' + op]))
      for (const target of TARGETS) {
        strictEqual(/\btitle\b/.test(starts[target]), 'remove' !== op,
          target + ': the member the entity requires:\n' + starts[target])
      }
    })
  }


  test('from a generator that names none, the first active one, and lean the client alone', async () => {
    deepStrictEqual(calls(await quickStarts(OFF + entity('base', ['list', 'load']) + entity('cell', ['list']))),
      { ...all(['Base.list', 'Base.load']), lean: [] })
    deepStrictEqual(calls(await quickStarts(OFF + entity('acid', ['create']) + entity('base', ['list']))),
      all([]))
  })


  for (const [name, extra, named] of [['active entity', OFF, ''],
    ['operation', OFF + entity('acid', []), 'acid']]) {
    test('the client alone, where the API has no ' + name, async () => {
      deepStrictEqual(calls(await quickStarts(extra, named)), all([]))
    })

    test('haskell: no program ends at a binding, where the API has no ' + name, async () => {
      const programs = [...(await rootReadme(extra, named)).matchAll(/^```haskell\n([\s\S]*?)\n```$/gm)]
        .map((m) => m[1])
      ok(1 < programs.length, 'the root README has no haskell program')
      deepStrictEqual(programs.filter((code) => code.split('\n').at(-1).includes(' <- ')), [])
    })
  }
})
