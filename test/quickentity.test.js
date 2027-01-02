// The root README's quick starts call the entity that the generator's
// `quick.top.entity` fact names: its list and load, or else its primary
// operation. Each target's tutorial calls an entity with an operation too.

const { test, describe, before, after } = require('node:test')
const { deepStrictEqual, ok, strictEqual } = require('node:assert')

const { cmp, names, Project, ReadmeTop } = require('@voxgig/sdkgen')
const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')

const { codeBlocks } = require('./examples')
const { ACTS, PKG, TARGETS, compile, consumerModel, docsRoot } = require('./stage')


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
  fsharp: (code) => [...code.matchAll(/client\.(\w+)\(\)\.(\w+)(?=\(| \[)/g)]
    .map((m) => m[1] + '.' + m[2].toLowerCase()),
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

  async function rootReadme(extra) {
    const root = cmp(function Root({ model, ctx$ }) {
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
  async function quickStarts(extra) {
    const starts = (await rootReadme(extra)).split(/^(?=## )/m)
      .filter((part) => part.startsWith('## Quickstart')).join('')
    return Object.fromEntries(TARGETS.map((t) => {
      const code = new RegExp('^```' + t + '\\n([\\s\\S]*?)\\n```$', 'm').exec(starts)
      ok(null != code, t + ': the root README has no quick start')
      return [t, code[1]]
    }))
  }

  // The programs of each target's own README, the tutorial's or a how-to's.
  async function ownPrograms(extra, heading) {
    const { files } = await generateInto(consumer, {
      model: consumerModel(consumer.sdk, extra), root: docsRoot(),
    })
    return Object.fromEntries(TARGETS.map((t) => {
      const part = String(files[t + '/README.md']).split(heading)[1] ?? ''
      return [t, codeBlocks(part.split(/^##+ (?!\d)/m)[0], t).join('\n')]
    }))
  }

  const calls = (starts) => Object.fromEntries(TARGETS.map((t) => [t, CALLS[t](starts[t])]))
  const all = (want) => Object.fromEntries(TARGETS.map((t) => [t, want]))
  const OFF = 'main: kit: entity: planet: active: false\n'


  test('the one the generator names, past the first', async () => {
    const extra = OFF + entity('acid', ['create']) + entity('base', ['load'])
    deepStrictEqual(calls(await quickStarts(extra)), all(['Base.load']))
    deepStrictEqual(calls(await quickStarts(extra + entity('cell', ['list', 'load']))),
      all(['Cell.list', 'Cell.load']))
  })


  for (const op of ['create', 'update', 'patch', 'remove']) {
    test('its ' + op + ', where it neither lists nor loads', async () => {
      const starts = await quickStarts(OFF + entity('acid', [op]))
      deepStrictEqual(calls(starts), all(['Acid.' + op]))
      for (const target of TARGETS) {
        strictEqual(/\btitle\b/.test(starts[target]), 'remove' !== op,
          target + ': the member the entity requires:\n' + starts[target])
      }
    })
  }


  for (const [name, extra] of [['active entity', OFF], ['operation', OFF + entity('acid', [])]]) {
    test('the client alone, where the API has no ' + name, async () => {
      deepStrictEqual(calls(await quickStarts(extra)), all([]))
    })

    test('haskell: no program ends at a binding, where the API has no ' + name, async () => {
      const programs = [...(await rootReadme(extra)).matchAll(/^```haskell\n([\s\S]*?)\n```$/gm)]
        .map((m) => m[1])
      ok(1 < programs.length, 'the root README has no haskell program')
      deepStrictEqual(programs.filter((code) => code.split('\n').at(-1).includes(' <- ')), [])
    })
  }


  for (const [name, extra] of [['no active entity', OFF], ['no operation', OFF + entity('acid', [])],
    ['actions alone', ACTS]]) {
    test('each tutorial ends at the client, where the API has ' + name, async () => {
      const told = await ownPrograms(extra, /^## Tutorial.*$/m)
      deepStrictEqual(calls(told), all([]))
      ok(told.dart.endsWith('\nfinal client = DemoSDK();\n'), told.dart)
      ok(told.fsharp.endsWith('\nlet client = DemoSDK()\n'), told.fsharp)
      ok(told.haskell.endsWith('\n  putStrLn "client ready"\n'), told.haskell)
      ok(told.lean.endsWith('\n    IO.println "client ready"\n  ).run ctx\n'), told.lean)
    })
  }


  test('each tutorial starts at the first entity that a plain call reaches', async () => {
    const told = calls(await ownPrograms(ACTS + entity('zone', ['list', 'load']), /^## Tutorial.*$/m))
    deepStrictEqual(told, { ...all(['Zone.list', 'Zone.load']), lean: ['Zone.list'] })
  })


  // Lean has no raw request, so its README shows none.
  test('a raw request in test mode fills its route, where the API has actions alone', async () => {
    const shown = await ownPrograms(ACTS, '### Use test mode\n')
    ok(shown.dart.includes(`client.direct({
  'path': '/label/{id}/image',
  'method': 'POST',
  'params': {'id': 'example'},
});`), shown.dart)
    ok(shown.fsharp.includes(`let result = client.Direct [
    "path", "/label/{id}/image"
    "method", "POST"
    "params", props [ ("id", "example") ]
]
`), shown.fsharp)
    ok(shown.haskell.includes(`  params <- jo [("id", Str "example")]
  args <- jo [("path", Str "/label/{id}/image"), ("method", Str "POST"), ("params", params)]
  result <- F.direct sdk args`), shown.haskell)
  })
})
