// Stages a consumer of this pack and compiles its model, for the suite and
// for `sdks.js`, which builds and runs what the same model generates.

const { strictEqual } = require('node:assert')

const Fs = require('node:fs')
const Path = require('node:path')
const { spawnSync } = require('node:child_process')

const { Aontu } = require('aontu')

const { cmp, each, names, fact, Project, Folder, Entity, Readme, ReadmeTop } = require('@voxgig/sdkgen')


const PKG = Path.resolve(__dirname, '..')

// The `.sdk` a consumer project is scaffolded with, and the compiler it runs.
const SCAFFOLD_SDK = Path.join(packageRoot('@voxgig/create-sdkgen'), 'project', 'standard', '.sdk')
const TSC = Path.join(packageRoot('typescript'), 'bin', 'tsc')

function packageRoot(name) {
  return Path.dirname(require.resolve(name + '/package.json', { paths: [PKG] }))
}

// Compile the installed components as the consumer's `npm run generate` does,
// under the scaffold's own tsconfig. The staged packages are links, and
// --preserveSymlinks keeps each where an install would put it; `--build`
// refuses that flag, so `-p` stands in for it.
function compile(consumer) {
  const src = Path.join(consumer.sdk, 'src')
  Fs.copyFileSync(Path.join(SCAFFOLD_SDK, 'src', 'tsconfig.json'), Path.join(src, 'tsconfig.json'))

  const types = Path.join(consumer.sdk, 'node_modules', '@types', 'node')
  if (!Fs.existsSync(types)) {
    Fs.mkdirSync(Path.dirname(types), { recursive: true })
    Fs.symlinkSync(packageRoot('@types/node'), types, 'junction')
  }

  const res = spawnSync(process.execPath, [TSC, '-p', 'src', '--preserveSymlinks'],
    { cwd: consumer.sdk, encoding: 'utf8' })
  if (0 !== res.status) {
    throw new Error('the components do not compile as a scaffolded project compiles them:\n' +
      res.stdout + res.stderr)
  }

  Fs.cpSync(Path.join(src, 'cmp'), Path.join(consumer.sdk, 'dist', 'cmp'), {
    recursive: true,
    filter: (path) => !path.endsWith('.ts') && Path.basename(path) !== 'fragment',
  })
}

// The targets this package provides, read from the manifest rather than
// restated. A target added to the pack without a line here would otherwise
// join with no coverage at all — the silently-absent shape.
const TARGETS = require('../sdkgen-package.json').provides.target


// The API every target is generated from. Small, but carrying the shapes that
// have historically broken generation: a required and an optional field, an
// entity with an id binding, more than one operation, a PATCH beside a PUT
// (apidef keeps it as a sixth operation, `patch`), and a flow (several
// targets' test emitters read one and throw without it).
const API = `
main: kit: info: { title: 'Demo', version: '1.0.0', auth: false }
main: kit: config: headers: { 'content-type': 'application/json' }

main: kit: entity: planet: {
  alias: field: {}
  name: "planet"
  id: { field: "id", name: "id" }
  field: {
    id:     { name: "id",     kind: "field", type: "\`$STRING\`", required: true }
    title:  { name: "title",  kind: "field", type: "\`$STRING\`", required: true }
    radius: { name: "radius", kind: "field", type: "\`$NUMBER\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id",     r: true,  t: "\`$STRING\`" }
    "radius": { h: 'Radius', n: "radius", r: false, t: "\`$NUMBER\`" }
    "title": { h: 'Title', n: "title",  r: true,  t: "\`$STRING\`" }
  }
  op: {
    list: {
      name: "list"
      points: [ {
        g: {}, m: "GET", o: "/planet", s: [{ lit: "planet" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    load: {
      name: "load"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`", ex: "p01" }
        ] }
        m: "GET", o: "/planet/{id}", s: [{ lit: "planet" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    create: {
      name: "create"
      points: [ {
        g: {}, m: "POST", o: "/planet", s: [{ lit: "planet" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    update: {
      name: "update"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`", ex: "p01" }
        ] }
        m: "PUT", o: "/planet/{id}", s: [{ lit: "planet" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    patch: {
      name: "patch"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`", ex: "p01" }
        ] }
        m: "PATCH", o: "/planet/{id}", s: [{ lit: "planet" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}

main: kit: flow: BasicPlanetFlow: {
  entity: "planet", kind: "basic", name: "BasicPlanetFlow"
  step: [
    { o: "list" }
    { o: "load", i: {
        ref: "planet_ref01", srcdatavar: "planet_ref01_data", suffix: "_dt0" } }
  ]
}
`


// The floor lane's apidef reads an ancestor as a bare path, not a typed link.
const TYPED_LINKS = 10 <= parseInt(require('@voxgig/apidef/package.json').version, 10)
const PLANET_PARENT = TYPED_LINKS
  ? '[[{ kind: "param", entity: path($.main.kit.entity.planet) }]]'
  : '[[path($.main.kit.entity.planet)]]'


// A child entity, whose routes name its parent: a load, list or remove of it
// that gives only its own id leaves {planet_id} unfilled, which makeUrl
// refuses. Separate from API, so the documentation tests keep planet as the
// entity each page leads with.
const CHILD = `
main: kit: entity: moon: {
  alias: field: {}
  name: "moon"
  id: { field: "id", name: "id" }
  relations: ancestors: ${PLANET_PARENT}
  field: {
    id:        { name: "id",        kind: "field", type: "\`$STRING\`", required: true }
    planet_id: { name: "planet_id", kind: "field", type: "\`$STRING\`", required: true }
    title:     { name: "title",     kind: "field", type: "\`$STRING\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" }
    "planet_id": { h: 'PlanetId', n: "planet_id", r: true, t: "\`$STRING\`" }
    "title": { h: 'Title', n: "title", r: false, t: "\`$STRING\`" }
  }
  op: {
    create: {
      name: "create"
      points: [ {
        g: { params: [
          { k: "param", n: "planet_id", or: "planet_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "POST", o: "/planet/{planet_id}/moon"
        s: [{ lit: "planet" }, { var: "planet_id" }, { lit: "moon" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    patch: {
      name: "patch"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" }
          { k: "param", n: "planet_id", or: "planet_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "PATCH", o: "/planet/{planet_id}/moon/{id}"
        s: [{ lit: "planet" }, { var: "planet_id" }, { lit: "moon" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    list: {
      name: "list"
      points: [ {
        g: { params: [
          { k: "param", n: "planet_id", or: "planet_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/planet/{planet_id}/moon"
        s: [{ lit: "planet" }, { var: "planet_id" }, { lit: "moon" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    load: {
      name: "load"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" }
          { k: "param", n: "planet_id", or: "planet_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/planet/{planet_id}/moon/{id}"
        s: [{ lit: "planet" }, { var: "planet_id" }, { lit: "moon" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    remove: {
      name: "remove"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" }
          { k: "param", n: "planet_id", or: "planet_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "DELETE", o: "/planet/{planet_id}/moon/{id}"
        s: [{ lit: "planet" }, { var: "planet_id" }, { lit: "moon" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}

main: kit: flow: BasicMoonFlow: {
  entity: "moon", kind: "basic", name: "BasicMoonFlow"
  step: [
    { o: "list", m: { planet_id: "planet01" } }
    { o: "load", m: { id: "moon01", planet_id: "planet01" }, i: {
        ref: "moon_ref01", srcdatavar: "moon_ref01_data", suffix: "_dt0" } }
    { o: "remove", m: { id: "moon01", planet_id: "planet01" }, i: {
        ref: "moon_ref01", srcdatavar: "moon_ref01_data", suffix: "_rm0" } }
  ]
}
`


// Petstore's shapes, which generated suites failed on before a project's CI
// saw them: a list whose two routes are both actions (pet.list), a load whose
// only route is an action (store.load), an update whose route carries no id
// (pet.update), and a remove whose route names its parameter for the entity
// rather than id. The flow is the one apidef writes for such an entity. The
// ring is found by its planet alone, as a settings record is by its user.
const SHAPES = `
main: kit: entity: ring: {
  alias: field: {}
  name: "ring"
  id: { field: "id", name: "id" }
  relations: ancestors: ${PLANET_PARENT}
  field: {
    id:        { name: "id",        kind: "field", type: "\`$STRING\`", required: true }
    planet_id: { name: "planet_id", kind: "field", type: "\`$STRING\`", required: true }
    title:     { name: "title",     kind: "field", type: "\`$STRING\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" }
    "planet_id": { h: 'PlanetId', n: "planet_id", r: true, t: "\`$STRING\`" }
    "title": { h: 'Title', n: "title", r: false, t: "\`$STRING\`" }
  }
  op: {
    load: {
      name: "load"
      points: [ {
        g: { params: [
          { k: "param", n: "planet_id", or: "planet_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/planet/{planet_id}/ring"
        s: [{ lit: "planet" }, { var: "planet_id" }, { lit: "ring" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}
main: kit: flow: BasicRingFlow: {
  entity: "ring", kind: "basic", name: "BasicRingFlow"
  step: [
    { o: "load", m: { id: "ring01" }, i: {
        ref: "ring_ref01", srcdatavar: "ring_ref01_data", suffix: "_dt0" } }
  ]
}

main: kit: entity: star: {
  alias: field: {}
  name: "star"
  id: { field: "id", name: "id" }
  field: {
    id:    { name: "id",    kind: "field", type: "\`$STRING\`", required: true }
    title: { name: "title", kind: "field", type: "\`$STRING\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" }
    "title": { h: 'Title', n: "title", r: false, t: "\`$STRING\`" }
  }
  op: {
    create: {
      name: "create"
      points: [ {
        g: {}, m: "POST", o: "/star", s: [{ lit: "star" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    list: {
      name: "list"
      points: [ {
        g: { query: [
          { k: "query", n: "size", or: "size", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/star/bySize", q: { "$action": "by_size", exist: ["size"] }
        s: [{ lit: "star" }, { lit: "bySize" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      }, {
        g: { query: [
          { k: "query", n: "label", or: "label", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/star/byLabel", q: { "$action": "by_label", exist: ["label"] }
        s: [{ lit: "star" }, { lit: "byLabel" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    load: {
      name: "load"
      points: [ {
        g: {}, m: "GET", o: "/star/brightest", q: { "$action": "brightest" }
        s: [{ lit: "star" }, { lit: "brightest" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    update: {
      name: "update"
      points: [ {
        g: {}, m: "PUT", o: "/star", s: [{ lit: "star" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    remove: {
      name: "remove"
      points: [ {
        g: { params: [
          { k: "param", n: "star_id", or: "star_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "DELETE", o: "/star/{star_id}", s: [{ lit: "star" }, { var: "star_id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}

main: kit: flow: BasicStarFlow: {
  entity: "star", kind: "basic", name: "BasicStarFlow"
  step: [
    { o: "create", i: { ref: "star_ref01" } }
    { o: "list", v: [{ apply: "ItemExists", def: { ref: "star_ref01" } }] }
    { o: "update", i: { ref: "star_ref01", srcdatavar: "star_ref01_data", suffix: "_up0",
        textfield: "title" }, s: [{ apply: "TextFieldMark", def: { mark: "Mark01-star_ref01" } }] }
    { o: "load", i: { ref: "star_ref01", srcdatavar: "star_ref01_data", suffix: "_dt0" },
        v: [{ apply: "TextFieldMark", def: { mark: "Mark01-star_ref01" } }] }
    { o: "remove", m: { star_id: "star01" }, i: { ref: "star_ref01", suffix: "_rm0" } }
    { o: "list", i: { suffix: "_rt0" }, v: [{ apply: "ItemNotExists", def: { ref: "star_ref01" } }] }
  ]
}
`


// An entity that is updated and never created, whose routes name its id after
// it: the update of its flow has to give that parameter, as the load does.
const OWNID = `
main: kit: entity: nova: {
  alias: field: {}
  name: "nova"
  id: { field: "id", name: "id" }
  field: {
    id:    { name: "id",    kind: "field", type: "\`$STRING\`", required: true }
    title: { name: "title", kind: "field", type: "\`$STRING\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" }
    "title": { h: 'Title', n: "title", r: false, t: "\`$STRING\`" }
  }
  op: {
    load: {
      name: "load"
      points: [ {
        g: { params: [
          { k: "param", n: "nova_id", or: "nova_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/nova/{nova_id}", s: [{ lit: "nova" }, { var: "nova_id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    update: {
      name: "update"
      points: [ {
        g: { params: [
          { k: "param", n: "nova_id", or: "nova_id", r: true, t: "\`$STRING\`" }
        ] }
        m: "PUT", o: "/nova/{nova_id}", s: [{ lit: "nova" }, { var: "nova_id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}

main: kit: flow: BasicNovaFlow: {
  entity: "nova", kind: "basic", name: "BasicNovaFlow"
  step: [
    { o: "update", m: { nova_id: "nova01" }, i: { ref: "nova_ref01",
        srcdatavar: "nova_ref01_data", suffix: "_up0", textfield: "title" }
        s: [{ apply: "TextFieldMark", def: { mark: "Mark01-nova_ref01" } }] }
    { o: "load", m: { nova_id: "nova01" }, i: { ref: "nova_ref01",
        srcdatavar: "nova_ref01_data", suffix: "_dt0" }
        v: [{ apply: "TextFieldMark", def: { mark: "Mark01-nova_ref01" } }] }
  ]
}
`


// An entity of that name, which is listed and loaded.
function named(name) {
  const Name = name.split('_').map((word) => word[0].toUpperCase() + word.slice(1)).join('')
  return `
main: kit: entity: ${name}: {
  alias: field: {}
  name: "${name}"
  id: { field: "id", name: "id" }
  field: {
    id:    { name: "id",    kind: "field", type: "\`$STRING\`", required: true }
    title: { name: "title", kind: "field", type: "\`$STRING\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" }
    "title": { h: 'Title', n: "title", r: false, t: "\`$STRING\`" }
  }
  op: {
    list: {
      name: "list"
      points: [ {
        g: {}, m: "GET", o: "/${name}", s: [{ lit: "${name}" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    load: {
      name: "load"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/${name}/{id}", s: [{ lit: "${name}" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}
main: kit: flow: Basic${Name}Flow: {
  entity: "${name}", kind: "basic", name: "Basic${Name}Flow"
  step: [
    { o: "list" }
    { o: "load", i: { ref: "${name}_ref01", srcdatavar: "${name}_ref01_data", suffix: "_dt0" } }
  ]
}
`
}


// Entities named like a part of a client, or like a type or a word of a
// language here, whose SDK did not compile.
const TAKEN = ['config', 'direct', 'exception', 'function', 'future', 'graphql', 'list', 'map',
  'prepare', 'prop', 'result', 'sort', 'spec', 'string', 'type', 'utility'].map(named).join('')


// An update whose second route sends a raw body the model marks binary, so
// a clean sweep has an operation to send bytes through. A call reaches it only
// by giving the header it requires, as it stands beside a plain route.
const BINARY = `
main: kit: entity: scan: {
  alias: field: {}
  name: "scan"
  id: { field: "id", name: "id" }
  field: {
    id:    { name: "id",    kind: "field", type: "\`$STRING\`", required: true }
    label: { name: "label", kind: "field", type: "\`$STRING\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$STRING\`" }
    "label": { h: 'Label', n: "label", r: false, t: "\`$STRING\`" }
  }
  op: {
    load: {
      name: "load"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" }
        ] }
        m: "GET", o: "/scan/{id}", s: [{ lit: "scan" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    update: {
      name: "update"
      points: [
        {
          g: { params: [
            { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" }
          ] }
          m: "PUT", o: "/scan/{id}", s: [{ lit: "scan" }, { var: "id" }]
          t: { req: "\`reqdata\`", res: "\`body\`" }
        }
        {
          g: {
            params: [ { k: "param", n: "id", or: "id", r: true, t: "\`$STRING\`" } ]
            header: [ { k: "header", n: "if_match", or: "If-Match", r: true, t: "\`$STRING\`" } ]
          }
          m: "PUT", o: "/scan/{id}/image", s: [{ lit: "scan" }, { var: "id" }, { lit: "image" }]
          q: { "$action": "image", exist: ["id", "if_match"] }
          rb: { kind: 'raw', media: 'image/png', binary: true }
          t: { req: "\`reqdata\`", res: "\`body\`" }
        }
      ]
    }
  }
}

main: kit: flow: BasicScanFlow: {
  entity: "scan", kind: "basic", name: "BasicScanFlow"
  step: [
    { o: "load", i: { ref: "scan_ref01", srcdatavar: "scan_ref01_data", suffix: "_dt0" } }
  ]
}
`


// The entities every model has are left out of an SDK with this beside its own.
const ALONE = [API, CHILD, SHAPES, OWNID, BINARY]
  .flatMap((src) => [...src.matchAll(/^main: kit: entity: (\w+): \{$/gm)])
  .map((m) => 'main: kit: entity: ' + m[1] + ': active: false\n').join('')


// An entity of a GraphQL schema with an operation of each kind, as apidef
// writes one: a create and an update that take an input object, and a list in
// pages.
const GRAPHQL = (() => {
  const RECORD = '{ ...TierFields }'
  const FRAGMENT = ' fragment TierFields on Tier { archivedAt displayName id position }'
  const op = (name, field, args, input, picked, more = '') => {
    const vars = [...args.map(([n, type]) => [n, n, type]), ...('' === input ? [] : [['input', '', input]])]
    const optype = ['list', 'load'].includes(name) ? 'query' : 'mutation'
    const doc = optype + ' Tier(' + vars.map(([n, , type]) => '$' + n + ': ' + type).join(', ') + ') { ' +
      field + '(' + vars.map(([n]) => n + ': $' + n).join(', ') + ') ' + picked + ' }' +
      (picked.includes(RECORD) ? FRAGMENT : '')
    const at = /\{ (\w+) \{ \.\.\./.exec(picked)
    return `
    ${name}: { name: "${name}", points: [ {
      cr: "unspecified"${more}
      g: { params: [${args.map(([n, type]) => `{ k: "param", n: "${n}", or: "${n}", r: ${type.endsWith('!')}, ` +
      `t: "\`${'Int' === type ? '$INTEGER' : '$STRING'}\`" }`).join(', ')}] }
      gq: {
        doc: ${JSON.stringify(doc)}, field: "${field}", optype: "${optype}"
        vars: [${vars.map(([n, from, type]) => `{ name: "${n}", from: "${from}", gqltype: "${type}" }`).join(', ')}]${
      'list' === name ? `
        page: { cursor: "pageInfo.endCursor", more: "pageInfo.hasNextPage", nodes: "nodes", style: "relay" }` : ''}
      }
      k: "graphql", m: "POST", o: "${field}"${args.some(([n]) => 'id' === n) ? ', q: { exist: ["id"] }' : ''}
      t: { req: "\`reqdata\`", res: "\`body.data.${field}${null == at ? '' : '.' + at[1]}\`" }
    } ] }`
  }
  const field = (n, type, r, ...ops) =>
    `"${n}": { h: "${n}", n: "${n}", r: ${r}, t: "\`${type}\`"${0 === ops.length ? '' : ', op: { ' +
      ops.map((name) => `${name}: { req: false, type: "\`${type}\`" }`).join(', ') + ' }'} }`
  const held = 'ref: "tier_ref01", srcdatavar: "tier_ref01_data"'
  const mark = '[ { apply: "TextFieldMark", def: { mark: "Mark01-tier_ref01" } } ]'
  return `
main: kit: entity: tier: {
  alias: field: {}
  name: "tier"
  id: { field: "id", name: "id" }
  fields: {
    ${field('archivedAt', '$ANY', false)}
    ${field('displayName', '$STRING', true, 'create', 'update')}
    ${field('id', '$STRING', true, 'create')}
    ${field('position', '$NUMBER', true, 'create', 'update')}
  }
  op: {${op('create', 'tierCreate', [], 'TierCreateInput!', '{ tier ' + RECORD + ' success }',
    ', bf: ["displayName", "id", "position"], br: ["displayName"]')}${
    op('list', 'tiers', [['after', 'String'], ['first', 'Int']], '',
      '{ nodes ' + RECORD + ' pageInfo { endCursor hasNextPage } }')}${
    op('load', 'tier', [['id', 'String!']], '', RECORD)}${
    op('remove', 'tierDelete', [['id', 'String!']], '', '{ entityId success }')}${
    op('update', 'tierUpdate', [['id', 'String!']], 'TierUpdateInput!', '{ tier ' + RECORD + ' success }',
      ', bf: ["displayName", "position"], br: false')}
  }
}

main: kit: flow: BasicTierFlow: {
  entity: "tier", kind: "basic", name: "BasicTierFlow"
  step: [
    { o: "create", i: { ref: "tier_ref01" } }
    { o: "list", v: [ { apply: "ItemExists", def: { ref: "tier_ref01" } } ] }
    { o: "update", i: { ${held}, suffix: "_up0", textfield: "displayName" }, s: ${mark} }
    { o: "load", i: { ${held}, suffix: "_dt0" }, m: { id: "tier01" }, v: ${mark} }
    { o: "remove", i: { ref: "tier_ref01", suffix: "_rm0" }, m: { id: "tier01" } }
    { o: "list", i: { suffix: "_rt0" }, v: [ { apply: "ItemNotExists", def: { ref: "tier_ref01" } } ] }
  ]
}

` + ALONE
})()


// An entity whose id is a number, as many APIs number their records, and whose
// list takes arguments under names that no language here can write as they are.
const NUMBERED = `
main: kit: entity: comet: {
  alias: field: {}
  name: "comet"
  id: { field: "id", name: "id" }
  field: {
    id:    { name: "id",    kind: "field", type: "\`$INTEGER\`", required: true }
    title: { name: "title", kind: "field", type: "\`$STRING\`" }
  }
  fields: {
    "id": { h: 'Id', n: "id", r: true, t: "\`$INTEGER\`" }
    "title": { h: 'Title', n: "title", r: false, t: "\`$STRING\`" }
  }
  op: {
    list: {
      name: "list"
      points: [ {
        g: {
          query: [
            { k: "query", n: "page[size]", or: "page[size]", r: false, t: "\`$INTEGER\`" }
            { k: "query", n: "page_size", or: "page_size", r: false, t: "\`$INTEGER\`" }
            { k: "query", n: "$filter", or: "$filter", r: false, t: "\`$STRING\`" }
            { k: "query", n: "for", or: "for", r: false, t: "\`$STRING\`" }
          ]
          header: [
            { k: "header", n: "X-Request-Id", or: "X-Request-Id", r: false, t: "\`$STRING\`" }
          ]
        }
        m: "GET", o: "/comet", s: [{ lit: "comet" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    load: {
      name: "load"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$INTEGER\`" }
        ] }
        m: "GET", o: "/comet/{id}", s: [{ lit: "comet" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
    update: {
      name: "update"
      points: [ {
        g: { params: [
          { k: "param", n: "id", or: "id", r: true, t: "\`$INTEGER\`" }
        ] }
        m: "PUT", o: "/comet/{id}", s: [{ lit: "comet" }, { var: "id" }]
        t: { req: "\`reqdata\`", res: "\`body\`" }
      } ]
    }
  }
}

main: kit: flow: BasicCometFlow: {
  entity: "comet", kind: "basic", name: "BasicCometFlow"
  step: [
    { o: "list" }
    { o: "update", i: { ref: "comet_ref01", srcdatavar: "comet_ref01_data", suffix: "_up0",
        textfield: "title" }, s: [{ apply: "TextFieldMark", def: { mark: "Mark01-comet_ref01" } }] }
    { o: "load", i: { ref: "comet_ref01", srcdatavar: "comet_ref01_data", suffix: "_dt0" },
        v: [{ apply: "TextFieldMark", def: { mark: "Mark01-comet_ref01" } }] }
  ]
}
`


const needed = (k, n, type = 'STRING') => ({ k, n, or: n, r: true, t: '`$' + type + '`' })

// An endpoint with the arguments it requires, an action where it is given one's name.
function endpoint(route, action, args = [], more = {}) {
  const [m, o] = route.split(' ')
  const placed = (k) => args.filter((arg) => k === arg.k)
  return {
    g: { params: placed('param'), query: placed('query'), header: placed('header') }, m, o,
    s: o.split('/').filter((part) => '' !== part)
      .map((part) => part.startsWith('{') ? { var: part.slice(1, -1) } : { lit: part }),
    q: { ...('' === action ? {} : { $action: action }), exist: args.map((arg) => arg.n) },
    t: { req: '`reqdata`', res: '`body`' },
    ...more,
  }
}


// Entities of these endpoints by operation, each with a title and an id. The id
// is a text named `id`, no field is required or added, the flow has no step and
// none moves a file, where `own` says no other. An `id` of null leaves an entity
// without fields.
function entitiesOf(entities, own = {}) {
  const field = (n, type = 'STRING', r = false) => ({ h: n, n, r, t: '`$' + type + '`' })
  return Object.entries(entities).map(([name, ops]) => {
    const { type, id = 'id', required = [], fields = {}, step = [], files } = own[name] || {}
    const flow = (kind, step) => {
      const called = [kind, name, 'flow'].join('_').replace(/(^|_)(.)/g, (_m, _u, c) => c.toUpperCase())
      return `main: kit: flow: ${called}: ${JSON.stringify({ entity: name, kind, name: called, step })}\n`
    }
    const types = null == id ? {} : { [id]: type, title: undefined, ...fields }
    return `
main: kit: entity: ${name}: ${JSON.stringify({
      alias: { field: {} }, name, ...(null == id ? {} : { id: { field: id, name: 'id' } }),
      fields: Object.fromEntries(Object.entries(types).map(([n, t]) => [n, field(n, t, required.includes(n))])),
      op: Object.fromEntries(Object.entries(ops).map(([op, points]) => [op, { name: op, points }])),
    })}
` + flow('basic', step) + (null == files ? '' : flow('file', files))
  }).join('')
}


const BYTES = { rb: { kind: 'raw', media: 'image/png', binary: true } }

// An API shaped as Petstore's. Every list and load needs an argument, and none
// an `id` alone: `pet` lists through an action and loads by a number beneath
// its shop, and `pet_owner` loads by a `username`.
const ARGUED = entitiesOf({
  pet: {
    create: [
      endpoint('POST /pet/{id}/uploadImage', 'upload_image', [needed('param', 'id', 'INTEGER')], BYTES),
      endpoint('POST /pet', ''),
    ],
    list: [endpoint('GET /pet/findByStatus', 'find_by_status', [needed('query', 'status')])],
    load: [endpoint('GET /shop/{shop_id}/pet/{id}', '', [needed('param', 'shop_id'), needed('param', 'id', 'INTEGER')])],
  },
  pet_owner: { load: [endpoint('GET /owner/{username}', '', [needed('param', 'username')])] },
}, { pet: { type: 'INTEGER' } }) + ALONE


// An API of actions alone, which no call without one reaches.
const ACTS = entitiesOf({
  depot: { load: [endpoint('GET /depot/inventory', 'inventory')] },
  label: { create: [endpoint('POST /label/{id}/image', 'image', [needed('param', 'id')], BYTES)] },
  parcel: {
    list: [endpoint('GET /parcel/track', 'track', [needed('query', 'code'), needed('header', 'X-Area')])],
    remove: [endpoint('DELETE /parcel/{id}/hold', 'release', [needed('param', 'id')])],
  },
}) + ALONE


// Shapes that real definitions declare, one to an entity: an action alone, a
// record made and then read as a page, a create that only an action reaches, a
// text body beside a read, creates that a call's fields choose between, one with
// a file in a form, a file read at a route of no record, or of more than its id,
// writes that answer text, a raw body with such an answer or a record's, a path
// parameter named as a secret beside fields that differ in case alone, a load at
// the API's root, and an upload that needs a header or a query argument.
const DECLARED = (() => {
  const JSON_ANSWER = { rs: { kind: 'json', media: 'application/json' } }
  const TEXT_ANSWER = { rs: { kind: 'raw', media: 'text/plain' } }
  const TEXT_BODY = { rb: { kind: 'raw', media: 'text/plain', binary: true } }
  const bytes = (media) => ({ rs: { kind: 'raw', media, binary: true } })
  const encoded = (kind, media, names) =>
    ({ rb: { kind, media, fields: [{ name: 'title' }, ...names.map((name) => ({ name, binary: true }))] } })
  const form = (...names) => encoded('multipart', 'multipart/form-data', names)
  const post = (...names) => encoded('form', 'application/x-www-form-urlencoded', names)
  const SCAN = { rb: { kind: 'multipart', media: 'multipart/form-data', fields: [
    { name: 'title' }, { name: 'scan', binary: true, media: 'image/png' },
  ] } }

  // An endpoint that requires each parameter of its path, and what `more` names.
  const at = (route, more = {}, sides = JSON_ANSWER) => {
    const made = endpoint(route, more.action || '', [
      ...[...route.matchAll(/\{(\w+)\}/g)].map((m) => needed('param', m[1])),
      ...(more.header ? [needed('header', more.header)] : []),
      ...(more.query ? [needed('query', more.query)] : []),
    ], sides)
    made.q.exist = [...made.q.exist, ...(more.asks || [])].sort()
    return made
  }

  const entities = {
    abode_history: { load: [at('GET /abode/{id}/history', { action: 'history' })] },
    about_page: {
      create: [at('POST /about_page/import', { action: 'import' }, form('page')), at('POST /about_page')],
      load: [at('GET /about_page/{id}', {}, { rs: { kind: 'raw', media: 'text/html' } })],
    },
    absence: {
      create: [at('POST /absence/{id}/approve', { action: 'approve' })],
      list: [at('GET /absence')],
      load: [at('GET /absence/{id}')],
      patch: [at('PATCH /absence/{id}')],
      remove: [at('DELETE /absence/{id}')],
    },
    access_note: {
      create: [at('POST /access_note')],
      list: [at('GET /access_note')],
      load: [at('GET /access_note/{id}', {}, TEXT_BODY)],
      remove: [at('DELETE /access_note/{id}', {}, TEXT_BODY)],
    },
    batch: { create: [at('POST /template/{template_id}/batch', { asks: ['rows'] }), at('POST /batch')] },
    bridge: { create: [at('POST /bridge')], load: [at('GET /bridge/download', {}, bytes('application/zip'))] },
    cipher: {
      create: [at('POST /cipher', {}, TEXT_ANSWER)],
      load: [at('GET /cipher/key', {}, TEXT_ANSWER)],
      update: [at('PUT /cipher/{id}', {}, TEXT_ANSWER)],
      remove: [at('DELETE /cipher/{id}', {}, TEXT_ANSWER)],
    },
    deed: {
      create: [
        at('POST /deed', {}, TEXT_ANSWER),
        at('POST /deed/scan', { action: 'scan' }, { ...SCAN, ...TEXT_ANSWER }),
      ],
      load: [at('GET /deed/{id}')],
    },
    flag: {
      create: [at('POST /project/{project_key}/flag')],
      load: [at('GET /project/{project_key}/flag/{id}')],
    },
    health: { load: [at('GET /')] },
    letter: { create: [at('POST /sender/{sender_id}/letter', {}, post()), at('POST /letter', {}, post('photo'))] },
    member: {
      create: [at('POST /project/{project_id}/member', { asks: ['user_id'] }), at('POST /user/{user_id}/member')],
    },
    poster: { load: [at('GET /poster/{id}/render/{format}', {}, bytes('image/png')), at('GET /poster/{id}')] },
    receipt: {
      create: [
        at('POST /receipt', { header: 'apikey', query: 'part' },
          { rb: { ...SCAN.rb, fields: [...SCAN.rb.fields, { name: 'Page/Plan file', binary: true }] } }),
        at('POST /receipt/check', { action: 'check', header: 'apikey', query: 'folder' }, SCAN),
      ],
      load: [
        at('GET /receipt/{id}/scan', { action: 'scan', header: 'apikey' }, bytes('image/png')),
        at('GET /receipt/{id}', { header: 'apikey' }),
      ],
      update: [at('PUT /receipt', { header: 'apikey', query: 'part' }, SCAN)],
      remove: [at('DELETE /receipt/{id}', { header: 'apikey' })],
    },
    seal: { create: [at('POST /vault/{vault_id}/seal', {}, { ...TEXT_BODY, ...TEXT_ANSWER })] },
    ticket: {
      create: [at('POST /ticket', { query: 'callback' },
        { rb: { kind: 'raw', media: 'application/jwt', binary: true }, ...JSON_ANSWER })],
    },
  }

  const read = (via, action, content, more = {}) => [{ via, action, dir: 'get', content, ...more }]
  const sent = (action, seed) => [{ via: 'field', action, field: 'scan', dir: 'put', content: 'bytes', size: 512, seed }]
  const own = {
    about_page: { files: [
      { o: 'create', i: { ref: 'about_page_ref01' } },
      {
        o: 'load', i: { ref: 'about_page_ref01', suffix: '_tf0' }, m: { id: 'about_page01' },
        f: read('body', '', 'text'),
      },
    ] },
    batch: { fields: { rows: 'ARRAY', template_id: 'STRING' } },
    bridge: { files: [
      { o: 'create', i: { ref: 'bridge_ref01' } },
      { o: 'create', i: { ref: 'bridge_ref01', suffix: '_tf0' } },
      { o: 'load', i: { ref: 'bridge_ref01', suffix: '_tf1' }, f: read('slot', '', 'bytes') },
    ] },
    flag: { fields: { project_key: 'STRING', Label: 'STRING', label: 'STRING' } },
    letter: { fields: { sender_id: 'STRING' } },
    member: { fields: { project_id: 'STRING', user_id: 'STRING' } },
    poster: { files: [
      { o: 'load', i: { ref: 'poster_ref01', suffix: '_tf0' }, m: { id: 'poster01' }, f: read('slot', '', 'bytes') },
    ] },
    receipt: { fields: { folder: 'STRING' }, files: [
      { o: 'create', i: { ref: 'receipt_ref01' }, f: sent('', 1) },
      {
        o: 'load', i: { ref: 'receipt_ref01', suffix: '_tf0' }, m: { id: 'receipt01' },
        f: read('slot', 'scan', 'bytes', { size: 512, seed: 1 }),
      },
      { o: 'update', i: { ref: 'receipt_ref01', suffix: '_tf1' }, f: sent('', 2) },
      { o: 'create', i: { ref: 'receipt_ref01', suffix: '_tf2' }, f: sent('check', 3) },
      { o: 'remove', i: { ref: 'receipt_ref01', suffix: '_rm0' }, m: { id: 'receipt01' } },
    ] },
    seal: { fields: { weight: 'INTEGER' } },
    ticket: { fields: { expires: 'INTEGER' } },
  }
  return entitiesOf(entities, Object.fromEntries(Object.keys(entities)
    .map((name) => [name, { required: ['id'], ...own[name] }]))) + ALONE
})()


// sdkgen's API that serves and takes files: the one plain load without an
// argument answers a file, a file goes up and a text comes back, another file is
// kept below two parents, a record's file is all that can be loaded of it, an
// export names no record, and a file that one operation makes another replaces.
const FILED = (() => {
  const JSON_ANSWER = { rs: { kind: 'json', media: 'application/json' } }
  const FILE = { kind: 'raw', media: 'application/octet-stream', binary: true }
  const TEXT = { kind: 'raw', media: 'text/plain' }
  const NAMED = { assetId: 'id', boxId: 'box_id', crateId: 'id', paperId: 'id', roomId: 'room_id', stampId: 'id' }

  // An endpoint whose path names its parameters as the API does.
  const at = (route, sides = JSON_ANSWER, action = '') => {
    const named = [...route.matchAll(/\{(\w+)\}/g)].map((m) => m[1])
      .sort((a, b) => NAMED[a].localeCompare(NAMED[b]))
    const param = Object.fromEntries(named.map((name) => [name, NAMED[name]]))
    return endpoint(route.replace(/\{(\w+)\}/g, (_m, name) => '{' + NAMED[name] + '}'), action,
      named.map((name) => ({ ...needed('param', NAMED[name]), or: name })),
      { o: route.split(' ')[1], ...(0 === named.length ? {} : { r: { param } }), ...sides })
  }

  const entities = {
    asset: {
      create: [at('POST /assets', { ...JSON_ANSWER, bf: ['id', 'title'] })],
      list: [at('GET /assets')],
      load: [at('GET /assets/{assetId}'), at('GET /assets/summary', { rs: TEXT }, 'summary')],
    },
    crate: { list: [at('GET /crates')], load: [at('GET /crates/{crateId}/label', { rs: FILE }, 'label')] },
    paper: {
      list: [at('GET /rooms/{roomId}/boxes/{boxId}/papers')],
      load: [
        at('GET /rooms/{roomId}/boxes/{boxId}/papers/{paperId}'),
        at('GET /rooms/{roomId}/boxes/{boxId}/papers/{paperId}/content', { rs: FILE }, 'content'),
      ],
    },
    report: {
      create: [at('POST /report', { rb: FILE })],
      load: [at('GET /report', { rs: FILE })],
      update: [at('PUT /report', { rb: TEXT })],
    },
    scroll: {
      create: [at('POST /scrolls', { ...JSON_ANSWER, bf: ['id', 'title'] })],
      list: [at('GET /scrolls')],
      load: [at('GET /scrolls/export', { rs: FILE }, 'export')],
    },
    stamp: {
      create: [at('POST /stamps', { rb: FILE, ...JSON_ANSWER })],
      load: [at('GET /stamps/{stampId}', { rs: FILE })],
      update: [at('PUT /stamps/{stampId}', { rb: FILE, ...JSON_ANSWER })],
    },
  }

  const marked = (name) => [{ apply: 'TextFieldMark', def: { mark: 'Mark01-' + name + '_ref01' } }]
  const create = (name, more = {}) => ({ o: 'create', i: { ref: name + '_ref01' }, ...more })
  const list = (name, more = {}) =>
    ({ o: 'list', v: [{ apply: 'ItemExists', def: { ref: name + '_ref01' } }], ...more })
  const held = (o, name, suffix, more) =>
    ({ o, i: { ref: name + '_ref01', srcdatavar: name + '_ref01_data', suffix }, ...more })
  const moved = (o, name, suffix, f, m) =>
    ({ o, i: { ref: name + '_ref01', ...('' === suffix ? {} : { suffix }) }, ...(null == m ? {} : { m }), f: [f] })
  const got = (action, more = {}) => ({ via: 'slot', action, dir: 'get', content: 'bytes', ...more })
  const put = (seed) => ({ via: 'slot', action: '', dir: 'put', content: 'bytes', size: 512, seed })

  const BOXED = { box_id: 'box01', room_id: 'room01' }
  const PAPER = { ...BOXED, id: 'paper01' }
  const STAMP = { id: 'stamp01' }
  const off = { a: false }

  return entitiesOf(entities, {
    asset: {
      step: [create('asset'), list('asset'), held('load', 'asset', '_dt0', { m: { id: 'asset01' }, v: marked('asset') })],
      files: [create('asset'), moved('load', 'asset', '_tf0', { via: 'body', action: 'summary', dir: 'get', content: 'text' })],
    },
    crate: {
      step: [list('crate'), held('load', 'crate', '_dt0', { ...off, m: { id: 'crate01' }, v: marked('crate') })],
      files: [moved('load', 'crate', '_tf0', got('label'), { id: 'crate01' })],
    },
    paper: {
      step: [list('paper', { m: BOXED }), held('load', 'paper', '_dt0', { m: PAPER, v: marked('paper') })],
      files: [moved('load', 'paper', '_tf0', got('content'), PAPER)],
    },
    report: {
      id: null,
      step: [
        create('report', off), held('update', 'report', '_up0', { ...off, s: marked('report') }),
        held('load', 'report', '_dt0', off),
      ],
      files: [
        moved('create', 'report', '', put(1)), moved('load', 'report', '_tf0', got('', { size: 512, seed: 1 })),
        moved('update', 'report', '_tf1', { via: 'body', action: '', dir: 'put', content: 'text', size: 192, seed: 2 }),
      ],
    },
    scroll: {
      step: [create('scroll'), list('scroll'), held('load', 'scroll', '_dt0', { ...off, v: marked('scroll') })],
      files: [create('scroll'), moved('load', 'scroll', '_tf0', got('export'))],
    },
    stamp: {
      step: [
        create('stamp', off), {
          o: 'update', i: { ref: 'stamp_ref01', srcdatavar: 'stamp_ref01_data', suffix: '_up0', textfield: 'title' },
          ...off, s: marked('stamp'),
        },
        held('load', 'stamp', '_dt0', { ...off, m: STAMP }),
      ],
      files: [
        moved('create', 'stamp', '', put(1)), moved('load', 'stamp', '_tf0', got('', { size: 512, seed: 1 }), STAMP),
        moved('update', 'stamp', '_tf1', put(2), STAMP),
        moved('load', 'stamp', '_tf2', got('', { size: 512, seed: 2 }), STAMP),
      ],
    },
  }) + ALONE
})()


// Records kept under another name than `id`, whose routes have one more for it,
// and operations of two endpoints where one asks for more: a call that gives
// what both need goes to that one.
const BOX = [{ ...needed('param', 'id'), or: 'boxId' }]
const BOXED = { o: '/box/{boxId}', r: { param: { boxId: 'id' } } }
const KEYED = entitiesOf({
  box: {
    create: [endpoint('POST /box', '', [], { bf: ['_id', 'title'] })],
    list: [endpoint('GET /box', '')],
    load: [endpoint('GET /box/{id}', '', BOX, BOXED)],
    remove: [endpoint('DELETE /box/{id}', '', BOX, BOXED)],
    update: [endpoint('PUT /box/{id}', '', BOX, { ...BOXED, bf: ['_id', 'title'] })],
  },
  stock: {
    load: [
      endpoint('GET /stock/{id}', '', [needed('param', 'id')]),
      endpoint('GET /audit', '', [needed('query', 'sku'), needed('query', 'at')]),
    ],
    remove: [
      endpoint('DELETE /stock/{id}', '', [needed('param', 'id')]),
      endpoint('DELETE /stray', '', [needed('query', 'id'), needed('query', 'reason')]),
    ],
    update: [
      endpoint('PUT /stock/{id}', '', [needed('param', 'id')], { bf: ['title'] }),
      endpoint('PUT /audit', '', [needed('query', 'sku'), needed('query', 'at')], { bf: ['title'] }),
    ],
  },
}, {
  box: {
    id: '_id',
    step: [
      { o: 'create', i: { ref: 'box_ref01' } },
      { o: 'list', v: [{ apply: 'ItemExists', def: { ref: 'box_ref01' } }] },
      {
        o: 'update', i: { ref: 'box_ref01', srcdatavar: 'box_ref01_data', suffix: '_up0', textfield: 'title' },
        s: [{ apply: 'TextFieldMark', def: { mark: 'Mark01-box_ref01' } }],
      },
      {
        o: 'load', m: { id: 'box01' }, i: { ref: 'box_ref01', srcdatavar: 'box_ref01_data', suffix: '_dt0' },
        v: [{ apply: 'TextFieldMark', def: { mark: 'Mark01-box_ref01' } }],
      },
      { o: 'remove', m: { id: 'box01' }, i: { ref: 'box_ref01', suffix: '_rm0' } },
      { o: 'list', i: { suffix: '_rt0' }, v: [{ apply: 'ItemNotExists', def: { ref: 'box_ref01' } }] },
    ],
  },
  stock: { id: 'sku' },
})


// sdkgen's own model of required options, one of each kind of value.
const REQUIRED_OPTIONS = `
main: kit: option: {
  'limit.buffer': required: true
  ratio: { type: '\`$NUMBER\`', required: true, example: 0.5 }
  region: { type: '\`$STRING\`', required: true, example: 'eu-west-1' }
  sandbox: { type: '\`$BOOLEAN\`', required: true }
  shard: { type: '\`$INTEGER\`', required: true }
  span: { type: { from: '\`$STRING\`', count: '\`$INTEGER\`' }, required: true }
  tags: { type: '\`$MAP\`', required: true }
  zones: { type: '\`$LIST\`', required: true, example: ['west', { name: 'east', weight: 2 }] }
}
`


function consumerModel(sdk, extra) {
  const src = [
    '@"@voxgig/apidef/model/apidef.aontu"',
    '@"@voxgig/sdkgen/model/sdkgen.aontu"',
    '@"target/target-index.aontu"',
    '@"feature/feature-index.aontu"',
    "name: 'demo'",
    API,
    extra || '',
  ].join('\n')

  const path = Path.join(sdk, 'model', 'generate-test.aontu')
  Fs.writeFileSync(path, src)

  const errs = []
  const model = new Aontu().generate(src, { path, errs })
  strictEqual(errs.length, 0,
    'model did not compile: ' + errs.map((e) => e.msg).join(' | '))

  return model
}


// The same API with one operation of one entity, so its pages show that call.
function only(model, entity, op) {
  const entities = model.main.kit.entity
  for (const ent of Object.values(entities)) {
    ent.active = entity === ent.name
  }
  entities[entity].op = { [op]: entities[entity].op[op] }
  return model
}


// The pages a reader sees, written where the root plan facts place them, as
// the standard Root does. ReadmeTop is the only route to each target's
// ReadmeTopQuick and ReadmeTopTest.
function docsRoot() {
  return cmp(function Root(props) {
    const { model, ctx$ } = props
    model.const = model.const || { name: model.name }
    names(model.const, model.name)
    names(model, model.name)
    ctx$.model = model
    ctx$.stdrep = ctx$.stdrep || {}
    names(ctx$.stdrep, model.Name, 'ProjectName')

    const kit = model.main.kit
    Project({}, () => {
      if (fact(kit, 'top')) ReadmeTop({})
      for (const name of fact(kit, 'active')) {
        const t = kit.target[name]
        names(t, t.name)
        const phase = fact(t, 'phase')
        const pages = () => {
          if (phase.entity) {
            each(kit.entity).filter((e) => false !== e.active).map((e) => {
              names(e, e.name)
              Entity({ target: t, entity: e })
            })
          }
          if (phase.readme) Readme({ target: t })
        }
        if ('root' === fact(t, 'place')) pages()
        else Folder({ name: t.name }, pages)
      }
    })
  })
}


module.exports = {
  PKG, SCAFFOLD_SDK, TSC, TARGETS, API, CHILD, SHAPES, OWNID, TAKEN, BINARY, GRAPHQL, NUMBERED, ARGUED, ACTS,
  DECLARED, FILED, KEYED, PLANET_PARENT, REQUIRED_OPTIONS, compile, consumerModel, docsRoot, named, only,
}
