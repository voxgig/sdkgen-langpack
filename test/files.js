// The models of files, and of bodies that are not JSON, as sdkgen's codec lanes
// have them in its ts/test/codeccases.ts. CODEC has a body of each kind, fields
// sent in brackets, records that a multipart create leaves out, and a slot whose
// endpoints take arguments outside their path. SESSION has an upload session of
// each dialect.

const TEXT = '`$STRING`'
const WHOLE = '`$INTEGER`'


function arg(k, n, more) {
  return { k, n, or: n, r: true, t: TEXT, ...more }
}

function id(ex) {
  return arg('param', 'id', { ex })
}

function raw(media, more = { binary: true }) {
  return { kind: 'raw', media, ...more }
}

function form(...fields) {
  return { kind: 'form', media: 'application/x-www-form-urlencoded', fields }
}

function multipart(...fields) {
  return { kind: 'multipart', media: 'multipart/form-data', fields }
}

function point(m, o, more) {
  const s = o.split('/').slice(1).map((part) =>
    part.startsWith('{') ? { var: part.slice(1, -1) } : { lit: part })
  return { g: {}, m, o, s, t: { req: '`reqdata`', res: '`body`' }, ...more }
}

// An endpoint that an action of the operation names, for a record by its id.
function action(name, m, o, ex, more) {
  return point(m, o, { g: { params: [id(ex)] }, q: { $action: name, exist: ['id'] }, ...more })
}


function heading(name) {
  return name.split('_').map((word) => word[0].toUpperCase() + word.slice(1)).join(' ')
}

function entity(name, fields, ops, more) {
  const all = Object.entries({ id: { r: true }, ...fields })
  return {
    alias: { field: {} },
    name,
    id: { field: 'id', name: 'id' },
    field: Object.fromEntries(all.map(([n, { t = TEXT }]) =>
      [n, { name: n, kind: 'field', type: t, ...('id' === n ? { required: true } : {}) }])),
    fields: Object.fromEntries(all.map(([n, { t = TEXT, ...rest }]) =>
      [n, { h: heading(n), n, r: false, t, ...rest }])),
    op: Object.fromEntries(Object.entries(ops).map(([n, points]) => [n, { name: n, points }])),
    ...more,
  }
}


// A step of a flow that writes a file or a text, or reads one: where it goes, and
// what it holds.
function step(o, ref, at, f, more) {
  return {
    o, i: { ref: ref + '_ref01', ...(null == at ? {} : { suffix: '_' + at }) },
    m: null == at ? {} : { id: ref + '01' }, d: {}, s: [], v: [], ...(null == f ? {} : { f: [f] }), ...more,
  }
}

function slot(actionName, dir, seed) {
  return { via: 'slot', action: actionName, dir, content: 'bytes', size: 512, seed }
}


function modelOf(entities, steps = {}) {
  const flow = (name, kind, list) => {
    const title = heading(kind) + heading(name) + 'Flow'
    return `main: kit: flow: ${title}: ${JSON.stringify({ entity: name, kind, name: title, step: list })}\n`
  }
  return '\n' + entities.map((ent) => `main: kit: entity: ${ent.name}: ${JSON.stringify(ent)}\n` +
    flow(ent.name, 'basic', []) + (null == steps[ent.name] ? '' : flow(ent.name, 'file', steps[ent.name]))).join('')
}


const transcript = { via: 'body', action: 'transcript', content: 'text', size: 192, seed: 3 }

const BODIES = modelOf([
  entity('episode', { title: {} }, {
    load: [
      point('GET', '/episode/{id}', { g: { params: [id('e01')] } }),
      action('audio', 'GET', '/episode/{id}/audio', 'e01', { rs: raw('audio/wav') }),
      action('transcript', 'GET', '/episode/{id}/transcript', 'e01', { rs: raw('text/vtt', {}) }),
    ],
    create: [
      point('POST', '/episode', {
        rb: multipart({ name: 'audio', binary: true, media: 'audio/wav' }, { name: 'tags', list: true },
          { name: 'title' }),
      }),
      action('note', 'POST', '/episode/{id}/note', 'e01', {
        rb: form({ name: 'ids', join: ',' }, { name: 'note' }, { name: 'topics', list: true }),
      }),
    ],
    update: [
      point('PUT', '/episode/{id}', { g: { params: [id('e01')] } }),
      action('audio', 'PUT', '/episode/{id}/audio', 'e01', { rb: raw('audio/wav') }),
      action('transcript', 'PUT', '/episode/{id}/transcript', 'e01', { rb: raw('text/vtt', {}) }),
    ],
  }),

  entity('artwork', {}, {
    load: [point('GET', '/artwork/{id}', { g: { params: [id('a01')] }, rs: raw('image/png') })],
    update: [point('PUT', '/artwork/{id}', { g: { params: [id('a01')] }, rb: raw('image/png') })],
  }),

  entity('parcel', { title: {} }, {
    create: [point('POST', '/parcel', {
      rb: form({ name: 'address', style: 'deepObject' }, { name: 'expand', style: 'deepObject', list: true },
        { name: 'title' }),
    })],
    update: [point('PUT', '/parcel/{id}', {
      g: { params: [id('p01')] },
      rb: multipart({ name: 'address', style: 'deepObject' }, { name: 'expand', style: 'deepObject', list: true },
        { name: 'label', binary: true, media: 'image/png' }),
    })],
  }),
], {
  // With no create, the write is off, and the read checks that content arrives.
  episode: [
    step('create', 'episode', null,
      { via: 'field', action: '', field: 'audio', dir: 'put', content: 'bytes', size: 512, seed: 1 }),
    step('load', 'episode', 'tf0', slot('audio', 'get', 1)),
    step('update', 'episode', 'tf1', slot('audio', 'put', 2)),
    step('load', 'episode', 'tf2', slot('audio', 'get', 2)),
    step('update', 'episode', 'tf3', { ...transcript, dir: 'put' }),
    step('load', 'episode', 'tf4', { ...transcript, dir: 'get' }),
  ],
  artwork: [
    step('update', 'artwork', 'tf0', slot('', 'put', 1), { a: false }),
    step('load', 'artwork', 'tf1', { via: 'slot', action: '', dir: 'get', content: 'bytes' }),
  ],
})


// A multipart create of an entity with no load, one whose load needs a parameter
// that the create does not take, beside a slot that its part fills, and a create
// with no body, the same way.
const KEPT = modelOf([
  entity('album', { label_id: {}, title: {} }, {
    load: [point('GET', '/label/{label_id}/album/{id}',
      { g: { params: [arg('param', 'label_id', { ex: 'lb01' }), id('al01')] } })],
    create: [point('POST', '/album')],
  }),

  entity('clip', { title: {} }, {
    create: [point('POST', '/clip',
      { rb: multipart({ name: 'media', binary: true, media: 'video/mp4' }, { name: 'title' }) })],
  }),

  entity('track', { album_id: {}, title: {} }, {
    load: [
      point('GET', '/album/{album_id}/track/{id}',
        { g: { params: [arg('param', 'album_id', { ex: 'al01' }), id('t01')] } }),
      action('audio', 'GET', '/track/{id}/audio', 't01', { rs: raw('audio/wav') }),
    ],
    create: [point('POST', '/track',
      { rb: multipart({ name: 'audio', binary: true, media: 'audio/wav' }, { name: 'title' }) })],
  }),
])


// A slot whose endpoints take arguments outside their path: one renamed, one under
// a name that no identifier spells, and some that a call may leave out. The plain
// load beside it needs one that the slot does not take.
const path = arg('query', 'path')
const region = arg('header', 'x_region', { or: 'X-Region' })
const pageSize = arg('query', 'page_size', { or: 'pageSize', r: false, t: WHOLE })

const LEDGER = modelOf([
  entity('ledger', { label: {} }, {
    load: [
      point('GET', '/ledger/{id}/content', {
        g: {
          params: [id('l01')], query: [pageSize, path], header: [region],
          cookie: [arg('cookie', 'viewer_token', { or: 'viewerToken', r: false })],
        },
        q: { $action: 'content', exist: ['id', 'path', 'x_region'] },
        rs: raw('application/zip'),
      }),
      point('GET', '/ledger/{id}', {
        g: {
          params: [id('l01')], query: [arg('query', 'as_of', { or: 'asOf' }), pageSize],
          header: [{ ...region, r: false }],
        },
        q: { exist: ['as_of', 'id'] },
      }),
    ],
    update: [point('PUT', '/ledger/{id}/content', {
      g: {
        params: [id('l01')], query: [path, arg('query', 'summary', { r: false })],
        header: [arg('header', 'X-Trace'), region],
      },
      q: { $action: 'content', exist: ['X-Trace', 'id', 'path', 'x_region'] },
      rb: raw('application/zip'),
    })],
    create: [point('POST', '/ledger', { rs: { kind: 'json', media: 'application/json' } })],
    remove: [point('DELETE', '/ledger/{id}', { g: { params: [id('l01')] }, q: { exist: ['id'] } })],
  }),
], {
  ledger: [
    step('create', 'ledger'),
    step('update', 'ledger', 'tf0', slot('content', 'put', 1)),
    step('load', 'ledger', 'tf1', slot('content', 'get', 1)),
    step('remove', 'ledger', 'rm0'),
  ],
})

const CODEC = BODIES + KEPT + LEDGER


// The headers of an append are its dialect's own, which no caller gives.
function session(name, dialect, media, headers) {
  const params = [id(name + '01')]
  const query = [arg('query', 'trace', { r: false })]
  return entity(name, { size: { t: WHOLE, r: true }, offset: { t: WHOLE, ro: true } }, {
    create: [point('POST', '/' + name)],
    load: [point('GET', `/${name}/{id}`, { g: { params, query } })],
    update: [point('PATCH', `/${name}/{id}`, {
      g: {
        params, query,
        header: headers.map((wire) => arg('header', wire.toLowerCase().replaceAll('-', '_'), { or: wire, a: false })),
      },
      q: { exist: ['id'] },
      rb: raw(media),
    })],
    remove: [point('DELETE', `/${name}/{id}`, { g: { params } })],
  }, { session: { dialect, append: 'update', offset: 'load' } })
}

const SESSION = modelOf([
  session('upload', 'tus', 'application/offset+octet-stream', ['Tus-Resumable', 'Upload-Offset']),
  session('part', 'ietf', 'application/partial-upload', ['Upload-Complete', 'Upload-Offset']),
])


module.exports = { CODEC, SESSION }
