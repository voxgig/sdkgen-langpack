import {
  activeArgs,
  canonScalarKey,
  each,
  entityDataIdField,
  entityIdField,
  matchExampleItems,
  opParams,
  opRequestShape,
  ownPoint,
  pointSegments,
  pointTerminalParam,
  requestExampleItems,
  requiredItems,
} from '@voxgig/sdkgen'


// `id` marks a member that holds the seed's key, and `text` is what a text says.
type MockItem = { name: string, type: any, id: boolean, text: string }

type MockPairs = [string, string][]

// `record` is null where the call reads none, and `call` where it sends nothing.
type MockExample = { key: string, record: MockPairs | null, call: MockPairs | null }


function isNumeric(type: any): boolean {
  return ['INTEGER', 'NUMBER'].includes(canonScalarKey(type))
}


// Sent as a header or a cookie, so no part of a record.
function carried(it: any): boolean {
  return null != it.wire
}


function withMore(items: any[], more: any[]): any[] {
  return items.concat(more.filter((it: any) => !items.some((have: any) => it.name === have.name)))
}


// The points a call can select: an action's only where every point is one.
function selectablePoints(op: any): any[] {
  const points = each(op?.points || [])
  const plain = points.filter((pt: any) => null == pt?.q?.$action)
  return 0 < plain.length ? plain : points
}


// The parameter the mock sets to a seeded record's key: the last of a path that
// ends in one, the only query parameter a call must give, or else the last of a
// path. The client gives the one that carries its credential.
function ownRouteParam(ent: any): string | undefined {
  const lastInPath = (pt: any): string | undefined =>
    pointSegments(pt).map((seg) => seg.var).filter((name) => null != name).pop()
  const own = ['load', 'remove', 'update', 'patch'].map((op) =>
    ownPoint(selectablePoints(ent?.op?.[op]).filter((pt: any) => false !== pt?.a)))

  for (const pt of own) {
    if (pointTerminalParam(pt)) {
      return lastInPath(pt)
    }
    const query = (activeArgs(pt?.g).query || [])
      .filter((q: any) => true === q.r && 'credential' !== q.fact?.sent)
    if (1 === query.length) {
      return query[0].n
    }
  }
  return own.map(lastInPath).find((name) => null != name)
}


// An update or patch addressed only by id and route also changes a field.
function dataItems(ent: any, op: string, idF: string | null): any[] {
  const routed = new Set(opParams(ent?.op?.[op]).map((p: any) => p.n))
  const isId = (it: any) => it.name === idF || 'id' === it.name
  const addresses = (it: any) => isId(it) || routed.has(it.name)
  const all = requestExampleItems(ent, op)
  const items = all.filter((it: any) => !carried(it) && (!isId(it) || !it.optional))
  const required = items.filter((it: any) => !it.optional)
  const changed = 'create' !== op && required.every(addresses) ?
    items.filter((it: any) => it.optional && !addresses(it)).slice(0, 1) : []
  return [...(0 < required.length ? [...required, ...changed] : items.slice(0, 3)),
    ...all.filter(carried)]
}


// A record holding these: its id first, with the type its field declares, and
// where it would hold nothing, the first field with a plain value.
function recordItems(ent: any, held: any[]): any[] {
  const fields = (ent?.fields ? each(ent.fields) : []).filter((f: any) => false !== f?.a)
  const idF = entityIdField(ent) ?? entityDataIdField(ent)
  if (null != idF) {
    const id = [...fields.map((f: any) => ({ name: f.n, type: f.t })),
      ...['load', 'remove'].flatMap((op) => opRequestShape(ent, op).items)]
      .find((it: any) => idF === it.name)
    return withMore([{ name: idF, type: id?.type }], held)
  }
  const plain = fields.find((f: any) => isNumeric(f.t) ||
    ['STRING', 'BOOLEAN'].includes(canonScalarKey(f.t)))
  return 0 < held.length ? held : [{ name: plain?.n ?? 'id', type: plain?.t }]
}


// A test-mode example in the literals `lit` writes; a member it answers null
// for is left out. The mock finds a record by its key and by each parameter
// the route requires, so the record holds those as the call sends them.
function mockExample(ent: any, op: string, lit: (it: MockItem) => string | null): MockExample {
  const idF = entityIdField(ent)
  const own = new Set([idF, 'id', ent?.id?.field, ownRouteParam(ent)])
  const isKey = (it: any): boolean => own.has(it.name) && !carried(it)
  const isMatch = 'list' === op || 'load' === op || 'remove' === op

  const sent = [...('list' === op ? requiredItems(ent, op) :
    isMatch ? matchExampleItems(ent, op, idF) : dataItems(ent, op, idF))]
    .sort((a: any, b: any) => Number(isKey(b)) - Number(isKey(a)))
  const routed = new Set(selectablePoints(ent?.op?.[op]).map((pt: any) => activeArgs(pt?.g))
    .flatMap((g: any) => [...(g.params || []), ...(g.query || [])]).map((p: any) => p.n))
  const record = 'create' === op ? [] : recordItems(ent, sent.filter((it: any) => !carried(it) &&
    (isMatch || isKey(it) || routed.has(it.name))))

  const numeric = [...record, ...sent].some((it: any) => isKey(it) && isNumeric(it.type))
  const key = numeric ? '1' : 'test01'
  const pairs = (items: any[]): MockPairs => items.flatMap((it: any): MockPairs => {
    const id = isKey(it)
    const value = lit({
      name: it.name,
      type: id && isNumeric(it.type) ? '`$INTEGER`' : it.type,
      id,
      text: id ? key : 'example',
    })
    return null == value ? [] : [[it.name, value]]
  })
  return {
    key,
    record: 'create' === op ? null : pairs(record),
    call: isMatch && 0 === sent.length ? null : pairs(sent),
  }
}


export {
  mockExample,
  selectablePoints,
}

export type {
  MockExample,
  MockItem,
  MockPairs,
}
