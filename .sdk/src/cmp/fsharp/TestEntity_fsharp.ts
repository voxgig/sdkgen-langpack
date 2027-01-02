
import {
  Content, File, cmp,
  buildIdNames, entityDataIdField, entityRecordIdField, entitySession, entitySlots,
  fact, fileContentDigest, flowLoadReadsRecord, flowLoadRoute, flowOwnIdParams, flowRemoveChecked,
  flowSteps, getMatchEntries, invalidRequest, leftWrites, liveEntity, liveExcludedLines,
  liveExcludedSummary, liveFlowNeeds, liveGates, liveIdentity, liveLoadComparesId, liveRepeatsId,
  liveRouteExamples, liveStepExamples, liveUnrouted, opParams, opReachable, opReadsRecord, routeCall,
  routeDirectPath, routeParams,
} from '@voxgig/sdkgen'

import { KIT, getModelPath, nom } from '@voxgig/apidef'

import { LANG, fsharpAccessor } from './Language_fsharp'
import { fits, fsCall, fsLet, fsList, fsMethod, fsString, fsValue, indent } from './utility_fsharp'


const OPERATIONS = ['load', 'list', 'remove', 'create', 'update', 'patch']

const OFFLINE = 'not (isLive ())'

const varName = LANG.call!.varName!

const held = (name: string, from: string) => `held ${fsString(name)} ${from}`


// An argument that a call names, and when it does so.
type Pair = { name: string, expr: string, when?: string }

const literals = (given: [string, any][]): Pair[] =>
  given.map(([name, value]) => ({ name, expr: fsValue(value) }))


const pairItems = (given: Pair[]): string[] =>
  given.map(({ name, expr, when }) => null == when ? `${fsString(name)}, ${expr}` :
    `if ${when} then\n    ${fsString(name)}, ${expr}\n`)


// A list of pairs that starts at this column: on one line where it fits.
const pairList = (given: Pair[], column: number): string => fsList(pairItems(given), column)


function binding(name: string, given: Pair[]): string {
  const text = fsLet(`let ${name}: (string * obj) list`, pairItems(given))
  return fits(text) ? text : text + '\n'
}


// The body of a flow: what its steps call, and what the record of each must hold.
class FlowBody {
  lines: string[] = []
  // What the lines name, and what stands there where no other line reads it.
  named: { name: string, at: number, unread: string | null }[] = []
  entity: any
  flow: any
  field: string
  accessor: string

  constructor(entity: any, flow: any) {
    this.entity = entity
    this.flow = flow
    this.field = entityRecordIdField(entity)
    this.accessor = fsharpAccessor(nom(entity, 'Name')) + '()'
    this.let('client', 'setup.Client', null)
    this.let('ids', 'setup.Ids', null)
  }

  let(name: string, value: string, unread: string | null = value + ' |> ignore') {
    this.named.push({ name, at: this.lines.length, unread })
    this.lines.push(`let ${name} =${value.startsWith('\n') ? '' : ' '}${value}`)
  }

  // Asks the API, and names what it reads of the answer. Arguments that do not fit the
  // line have a name of their own.
  ask(name: string, call: string, given: Pair[], args: string, read: string) {
    const list = 0 === given.length ? '' : pairList(given, 0)
    const line = `let ${name} = ${call}(${list})${read}`
    const isShort = fits(line)
    if (!isShort) {
      this.lines.push(...(this.lines[this.lines.length - 1].startsWith('//') ? [] : ['']), binding(args, given))
    }
    this.lines.push('livePace ()')
    this.let(name, `${call}(${isShort ? list : args})${read}`,
      `${call}${0 === given.length ? '()' : ' ' + (isShort ? list : args)} |> ignore`)
  }

  // The pairs of a call that has this much on its line: a name for them where that does
  // not hold them.
  passed(name: string, pairs: Pair[], taken: number): string {
    const list = pairList(pairs, taken)
    if (!list.includes('\n')) return list
    this.lines.push(binding(name, pairs))
    return name
  }

  check(what: string, holds: string, when = '') {
    const line = fsCall('check', [fsString(what), `(${holds})`])
    this.lines.push(...('' === when ? [line] : ['', `if ${when} then`, indent(line)]))
  }

  text(): string {
    const lines: (string | null)[] = [...this.lines]
    for (const { name, at, unread } of [...this.named].reverse()) {
      const reads = new RegExp('(?<![\\w"])' + name + '(?![\\w"])')
      if (!lines.some((line, i) => at !== i && null != line && reads.test(line))) lines[at] = unread
    }
    return indent(lines.filter((line) => null != line).join('\n').replace(/\n{3,}/g, '\n\n'))
  }
}


// What a step calls its values, as the model names them.
function stepNames(entity: any, step: any) {
  const ref = step.i?.ref ?? entity.name + '_ref01'
  const suffix = step.i?.suffix ?? ''
  const named = (key: string, name: string) => varName(step.i?.[key] ?? name)
  const source = named('srcdatavar', ref + '_data' + ('remove' === step.o ? '' : suffix))
  const data = named('datavar', ref + '_data' + suffix)
  return {
    ref,
    ent: named('entvar', ref + '_ent'),
    source,
    // The source keeps its name where the step would take it for its own data.
    data: 'create' !== step.o && data === source ? data + 'Next' : data,
    result: named('resdatavar', ref + '_resdata' + suffix),
    mark: named('markdefvar', ref + '_markdef' + suffix),
    list: named('listvar', ref + '_list' + suffix),
    matching: named('matchvar', ref + '_match' + suffix),
  }
}


const isChange = (step: any) => 'update' === step.o || 'patch' === step.o

const isMade = (flow: any) => flowSteps(flow).some((step: any) => 'create' === step.o)


// The steps of a flow that a test can take. Without a create the flow removes a record
// that it did not make, which ends with that step.
function takenSteps(entity: any, flow: any): any[] {
  const needsPath = (entity.op?.load?.points?.[0]?.g?.params || []).some((param: any) => false !== param.r)
  return flowSteps(flow).filter((step: any) => OPERATIONS.includes(step.o) &&
    !('remove' === step.o && null == entityDataIdField(entity)) &&
    !('list' === step.o && !isMade(flow) && (step.v || []).some((v: any) => 'ItemNotExists' === v.apply)) &&
    !('load' === step.o && null == entity.id && needsPath && null == flowLoadRoute(entity, step)))
}


function readsRecord(entity: any, step: any): boolean {
  return 'remove' === step.o ||
    (isChange(step) && (null != entity.id || 0 < flowOwnIdParams(entity, step).length)) ||
    ('load' === step.o && (null != entity.id || flowLoadReadsRecord(entity, step)))
}


function flowText(entity: any, flow: any): string {
  const body = new FlowBody(entity, flow)
  const steps = takenSteps(entity, flow)
  const needs: any = liveFlowNeeds(entity, flow)

  if (null != needs.blocked) {
    body.lines.push(`liveBlocked ${fsString(needs.blocked)}`)
  }
  if (0 < (needs.examples || []).length) {
    body.lines.push(`exampleIds ids ${pairList(literals(needs.examples), 15)}`)
  }
  if (0 < needs.keys.length) {
    body.lines.push(fsCall('needIds', ['facts.Entid', 'ids', fsList(needs.keys.map(fsString), 0)]))
  }

  const made = new Set<string>()
  const unmade = new Set<string>()
  for (const step of steps) {
    const { data, source } = stepNames(entity, step)
    if ('create' === step.o) made.add(data)
    else if (readsRecord(entity, step) && !made.has(source)) unmade.add(source)
  }
  if (0 < unmade.size || null != needs.discover || null != needs.record) {
    const [first, ...others] = [...unmade]
    body.lines.push('')
    body.let(first ?? 'existing', sourceRecord(body, needs))
    others.forEach((other) => body.let(other, first))
  }

  const entities = new Set<string>()
  for (const step of steps) {
    const { ent } = stepNames(entity, step)
    body.lines.push('', `// ${step.o.toUpperCase()}`)
    if (!entities.has(ent)) {
      entities.add(ent)
      body.lines.push(`let ${ent} = client.${body.accessor}`)
    }
    STEP[step.o](body, step)
  }

  return body.text()
}


// Where a flow without a create finds the record that it reads.
function sourceRecord(body: FlowBody, needs: any): string {
  const { entity, flow } = body
  if (null != needs.discover) {
    const unrouted: string[] = (needs.unrouted || []).map(([name]: [string, string]) => name)
    const given: Pair[] = Object.entries(needs.discover).map(([name, key]: any) => ({
      name, expr: held(key, 'ids'),
      ...(unrouted.includes(name) ? { when: `not (isNull (${held(key, 'ids')}))` } : {}),
    }))
    const pairs = [...given, ...literals(liveRouteExamples(entity, 'list', Object.keys(needs.discover)))]
    const { key, ex }: any = liveIdentity(entity, flow)
    const identity = undefined === ex ? held(key, 'ids') : `firstOf [ ${held(key, 'ids')}; ${fsValue(ex)} ]`
    const call = `client.${body.accessor}.List`
    const list = 0 === pairs.length ? call + '()' : `${call} ${pairList(pairs, 9 + call.length)}`
    const first = `firstRecord facts setup (${identity}) (fun () ->`
    return `
    ${fits(first + list) ? `${first} ${list}` : `${first}\n        ${list}`})
`
  }
  return null != needs.record ? `namedRecord facts setup (${held(needs.record, 'ids')})` :
    'fixtureRecord facts setup'
}


// What a step gives the record's parents: the record's own value where the route's
// name is the entity's own id, else an id.
function parentPairs(entity: any, step: any, source?: string): Pair[] {
  const own = null == source ? [] : flowOwnIdParams(entity, step)
  return getMatchEntries(step).filter(([name]) => 'id' !== name).map(([name, key]) => ({
    name, expr: own.includes(name) ? firstHeld([name, entityRecordIdField(entity)], source!) :
      firstHeld([name, key], 'ids'),
  }))
}

function firstHeld(names: string[], from: string): string {
  const asked = [...new Set(names)].map((name) => held(name, from))
  return 1 === asked.length ? asked[0] : `firstOf ${fsList(asked)}`
}


// Each name once, with the last value given for it.
function once(given: Pair[]): Pair[] {
  return [...new Map(given.map((pair) => [pair.name, pair])).values()]
}


const liveOnly = (examples: [string, any][]): Pair[] =>
  literals(examples).map((pair) => ({ ...pair, when: 'isLive ()' }))

const memberOf = (step: any) => step.o.charAt(0).toUpperCase() + step.o.slice(1)


const STEP: Record<string, (body: FlowBody, step: any) => void> = {
  create(body, step) {
    const { ref, ent, data } = stepNames(body.entity, step)
    const given = getMatchEntries(step).map(([name, key]) => ({ name, expr: held(key, 'ids') }))
    const create = (pairs: string) => `${ent}.Create(newRecord facts setup ${fsString(ref)} ${pairs}).Data()`
    const pairs = body.passed('given', given, `let ${data} = ${create('')}`.length)
    body.lines.push('livePace ()')
    body.let(data, create(pairs))
    if (null != body.entity.id) {
      body.check('the created record has its identity', `not (isNull (${held(body.field, data)}))`)
    }
  },

  list(body, step) {
    const { entity, flow, field } = body
    const { ent, list, matching } = stepNames(entity, step)
    const examples = new Map<string, any>(liveStepExamples(entity, step, flow))
    const unrouted = new Map<string, string>(liveUnrouted(entity, step, flow))
    const bound = getMatchEntries(step).map(([name, key]): Pair => ({
      name,
      expr: !examples.has(name) ? held(key, 'ids') :
        `(if isLive () then box ${fsValue(examples.get(name))} else ${held(key, 'ids')})`,
      ...(unrouted.has(name) ? { when: `not (isNull (${held(unrouted.get(name)!, 'ids')}))` } : {}),
    }))
    const others = [...examples].filter(([name]) => !bound.some((pair) => name === pair.name))
    body.ask(list, ent + '.List', [...bound, ...liveOnly(others)], matching, ' |> recordsOf')

    for (const { apply, def } of step.v || []) {
      const made = flowSteps(flow).find((prior: any) => 'create' === prior.o &&
        def?.ref === stepNames(entity, prior).ref)
      if (null == made || null == entityDataIdField(entity)) continue
      const holds = `holdsId ${fsString(field)} (${held(field, stepNames(entity, made).data)}) ${list}`
      if ('ItemExists' === apply) body.check('the created record is listed', holds)
      if ('ItemNotExists' === apply) body.check('the removed record is not listed', `not (${holds})`)
    }
  },

  update: change,
  patch: change,

  load(body, step) {
    const { entity, flow, field } = body
    const { ent, data, source, matching } = stepNames(entity, step)
    const keyed = null != entity.id
    const given = once([
      ...(keyed ? [{ name: 'id', expr: held(field, source) }] : []),
      ...routePairs(entity, step, source),
    ])
    const examples = liveStepExamples(entity, step, flow).filter(([name]) => !given.some((pair) => name === pair.name))
    body.ask(data, ent + '.Load', [...given, ...liveOnly(examples)], matching, '.Data()')
    if (keyed) {
      body.check('the record that was asked for is loaded', `sameId (${held(field, source)}) (${held(field, data)})`,
        liveLoadComparesId(entity, flow) ? '' : OFFLINE)
    }
  },

  remove(body, step) {
    const { entity, flow, field } = body
    const { ent, source, matching } = stepNames(entity, step)
    const given = once([{ name: 'id', expr: held(field, source) }, ...parentPairs(entity, step, source)])
    const checked = flowRemoveChecked(entity, step)
    const before = `check
    "the record loads before it is removed"
    (sameId (${held(field, source)}) (${held(field, `(${ent}.Load(${matching}).Data())`)}))
`
    const after = `notFound (fun () -> ${ent}.Load ${matching})`
    const remove = `${ent}.Remove ${matching} |> ignore`

    if (isMade(flow)) {
      const offline = (text: string) => !checked ? [] : ['', `if ${OFFLINE} then`, indent(text), '']
      body.lines.push('', binding(matching, given), ...offline(before), 'livePace ()', remove, ...offline(after))
    }
    else {
      body.lines.push('// It is no record of the flow\'s own, so a live run leaves it.', `if ${OFFLINE} then`,
        ...[binding(matching, given), ...(checked ? [before, remove, after] : [remove])].map((text) => indent(text)))
    }
  },
}


function change(body: FlowBody, step: any) {
  const { entity, field } = body
  const { ref, ent, data, result, mark, source } = stepNames(entity, step)
  const keyed = null != entity.id
  const marks = (step.s || []).find((spec: any) => 'TextFieldMark' === spec.apply)
  const marked = null == marks ? null : step.i?.textfield

  if (null != marked) {
    body.let(mark, `${fsString((marks.def?.mark ?? 'Mark01-' + ref) + '_')} + string setup.Now`)
  }
  const given = once([
    ...(keyed ? [{ name: 'id', expr: held(field, source) }] : []),
    ...Object.entries(step.d || {}).filter(([name]) => 'id' !== name && !name.endsWith('$'))
      .map(([name, key]: any) => ({ name, expr: firstHeld([name, key], 'ids') })),
    ...parentPairs(entity, step, keyed ? source : undefined),
    ...(null == marked ? [] : [{ name: marked, expr: mark }]),
  ])
  body.ask(result, `${ent}.${memberOf(step)}`, given, data, '.Data()')
  // A live answer may leave the identity out, where the model declares no field for it.
  if (keyed) {
    body.check('the answer is the record that was changed', `sameId (${held(field, source)}) (${held(field, result)})`,
      liveRepeatsId(entity) ? '' : OFFLINE)
  }
  if (null != marked) body.lines.push(`equal ${mark} (${held(marked, result)})`)
}


// A load of a known record fills its route from that record, and from the step's ids
// where the record holds no scalar for it. The record of an entity without an id is
// the fixture's alone, and so not a live run's.
function routePairs(entity: any, step: any, source: string): Pair[] {
  const route: any = flowLoadRoute(entity, step)
  if (null == route) return parentPairs(entity, step, null == entity.id ? undefined : source)

  const read = route.offline ? 'seededIn' : 'routed'
  const own = route.args.map(({ name, field, idmap }: any): Pair => ({
    name, expr: null == field ? firstHeld(idmap, 'ids') :
      `firstOf ${fsList([`${read} ${fsString(field)} ${source}`, ...idmap.map((key: string) => held(key, 'ids'))])}`,
  }))
  return route.offline ? [...parentPairs(entity, step), ...own] : own
}


// The entity's file flow: each step moves content that the model describes by size and
// seed, through the slot's handle, a binary field or the raw body, and a read compares
// with what the flow wrote.
function fileBody(entity: any, flow: any): string {
  const body = new FlowBody(entity, flow)
  const { lines } = body
  const accessor = 'client.' + body.accessor
  const some = entitySlots(entity).some((slot: any) => '' !== slot.name)

  const content = (file: any) =>
    `file${'text' === file.content ? 'Text' : 'Bytes'} ${Number(file.size)} ${Number(file.seed)}`
  const source = (file: any) => 'text' === file.content ? content(file) : `BinarySource.Bytes(${content(file)})`
  const handle = (file: any) => `Binary(${some && '' !== (file.action ?? '') ? fsString(file.action) : ''})`
  const action = (file: any): Pair[] => '' === (file.action ?? '') ? [] :
    [{ name: '$action', expr: fsString(file.action) }]
  const key = (file: any) => 'field' === file.via ? file.field : '$body'

  const live = (text: string) => {
    const line = `run.Live(fun () -> ${text})`
    return fits(line) ? line : `run.Live(fun () ->\n${indent(text)})`
  }

  body.let('at', '', null)
  lines[lines.length - 1] = `let at matching = run.At(${accessor}, matching)`

  for (const step of flowSteps(flow)) {
    const files: any[] = step.f || []
    const moves = files.map((file) => `${file.via} ${file.field ?? (file.action || '(own)')} ${file.dir}`)
    lines.push('', `// ${step.o.toUpperCase()}${0 < moves.length ? ': ' + moves.join(', ') : ''}`)

    if ('create' === step.o) {
      const bound = [
        ...getMatchEntries(step).map(([name, id]) => ({ name, expr: held(id, 'ids') })),
        ...files.flatMap((file) => [{ name: key(file), expr: source(file) }, ...action(file)]),
      ]
      const create = (data: string) =>
        `run.Created(${accessor}.Create(newRecord facts setup ${fsString(stepNames(entity, step).ref)} ${data}))`
      const data = pairList(bound, 0)
      lines.push(...(fits(create(data)) ? [] : [binding('data', bound)]), 'livePace ()',
        create(fits(create(data)) ? data : 'data'), ...files.map(() => 'run.Moved()'))
      continue
    }

    const given: Pair[] = getMatchEntries(step).map(([name, id]) => ({
      name, expr: 'id' === name && isMade(flow) ? 'run.Id' : '*' === id ? fsString(id) : firstHeld([id, name], 'ids'),
    }))
    lines.push(binding('matching', given), 'livePace ()')
    if ('remove' === step.o) lines.push('(at matching).Remove matching |> ignore')

    for (const file of files) {
      const digest = null == file.size ? '' : fsString(fileContentDigest(file.content, file.size, file.seed))

      if ('put' === file.dir && 'slot' === file.via) {
        lines.push(`(at matching).${handle(file)}.Put(${source(file)}) |> ignore`, 'run.Moved()')
      }
      else if ('put' === file.dir) {
        const sent = once([...given, ...action(file), { name: key(file), expr: source(file) }])
        const put = `(at matching).${memberOf(step)} ${body.passed('sent', sent, 31)} |> ignore`
        lines.push(...('text' === file.content ? [live(put)] : [put, 'run.Moved()']))
      }
      else if ('slot' === file.via) {
        if (null == file.size) {
          lines.push(`run.Seed(${fsString(file.action ?? '')}, ${true === file.first ? '[]' : 'matching'})`)
        }
        const read = `(at matching).${handle(file)}.Bytes()`
        lines.push(null == file.size ? `check "the file is read" (0 < ${read}.Length)` :
          fsMethod('run.Same', [content(file), digest, read]), 'run.Moved()')
      }
      else {
        const asked = body.passed('asked', once([...given, ...action(file)]), 44)
        const read = held('$body', `((at matching).Load(${asked}).Data())`)
        lines.push(live(null == file.size ? `check "the text is read" ("" <> textOf (${read}))` :
          fsMethod('run.SameText', [content(file), digest, read])))
      }
    }
  }

  lines.push('', fsCall('run.Report', [fsList(leftWrites(flow).map(fsString), 0)]))
  return body.text()
}


function isFileFlow(entity: any, flow: any): boolean {
  return true === flow?.active && 'file' === flow.kind && null == entitySession(entity)
}


const TestEntity = cmp(function TestEntity(props: any) {
  const { target } = props
  const { ctx$ } = props
  const { model } = ctx$
  const Name = model.const.Name
  const Entity = nom(props.entity, 'Name')
  const entity: any = liveEntity(ctx$, props.entity)
  const accessor = fsharpAccessor(Entity)
  const env = fact(model.main[KIT], 'env')

  const flowOf = (kind: string) =>
    getModelPath(model, `main.${KIT}.flow.${kind}${Entity}Flow`, { required: false })
  const basic: any = true === flowOf('Basic')?.active ? flowOf('Basic') : null
  const file: any = isFileFlow(entity, flowOf('File')) ? flowOf('File') : null
  const flows = [basic, file].filter((flow) => null != flow)

  const ids = [...new Set<string>(flows.flatMap((flow) => buildIdNames(entity, flow)))]
  const ops = OPERATIONS.filter((op) => null != entity.op?.[op])
  const listed = opReachable(entity.op?.list, [])
  const functions: string[] = []
  const tests = [`yield! entityTests ${fsList(ops.map(fsString))} entity`]

  if (listed) tests.push('yield! listTests facts entity')

  const steps = null == basic ? [] : takenSteps(entity, basic)
  if (0 < steps.length) {
    const flowFunction = (name: string, flow: any) => functions.push(`let private ${name} (setup: Setup) : unit =
${flowText(entity, flow)}
`)
    flowFunction('basic', basic)
    const branches = liveGates(entity, basic).map(({ getOnly, plan, runs }: any) => {
      const name = getOnly ? 'basicGetOnly' : 'basicLive'
      if (runs) flowFunction(name, plan.flow)
      return `if ${getOnly ? 'isGetOnly' : 'isLive'} () then
${indent(fsCall('excluded', [fsList(liveExcludedLines(plan).map(fsString), 0)]))}

    ${runs ? `${name} setup` : `skip ${fsString(liveExcludedSummary(plan))}`}`
    })

    if (listed && steps.some((step) => 'list' === step.o)) tests.push('streamTest facts entity')
    const flow = `flowTest "basic" facts ${fsList([...new Set(steps.map((step) => step.o))].map(fsString))} `
    tests.push(flow + (0 === branches.length ? 'basic' :
      `(fun setup ->\n${indent(branches.join('\nel') + '\nelse\n    basic setup)')}`))
  }

  const given = (op: string): string[] => [...new Set<string>(
    opParams(entity.op?.[op]).map((param: any) => param.n))].filter((name) => 'id' !== name)
  if (null != entityDataIdField(entity) && opReachable(entity.op?.create, given('create')) &&
    opReachable(entity.op?.patch, ['id', ...given('patch')])) {
    const field = Object.values(entity.fields || {}).map((one: any) => one.n).find((name) =>
      name !== entityDataIdField(entity) && 'id' !== name && !name.endsWith('$') && !given('patch').includes(name))
    tests.push(fsCall('patchTest', ['facts', ...['create', 'patch'].map((op) => fsList(given(op).map(fsString), 0)),
      fsString(field ?? 'name'), 'entity']))
  }

  // sdkgen's request may fill the route of a file, whose answer no plain call takes.
  const invalid: any = invalidRequest(props.entity)
  if (null != invalid && opReadsRecord(props.entity.op?.[invalid.op], Object.keys(invalid.args))) {
    const call = `validateTest (fun client -> client.${accessor}().${memberOf({ o: invalid.op })} `
    tests.push(`${call}${pairList(literals(Object.entries(invalid.args)), call.length)})`)
  }

  const create = (props.entity.op as any)?.create
  const params: any[] = routeParams(create)
  if (0 < params.length) {
    const { rest, rivals } = routeCall(create)
    const values = (args: any[]) => pairList(literals(args.map(({ name, value }) => [name, value])), 0)
    tests.push(fsCall('createRouteTest', ['facts', values(params), values(rest), fsList(rivals.map(fsString), 0),
      `(fun client own data ctrl -> client.${accessor}(own).Create(data, ctrl) |> ignore)`]))
    const path = routeDirectPath(model, create)
    if ('' !== path) tests.push(fsCall('directRouteTest', [fsString(path), values(params)]))
  }

  if (null != file) {
    const steps: any[] = flowSteps(file)
    const writes = steps.some((step) => 'create' === step.o ||
      (step.f || []).some((one: any) => 'put' === one.dir))
    functions.push(`let private file (setup: Setup) (run: FileRun) : unit =
${fileBody(entity, file)}
`)
    tests.push(`fileTest ${fsString(file.name)} facts ${fsList([...new Set(steps.map((step) => step.o))].map(fsString))} ` +
      `${writes} file`)
  }

  File({ name: Entity + 'EntityTest.' + target.ext }, () => Content(`// ${Name} SDK test: the ${entity.name} entity.

module ${Name}Sdk.Test.${Entity}EntityTest

open ${Name}Sdk
open ${Name}Sdk.Util

let private facts: EntityFacts =
    { Name = ${fsString(entity.name)}
      File = ${fsString(Entity + 'TestData.json')}
      Entid = ${fsString(env.entid[entity.name])}
      Field = ${fsString(entityRecordIdField(entity))}
      Ids = ${fsList(ids.map(fsString), 12)} }

let private entity: Accessor = fun client -> client.${accessor}()

${functions.map((text) => text + '\n').join('')}let tests =
    suite
        ${fsString(entity.name + ' entity')}
        [ ${indent(tests.join('\n\n'), 10).trim()} ]
`))
})


export {
  TestEntity,
}
