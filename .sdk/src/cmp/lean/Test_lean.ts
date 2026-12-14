import {
  Content,
  File,
  Folder,
  cmp,
  each,
  entityCollection,
  fact,
  opReachable,
} from '@voxgig/sdkgen'

import {
  KIT,
  Model,
} from '@voxgig/apidef'

import { leanString } from './utility_lean'


// A call names no action, so it reaches only a plain route whose
// placeholders it gives.
function reaches(e: any, op: string, given: string[]): boolean {
  const o = (e.op || {})[op]
  return null != o && opReachable(o, given)
}


function fieldNames(e: any): string[] {
  return Object.values(e.fields || {}).map((f: any) => f?.n)
    .filter((n: any) => 'string' === typeof n && 'id' !== n)
}


// True when an op selects a single record by path params — i.e. loading it by
// id is meaningful. A load whose every point is param-free is a singleton
// endpoint (`/current`): passing it an id matches no point at all, and the
// runtime raises `has no matching endpoint`.
function selectsByParams(op: any): boolean {
  if (null == op) return false
  const points = op.points || []
  for (const pt of points) {
    const params = ((pt.g || {}).params) || []
    if (0 < params.length) return true
  }
  return false
}


// Every path parameter an operation's points declare, as the generated
// config carries them (point.args.params[].name).
function pointParams(op: any): string[] {
  const vals = (x: any): any[] => null == x ? [] : Array.isArray(x) ? x : Object.values(x)
  const names: string[] = []
  for (const pt of vals(op?.points)) {
    if (null == pt || false === pt.a) continue
    for (const p of vals(pt.g?.params)) {
      if (null != p && false !== p.a && 'string' === typeof p.n && !names.includes(p.n)) {
        names.push(p.n)
      }
    }
  }
  return names
}


function synthData(fields: any): any {
  const o: any = {}
  each(fields, (f: any) => {
    if (f.r && f.n !== 'id') {
      const t = String(f.t || '').toLowerCase()
      o[f.n] =
        (t.includes('number') || t.includes('integer') || t.includes('decimal')) ? 42
          : t.includes('bool') ? true
            : 'leantest'
    }
  })
  return o
}


// A child's route names its parents, so each call gives them with its id.
function parents(e: any, op: string): string[] {
  return pointParams((e.op || {})[op]).filter((n) => 'id' !== n)
}


// Each parent of the op's route, copied into a match from a record.
function fill(e: any, op: string, mv: string, from: string, indent: string): string {
  return parents(e, op).map((n) =>
    `${indent}SdkUtility.sp ${mv} ${leanString(n)} (← SdkUtility.gp ${from} ${leanString(n)})\n`).join('')
}


// A child's create gives its parents too, from a seeded record as list does:
// the seed's new records carry no parent ids.
function createData(e: any, indent: string): string {
  const routed = parents(e, 'create')
  return `${indent}let cd ← newRefData seed "${e.name}"\n` + (routed.length
    ? `${indent}if ids.size > 0 then do\n` +
      `${indent}  let rec0 ← SdkUtility.gp existing ids[0]!\n` +
      fill(e, 'create', 'cd', 'rec0', indent + '  ')
    : '')
}


// A call on a record it created gives the record's own value for each
// parameter of its route, else the seed's: a route may name a parameter for
// its entity (`<entity>_id`) that a created record does not hold.
function routeFill(e: any, op: string, mv: string, indent: string): string {
  return parents(e, op).map((n) =>
    `${indent}SdkUtility.sp ${mv} ${leanString(n)} (← routeArg created existing ids ${leanString(n)})\n`).join('')
}


function seedLines(e: any, indent: string): string {
  return `${indent}let existing ← SdkRuntime.gp (← SdkRuntime.gp seed "existing") "${e.name}"\n` +
    `${indent}let ids ← keysof existing\n`
}


function patchField(e: any): string {
  const routed = parents(e, 'patch')
  return Object.keys(e.fields || {}).find((k) =>
    k !== 'id' && !k.endsWith('$') && !routed.includes(k)) || 'name'
}


const Test = cmp(async function Test(props: any) {
  const ctx$ = props.ctx$
  const target = props.target
  const model: Model = ctx$.model

  const entity = each(entityCollection(model))
    .filter((e: any) => false !== e.active)

  let offline = ''
  let offlineDefs = ''
  each(entity, (e: any) => {
    const ns = e.name.charAt(0).toUpperCase() + e.name.slice(1)
    const Name = e.Name || (e.name.charAt(0).toUpperCase() + e.name.slice(1))
    const ops = e.op || {}

    const checks: string[] = []
    const emitCheck = (kind: string, doc: string, body: string) => {
      const def = kind + 'Offline' + ns
      offlineDefs += `/-- ${e.name}: ${doc} -/
def ${def} (tclient seed : Value) : SIO Unit := runTest "${e.name}.${kind} offline" do
${body}
`
      checks.push(def)
    }

    const listed = parents(e, 'list')
    if (reaches(e, 'list', listed)) {
      emitCheck('list', 'list returns every seeded entity.', seedLines(e, '  ') +
        `  let lm ← emptyMap
${listed.length ? `  if ids.size > 0 then do
    let rec0 ← SdkUtility.gp existing ids[0]!
${fill(e, 'list', 'lm', 'rec0', '    ')}` : ''}  let items ← ${ns}.list tclient lm (← emptyMap)
  let n ← (match items with | Value.list lid => do pure (← listItems lid).size | _ => pure 0)
  if n == ids.size then pass s!"${e.name}.list offline -> {n} seeded"
  else fail s!"${e.name}.list offline: got {n}, want {ids.size}"
`)
    }

    const canLoad = reaches(e, 'load', ['id', ...parents(e, 'load')])
    if (canLoad && selectsByParams(ops.load)) {
      emitCheck('load', 'load the first seeded entity by id.', seedLines(e, '  ') +
        `  if ids.size > 0 then do
    let wid := ids[0]!
    let m ← newMap #[("id", Value.str wid)]
${parents(e, 'load').length ? `    let rec0 ← SdkUtility.gp existing wid
${fill(e, 'load', 'm', 'rec0', '    ')}` : ''}    let got ← ${ns}.load tclient m (← emptyMap)
    let gid ← SdkRuntime.gpS got "id"
    if gid == wid then pass s!"${e.name}.load offline (id={wid})"
    else fail s!"${e.name}.load offline: got {gid}, want {wid}"
`)
    }

    // A create gives the record's fields; each call after it gives the id.
    const canCreate = reaches(e, 'create', [...fieldNames(e), ...parents(e, 'create')])
    if (canCreate && reaches(e, 'remove', ['id', ...parents(e, 'remove')])) {
      const seeded = 0 < parents(e, 'create').length + parents(e, 'remove').length +
        (canLoad ? parents(e, 'load').length : 0)
      emitCheck('create', 'create, load back where a load reaches it, and remove, all in the store.',
        (seeded ? seedLines(e, '  ') : '') + createData(e, '  ') +
        `  let created ← ${ns}.create tclient cd (← emptyMap)
  let cid ← SdkRuntime.gpS created "id"
  if cid == "" then fail "${e.name}.create offline returned no id" else do
${canLoad ? `    let m2 ← newMap #[("id", Value.str cid)]
${routeFill(e, 'load', 'm2', '    ')}    let back ← ${ns}.load tclient m2 (← emptyMap)
    if (← SdkRuntime.gpS back "id") == cid then
      pass s!"${e.name}.create/load offline (id={cid})"
    else fail s!"${e.name}.create/load offline mismatch"
` : `    check (SdkUtility.isMapV (← stored tclient "${e.name}" cid)) s!"${e.name}.create offline (id={cid})"
`}    let mr ← newMap #[("id", Value.str cid)]
${routeFill(e, 'remove', 'mr', '    ')}    let _ ← ${ns}.remove tclient mr (← emptyMap)
${canLoad ? `    let gone ← ${ns}.load tclient m2 (← emptyMap)
    match gone with
    | Value.map _ => fail s!"${e.name}.remove offline: still present"
    | _ => pass s!"${e.name}.remove offline (id={cid})"
` : `    check (!(SdkUtility.isMapV (← stored tclient "${e.name}" cid))) s!"${e.name}.remove offline (id={cid})"
`}`)
    }

    const field = patchField(e)
    if (canCreate && reaches(e, 'patch', ['id', field, ...parents(e, 'patch')])) {
      const seeded = 0 < parents(e, 'create').length + parents(e, 'patch').length
      emitCheck('patch', 'a patch changes the field it sends, in the store.',
        (seeded ? seedLines(e, '  ') : '') + createData(e, '  ') +
        `  let created ← ${ns}.create tclient cd (← emptyMap)
  let cid ← SdkRuntime.gpS created "id"
  let m ← newMap #[("id", Value.str cid)]
${routeFill(e, 'patch', 'm', '  ')}  let d ← newMap #[("id", Value.str cid), (${leanString(field)}, Value.str "PatchedMark")]
  let patched ← ${ns}.patch tclient m d (← emptyMap)
  check (SdkUtility.isMapV patched && (← SdkRuntime.gpS patched "id") == cid
      && (← SdkRuntime.gpS patched ${leanString(field)}) == "PatchedMark")
    s!"${e.name}.patch offline (id={cid})"
`)
    }

    if (0 === checks.length) return

    offline += `    -- ${e.name}: offline (test-mode) entity behaviour
    (do
      let seedPath := "../.sdk/test/entity/${e.name}/${Name}TestData.json"
      if !(← System.FilePath.pathExists seedPath) then
        IO.println s!"skip - ${e.name}: no seed at {seedPath}"
      else runTest "${e.name} offline" do
        let seed ← SdkJson.jsonRead (← IO.FS.readFile seedPath)
        let tclient ← Sdk.testSdk0 seed
${checks.map((def) => `        ${def} tclient seed\n`).join('')})
`
  })

  let blocks = ''
  each(entity, (e: any) => {
    const ns = e.name.charAt(0).toUpperCase() + e.name.slice(1)

    if (reaches(e, 'list', [])) {
      blocks += `    -- ${e.name}: list smoke
    (runTest "${e.name}.list" do
      let items ← ${ns}.list client (← emptyMap) (← emptyMap)
      match items with
      | Value.list lid => pass s!"${e.name}.list -> {(← listItems lid).size} items"
      | _ => fail "${e.name}.list did not return a list")
`
    }

    if (reaches(e, 'create', []) && reaches(e, 'load', ['id', ...parents(e, 'load')]) &&
      reaches(e, 'remove', ['id', ...parents(e, 'remove')])) {
      const data = JSON.stringify(synthData(e.fields))
      blocks += `    -- ${e.name}: create / load / remove round-trip
    (runTest "${e.name} round-trip" do
      let d ← SdkJson.jsonRead ${JSON.stringify(data)}
      let created ← ${ns}.create client d (← emptyMap)
      let nid ← SdkRuntime.gpS created "id"
      if nid == "" then fail "${e.name}.create returned no id" else do
        let m ← newMap #[("id", .str nid)]
${fill(e, 'load', 'm', 'created', '        ')}        let back ← ${ns}.load client m (← emptyMap)
        let bid ← SdkRuntime.gpS back "id"
        if bid == nid then pass s!"${e.name}.create/load round-trip (id={nid})"
        else fail s!"${e.name}.load mismatch: {bid} != {nid}"
        let mr ← newMap #[("id", .str nid)]
${fill(e, 'remove', 'mr', 'created', '        ')}        let _ ← ${ns}.remove client mr (← emptyMap)
        pass s!"${e.name}.remove (id={nid})")
`
    }
  })

  const liveBlocks = blocks.split('\n').map((l) => l ? '  ' + l : l).join('\n')

  // A `do` block whose last statement is a `let` is a type error in Lean
  // ("the rest of the do block has monadic result type"), and an entirely
  // empty one does not parse at all. An API whose entities offer no op these
  // lanes can drive leaves both empty, so terminate them explicitly.
  const offlineBody = '' === offline ? '    pure ()\n' : offline
  const liveBody = '' === blocks ? '      pure ()\n' : liveBlocks

  // The secret-redaction sweep's candidate operations: every entity op this
  // SDK offers that a call without an action reaches, list and load first.
  // Lean has no reflection, so they are listed at generation time.
  const authFact = fact(model.main[KIT], 'auth')
  const auth = {
    suppressed: authFact.suppressed,
    where: authFact.in,
    name: 'header' === authFact.in ? authFact.name.toLowerCase() : authFact.name,
    basic: authFact.basic,
  }
  const slotRead = 'query' === auth.where
    ? `SdkRuntime.gpS (← SdkRuntime.gp spec "query") ${leanString(auth.name)}`
    : `headerOf (← SdkRuntime.gp spec "headers") ${leanString('cookie' === auth.where ? 'cookie' : auth.name)}`
  const slotMasked = 'query' === auth.where ? 'slot == mask'
    : 'cookie' === auth.where ? 'containsStr slot mask' : 'slot.endsWith mask'
  const rank: Record<string, number> = { list: 0, load: 1 }
  const candidates: string[] = []
  each(entity, (e: any) => {
    const ns = e.name.charAt(0).toUpperCase() + e.name.slice(1)
    const ops = Object.keys(e.op || {})
      .filter((op) => ['list', 'load', 'create', 'update', 'patch', 'remove'].includes(op))
      .filter((op) => opReachable(e.op[op], pointParams(e.op[op])))
      .sort((a, b) => (rank[a] ?? 2) - (rank[b] ?? 2))
    for (const op of ops) {
      const call = 'update' === op || 'patch' === op
        ? `${ns}.${op} c m (← emptyMap) ctrl`
        : `${ns}.${op} c m ctrl`
      const params = pointParams(e.op[op]).map(leanString).join(', ')
      candidates.push(`  { name := "${e.name}.${op}", params := #[${params}],\n` +
        `    run := fun c m ctrl => do ${call} }`)
    }
  })
  const candidateBody = 0 === candidates.length ? '' : '\n' + candidates.join(',\n')

  Folder({ name: 'test' }, () => {
  File({ name: 'Runner.' + target.ext }, () => {
    Content(`-- ${model.const.Name} SDK test runner (generated by @voxgig/sdkgen).
--
-- OFFLINE lane (always): a test-mode client seeded from the generated entity
-- test data answers operations from an in-memory store — no server needed.
-- LIVE lane (only when SDK_TEST_BASE is set): the same flow over real HTTP.
-- CLEAN lane (always): the secret-redaction sweep over a scripted transport.

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import SdkRuntime
import SdkClient

open VoxgigStruct

initialize npass : IO.Ref Nat ← IO.mkRef 0
initialize nfail : IO.Ref Nat ← IO.mkRef 0

def pass (msg : String) : SIO Unit := do
  npass.modify (· + 1)
  IO.println s!"ok   - {msg}"

def fail (msg : String) : SIO Unit := do
  nfail.modify (· + 1)
  IO.println s!"FAIL - {msg}"

def check (cond : Bool) (msg : String) : SIO Unit := do
  if cond then pass msg else fail msg

/-- A check's exception is that check's failure, so the run reaches its tally. -/
def runTest (name : String) (act : SIO Unit) : SIO Unit := do
  try act catch err => fail s!"{name}: {err}"

-- ---------------------------------------------------------------------------
-- The secret-redaction sweep. Every credential slot holds a canary, every
-- diagnostic feature this SDK carries is switched on, a real operation runs
-- through every outcome, and every string that leaves the SDK is searched
-- for the canaries and their encoded forms. The second half switches clean
-- off and requires the canary to show, so a sweep that cannot see a leak
-- fails rather than passing.
-- ---------------------------------------------------------------------------

-- Generated: the credential's wire placement is fixed when the SDK is built.
-- Placement: ${auth.where} (${auth.name}), basic: ${auth.basic}.
def authSuppressed : Bool := ${auth.suppressed ? 'true' : 'false'}

def canaryApikey : String := "CANARY-APIKEY-k9x2m7q4p1"
def canarySecret : String := "CANARY-SECRET-w3e8r5t2y6"
def canaryHeader : String := "CANARY-HEADER-z1x4c7v0b3"
def canaryValue : String := "CANARY-VALUE-n5m8b2v9c4"
def mask : String := "[redacted]"

/-- Every form a canary can travel in. -/
def canaryForms : SIO (Array String) := do
  let mut out : Array String := #[]
  for v in #[canaryApikey, canarySecret, canaryHeader, canaryValue] do
    let pe ← match (← escurl (.str v)) with | .str s => pure s | _ => pure v
    out := out ++ #[v, SdkUtility.base64Encode v, pe]
  pure (out.push (SdkUtility.base64Encode (canaryApikey ++ ":" ++ canarySecret)))

def containsStr (text pat : String) : Bool := (text.splitOn pat).length > 1

def leaksIn (fs : Array String) (text : String) : Array String :=
  fs.filter (containsStr text)

initialize cleanSinks : IO.Ref (Array (String × String)) ← IO.mkRef #[]

def pushSink (name text : String) : SIO Unit := cleanSinks.modify (·.push (name, text))

def pushValue (name : String) (v : Value) : SIO Unit := do
  pushSink (name ++ ":json") (← jsonify v (← newMap #[("indent", .num 0.0)]))
  pushSink (name ++ ":string") (← stringify v)

/-- Header maps keep the caller's spelling; the assertion should not care. -/
def headerOf (m : Value) (name : String) : SIO String := do
  match m with
  | .map _ => pure (SdkUtility.vs (← SdkFeature.headerCI m name))
  | _ => pure ""

/-- What a spec carries where the credential travels, and whether that is
    masked: a query parameter whole, within the cookie header, or after the
    scheme's prefix in its header. -/
def credentialSlot (spec : Value) : SIO (String × Bool) := do
  let slot ← ${slotRead}
  pure (slot, ${slotMasked})

def numOf (v : Value) : Float := match v with | .num n => n | _ => -1.0

def responseOf (status : Float) (body : Value) (headers : Array (String × Value)) : SIO Value := do
  let h ← newMap (#[("content-type", Value.str "application/json")] ++ headers)
  newMap #[("status", .num status), ("statusText", .str (if status < 400.0 then "OK" else "ERR")),
           ("headers", h), ("body", body)]

structure Scenario where
  name : String
  respond : String → SIO Value

def scenarioOk : Scenario := { name := "ok", respond := fun _ => do
  responseOf 200.0 (← newMap #[("id", .str "i1"), ("name", .str "n1")])
    #[("x-session-token", .str "RESP-TOKEN-a1b2c3d4e5")] }
def scenarioNotfound : Scenario := { name := "notfound", respond := fun _ => do
  responseOf 404.0 (← newMap #[("error", .str "no such record")]) #[] }
def scenarioServer : Scenario := { name := "server", respond := fun _ => do
  responseOf 500.0 (← newMap #[("error", .str "boom")]) #[] }
-- A transport failure is thrown, quoting the URL as a client library would.
def scenarioTransport : Scenario := { name := "transport", respond := fun url => do
  throw (IO.userError s!"socket hang up (URL was: \\"{url}\\")") }
def scenarioNotjson : Scenario := { name := "notjson", respond := fun _ => do
  responseOf 200.0 (.str "<html>") #[] }

def scenarios : Array Scenario :=
  #[scenarioOk, scenarioNotfound, scenarioServer, scenarioTransport, scenarioNotjson]

/-- A live client over the scenario's transport, every diagnostic feature the
    config carries switched on, and a capture feature that serialises the
    context from inside the pipeline (what a hook author would log). -/
def makeCleanSdk (sc : Scenario) (cleanopts : Option (Array (String × Value)))
    (extra : Array SdkFeature.Feature := #[]) : SIO Value := do
  let feature ← emptyMap
  let config ← SdkJson.jsonRead SdkConfig.configJson
  let cfeat ← SdkRuntime.gp config "feature"
  for name in #["log", "debug", "audit", "telemetry", "cost", "metrics", "clienttrack"] do
    if SdkUtility.isMapV (← SdkRuntime.gp cfeat name) then
      SdkUtility.sp feature name (← newMap #[("active", .bool true)])
  let headers ← newMap #[("X-Custom-Token", .str canaryHeader)]
  let opts ← newMap #[("apikey", .str canaryApikey), ("secret", .str canarySecret),
                      ("headers", headers), ("feature", feature)]
  -- none builds the client with no clean block at all, as most callers do.
  if let some more := cleanopts then
    SdkUtility.sp opts "clean" (← newMap (#[("values", Value.str canaryValue)] ++ more))
  let client ← SdkRuntime.mkClientWith opts SdkConfig.configJson
    (fun _ url _ => do pure ((← sc.respond url), none))
  let capture : SdkFeature.Feature := { name := "capture", hook := fun stage ctx => do
    if stage == "PreRequest" || stage == "PreResponse" || stage == "PreUnexpected" then
      pushValue ("ctx@" ++ stage) (← SdkUtility.contextJson ctx) }
  for f in (#[capture] ++ extra) do
    let id ← SdkFeature.registerFeature f
    match (← SdkRuntime.gp client "features") with
    | .list lid => setListItems lid ((← listItems lid).push (.num id.toFloat))
    | _ => SdkUtility.sp client "features" (← newList #[.num id.toFloat])
    SdkUtility.sp (← SdkUtility.gpMap client "featureopts") f.name (← newMap #[("active", .bool true)])
  pure client

/-- A feature that throws from inside the pipeline at the named stages,
    quoting the request it saw: an error makeError never handled. -/
def throwFeature (stages : Array String) : SdkFeature.Feature := { name := "throwhook", hook := fun stage ctx => do
  if stages.contains stage then
    let spec ← jsonify (← SdkRuntime.gp ctx "spec") (← newMap #[("indent", .num 0.0)])
    throw (IO.userError ("hook saw " ++ spec)) }

structure Candidate where
  name : String
  params : Array String
  run : Value → Value → Value → SIO Value

def candidates : Array Candidate := #[${candidateBody}
  ]

/-- An operation and the match it completes with. -/
abbrev Target := Candidate × Array (String × Value)

/-- The options given, plus each option the config's credential list names
    that they leave out, set to the value given. -/
def withCredential (value : String) (opts : Array (String × Value)) :
    SIO (Array (String × Value)) := do
  let mut all := opts
  match (← SdkRuntime.gp (← SdkJson.jsonRead SdkConfig.configJson) "credential") with
  | .list i =>
    for n in (← listItems i) do
      if let .str s := n then
        if !(all.any (·.1 == s)) then all := all.push (s, .str value)
  | _ => pure ()
  pure all

/-- The first operation that completes against a plain 200: with no
    arguments, else with every path parameter its points declare filled in. -/
def usableOp : SIO (Option Target) := do
  for c in candidates do
    for m in #[(#[] : Array (String × Value)), c.params.map (fun p => (p, Value.str "p1"))] do
      let client ← SdkRuntime.mkClientWith
        (← newMap (← withCredential canaryApikey #[("apikey", .str canaryApikey)])) SdkConfig.configJson
        (fun _ _ _ => do pure ((← responseOf 200.0 (← newMap #[("id", .str "i1")]) #[]), none))
      let ok ← try (do let _ ← c.run client (← newMap m) (← emptyMap); pure true) catch _ => pure false
      if ok then return some (c, m)
  pure none

initialize lastThrown : IO.Ref String ← IO.mkRef ""

def sameMap : Value → Value → Bool
  | .map a, .map b => a == b
  | _, _ => false

/-- Runs the operation and sweeps what it left; true when it failed. -/
def drive (client : Value) (target : Target) (ctrl : Value) : SIO Bool := do
  -- A caller may keep the record it passed rather than read ctrl.explain.
  let held ← SdkRuntime.gp ctrl "explain"
  lastThrown.set ""
  let mut threw := false
  try
    let out ← target.1.run client (← newMap target.2) ctrl
    pushValue "result" out
  catch e =>
    pushSink "error:message" (toString e)
    lastThrown.set (toString e)
    threw := true
  let e ← SdkRuntime.gp ctrl "err"
  if SdkUtility.isMapV e then pushValue "error" e
  let ex ← SdkRuntime.gp ctrl "explain"
  if SdkUtility.isMapV ex then pushValue "explain" ex
  if SdkUtility.isMapV held && !sameMap held ex then pushValue "explain:held" held
  -- Every feature's records sit in the client's track buckets.
  pushValue "track" (← SdkRuntime.gp client "track")
  pure (threw || SdkUtility.isMapV e)

def variants : Array (String × SIO Value) := #[
  ("throw", emptyMap),
  ("explain", do newMap #[("explain", ← emptyMap)]),
  ("nothrow", do newMap #[("throw", .bool false), ("explain", ← emptyMap)]) ]

def skipLine : String :=
  "SKIP clean: no operation of this SDK completes against a plain 200; nothing to sweep"

def cleanSweep : SIO Unit := do
  match (← usableOp) with
  | none => IO.println skipLine
  | some target =>
    cleanSinks.set #[]
    let mut errors : Array (String × Value) := #[]
    let mut explains : Array (String × Value) := #[]
    for sc in scenarios do
      for (vname, mk) in variants do
        let client ← makeCleanSdk sc (some #[])
        let ctrl ← mk
        let _ ← drive client target ctrl
        let key := sc.name ++ "/" ++ vname
        let e ← SdkRuntime.gp ctrl "err"
        if SdkUtility.isMapV e then errors := errors.push (key, e)
        let ex ← SdkRuntime.gp ctrl "explain"
        if SdkUtility.isMapV ex then explains := explains.push (key, ex)
        -- The client is a struct value whose serialisation IS its options
        -- map (documented as the raw credential), so it is not a surface.
    -- A credential mistyped as a map, with and without a clean block. Lean's
    -- makeOptions validates nothing, so only a project that requires the
    -- credential refuses it: what an operation on that client leaves, or the
    -- refusal, is swept instead.
    for withClean in #[true, false] do
      let mopts ← newMap #[("apikey", ← newMap #[("value", .str canaryApikey)])]
      if withClean then SdkUtility.sp mopts "clean" (← newMap #[("values", .str canaryValue)])
      try
        let mclient ← SdkRuntime.mkClientWith mopts SdkConfig.configJson
          (fun _ url _ => do pure ((← scenarioNotfound.respond url), none))
        let _ ← drive mclient target (← emptyMap)
      catch e => pushSink "error:message" (toString e)
    -- An error a feature hook throws, quoting the request, skips makeError,
    -- and so does the explain record it leaves behind. This catch path fires
    -- no PreUnexpected, so the 404 reaches that hook through failOp.
    for (sc, stages) in #[(scenarioOk, #["PreResponse"]), (scenarioOk, #["PreResponse", "PreUnexpected"]),
                          (scenarioNotfound, #["PreUnexpected"])] do
      let hooked ← makeCleanSdk sc (some #[]) #[throwFeature stages]
      let failed ← drive hooked target (← newMap #[("explain", ← emptyMap)])
      let label := String.intercalate " " stages.toList
      check (failed && containsStr (← lastThrown.get) "hook saw")
        s!"clean: the throwing hook fails the operation ({label})"
    -- Most callers pass no clean block; the defaults alone must mask.
    for sc in #[scenarioNotfound, scenarioTransport] do
      let bare ← makeCleanSdk sc none
      let _ ← drive bare target (← newMap #[("explain", ← emptyMap)])
    let fs ← canaryForms
    let swept ← cleanSinks.get
    let leaked := swept.filter (fun (_, t) => (leaksIn fs t).size > 0)
    IO.println s!"clean: swept {swept.size} surface(s), {leaked.size} leak(s)"
    for (n, t) in leaked do
      IO.println s!"  leak: {n} [{", ".intercalate (leaksIn fs t).toList}]"
    check (leaked.size == 0) "clean: no credential leaves the SDK in any form"
    -- The positive half: the slot the credential travelled in is masked, and
    -- an unregistered token in a response header is masked by name.
    match errors.find? (·.1 == "notfound/throw") with
    | none => fail "clean: the 404 scenario must throw"
    | some (_, e) =>
      check (numOf (← SdkRuntime.gp e "status") == 404.0) "clean: the 404 error carries its status"
      let spec ← SdkRuntime.gp e "spec"
      let (slot, masked) ← credentialSlot spec
      check (authSuppressed || masked) s!"clean: the credential slot is masked ({slot})"
      check ((← headerOf (← SdkRuntime.gp spec "headers") "x-custom-token") == mask)
        "clean: the custom token header is masked"
    match explains.find? (·.1 == "ok/explain") with
    | none => fail "clean: the explain variant must fill the record"
    | some (_, ex) =>
      let res ← SdkRuntime.gp ex "result"
      check (SdkUtility.isMapV res) "clean: the explain record carries the result"
      check ((← headerOf (← SdkRuntime.gp res "headers") "x-session-token") == mask)
        "clean: a response token is masked by name"

def cleanSensitivity : SIO Unit := do
  match (← usableOp) with
  | none => IO.println skipLine
  | some target =>
    cleanSinks.set #[]
    let client ← makeCleanSdk scenarioNotfound (some #[("active", .bool false)])
    let ctrl ← emptyMap
    let _ ← drive client target ctrl
    let fs ← canaryForms
    let swept ← cleanSinks.get
    check ((swept.filter (fun (_, t) => (leaksIn fs t).size > 0)).size > 0)
      "clean: with clean off, the canary shows (the sweep can see a leak)"
    let e ← SdkRuntime.gp ctrl "err"
    let text ← jsonify (← SdkRuntime.gp e "spec") (← newMap #[("indent", .num 0.0)])
    check (authSuppressed || containsStr text canaryApikey ||
           containsStr text (SdkUtility.base64Encode (canaryApikey ++ ":" ++ canarySecret)))
      "clean: the raw spec carries the credential when clean is off"
    -- Explaining a failure must not cost it its error.
    let ectrl ← newMap #[("explain", ← emptyMap)]
    let _ ← drive (← makeCleanSdk scenarioNotfound (some #[("active", .bool false)])) target ectrl
    let plain ← SdkRuntime.gpS e "message"
    let explained ← SdkRuntime.gpS (← SdkRuntime.gp ectrl "err") "message"
    check (plain != "" && explained == plain)
      s!"clean: with clean off, explain keeps the error ({explained})"

/-- The first new record the seed holds for an entity, or an empty map when it
    holds none, so a check that creates from it still runs. -/
def newRefData (seed : Value) (entName : String) : SIO Value := do
  let newEnts ← SdkRuntime.gp (← SdkRuntime.gp seed "new") entName
  let refs ← keysof newEnts
  match refs[0]? with
  | some ref => do clone (← SdkRuntime.gp newEnts ref)
  | none => emptyMap

/-- A route parameter's value for a call on a record: the record's own, else
    the first seeded record's. -/
def routeArg (record existing : Value) (ids : Array String) (name : String) : SIO Value := do
  let own ← SdkUtility.gp record name
  if !(SdkUtility.isNov own) || ids.size == 0 then pure own
  else SdkUtility.gp (← SdkUtility.gp existing ids[0]!) name

/-- The record a test client's store holds under an id. -/
def stored (tclient : Value) (entName id : String) : SIO Value := do
  SdkRuntime.gp (← SdkRuntime.gp (← SdkRuntime.gp tclient "store") entName) id

${offlineDefs}def defaultBase : String := "http://localhost:8901"

def main : IO UInt32 := do
  let liveBase ← IO.getEnv "SDK_TEST_BASE"
  let ctx ← mkCtx
  let offline : SIO Unit := do
${offlineBody}  offline.run ctx
  let sweep : SIO Unit := do
    runTest "clean sweep" cleanSweep
    runTest "clean sensitivity" cleanSensitivity
  sweep.run ctx
  match liveBase with
  | none => IO.println "skip - live lane (set SDK_TEST_BASE to enable)"
  | some base => do
    let live : SIO Unit := do
      let opts ← newMap #[("base", .str base)]
      let client ← Sdk.newSdk opts
${liveBody}    live.run ctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"PASS {p}  FAIL {f}"
  if f > 0 then return 1 else return 0
`)
  })
  })
})


export {
  Test
}
