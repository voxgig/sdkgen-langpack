import {
  Content,
  File,
  Folder,
  cmp,
  each,
  entityCollection,
  opReachable,
} from '@voxgig/sdkgen'

import {
  Model,
} from '@voxgig/apidef'

import { leanNamespace, leanString, pointParams } from './utility_lean'
import { TestClean } from './TestClean_lean'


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


function seedLines(e: any, indent: string): string {
  return `${indent}let existing ← SdkRuntime.gp (← SdkRuntime.gp seed "existing") "${e.name}"\n` +
    `${indent}let ids ← keysof existing\n`
}


// A child's create gives its parents too, from a seeded record as list does:
// the seed's new records carry no parent ids.
function createData(e: any, indent: string): string {
  const routed = parents(e, 'create')
  return (routed.length ? seedLines(e, indent) : '') +
    `${indent}let cd ← newRefData seed "${e.name}"\n` + (routed.length
    ? `${indent}if ids.size > 0 then do\n` +
      `${indent}  let rec0 ← SdkUtility.gp existing ids[0]!\n` +
      fill(e, 'create', 'cd', 'rec0', indent + '  ')
    : '')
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

  const offline: string[] = []
  const unchecked: string[] = []
  let offlineDefs = ''
  each(entity, (e: any) => {
    const ns = leanNamespace(e)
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
  let n ← (match items with | .list lid => do pure (← listItems lid).size | _ => pure 0)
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

    // A create gives the record's fields; each call after it gives the id, and
    // its route's other keys from the created record, which holds its parents
    // and the own id fields the mock gives it.
    const canCreate = reaches(e, 'create', [...fieldNames(e), ...parents(e, 'create')])
    if (canCreate && reaches(e, 'remove', ['id', ...parents(e, 'remove')])) {
      emitCheck('create', 'create, load back where a load reaches it, and remove, all in the store.',
        createData(e, '  ') +
        `  let created ← ${ns}.create tclient cd (← emptyMap)
  let cid ← SdkRuntime.gpS created "id"
  if cid == "" then fail "${e.name}.create offline returned no id" else do
${canLoad ? `    let m2 ← newMap #[("id", Value.str cid)]
${fill(e, 'load', 'm2', 'created', '    ')}    let back ← ${ns}.load tclient m2 (← emptyMap)
    if (← SdkRuntime.gpS back "id") == cid then
      pass s!"${e.name}.create/load offline (id={cid})"
    else fail s!"${e.name}.create/load offline mismatch"
` : `    check (SdkUtility.isMapV (← stored tclient "${e.name}" cid)) s!"${e.name}.create offline (id={cid})"
`}    let mr ← newMap #[("id", Value.str cid)]
${fill(e, 'remove', 'mr', 'created', '    ')}    let _ ← ${ns}.remove tclient mr (← emptyMap)
${canLoad ? `    let ctrl ← emptyMap
    let gone ← try ${ns}.load tclient m2 ctrl catch _ => pure .noval
    match gone with
    | Value.map _ => fail s!"${e.name}.remove offline: still present"
    | _ => pass s!"${e.name}.remove offline (id={cid})"
` : `    check (!(SdkUtility.isMapV (← stored tclient "${e.name}" cid))) s!"${e.name}.remove offline (id={cid})"
`}`)
    }

    const field = patchField(e)
    if (canCreate && reaches(e, 'patch', ['id', field, ...parents(e, 'patch')])) {
      emitCheck('patch', 'a patch changes the field it sends, in the store.',
        createData(e, '  ') +
        `  let created ← ${ns}.create tclient cd (← emptyMap)
  let cid ← SdkRuntime.gpS created "id"
  let m ← newMap #[("id", Value.str cid)]
${fill(e, 'patch', 'm', 'created', '  ')}  let d ← newMap #[("id", Value.str cid), (${leanString(field)}, Value.str "PatchedMark")]
  let patched ← ${ns}.patch tclient m d (← emptyMap)
  check (SdkUtility.isMapV patched && (← SdkRuntime.gpS patched "id") == cid
      && (← SdkRuntime.gpS patched ${leanString(field)}) == "PatchedMark")
    s!"${e.name}.patch offline (id={cid})"
`)
    }

    if (0 === checks.length) {
      unchecked.push(leanString(e.name))
      return
    }

    offlineDefs += `/-- ${e.name}: offline (test-mode) entity behaviour. -/
def offline${ns} : SIO Unit := do
  let seedPath := "../.sdk/test/entity/${e.name}/${Name}TestData.json"
  if !(← System.FilePath.pathExists seedPath) then
    IO.println s!"skip - ${e.name}: no seed at {seedPath}"
  else runTest "${e.name} offline" do
    let seed ← SdkJson.jsonRead (← IO.FS.readFile seedPath)
    let tclient ← Sdk.testSdk0 seed
${checks.map((def) => `    ${def} tclient seed\n`).join('')}
`
    offline.push('offline' + ns)
  })

  const live: string[] = []
  let liveDefs = ''
  each(entity, (e: any) => {
    const ns = leanNamespace(e)
    let blocks = ''

    if (reaches(e, 'list', [])) {
      blocks += `  runTest "${e.name}.list" do
    let items ← ${ns}.list client (← emptyMap) (← emptyMap)
    match items with
    | .list lid => pass s!"${e.name}.list -> {(← listItems lid).size} items"
    | _ => fail "${e.name}.list did not return a list"
`
    }

    if (reaches(e, 'create', []) && reaches(e, 'load', ['id', ...parents(e, 'load')]) &&
      reaches(e, 'remove', ['id', ...parents(e, 'remove')])) {
      const data = JSON.stringify(synthData(e.fields))
      blocks += `  runTest "${e.name} round-trip" do
    let d ← SdkJson.jsonRead ${JSON.stringify(data)}
    let created ← ${ns}.create client d (← emptyMap)
    let nid ← SdkRuntime.gpS created "id"
    if nid == "" then fail "${e.name}.create returned no id" else do
      let m ← newMap #[("id", .str nid)]
${fill(e, 'load', 'm', 'created', '      ')}      let back ← ${ns}.load client m (← emptyMap)
      let bid ← SdkRuntime.gpS back "id"
      if bid == nid then pass s!"${e.name}.create/load round-trip (id={nid})"
      else fail s!"${e.name}.load mismatch: {bid} != {nid}"
      let mr ← newMap #[("id", .str nid)]
${fill(e, 'remove', 'mr', 'created', '      ')}      let _ ← ${ns}.remove client mr (← emptyMap)
      pass s!"${e.name}.remove (id={nid})"
`
    }

    if ('' === blocks) return
    liveDefs += `/-- ${e.name}: live list smoke and create / load / remove round-trip. -/
def live${ns} (client : Value) : SIO Unit := do
${blocks}
`
    live.push('live' + ns)
  })


  Folder({ name: 'test' }, () => {
  TestClean({ target })
  File({ name: 'Runner.' + target.ext }, () => {
    Content(`-- ${model.const.Name} SDK test runner (generated by @voxgig/sdkgen).
--
-- OFFLINE lane (always): a test-mode client seeded from the generated entity
-- test data answers operations from an in-memory store — no server needed.
-- LIVE lane (only when SDK_TEST_BASE is set): the same flow over real HTTP.
-- The secret-redaction sweep is its own executable, test/TClean.lean.

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import SdkRuntime
import SdkClient
import TestUtility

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

/-- The first new record the seed holds for an entity, or an empty map when it
    holds none, so a check that creates from it still runs. -/
def newRefData (seed : Value) (entName : String) : SIO Value := do
  let newEnts ← SdkRuntime.gp (← SdkRuntime.gp seed "new") entName
  let refs ← keysof newEnts
  match refs[0]? with
  | some ref => do clone (← SdkRuntime.gp newEnts ref)
  | none => emptyMap

/-- The record a test client's store holds under an id. -/
def stored (tclient : Value) (entName id : String) : SIO Value := do
  SdkRuntime.gp (← SdkRuntime.gp (← SdkRuntime.gp tclient "store") entName) id

/-- A client in test mode, which every SDK has, whatever its entities offer. -/
def testClientCheck : SIO Unit := runTest "test client" do
  check ((← SdkRuntime.gpS (← Sdk.testSdk0 (← emptyMap)) "mode") == "test") "a client is made in test mode"

${offlineDefs}${liveDefs}/-- Each entity's offline checks, run by main. -/
def entityOfflineSuites : Array (SIO Unit) := #[${offline.join(', ')}]

/-- The entities that have none. -/
def uncheckedEntities : Array String := #[${unchecked.join(', ')}]

/-- Each entity's live checks, run by main over one live client. -/
def entityLiveSuites : Array (Value → SIO Unit) := #[${live.join(', ')}]

def defaultBase : String := "http://localhost:8901"

def main : IO UInt32 := do
  let liveBase ← IO.getEnv "SDK_TEST_BASE"
  -- A context of its own for each entity: nothing a context holds is freed.
  for suite in #[testClientCheck] ++ entityOfflineSuites do
    suite.run (← mkCtx)
  for name in uncheckedEntities do
    IO.println s!"skip - {name}: no operation of this entity has an offline check"
  let ctx ← mkCtx
  match liveBase with
  | none => IO.println "skip - live lane (set SDK_TEST_BASE to enable)"
  | some base => do
    let live : SIO Unit := do
      let client ← Sdk.newSdk (← TestUtility.withRequired
        (← TestUtility.atPath (← newMap #[("base", .str base)])))
      for suite in entityLiveSuites do
        suite client
    live.run ctx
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
