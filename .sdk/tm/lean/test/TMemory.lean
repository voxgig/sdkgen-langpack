/- ProjectName SDK memory test.

   Each operation runs in voxgig/struct's `scope`, which releases the heap
   slots and the function, modify and injection ids it made, apart from what
   its result holds and what it wrote into older nodes. This suite measures
   that against a transport whose store is Lean data, so nothing on the heap
   belongs to the store.

   A. With the features that keep no records on, the function, modify and
      injection arrays stay at their warmed-up sizes, and the node heap grows
      by exactly the slots reachable from what each call returned and from
      the error it left on the caller's options. The same loop run without
      the scope fails that check.
   B. The same calls, each in a scope of the test's own that returns a
      scalar, leave all four arrays at their warmed-up sizes.
   C. Each feature that keeps records, alone, grows the heap by a stated
      count per operation, or per retry. -/

import Std.Data.HashSet
import VoxgigStruct
import SdkJson
import SdkOption
import SdkUtility
import SdkFeature
import SdkFeatures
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

def gp := SdkUtility.gp
def gpS := SdkUtility.gpS

def memConfig : String := r#"{
  "main": {"name": "Mem"},
  "options": {"base": "http://api.test", "headers": {"content-type": "application/json"}},
  "entity": {
    "item": {"name": "item", "op": {
      "list": {"name": "list", "points": [{"kind": "http", "method": "GET",
        "parts": ["item"], "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {}, "select": {}}]},
      "load": {"name": "load", "points": [{"kind": "http", "method": "GET",
        "parts": ["item", "{id}"], "params": ["id"],
        "transform": {"req": "`reqdata`", "res": {"id": "`body.id`", "title": "`body.title`"}},
        "args": {"params": [{"name": "id"}]}, "select": {}}]},
      "create": {"name": "create", "points": [{"kind": "http", "method": "POST",
        "parts": ["item"], "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {}, "select": {}}]},
      "update": {"name": "update", "points": [{"kind": "http", "method": "PUT",
        "parts": ["item", "{id}"], "params": ["id"],
        "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"params": [{"name": "id"}]}, "select": {}}]},
      "patch": {"name": "patch", "points": [{"kind": "http", "method": "PATCH",
        "parts": ["item", "{id}"], "params": ["id"],
        "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"params": [{"name": "id"}]}, "select": {}}]},
      "remove": {"name": "remove", "points": [{"kind": "http", "method": "DELETE",
        "parts": ["item", "{id}"], "params": ["id"],
        "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"params": [{"name": "id"}]}, "select": {}}]}
    }}
  }
}"#

/-- The memory model with this SDK's features, which these clients switch on.
    Its load shapes a record, which takes functions and injections; a transform
    of one path takes none. -/
def memFeatured : SIO String := do
  let config ← SdkJson.jsonRead memConfig
  SdkUtility.sp config "feature" (← SdkUtility.gp (← SdkJson.jsonRead SdkConfig.configJson) "feature")
  jsonEncode config

/-- A server whose records are Lean data. `/item/fail-*` answers 500, and
    `/item/flaky-*` answers 503 to its first request and 200 to the next. -/
structure Server where
  records : IO.Ref (Array (String × SdkUtility.Frozen))
  flaked : IO.Ref (Array String)
  seq : IO.Ref Nat

def mkServer : SIO Server := do
  pure { records := ← IO.mkRef #[], flaked := ← IO.mkRef #[], seq := ← IO.mkRef 0 }

def reply (status : Float) (body : Value) (headers : Array (String × Value) := #[])
    : SIO (Value × Option Value) := do
  pure (← newMap #[("status", .num status), ("statusText", .str "S"), ("body", body),
    ("headers", ← newMap headers)], none)

def lastSeg (u : String) : String :=
  let path := (u.splitOn "?").headD u
  (path.splitOn "/").getLastD ""

def serve (sv : Server) : SdkFeature.Fetcher := fun _ u f => do
  let method ← gpS f "method"
  let id := lastSeg u
  let body ← match (← gp f "body") with
    | .str t => try SdkJson.jsonRead t catch _ => pure .noval
    | other => pure other
  if id.startsWith "fail-" then return ← reply 500.0 (← emptyMap)
  if id.startsWith "flaky-" then
    if !(← sv.flaked.get).contains id then
      sv.flaked.modify (·.push id)
      return ← reply 503.0 (← emptyMap) #[("Retry-After", .str "0")]
    return ← reply 200.0 (← newMap #[("id", .str id), ("title", .str "flaky")])
  let find : SIO (Option SdkUtility.Frozen) := do
    pure (((← sv.records.get).find? (·.1 == id)).map (·.2))
  match method with
  | "POST" =>
    let n ← sv.seq.modifyGet fun k => (k + 1, k + 1)
    let rid := s!"r{n}"
    let rec ← newMap #[("id", .str rid), ("title", .str (← gpS body "title"))]
    sv.records.modify (·.push (rid, .leaf .noval))
    let fz ← SdkUtility.freeze rec
    sv.records.modify (·.map fun (k, v) => if k == rid then (k, fz) else (k, v))
    reply 200.0 rec
  | "PUT" | "PATCH" =>
    match ← find with
    | none => reply 404.0 (← emptyMap)
    | some fz =>
      let rec ← SdkUtility.thaw fz
      for (k, v) in (← mapEntriesOf body) do
        SdkUtility.sp rec k v
      let nf ← SdkUtility.freeze rec
      sv.records.modify (·.map fun (k, v) => if k == id then (k, nf) else (k, v))
      reply 200.0 rec
  | "DELETE" =>
    sv.records.modify (·.filter (·.1 != id))
    reply 200.0 (← emptyMap)
  | _ =>
    if id == "item" then
      reply 200.0 (← newList (← (← sv.records.get).mapM (SdkUtility.thaw ·.2)))
    else match ← find with
      | none => reply 404.0 (← emptyMap)
      | some fz => reply 200.0 (← SdkUtility.thaw fz)

/-- The sizes of the four arrays a Ctx keeps. -/
structure Sizes where
  nodes : Nat
  funcs : Nat
  mods : Nat
  injs : Nat
  deriving BEq

def sizes : SIO Sizes := do
  let c ← read
  pure { nodes := (← c.valueHeap.get).size, funcs := (← c.funcReg.get).size,
         mods := (← c.modifyReg.get).size, injs := (← c.injHeap.get).size }

instance : ToString Sizes where
  toString s := s!"nodes {s.nodes}, funcs {s.funcs}, modify {s.mods}, injections {s.injs}"

/-- The nodes at or above `mark` reachable from `roots`, each counted once,
    added to `seen`. -/
partial def reachNew (mark : Nat) (seen : Std.HashSet Nat) (v : Value)
    : SIO (Std.HashSet Nat) := do
  match v with
  | .list h =>
    let i := handleIdx h
    if seen.contains i then return seen
    let seen := seen.insert i
    (← listItems h).foldlM (reachNew mark) seen
  | .map h =>
    let i := handleIdx h
    if seen.contains i then return seen
    let seen := seen.insert i
    (← mapEntries h).foldlM (fun s (_, x) => reachNew mark s x) seen
  | _ => pure seen

def countNew (mark : Nat) (seen : Std.HashSet Nat) : Nat :=
  seen.fold (fun n i => if mark ≤ i then n + 1 else n) 0

/-- One call, as the loop makes it: what it was, and its arguments. -/
inductive Call where
  | create | load (id : String) | update (id : String) | patch (id : String)
  | list | remove (id : String)

/-- One round: a create, a load and the cache hit after it, an update, a
    patch, a list, a failing load, a retried load and a remove. -/
def round (r : Nat) : Array Call :=
  #[.create, .load s!"r{r}", .load s!"r{r}", .update s!"r{r}", .patch s!"r{r}", .list,
    .load s!"fail-{r}", .load s!"flaky-{r}", .remove s!"r{r}"]

/-- A call's operation, match and data. -/
def argsOf (call : Call) : SIO (String × Value × Value) := do
  let idm (id : String) : SIO Value := newMap #[("id", .str id)]
  match call with
  | .create => pure ("create", .noval, ← newMap #[("title", .str "t")])
  | .load id => pure ("load", ← idm id, .noval)
  | .update id => pure ("update", ← idm id, ← newMap #[("id", .str id), ("title", .str "u")])
  | .patch id => pure ("patch", ← idm id, ← newMap #[("id", .str id), ("note", .str "p")])
  | .list => pure ("list", .noval, .noval)
  | .remove id => pure ("remove", ← idm id, .noval)

/-- Run one call with `run`, which is runOp or its unscoped body. A failure
    is the operation's own, so it is caught. -/
def perform (run : Value → String → String → Value → Value → Value → SIO Value)
    (client : Value) (args : String × Value × Value) (callopts : Value) : SIO Value := do
  try run client "item" args.1 args.2.1 args.2.2 callopts catch _ => pure .noval

/-- An operation through the runtime's public wrappers, each in its scope. -/
def withScope (c : Value) (e o : String) (m d co : Value) : SIO Value :=
  match o with
  | "list" => SdkRuntime.opList c e m co
  | "load" => SdkRuntime.opLoad c e m co
  | "create" => SdkRuntime.opCreate c e d co
  | "update" => SdkRuntime.opUpdate c e m d co
  | "patch" => SdkRuntime.opPatch c e m d co
  | "remove" => SdkRuntime.opRemove c e m co
  | _ => SdkRuntime.runOp c e o m d co

def withoutScope (c : Value) (e o : String) (m d co : Value) : SIO Value :=
  SdkRuntime.runOpBody c e o m d co

/-- What a loop of calls added: the node heap's growth, and the new nodes
    reachable from each call's result, from the options it was handed, from
    the client (the features' records) and from its own arguments. -/
structure Tally where
  calls : Nat := 0
  grown : Nat := 0
  byResult : Nat := 0
  ctrl : Nat := 0
  client : Nat := 0
  args : Nat := 0
  failed : Nat := 0
  cacheHits : Nat := 0
  retried : Nat := 0

def Tally.held (t : Tally) : Nat := t.byResult + t.ctrl + t.client + t.args

/-- Run `rounds` rounds through `run`, measuring each call as it returns.
    The arguments are made before the measurement starts, and the call's
    options map with them, so the call's growth is its own. -/
def runLoop (run : Value → String → String → Value → Value → Value → SIO Value)
    (client : Value) (rounds : Nat) (first : Nat := 0) : SIO Tally := do
  let mut t : Tally := {}
  for r in [first:first + rounds] do
    for call in round r do
      let callopts ← emptyMap
      let args ← argsOf call
      let before := (← sizes).nodes
      let out ← perform run client args callopts
      let grown := (← sizes).nodes - before
      let sr ← reachNew before {} out
      let sc ← reachNew before sr callopts
      let sk ← reachNew before sc client
      let sa ← reachNew before (← reachNew before sk args.2.1) args.2.2
      let nr := countNew before sr
      let nc := countNew before sc - nr
      let nk := countNew before sk - nr - nc
      let na := countNew before sa - nr - nc - nk
      let failed := match (← gp callopts "err") with
        | .noval => false
        | _ => true
      t := { calls := t.calls + 1, grown := t.grown + grown,
             byResult := t.byResult + nr, ctrl := t.ctrl + nc, client := t.client + nk,
             args := t.args + na,
             failed := t.failed + (if failed then 1 else 0) }
  pure t

def liveOpts (feats : Array (String × Value)) : SIO Value := do
  let fmap ← emptyMap
  for (n, o) in feats do SdkUtility.sp fmap n o
  newMap #[("feature", fmap)]

def onOpts (extra : Array (String × Value)) : SIO Value := do
  let o ← newMap #[("active", .bool true)]
  for (k, v) in extra do SdkUtility.sp o k v
  pure o

def numAt (v : Value) (k : String) : SIO Float := do
  match (← gp v k) with
  | .num n => pure n
  | _ => pure 0.0

/-- Retry waits a millisecond, or the loop would wait for it. -/
def atOnce : SIO (Array (String × Value)) := do
  pure #[("delay", ← newMap #[("min", .num 1.0), ("max", .num 1.0)])]

/-- The features that keep no records, with the options the loop needs: retry
    is told to keep none, so an SDK without that option leaves it out, and
    the cache holds its responses as Lean data. -/
def quietFeatures : SIO (Array (String × Value)) := do
  let retry ← onOpts ((← atOnce).push ("max", .num 0.0))
  let told := (SdkOption.featureEntry "retry" "max").isSome
  pure ((if told then #[("retry", retry)] else #[]) ++ #[
    ("cache", ← onOpts #[]), ("timeout", ← onOpts #[]), ("idempotency", ← onOpts #[]),
    ("metrics", ← onOpts #[]), ("ratelimit", ← onOpts #[]), ("clienttrack", ← onOpts #[]),
    ("proxy", ← onOpts #[]), ("streaming", ← onOpts #[])])

def present (names : Array String) (feats : Array (String × Value)) : Array (String × Value) :=
  feats.filter (names.contains ·.1)

def ROUNDS : Nat := 12

def partA : SIO Unit := do
  let names ← TestUtility.generatedNames
  let feats := present names (← quietFeatures)
  let sv ← mkServer
  let c ← TestUtility.mkClientWith (← liveOpts feats) (← memFeatured) (serve sv)
  let _ ← runLoop withScope c 2
  let warm ← sizes
  let t ← runLoop withScope c ROUNDS 2
  let after ← sizes
  let cache ← gp (← gp c "track") "cache"
  let retry ← gp (← gp c "track") "retry"
  IO.println s!"memory: A: features {feats.map (·.1)}, {t.calls} operations ({t.failed} failed, cache hits {← numAt cache "hit"}, retries {← numAt retry "attempts"}): nodes +{t.grown}, held by results {t.byResult}, by the error on the options {t.ctrl}, by the client {t.client}, by the arguments {t.args}; funcs +{after.funcs - warm.funcs}, modify +{after.mods - warm.mods}, injections +{after.injs - warm.injs}"
  check (t.failed ≥ 1) s!"memory: A makes a failing call ({t.failed})"
  check ((← numAt cache "hit") ≥ 1.0 || !names.contains "cache")
    "memory: A makes a cache hit"
  check ((← numAt retry "attempts") ≥ 1.0 || !feats.any (·.1 == "retry"))
    "memory: A makes a retried call"
  check (after.funcs == warm.funcs && after.mods == warm.mods && after.injs == warm.injs)
    s!"memory: A leaves the function, modify and injection arrays at their warmed-up sizes ({warm} -> {after})"
  check (t.grown == t.held && t.client == 0)
    s!"memory: A grows the node heap by exactly what the results and the errors hold ({t.grown} vs {t.held})"
  -- Control: the same calls without the scope.
  let sv2 ← mkServer
  let c2 ← TestUtility.mkClientWith (← liveOpts feats) (← memFeatured) (serve sv2)
  let _ ← runLoop withoutScope c2 2
  let warm2 ← sizes
  let t2 ← runLoop withoutScope c2 ROUNDS 2
  let after2 ← sizes
  IO.println s!"memory: A control without the scope: {t2.calls} operations: nodes +{t2.grown}, held {t2.held}; funcs +{after2.funcs - warm2.funcs}, injections +{after2.injs - warm2.injs}"
  check (t2.grown > 4 * t2.held && !(after2.funcs == warm2.funcs && after2.injs == warm2.injs))
    s!"memory: A's check fails with the scope taken out ({t2.grown} vs {t2.held})"

def partB : SIO Unit := do
  let feats := present (← TestUtility.generatedNames) (← quietFeatures)
  let sv ← mkServer
  let c ← TestUtility.mkClientWith (← liveOpts feats) (← memFeatured) (serve sv)
  let once (r : Nat) : SIO Unit := do
    for call in round r do
      let _ ← scope (do
        let _ ← perform withScope c (← argsOf call) (← emptyMap)
        pure (.num 0.0))
  once 0
  once 1
  let warm ← sizes
  for r in [2:2 + ROUNDS] do once r
  let after ← sizes
  IO.println s!"memory: B: {ROUNDS * (round 0).size} operations, each in a scope of the caller's: {warm} -> {after}"
  check (after == warm)
    s!"memory: B leaves all four arrays at their warmed-up sizes ({warm} -> {after})"

/-- The options each recording feature is measured under, and what it
    keeps per operation in node slots: `some k`, exactly k for every
    operation (every list for paging, every retry for retry); `none`, a
    bound instead. -/
def recorders : SIO (Array (String × Value × Option Nat)) := do
  let rules ← newMap (#["list", "load", "create", "update", "patch", "remove"].map
    fun op => (op, Value.str "item:use"))
  pure #[
    ("log", ← onOpts #[], none),
    ("rbac", ← onOpts #[("rules", rules), ("permissions", ← newList #[.str "*"])], some 1),
    ("paging", ← onOpts #[], some 1),
    ("cost", ← onOpts #[], some 1),
    ("debug", ← onOpts #[], some 2),
    ("audit", ← onOpts #[], some 1),
    ("telemetry", ← onOpts #[], some 1),
    ("netsim", ← onOpts #[], some 1),
    ("retry", ← onOpts (← atOnce), some 1)]

/-- A log record holds the request spec and a summary of the context, so
    its size follows the call; this bounds it per operation. -/
def LOG_BOUND : Nat := 48

def partC : SIO Unit := do
  let names ← TestUtility.generatedNames
  let loop (feats : Array (String × Value)) : SIO (Tally × Sizes × Sizes) := do
    let sv ← mkServer
    let c ← TestUtility.mkClientWith (← liveOpts feats) (← memFeatured) (serve sv)
    -- Isolated, or the log feature's lines fill the suite's output.
    let (_, out) ← IO.FS.withIsolatedStreams do
      let _ ← runLoop withScope c 2
      let warm ← sizes
      let t ← runLoop withScope c ROUNDS 2
      pure (t, warm, ← sizes)
    pure out
  let (base, _, _) ← loop #[]
  let lists := ROUNDS
  IO.println s!"memory: C: with no feature, {base.calls} operations grow the heap by {base.grown}, all held by results, errors and arguments ({base.held})"
  check (base.grown == base.held) "memory: C's baseline is wholly accounted for"
  let mut measured := 0
  for (name, o, per) in ← recorders do
    if !names.contains name then continue
    let (t, warm, after) ← loop #[(name, o)]
    -- A retried call ends otherwise than in the run without a feature.
    let kept := t.grown - (if name == "retry" then t.byResult + t.ctrl + t.args else base.grown)
    let ops := match name with
      | "paging" => lists
      | "retry" => 3 * ROUNDS
      | _ => t.calls
    let want := match per with
      | some k => s!"exactly {k * ops}"
      | none => s!"at most {LOG_BOUND * ops}"
    IO.println s!"memory: C {name}: N={t.calls}, +{kept} slots ({want}), funcs +{after.funcs - warm.funcs}, injections +{after.injs - warm.injs}"
    let ok := match per with
      | some k => kept == k * ops
      | none => kept ≤ LOG_BOUND * ops
    check (ok && after.funcs == warm.funcs && after.injs == warm.injs)
      s!"memory: C {name} keeps {want} slots over {ops} operations ({kept})"
    measured := measured + 1
  for name in names do
    if (← recorders).any (·.1 == name) then continue
    let (t, warm, after) ← loop #[(name, ← onOpts #[])]
    let kept := t.grown - base.grown
    IO.println s!"memory: C {name}: N={t.calls}, +{kept} slots, funcs +{after.funcs - warm.funcs}, injections +{after.injs - warm.injs}"
    check (kept == 0 && after.funcs == warm.funcs && after.injs == warm.injs)
      s!"memory: C {name} keeps no records ({kept})"
    measured := measured + 1
  check (measured == names.size) s!"memory: C measures every feature this SDK generates ({measured} of {names.size})"

def main : IO UInt32 := do
  let sctx ← mkCtx
  let go : SIO Unit := do
    partA
    partB
    partC
  go.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"memory: PASS {p}  FAIL {f}"
  if f > 0 || p == 0 then return 1 else return 0
