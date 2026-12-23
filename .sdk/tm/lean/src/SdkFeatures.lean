/- ProjectName SDK feature catalog: the concrete features.

   Each constructor returns a `Feature` closing over its own state refs. A
   feature wraps the transport (those whose model declares `transport: 'wrap'`,
   and `test`), handles pipeline hooks, or both.

   Observable state is recorded in the client's `track` buckets under the
   feature's own name, so behaviour is assertable from tests. -/

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
-- The one feature that lives OUTSIDE this module: `secrets` sits in its own
-- container (src/feature/secrets/) so `feature add`/`target add` can trim it
-- with the vendored sekreto port it wraps. Main_lean fills the three
-- secrets marker lines in this module (here, in `makeFeature` and in
-- `featureNames`) only when the model activates the feature; an unconditional
-- import would break every SDK that ships without the container. The markers
-- are blanked otherwise.
-- #SecretsImport

open VoxgigStruct
open SdkFeature

namespace SdkFeatures

def gp := SdkUtility.gp
def sp := SdkUtility.sp
def gpS := SdkUtility.gpS
def vs := SdkUtility.vs
def isNov := SdkUtility.isNov
def truthy := SdkUtility.truthy

def numOf (v : Value) (d : Float) : Float :=
  match v with
  | .num n => n
  | _ => d

/-- Append a value to a struct list held at `key` on `parent`. -/
def appendTo (parent : Value) (key : String) (v : Value) : SIO Unit := do
  match (← gp parent key) with
  | .list i => do
    let items ← listItems i
    sp parent key (← newList (items.push v))
  | _ => sp parent key (← newList #[v])

/-- Append, keeping the newest `max`. -/
def appendCapped (parent : Value) (key : String) (v : Value) (max : Nat) : SIO Unit := do
  let items ← (match (← gp parent key) with
    | .list i => listItems i
    | _ => pure #[])
  let all := items.push v
  sp parent key (← newList (if all.size > max then all.extract (all.size - max) all.size else all))

-- ---------------------------------------------------------------------------
-- base / log
-- ---------------------------------------------------------------------------

def baseFeature : SIO Feature := do
  pure { name := "base" }

/-- An unknown name is read as info. -/
def logLevel (name : String) : Nat :=
  match name with
  | "trace" => 10
  | "debug" => 20
  | "warn" => 40
  | "error" => 50
  | "fatal" => 60
  | "silent" => 70
  | _ => 30

-- Every hook logs at info: a line on stderr where `level` lets it through.
-- Lean options cannot carry a logger closure, so the bucket's `last` entry is
-- the record one would receive, whatever the level. A line and a record leave
-- the pipeline, so both are CLEANED: the spec after auth holds the credential.
def logFeature : SIO Feature := do
  let level ← IO.mkRef "info"
  pure { name := "log"
       , init := fun _ opts => do level.set (← optStr opts "level" "info")
       , hook := fun stage ctx => do
           if #["PrePoint", "PreSpec", "PreRequest", "PreResponse", "PreResult"].contains stage
               && logLevel (← level.get) <= logLevel "info" then do
             let spec ← gp ctx "spec"
             let route := " ".intercalate
               ([← gpS spec "method", ← gpS spec "path"].filter (· != ""))
             let line ← SdkUtility.clean ctx
               (.str s!"name=log hook={stage} op={← SdkUtility.opnameOf ctx} spec={route}")
             try IO.eprintln (vs line) catch _ => pure ()
           if stage == "PreRequest" then do
             let b ← trackCtx ctx "log" (newMap #[("calls", .num 0.0)])
             bumpNum b "calls" 1.0
             let record ← newMap #[("hook", .str stage), ("op", .str (← SdkUtility.opnameOf ctx)),
                                   ("spec", ← gp ctx "spec"), ("ctx", ← SdkUtility.contextJson ctx)]
             sp b "last" (← SdkUtility.clean ctx record) }

-- ---------------------------------------------------------------------------
-- retry
-- ---------------------------------------------------------------------------

def RETRY_STATUSES : Array Float := #[408.0, 425.0, 429.0, 500.0, 502.0, 503.0, 504.0]

/-- RFC 9110 Retry-After as delay-seconds, in milliseconds. lean has no wall
    clock, so an HTTP-date is `none` here and the computed backoff applies. -/
def retryAfterMs (value : String) : Option Float :=
  let blank (c : Char) : Bool := c == ' ' || c == '\t'
  let s := String.ofList ((value.toList.dropWhile blank).reverse.dropWhile blank).reverse
  if s != "" && s.all Char.isDigit then some (s.toNat!.toFloat * 1000.0) else none

def retryAfterOf (res : Value) : SIO (Option Float) := do
  match (← headerCI (← gp res "headers") "retry-after") with
  | .str s => pure (retryAfterMs s)
  | .num n => pure (retryAfterMs (numToString n))
  | _ => pure none

def retryFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  -- A transport error and a missing response are retryable, and so is any
  -- status in `statuses`.
  let retryable (out : Value × Option Value) (statuses : Array Float) : SIO Bool := do
    match out.2, out.1 with
    | some _, _ => pure true
    | none, .noval => pure true
    | none, res => pure (statuses.contains (numOf (← gp res "status") (-1.0)))
  pure { name := "retry"
       , init := fun ctx opts => do
           let om ← toOptsMap opts
           optsR.set om
           if (← optActive opts) then do
             let client ← clientOf ctx
             let inner ← getFetcher client
             setFetcher client fun c u f => do
               let o ← optsR.get
               let retries := (← optInt o "retries" 2).toNat
               let minDelay ← optNum o "minDelay" 50.0
               let maxDelay ← optNum o "maxDelay" 2000.0
               let factor ← optNum o "factor" 2.0
               let statuses ← optNums o "statuses" RETRY_STATUSES
               let mut attempt := 0
               let mut out ← inner c u f
               while attempt < retries do
                 if !(← retryable out statuses) then break
                 -- A server-provided Retry-After wins over the computed backoff.
                 let wait ← match (← retryAfterOf out.1) with
                   | some ra => pure (if ra > maxDelay then maxDelay else ra)
                   | none => do
                     let mut delay := minDelay
                     for _ in [0:attempt] do delay := delay * factor
                     pure (if delay > maxDelay then maxDelay else delay)
                 let b ← trackCtx c "retry" (newMap #[("attempts", .num 0.0)])
                 bumpNum b "attempts" 1.0
                 sleepMs wait
                 out ← inner c u f
                 attempt := attempt + 1
               pure out }

-- ---------------------------------------------------------------------------
-- timeout
-- ---------------------------------------------------------------------------

def timeoutFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "timeout"
       , init := fun ctx opts => do
           let om ← toOptsMap opts
           optsR.set om
           if (← optActive opts) then do
             let client ← clientOf ctx
             let inner ← getFetcher client
             setFetcher client fun c u f => do
               let o ← optsR.get
               let ms ← optNum o "ms" 30000.0
               if ms <= 0.0 then inner c u f
               else do
                 sp f "timeout" (.num (ms / 1000.0))
                 let start ← nowMs
                 let out ← inner c u f
                 let elapsed := (← nowMs) - start
                 if elapsed > ms then do
                   let b ← trackCtx c "timeout" (newMap #[("count", .num 0.0), ("ms", .num ms)])
                   bumpNum b "count" 1.0
                   let e ← SdkUtility.mkErr "timeout"
                     ("Request exceeded timeout of " ++ numToString ms ++ "ms")
                   pure (.noval, some e)
                 else pure out }

-- ---------------------------------------------------------------------------
-- ratelimit (token bucket)
-- ---------------------------------------------------------------------------

def ratelimitFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  -- The tokens left and when they were counted, updated as one.
  let bucketR ← IO.mkRef ((0.0 : Float), (0.0 : Float))
  let rateOf (o : Value) : SIO Float := do
    let r ← optNum o "rate" 5.0
    pure (if r == 0.0 then 5.0 else r)
  pure { name := "ratelimit"
       , init := fun ctx opts => do
           let om ← toOptsMap opts
           optsR.set om
           if (← optActive opts) then do
             let burst ← optNum om "burst" (← rateOf om)
             bucketR.set (burst, ← nowMs)
             let client ← clientOf ctx
             let inner ← getFetcher client
             setFetcher client fun c u f => do
               let o ← optsR.get
               let r ← rateOf o
               let b ← optNum o "burst" r
               let now ← nowMs
               -- The token is taken before the wait: a negative count is the
               -- calls already queued, so overlapping calls pace in turn.
               let left ← bucketR.modifyGet fun (tk, last) =>
                 let full := tk + ((now - last) / 1000.0) * r
                 let tk' := (if full > b then b else full) - 1.0
                 (tk', (tk', now))
               if left < 0.0 then do
                 let waitMs := Float.ceil ((-left / r) * 1000.0)
                 let bucket ← trackCtx c "ratelimit"
                   (newMap #[("throttled", .num 0.0), ("waitMs", .num 0.0)])
                 bumpNum bucket "throttled" 1.0
                 bumpNum bucket "waitMs" waitMs
                 sleepMs waitMs
               inner c u f }

-- ---------------------------------------------------------------------------
-- cache
-- ---------------------------------------------------------------------------

/-- One stored response: what it answers, until when, and the path a write
    drops it under. The response is frozen: the node the operation made is
    released when it returns. -/
structure CacheEntry where
  key : String
  expiry : Float
  scope : String
  snapshot : SdkUtility.Frozen

def rotl (x b : UInt64) : UInt64 := (x <<< b) ||| (x >>> (64 - b))

def le64 (bs : ByteArray) (off : Nat) : UInt64 := Id.run do
  let mut out : UInt64 := 0
  for i in [0:8] do
    out := out ||| (bs[off + i]!.toUInt64 <<< (8 * i).toUInt64)
  return out

structure SipState where
  v0 : UInt64
  v1 : UInt64
  v2 : UInt64
  v3 : UInt64

def sipRound (s : SipState) : SipState :=
  let v0 := s.v0 + s.v1
  let v1 := rotl s.v1 13 ^^^ v0
  let v0 := rotl v0 32
  let v2 := s.v2 + s.v3
  let v3 := rotl s.v3 16 ^^^ v2
  let v0 := v0 + v3
  let v3 := rotl v3 21 ^^^ v0
  let v2 := v2 + v1
  let v1 := rotl v1 17 ^^^ v2
  let v2 := rotl v2 32
  { v0, v1, v2, v3 }

/-- SipHash-2-4 of `data` under a 16-byte key, as the SipHash paper defines
    it. lean's core has no HMAC: under a random per-client key this separates
    header sets within one store without holding a header value. It is not a
    cryptographic commitment. -/
def siphash24 (key data : ByteArray) : UInt64 := Id.run do
  let k0 := le64 key 0
  let k1 := le64 key 8
  let mut s : SipState := { v0 := 0x736f6d6570736575 ^^^ k0, v1 := 0x646f72616e646f6d ^^^ k1,
                            v2 := 0x6c7967656e657261 ^^^ k0, v3 := 0x7465646279746573 ^^^ k1 }
  let len := data.size
  let full := len - len % 8
  for i in [0:full:8] do
    let m := le64 data i
    s := sipRound (sipRound { s with v3 := s.v3 ^^^ m })
    s := { s with v0 := s.v0 ^^^ m }
  let mut b : UInt64 := (len.toUInt64 &&& 0xff) <<< 56
  for j in [0:len % 8] do
    b := b ||| (data[full + j]!.toUInt64 <<< (8 * j).toUInt64)
  s := sipRound (sipRound { s with v3 := s.v3 ^^^ b })
  s := { s with v0 := s.v0 ^^^ b, v2 := s.v2 ^^^ 0xff }
  for _ in [0:4] do s := sipRound s
  return s.v0 ^^^ s.v1 ^^^ s.v2 ^^^ s.v3

def hex64 (x : UInt64) : String :=
  let s := String.ofList (Nat.toDigits 16 x.toNat)
  String.ofList (List.replicate (16 - s.length) '0') ++ s

/-- The request headers, names lower-cased and pairs sorted, under the
    client's key. -/
def headerDigest (key : ByteArray) (headers : Value) : SIO String := do
  let mut pairs : Array (String × String) := #[]
  if SdkUtility.isMapV headers then
    for k in (← keysof headers) do
      let v ← gp headers k
      if !(isNullish v) then pairs := pairs.push (lower k, ← jsString v)
  let sorted := pairs.qsort (fun a b => a.1 < b.1 || (a.1 == b.1 && a.2 < b.2))
  let text := String.join (sorted.toList.map (fun p => p.1 ++ ":" ++ p.2 ++ "\n"))
  pure (hex64 (siphash24 key text.toUTF8))

def maxAgeOf (d : String) : Option Float := Id.run do
  if !(d.startsWith "max-age") then return none
  match (d.toList.drop 7).dropWhile (fun c => c == ' ' || c == '\t') with
  | '=' :: v =>
    let v1 := v.dropWhile (fun c => c == ' ' || c == '\t')
    let v2 := if v1.head? == some '"' then v1.drop 1 else v1
    let digits := v2.takeWhile Char.isDigit
    let tail := v2.drop digits.length
    if !digits.isEmpty && (tail.isEmpty || tail == ['"']) then
      return some (String.ofList digits).toNat!.toFloat
    return none
  | _ => return none

/-- The configured ttl, capped by the response's Cache-Control; zero when the
    response may not be stored. -/
def cacheLifetime (headers : Value) (ttl : Float) : SIO Float := do
  let control := lower (vs (← headerCI headers "cache-control"))
  let mut life := ttl
  for part in control.splitOn "," do
    let d := String.ofList ((part.toList.dropWhile Char.isWhitespace).reverse.dropWhile
      Char.isWhitespace).reverse
    if d == "no-store" || d == "private" || d == "no-cache" then return 0.0
    if let some secs := maxAgeOf d then
      if secs * 1000.0 < life then life := secs * 1000.0
  return life

def urlScope (url : String) : String :=
  String.ofList ((url.toList.takeWhile (fun c => c != '?' && c != '#')).reverse.dropWhile
    (· == '/')).reverse

partial def findSub (cs pat : List Char) (i : Nat := 0) : Option Nat :=
  if pat.isPrefixOf cs then some i
  else match cs with
    | [] => none
    | _ :: t => findSub t pat (i + 1)

def urlParent (scope : String) : String := Id.run do
  let cs := scope.toList
  let afterScheme := (findSub cs [':', '/', '/']).map (· + 3)
  let rootAt := afterScheme.bind (fun p => ((cs.drop p).findIdx? (· == '/')).map (p + ·))
  if afterScheme.isSome && rootAt.isNone then return scope
  let root := rootAt.getD 0
  let cut := match cs.reverse.findIdx? (· == '/') with
    | some k => cs.length - 1 - k
    | none => 0
  return String.ofList (cs.take (if cut < root then root else cut))

def scopeUnder (scope pfx : String) : Bool :=
  scope == pfx || scope.startsWith (pfx ++ "/")

/-- A write drops its own path, what lies under it and its parent listing. -/
def cacheInvalidate (url : String) (store : Array CacheEntry) : Array CacheEntry :=
  let path := urlScope url
  let collection := urlParent path
  store.filter (fun e => !(scopeUnder e.scope path || e.scope == collection))

/-- Room for one more entry, the oldest going first. -/
def cacheEvict (max : Nat) (store : Array CacheEntry) : Array CacheEntry :=
  if max == 0 then #[]
  else if store.size >= max then store.extract (store.size - max + 1) store.size
  else store

def cacheFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  let storeR ← IO.mkRef (#[] : Array CacheEntry)
  let secretR ← IO.mkRef ByteArray.empty
  let track (c : Value) (kind : String) : SIO Unit := do
    let b ← trackCtx c "cache"
      (newMap #[("hit", .num 0.0), ("miss", .num 0.0), ("bypass", .num 0.0)])
    bumpNum b kind 1.0
  pure { name := "cache"
       , init := fun ctx opts => do
           let om ← toOptsMap opts
           optsR.set om
           if (← optActive opts) then do
             storeR.set #[]
             secretR.set (← IO.getRandomBytes 16)
             let client ← clientOf ctx
             let inner ← getFetcher client
             setFetcher client fun c u f => do
               let o ← optsR.get
               let m0 := upper (← gpS f "method")
               let meth := if m0 == "" then "GET" else m0
               let methods := (← optStrList o "methods" #["GET"]).map upper
               if !(methods.contains meth) then
                 if meth == "GET" || meth == "HEAD" then inner c u f
                 else
                   try inner c u f
                   finally storeR.modify (cacheInvalidate u)
               else do
                 let key := meth ++ " " ++ u ++ " " ++ (← headerDigest (← secretR.get) (← gp f "headers"))
                 let now ← nowMs
                 match (← storeR.get).find? (fun e => e.key == key && e.expiry > now) with
                 | some e => do
                   track c "hit"
                   pure (← SdkUtility.thaw e.snapshot, none)
                 | none => do
                   let out ← inner c u f
                   let st := numOf (← gp out.1 "status") 0.0
                   if out.2.isNone && st >= 200.0 && st < 300.0 then do
                     let ttl ← cacheLifetime (← gp out.1 "headers") (← optNum o "ttl" 5000.0)
                     if ttl <= 0.0 then track c "bypass"
                     else do
                       let mx := (← optInt o "max" 256).toNat
                       let snap ← SdkUtility.freeze out.1
                       storeR.modify fun s => (cacheEvict mx (s.filter (·.key != key))).push
                         { key := key, expiry := now + ttl, scope := urlScope u, snapshot := snap }
                       track c "miss"
                   else track c "bypass"
                   pure out }

-- ---------------------------------------------------------------------------
-- idempotency
-- ---------------------------------------------------------------------------

def idempotencyFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "idempotency"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           if stage == "PreRequest" then do
             let o ← optsR.get
             let specV ← gp ctx "spec"
             match specV with
             | .map _ => do
               let methods ← optStrList o "methods" #["POST", "PUT", "PATCH", "DELETE"]
               let meth := upper (← gpS specV "method")
               let ops ← optStrList o "ops" #["create", "update", "remove"]
               let opname ← SdkUtility.opnameOf ctx
               if (methods.map upper).contains meth || ops.contains opname then do
                 let header ← optStr o "header" "Idempotency-Key"
                 let hdrs ← SdkUtility.gpMap specV "headers"
                 if isNov (← headerCI hdrs header) then do
                   let key ← genId
                   sp hdrs header (.str key)
                   let b ← trackCtx ctx "idempotency"
                     (newMap #[("issued", .num 0.0), ("last", .noval)])
                   bumpNum b "issued" 1.0
                   sp b "last" (.str key)
             | _ => pure () }

-- ---------------------------------------------------------------------------
-- rbac (PrePoint short-circuit)
-- ---------------------------------------------------------------------------

def rbacFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "rbac"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           if stage == "PrePoint" then do
             let o ← optsR.get
             let opname ← SdkUtility.opnameOf ctx
             let action ← SdkUtility.opAction ctx
             let granted ← optStrList o "permissions" #[]
             let rules ← gp o "rules"
             let mut required : Option String := none
             for k in (← SdkUtility.opKeys ctx) do
               if required.isNone then
                 let r ← gp rules k
                 if !(isNullish r) then required := some (← jsString r)
             let deny := truthy (← gp o "deny")
             let needed := match required with
               | some r => some r
               | none => if deny then some "<default-deny>" else none
             if let some req := needed then
               let allowed := required.isSome && (granted.contains "*" || granted.contains req)
               let b ← trackCtx ctx "rbac"
                 (newMap #[("allowed", .num 0.0), ("denied", .num 0.0), ("last", .noval)])
               bumpNum b (if allowed then "allowed" else "denied") 1.0
               let last ← newMap #[("required", .str req), ("allowed", .bool allowed),
                                   ("op", .str opname)]
               if action != "" then sp last "action" (.str action)
               sp b "last" (← SdkUtility.clean ctx last)
               if !allowed then do
                 let named := (if opname == "" then "?" else opname) ++
                   (if action == "" then "" else ":" ++ action)
                 let e ← SdkUtility.mkErr "rbac_denied"
                   ("Permission \"" ++ req ++ "\" required for operation \"" ++ named ++ "\"")
                 let out ← SdkUtility.gpMap ctx "out"
                 sp out "point" e }

-- ---------------------------------------------------------------------------
-- metrics
-- ---------------------------------------------------------------------------

def metricsFeature : SIO Feature := do
  pure { name := "metrics"
       , hook := fun stage ctx => do
           let mk : SIO Value := do
             let tot ← newMap #[("count", .num 0.0), ("ok", .num 0.0), ("err", .num 0.0),
                                ("totalMs", .num 0.0), ("maxMs", .num 0.0)]
             let ops ← emptyMap
             newMap #[("total", tot), ("ops", ops)]
           let bump (b : Value) (ok : Bool) (dur : Float) : SIO Unit := do
             bumpNum b "count" 1.0
             bumpNum b (if ok then "ok" else "err") 1.0
             bumpNum b "totalMs" dur
             if dur > numOf (← gp b "maxMs") 0.0 then sp b "maxMs" (.num dur)
           if stage == "PrePoint" then SdkUtility.sp ctx "metrics_start" (.num (← nowMs))
           else if stage == "PreDone" || stage == "PreUnexpected" then do
             -- Once per call: whichever of the two runs first records it.
             match (← gp ctx "metrics_start") with
             | .num start => do
               SdkUtility.dp ctx "metrics_start"
               let m ← trackCtx ctx "metrics" mk
               let elapsed := (← nowMs) - start
               let dur := if elapsed > 0.0 then elapsed else 0.0
               let ok := stage == "PreDone" && truthy (← gp (← gp ctx "result") "ok")
               bump (← gp m "total") ok dur
               let ops ← gp m "ops"
               let key ← SdkUtility.opFileKey ctx
               let opb ← (match (← gp ops key) with
                 | .map i => pure (Value.map i)
                 | _ => do
                   let b ← newMap #[("count", .num 0.0), ("ok", .num 0.0), ("err", .num 0.0),
                                    ("totalMs", .num 0.0), ("maxMs", .num 0.0)]
                   sp ops key b
                   pure b)
               bump opb ok dur
             | _ => pure () }

-- ---------------------------------------------------------------------------
-- telemetry (spans)
-- ---------------------------------------------------------------------------

def telemetryFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "telemetry"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           let mk : SIO Value := do
             let sp0 ← emptyList
             newMap #[("spans", sp0), ("active", .num 0.0)]
           if stage == "PrePoint" then do
             let t ← trackCtx ctx "telemetry" mk
             let opname ← SdkUtility.opnameOf ctx
             let entity ← gpS (← gp ctx "op") "entity"
             let s ← newMap #[("traceId", .str (← w3cId 16)), ("spanId", .str (← w3cId 8)),
                              ("name", .str ((if entity == "" then "_" else entity) ++ "." ++
                                (if opname == "" then "_" else opname))),
                              ("start", .num (← nowMs)), ("ok", .bool false)]
             SdkUtility.sp ctx "telemetry_span" s
             bumpNum t "active" 1.0
           else if stage == "PreRequest" then do
             let s ← gp ctx "telemetry_span"
             let specV ← gp ctx "spec"
             if SdkUtility.isMapV s && SdkUtility.isMapV specV then do
               let h ← gp (← optsR.get) "headers"
               let hdrs ← SdkUtility.gpMap specV "headers"
               let tid ← gpS s "traceId"
               let sid ← gpS s "spanId"
               sp hdrs (← optStr h "trace" "X-Trace-Id") (.str tid)
               sp hdrs (← optStr h "span" "X-Span-Id") (.str sid)
               sp hdrs (← optStr h "parent" "traceparent") (.str ("00-" ++ tid ++ "-" ++ sid ++ "-01"))
           else if stage == "PreDone" || stage == "PreUnexpected" then do
             -- Closed once per operation: the span leaves into the bucket as
             -- a cleaned copy when it is complete, not while it is open.
             let s ← gp ctx "telemetry_span"
             match s with
             | .map _ => do
               SdkUtility.dp ctx "telemetry_span"
               let t ← trackCtx ctx "telemetry" mk
               let endMs ← nowMs
               sp s "end" (.num endMs)
               sp s "durationMs" (.num (endMs - numOf (← gp s "start") 0.0))
               sp s "ok" (.bool (stage == "PreDone" && truthy (← gp (← gp ctx "result") "ok")))
               appendTo t "spans" (← SdkUtility.clean ctx s)
               bumpNum t "active" (-1.0)
             | _ => pure () }

-- ---------------------------------------------------------------------------
-- debug (redacted request/response log)
--
-- The core clean rules apply to every entry (clean.keys, every registered
-- value); the feature's own `redact` list ADDS header names on top of them.
-- ---------------------------------------------------------------------------

def debugFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "debug"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           let mk : SIO Value := do
             let es ← emptyList
             newMap #[("entries", es)]
           if stage == "PreRequest" then do
             let o ← optsR.get
             let patterns := (← optStrList o "redact" #[]).map lower
             let specV ← gp ctx "spec"
             let hdrs ← gp specV "headers"
             let safe ← emptyMap
             match hdrs with
             | .map i =>
               for k in (← keysof (.map i)) do
                 if patterns.contains (lower k) then sp safe k (.str "[redacted]")
                 else sp safe k (← gp (.map i) k)
             | _ => pure ()
             let opname ← SdkUtility.opnameOf ctx
             let url ← gp specV "url"
             let e ← newMap #[("op", .str opname), ("start", .num (← nowMs)),
                              ("url", url), ("headers", ← SdkUtility.clean ctx safe),
                              ("ok", .bool false)]
             SdkUtility.sp ctx "debug_entry" e
           else if stage == "PreDone" || stage == "PreUnexpected" then do
             -- The whole entry leaves through the buffer once it is finished:
             -- the url and the error message can carry a query credential the
             -- header mask never saw.
             let e ← gp ctx "debug_entry"
             match e with
             | .map _ => do
               SdkUtility.dp ctx "debug_entry"
               let d ← trackCtx ctx "debug" mk
               let endMs ← nowMs
               sp e "durationMs" (.num (endMs - numOf (← gp e "start") 0.0))
               let res ← gp ctx "result"
               sp e "ok" (.bool (stage == "PreDone" && truthy (← gp res "ok")))
               sp e "status" (← gp res "status")
               if stage == "PreUnexpected" then
                 sp e "error" (← gp (← gp (← gp ctx "ctrl") "err") "message")
               appendCapped d "entries" (← SdkUtility.clean ctx e)
                 (← optInt (← optsR.get) "max" 100).toNat
             | _ => pure () }

-- ---------------------------------------------------------------------------
-- audit
-- ---------------------------------------------------------------------------

def auditFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "audit"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           -- PreDone runs once on every exit, so it records each call once.
           if stage == "PreDone" then do
             let a ← trackCtx ctx "audit" (do let rs ← emptyList; newMap #[("records", rs)])
             let opname ← SdkUtility.opnameOf ctx
             let res ← gp ctx "result"
             let rec0 ← newMap #[("op", .str opname),
                                 ("entity", ← gp (← gp ctx "op") "entity"),
                                 ("ok", .bool (truthy (← gp res "ok"))),
                                 ("at", .num (← nowMs))]
             let action ← SdkUtility.opAction ctx
             if action != "" then sp rec0 "action" (.str action)
             appendCapped a "records" (← SdkUtility.clean ctx rec0)
               (← optInt (← optsR.get) "max" 1000).toNat }

-- ---------------------------------------------------------------------------
-- clienttrack (request/session identity headers)
-- ---------------------------------------------------------------------------

def clienttrackFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  let sessionR ← IO.mkRef ""
  pure { name := "clienttrack"
       , init := fun _ opts => do
           optsR.set (← toOptsMap opts)
           if (← sessionR.get) == "" then sessionR.set ("s-" ++ (← genId))
       , hook := fun stage ctx => do
           if stage == "PreRequest" then do
             let o ← optsR.get
             let nm ← optStr o "clientName" "ProjectName-SDK"
             let ver ← optStr o "clientVersion" "0.0.1"
             let rid := "r-" ++ (← genId)
             let session ← sessionR.get
             let specV ← gp ctx "spec"
             let hdrs ← SdkUtility.gpMap specV "headers"
             let hopt ← gp o "headers"
             let reqH ← optStr hopt "request" "X-Request-Id"
             let sesH ← optStr hopt "session" "X-Session-Id"
             let cliH ← optStr hopt "client" "X-Client"
             if isNov (← headerCI hdrs reqH) then sp hdrs reqH (.str rid)
             if isNov (← headerCI hdrs sesH) then sp hdrs sesH (.str session)
             if isNov (← headerCI hdrs cliH) then sp hdrs cliH (.str (nm ++ "/" ++ ver))
             let b ← trackCtx ctx "clienttrack"
               (newMap #[("session", .str session), ("requests", .num 0.0),
                         ("clientName", .str nm)])
             bumpNum b "requests" 1.0
             sp b "lastRequestId" (.str rid) }

-- ---------------------------------------------------------------------------
-- paging / streaming
-- ---------------------------------------------------------------------------

def pagingNum (v : Value) : Value :=
  match v with
  | .noval | .null => .noval
  | _ => let n := jsNumber v; if n.isNaN then .noval else .num n

/-- The target of a Link header's `rel="next"` entry. -/
partial def linkNext (cs : List Char) : Option String :=
  match cs.dropWhile (· != '<') with
  | [] => none
  | _ :: after =>
    let inner := after.takeWhile (· != '>')
    match after.drop inner.length with
    | '>' :: tail =>
      let ok := match tail.dropWhile Char.isWhitespace with
        | ';' :: t2 =>
          let low := (String.ofList (t2.dropWhile Char.isWhitespace)).toLower
          low.startsWith "rel=next" || low.startsWith "rel=\"next"
        | _ => false
      if ok && !inner.isEmpty then some (String.ofList inner) else linkNext after
    | _ => none

/-- Under the `next` option's default, a URL or an absolute path is a link
    and anything else a cursor; `cursor` and `url` pin the reading. -/
def pagingIsLink (mode : String) (v : Value) : Bool :=
  match v with
  | .str s => mode == "url" || (mode != "cursor" && (urlOrigin s != "" || s.startsWith "/"))
  | _ => false

def unescapeQuery (t : String) : String :=
  (SdkUtility.percentDecode (t.map (fun c => if c == '+' then ' ' else c))).getD t

/-- The request goes to the link's path and query, on the SDK's own origin,
    keeping the credential's query parameters. -/
def pagingFollow (spec : Value) (next : String) : SIO Unit := do
  let (lpath, lquery) := splitQuery (beforeHash (String.ofList (next.toList.drop (originOf next).length)))
  let query ← emptyMap
  for pair in (lquery.getD "").splitOn "&" do
    if pair != "" then
      match pair.splitOn "=" with
      | k :: rest => sp query (unescapeQuery k) (.str (unescapeQuery ("=".intercalate rest)))
      | [] => pure ()
  let oldq ← gp spec "query"
  for k in (← listItemsOf (← gp spec "authquery")) do
    sp query (vs k) (← gp oldq (vs k))
  sp spec "base" (.str (originOf (← gpS spec "base")))
  sp spec "prefix" (.str "")
  sp spec "path" (.str lpath)
  sp spec "suffix" (.str "")
  sp spec "followed" (.bool true)
  sp spec "query" query

/-- Relay pagination: the cursor is the `after` variable and the page size
    the `first` variable, each bound only where the operation declares it. -/
def pagingGraphql (o spec point paging : Value) : SIO Unit := do
  let body ← gp spec "body"
  if !(SdkUtility.isMapV body) then return
  let vars ← SdkUtility.gpMap body "variables"
  let afterVar ← optStr o "afterVar" "after"
  let firstVar ← optStr o "firstVar" "first"
  let declared ← (← listItemsOf (← gp (← gp point "graphql") "vars")).mapM (fun v => gpS v "name")
  let cur ← gp paging "cursor"
  if !(isNullish cur) && declared.contains afterVar then sp vars afterVar cur
  let lim ← gp o "limit"
  if !(isNullish lim) && isNullish (← gp vars firstVar) && declared.contains firstVar then
    sp vars firstVar lim

/-- What the response says of the next page: headers, a relay page info at
    the path the model records, and the body's own fields. -/
def pagingRecord (o ctx result : Value) : SIO Value := do
  let headers ← gp result "headers"
  let body ← gp result "body"
  let paging ← newMap #[("page", pagingNum (← headerCI headers "x-page")),
                        ("totalCount", pagingNum (← headerCI headers "x-total-count")),
                        ("nextPage", pagingNum (← headerCI headers "x-next-page")),
                        ("hasMore", .bool false)]
  if let .str l := (← headerCI headers "link") then
    if let some nx := linkNext l.toList then sp paging "next" (.str nx)
  -- Set when the response states hasMore outright, rather than leaving it to
  -- be inferred from the presence of a cursor.
  let mut explicitMore := false
  let page ← gp (← gp (← gp ctx "point") "graphql") "page"
  if SdkUtility.isMapV page && SdkUtility.isMapV body then
    let connpath ← gpS page "connpath"
    let conn ← if connpath == "" then pure body else do
      let sub ← getpath body (.str connpath)
      pure (if isNullish sub then body else sub)
    let cpath ← gpS page "cursor"
    if cpath != "" then
      let cursor ← getpath conn (.str cpath)
      if !(isNullish cursor) then sp paging "cursor" cursor
    let mpath ← gpS page "more"
    if mpath != "" then
      if let .bool m := (← getpath conn (.str mpath)) then
        sp paging "hasMore" (.bool m)
        explicitMore := true
  if SdkUtility.isMapV body then
    let bn ← gp body "next"
    if !(isNullish bn) then
      if pagingIsLink (← optStr o "next" "auto") bn then
        if isNullish (← gp paging "next") then sp paging "next" bn
      else sp paging "cursor" bn
    for k in #["next_cursor", "cursor", "nextCursor"] do
      let v ← gp body k
      if !(isNullish v) then sp paging "cursor" v
    if isNullish (← gp paging "nextPage") then
      let bnp ← gp body "nextPage"
      let np ← if isNullish bnp then gp body "next_page" else pure bnp
      match np with
      | .num _ | .str _ => sp paging "nextPage" np
      | _ => pure ()
    for k in #["has_more", "hasMore"] do
      if let .bool m := (← gp body k) then
        sp paging "hasMore" (.bool m)
        explicitMore := true
  -- A link to another origin is recorded, never followed, and ends the walk.
  let spec ← gp ctx "spec"
  let base ← if SdkUtility.isMapV spec then gpS spec "base" else pure (SdkUtility.vs (← SdkOption.option ctx "base"))
  if let .str nx := (← gp paging "next") then
    let resolved := resolveLink nx (← gpS spec "url")
    if linkForeign resolved base then
      sp paging "foreign" (.str resolved)
      SdkUtility.dp paging "next"
    else sp paging "next" (.str resolved)
  -- Cursor presence only INFERS another page; a server that states the
  -- answer outright is believed, or a final page carrying an end cursor
  -- would send the caller back forever.
  if !explicitMore then
    let more := truthy (← gp paging "hasMore") || !(isNullish (← gp paging "next")) ||
      !(isNullish (← gp paging "cursor")) || !(isNullish (← gp paging "nextPage"))
    sp paging "hasMore" (.bool more)
  if !(isNullish (← gp paging "foreign")) && isNullish (← gp paging "cursor") &&
      isNullish (← gp paging "nextPage") then
    sp paging "hasMore" (.bool false)
  pure paging

def pagingFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  let mkBucket : SIO Value := newMap #[("pages", .num 0.0), ("items", .num 0.0)]
  let isList (o ctx : Value) : SIO Bool := do
    pure ((← optStrList o "ops" #["list"]).contains (← SdkUtility.opnameOf ctx))
  pure { name := "paging"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           let o ← optsR.get
           if !(← isList o ctx) then return
           -- After makeSpec, whose prepareQuery would replace the query map.
           if stage == "PreRequest" then do
             let spec ← gp ctx "spec"
             if !(SdkUtility.isMapV spec) then return
             let q ← SdkUtility.gpMap spec "query"
             let paging ← gp (← gp ctx "ctrl") "paging"
             let point ← gp ctx "point"
             if (← gpS point "kind") == "graphql" then
               pagingGraphql o spec point paging
             else
               let cur ← gp paging "cursor"
               let base ← gpS spec "base"
               let follow := match (← gp paging "next") with
                 | .str s => if linkForeign s base then none else some s
                 | _ => none
               if !(isNullish cur) then sp q (← optStr o "cursorParam" "cursor") cur
               else if let some link := follow then pagingFollow spec link
               else
                 let pageParam ← optStr o "pageParam" "page"
                 if isNullish (← gp q pageParam) then
                   -- A record written back by PreResult holds the page just
                   -- fetched as `page` and the one to fetch as `nextPage`.
                   let np ← gp paging "nextPage"
                   let pg ← gp paging "page"
                   let start : Value := match (← gp o "startPage") with
                     | .num n => if n == 0.0 then .num 1.0 else .num n
                     | .noval | .null => .num 1.0
                     | v => v
                   sp q pageParam (if !(isNullish np) then np else if !(isNullish pg) then pg else start)
               let lim ← gp o "limit"
               let limitParam ← optStr o "limitParam" "limit"
               let q2 ← SdkUtility.gpMap spec "query"
               if !(isNullish lim) && isNullish (← gp q2 limitParam) then sp q2 limitParam lim
             let b ← trackCtx ctx "paging" mkBucket
             bumpNum b "pages" 1.0
           else if stage == "PreResult" then do
             let result ← gp ctx "result"
             if !(SdkUtility.isMapV result) then return
             let paging ← pagingRecord o ctx result
             sp result "paging" paging
             -- The caller's control carries the record once the call returns.
             let ctrl ← gp ctx "ctrl"
             if SdkUtility.isMapV ctrl then sp ctrl "paging" paging
             sp (← trackCtx ctx "paging" mkBucket) "last" paging
           else if stage == "PreDone" then do
             let n ← (match (← gp (← gp ctx "result") "resdata") with
               | .list i => do pure (← listItems i).size
               | _ => pure 0)
             bumpNum (← trackCtx ctx "paging" mkBucket) "items" n.toFloat }

-- ---------------------------------------------------------------------------
-- cost
-- ---------------------------------------------------------------------------
-- Prices every transport ATTEMPT and commits the spend once per OPERATION.
-- Mirrors tm/ts/src/feature/cost/CostFeature.ts.
--
-- ORDER MATTERS. Cost must sit INSIDE the cache, or a response served from
-- cache is charged for money that was never spent.

def costFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  let seqR ← IO.mkRef 0

  let record : Value → SIO Value := fun ctx => do
    let o ← optsR.get
    let cur ← optStr o "currency" "USD"
    let lim ← optNum o "budget" 0.0
    let total ← newMap #[("calls", Value.num 0.0), ("attempts", Value.num 0.0),
                         ("amount", Value.num 0.0), ("reported", Value.num 0.0),
                         ("estimated", Value.num 0.0)]
    let ops ← emptyMap
    let actors ← emptyMap
    let budget ← newMap #[("limit", Value.num lim), ("spent", Value.num 0.0),
                          ("remaining", Value.num lim), ("exceeded", Value.bool false)]
    trackCtx ctx "cost" (newMap #[("currency", Value.str cur), ("total", total),
                                  ("ops", ops), ("actors", actors), ("budget", budget),
                                  ("last", Value.noval)])

  -- The call's own spend, accumulated on its context and committed once:
  -- adding each attempt to the running total and subtracting it again loses
  -- precision.
  let pendingOf : Value → SIO Value := fun ctx => do
    match (← gp ctx "cost_pending") with
    | Value.map i => pure (Value.map i)
    | _ => do
      let p ← newMap #[("attempts", Value.num 0.0), ("amount", Value.num 0.0),
                       ("reported", Value.num 0.0), ("estimated", Value.num 0.0),
                       ("source", Value.str "none")]
      sp ctx "cost_pending" p
      pure p

  -- Pricing precedence: a server-stated header beats the rate table, which
  -- beats the flat unit.
  let priceOf : Value → Value → SIO (Float × String) := fun ctx res => do
    let o ← optsR.get
    let perUnit ← optNum o "perUnit" 0.0
    let hname ← optStr o "header" ""
    let hv ← if hname == "" then pure Value.noval else headerCI (← gp res "headers") hname
    -- A wire header is a string; ts prices it through Number().
    let hn := if isNov hv then -1.0 else (let n := jsNumber hv; if n.isNaN then -1.0 else n)
    if hname != "" && hn >= 0.0 then
      pure (hn * perUnit, "header")
    else do
      let rates ← gp o "rates"
      let mut rate : Option Float := none
      for k in (← SdkUtility.opKeys ctx) do
        if rate.isNone then
          if let .num n := (← gp rates k) then rate := some n
      if let some r := rate then pure (r, "table")
      else do
        let unit ← optNum o "unit" 0.0
        if unit != 0.0 then pure (unit, "unit") else pure (0.0, "none")

  let bucketOf : Value → String → SIO Value := fun bucket key => do
    let b ← gp bucket key
    match b with
    | Value.map _ => pure b
    | _ => do
        let m ← newMap #[("calls", Value.num 0.0), ("amount", Value.num 0.0)]
        sp bucket key m
        pure m

  let commit : Value → Value → SIO Unit := fun ctx p => do
    let o ← optsR.get
    let rec_ ← record ctx

    -- A body usage figure prices the WHOLE call, so it replaces the
    -- per-attempt estimate rather than adding to it - and, being
    -- server-stated, the whole amount counts as reported. Read here, not at
    -- the transport seam, because the body is one-shot.
    let path ← optStr o "path" ""
    let perUnit ← optNum o "perUnit" 0.0
    let bodyAmt ← if path == "" then pure (-1.0) else do
      let body ← gp (← gp ctx "result") "body"
      pure (numOf (← getpath body (Value.str path)) (-1.0))

    -- Bind the pending figures first: `←` cannot be nested inside an
    -- if-then-else that is not itself a `do` block.
    let pendAmount := numOf (← gp p "amount") 0.0
    let pendReported := numOf (← gp p "reported") 0.0
    let pendEstimated := numOf (← gp p "estimated") 0.0
    let amount := if bodyAmt >= 0.0 then bodyAmt * perUnit else pendAmount
    let reported := if bodyAmt >= 0.0 then amount else pendReported
    let estimated := if bodyAmt >= 0.0 then 0.0 else pendEstimated
    if bodyAmt >= 0.0 then sp p "source" (Value.str "body")

    let total ← gp rec_ "total"
    bumpNum total "amount" amount
    bumpNum total "reported" reported
    bumpNum total "estimated" estimated
    bumpNum total "calls" 1.0

    let budget ← gp rec_ "budget"
    let lim := numOf (← gp budget "limit") 0.0
    let spent := numOf (← gp total "amount") 0.0
    sp budget "spent" (Value.num spent)
    sp budget "remaining"
      (Value.num (if lim > 0.0 then (if lim - spent > 0.0 then lim - spent else 0.0) else 0.0))
    if lim > 0.0 && spent >= lim then sp budget "exceeded" (Value.bool true)

    let opname ← SdkUtility.opnameOf ctx
    let entity ← gpS (← gp ctx "op") "entity"
    let actorV ← gp (← gp ctx "ctrl") "actor"
    let actorS := match actorV with | Value.str a => a | _ => ""
    let actor ← if actorS != "" then pure actorS else optStr o "actor" "anonymous"

    let opB ← bucketOf (← gp rec_ "ops") (← SdkUtility.opFileKey ctx)
    bumpNum opB "calls" 1.0
    bumpNum opB "amount" amount
    let acB ← bucketOf (← gp rec_ "actors") actor
    bumpNum acB "calls" 1.0
    bumpNum acB "amount" amount

    let n ← seqR.modifyGet fun n => (n + 1, n + 1)
    let last ← newMap #[("seq", Value.num n.toFloat),
                        ("entity", Value.str (if entity == "" then "_" else entity)),
                        ("op", Value.str (if opname == "" then "_" else opname)),
                        ("actor", Value.str actor), ("amount", Value.num amount),
                        ("currency", ← gp rec_ "currency"), ("source", ← gp p "source"),
                        ("attempts", ← gp p "attempts")]
    let action ← SdkUtility.opAction ctx
    if action != "" then sp last "action" (Value.str action)
    sp rec_ "last" (← SdkUtility.clean ctx last)

  -- Once per call, by whichever of PreDone and PreUnexpected runs first. A
  -- call that failed having made NO attempt was refused before the network
  -- and is not counted.
  let finish : Value → Bool → SIO Unit := fun ctx done => do
    match (← gp ctx "cost_pending") with
    | Value.map i => do
      SdkUtility.dp ctx "cost_pending"
      let attempts := numOf (← gp (Value.map i) "attempts") 0.0
      if done || attempts > 0.0 then commit ctx (Value.map i)
    | _ => pure ()

  pure { name := "cost"
       , init := fun ctx opts => do
           let om ← toOptsMap opts
           optsR.set om
           if (← optActive opts) then do
             let _ ← record ctx
             let client ← clientOf ctx
             let inner ← getFetcher client
             setFetcher client fun c u f => do
               -- The transport answers (response, error): a rejecting attempt
               -- still costs, or a run of failures under retry would be free.
               let (res, rerr) ← inner c u f
               let (amount, source) ← priceOf c res
               let p ← pendingOf c
               bumpNum p "attempts" 1.0
               bumpNum p "amount" amount
               bumpNum p (if source == "header" then "reported" else "estimated") amount
               sp p "source" (Value.str source)
               let rec_ ← record c
               bumpNum (← gp rec_ "total") "attempts" 1.0
               pure (res, rerr)
       , hook := fun stage ctx => do
           let o ← optsR.get
           if stage == "PrePoint" then do
             let _ ← pendingOf ctx
             let lim ← optNum o "budget" 0.0
             if lim > 0.0 then do
               let rec_ ← record ctx
               let spent := numOf (← gp (← gp rec_ "total") "amount") 0.0
               if spent >= lim then do
                 sp (← gp rec_ "budget") "exceeded" (Value.bool true)
                 if (← optStr o "onBudget" "warn") == "deny" then do
                   let e ← SdkUtility.mkErr "cost_budget"
                     ("Cost budget of " ++ toString lim ++ " is spent")
                   let out ← SdkUtility.gpMap ctx "out"
                   sp out "point" e
           else if stage == "PreDone" then finish ctx true
           else if stage == "PreUnexpected" then finish ctx false }

def streamingFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "streaming"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           if stage == "PreDone" then do
             let res ← gp ctx "result"
             -- A failed result streams nothing.
             if truthy (← gp res "ok") then
               match (← gp res "resdata") with
               | .list i => do
                 let its ← listItems i
                 let b ← trackCtx ctx "streaming"
                   (newMap #[("emitted", .num 0.0), ("chunks", .num 0.0)])
                 bumpNum b "emitted" its.size.toFloat
                 bumpNum b "chunks" 1.0
               | _ => pure () }

-- ---------------------------------------------------------------------------
-- proxy
-- ---------------------------------------------------------------------------

/-- The first of these environment variables set to more than nothing. -/
def firstEnv (names : Array String) : IO String := do
  for name in names do
    if let some v := (← IO.getEnv name) then
      if v != "" then return v
  return ""

/-- The hosts a `noProxy` value names: a list, or text split at its commas. -/
def hostsOf (v : Value) : SIO (Array String) := do
  let named ← match v with
    | .str s => pure (s.splitOn ",").toArray
    | .list i => pure ((← listItems i).map vs)
    | _ => pure #[]
  pure ((named.map SdkUtility.trimS).filter (· != ""))

/-- Is the URL's host one of these, or a subdomain of one? `*` is every host. -/
def namesHost (hosts : Array String) (url : String) : Bool :=
  let host := match url.splitOn "://" with
    | _ :: rest@(_ :: _) =>
      String.ofList (("://".intercalate rest).toList.takeWhile (fun c => c != '/' && c != ':'))
    | _ => url
  hosts.any fun h =>
    h == "*" || host == h || host.endsWith (if h.startsWith "." then h else "." ++ h)

/-- With `fromEnv`, a `url` or `noProxy` left empty, as the model's defaults
    are, is read from the environment. curl reads that itself, its `NO_PROXY`
    included, so each request also tells curl what was decided: no host is
    exempt from the proxy (`,`), or every host is (`*`). -/
def proxyFeature : SIO Feature := do
  pure { name := "proxy"
       , init := fun ctx opts => do
           let om ← toOptsMap opts
           if (← optActive opts) then do
             let client ← clientOf ctx
             let fromEnv := (← gp om "fromEnv") == .bool true
             let given ← gpS om "url"
             let purl ← if given == "" && fromEnv then
                 firstEnv #["HTTPS_PROXY", "https_proxy", "HTTP_PROXY", "http_proxy"]
               else pure given
             let named ← hostsOf (← gp om "noProxy")
             let direct ← if named.isEmpty && fromEnv then
                 hostsOf (.str (← firstEnv #["NO_PROXY", "no_proxy"]))
               else pure named
             -- A proxy URL may carry credentials as userinfo, and neither
             -- part is under a sensitive key name, so both are registered in
             -- the client's own registry.
             let authority := match (purl.splitOn "://") with
               | [_, rest] => (rest.splitOn "/").headD ""
               | _ => ""
             if (authority.splitOn "@").length > 1 then
               let info := "@".intercalate ((authority.splitOn "@").dropLast)
               -- The password runs from the first colon and may hold more.
               let parts := match info.splitOn ":" with
                 | user :: rest => [user, ":".intercalate rest]
                 | [] => []
               for part in parts do
                 if part != "" then
                   SdkUtility.cleanAddClient client (.str part)
                   if let some decoded := SdkUtility.percentDecode part then
                     SdkUtility.cleanAddClient client (.str decoded)
             let inner ← getFetcher client
             setFetcher client fun c u f => do
               if purl == "" then inner c u f
               else if namesHost direct u then do
                 sp f "noproxy" (.str "*")
                 inner c u f
               else do
                 sp f "proxy" (.str purl)
                 sp f "noproxy" (.str ",")
                 let proxies ← newMap #[("http", .str purl), ("https", .str purl)]
                 sp f "proxies" proxies
                 let b ← trackCtx c "proxy"
                   (do newMap #[("routed", .num 0.0), ("url", ← SdkUtility.clean c (.str purl))])
                 bumpNum b "routed" 1.0
                 inner c u f }

-- ---------------------------------------------------------------------------
-- netsim (offline / latency / failStatus simulation)
-- ---------------------------------------------------------------------------

def netsimFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  let seedR ← IO.mkRef (1 : Nat)
  let callR ← IO.mkRef (0 : Nat)
  -- A deterministic 0..1 sequence from a linear congruential generator.
  let rand : SIO Float := do
    let s ← seedR.modifyGet fun s =>
      let n := (s * 1103515245 + 12345) % 2147483648
      (n, n)
    pure (s.toFloat / 2147483647.0)
  -- A fixed number of milliseconds, or a uniform sample from {min, max}.
  let latency (o : Value) : SIO Float := do
    match (← gp o "latency") with
    | .num n => pure (if n < 0.0 then 0.0 else n)
    | .map i => do
      let lo := (← optInt (.map i) "min" 0).toNat.toFloat
      let hi := match (← gp (.map i) "max") with
        | .num n => (fToInt n).toNat.toFloat
        | _ => lo
      if hi <= lo then pure lo
      else do
        let r ← rand
        pure (lo + Float.floor (r * (hi - lo)))
    | _ => pure 0.0
  pure { name := "netsim"
       , init := fun ctx opts => do
           let om ← toOptsMap opts
           optsR.set om
           let seed := (← optInt om "seed" 1).toNat
           seedR.set (if seed == 0 then 1 else seed)
           callR.set 0
           if (← optActive opts) then do
             let client ← clientOf ctx
             let inner ← getFetcher client
             setFetcher client fun c u f => do
               let o ← optsR.get
               let call ← callR.modifyGet fun n => (n + 1, n + 1)
               let applied ← emptyMap
               let b ← trackCtx c "netsim"
                 (do let ap ← emptyList; newMap #[("calls", .num 0.0), ("applied", ap)])
               bumpNum b "calls" 1.0
               let times (k : String) : SIO Nat := do pure (← optInt o k 0).toNat
               if truthy (← gp o "offline") then do
                 sleepMs (← latency o)
                 sp applied "offline" (.bool true)
                 appendTo b "applied" applied
                 let e ← SdkUtility.mkErr "netsim_offline"
                   ("Simulated network offline (URL was: \"" ++ u ++ "\")")
                 return (.noval, some e)
               if call <= (← times "errorTimes") then do
                 sleepMs (← latency o)
                 sp applied "error" (.bool true)
                 appendTo b "applied" applied
                 let e ← SdkUtility.mkErr "netsim_conn"
                   ("Simulated connection error (call " ++ toString call ++ ")")
                 return (.noval, some e)
               if call <= (← times "rateLimitTimes") then do
                 sleepMs (← latency o)
                 sp applied "rateLimited" (.bool true)
                 appendTo b "applied" applied
                 let after := numToString (← optNum o "retryAfter" 0.0)
                 let resp ← newMap #[("status", .num 429.0), ("statusText", .str "Too Many Requests"),
                                     ("body", ← emptyMap),
                                     ("headers", ← newMap #[("retry-after", .str after)])]
                 return (resp, none)
               let failStatus ← optNum o "failStatus" 503.0
               let every ← times "failEvery"
               let rate ← optNum o "failRate" 0.0
               let byCount := call <= (← times "failTimes")
               let byEvery := 0 < every && call % every == 0
               let byRate ← if rate > 0.0 then do
                   let r ← rand
                   pure (decide (r < rate))
                 else pure false
               if byCount || byEvery || byRate then do
                 sleepMs (← latency o)
                 sp applied "failStatus" (.num failStatus)
                 appendTo b "applied" applied
                 let resp ← newMap #[("status", .num failStatus),
                                     ("statusText", .str "Simulated Failure"), ("body", ← emptyMap)]
                 return (resp, none)
               let wait ← latency o
               sp applied "latency" (.num wait)
               appendTo b "applied" applied
               sleepMs wait
               inner c u f }

-- ---------------------------------------------------------------------------
-- the catalog
-- ---------------------------------------------------------------------------

/-- Every feature by name (the factory the client uses). -/
def makeFeature (name : String) : SIO Feature :=
  match name with
  | "log" => logFeature
  | "retry" => retryFeature
  | "timeout" => timeoutFeature
  | "ratelimit" => ratelimitFeature
  | "cache" => cacheFeature
  | "idempotency" => idempotencyFeature
  | "rbac" => rbacFeature
  | "metrics" => metricsFeature
  | "telemetry" => telemetryFeature
  | "debug" => debugFeature
  | "audit" => auditFeature
  | "clienttrack" => clienttrackFeature
  | "paging" => pagingFeature
  | "streaming" => streamingFeature
  | "proxy" => proxyFeature
  | "netsim" => netsimFeature
  | "cost" => costFeature
  -- #SecretsMakeFeature
  | _ => baseFeature

/-- The catalog order: transport wrappers compose in this order, the LAST
    name outermost. `secrets` (when the model ships it) goes last: it must
    write the credential onto the request before any other wrapper sees it,
    and its fail-closed refusal must reach the caller untouched rather than
    be retried by `retry` or rewritten by `netsim`. -/
def featureNames : Array String :=
  #["log", "rbac", "idempotency", "clienttrack", "paging", "streaming",
    "metrics", "telemetry", "debug", "audit",
    "cost", "cache", "ratelimit", "timeout", "retry", "proxy", "netsim"
    -- #SecretsFeatureName
    ]

end SdkFeatures
