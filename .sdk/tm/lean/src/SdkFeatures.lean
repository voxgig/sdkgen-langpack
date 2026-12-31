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

/-- Append to the list held at `key` on `parent`, keeping the newest `max`. The
    list is changed in place: one put there anew for each record would leave
    the one before it on the heap. -/
def appendCapped (parent : Value) (key : String) (v : Value) (max : Nat) : SIO Unit := do
  if !(islist (← gp parent key)) then sp parent key (← emptyList)
  let .list i := (← gp parent key) | return
  let all := (← listItems i).push v
  setListItems i (all.extract (all.size - max) all.size)

/-- The names of the headers that features write anew for each call. -/
def percall (ctx : Value) : SIO (Array String) := do
  pure ((← listItemsOf (← gp (← gp ctx "out") "percall")).map vs)

def addPercall (ctx : Value) (names : Array String) : SIO Unit := do
  let out ← SdkUtility.gpMap ctx "out"
  sp out "percall" (← newList (((← percall ctx) ++ names).map Value.str))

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

/-- The SDK's own refusals: another attempt would be refused the same way. -/
def REFUSED : Array String := #["fetch_getonly_block", "fetch_invalid", "fetch_mode_block",
  "fetch_no_transport", "fetch_test_block", "request_aborted"]

def retryFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  -- A transport error and a missing response are retryable, and so is any
  -- status in `statuses`.
  let retryable (out : Value × Option Value) (statuses : Array Float) : SIO Bool := do
    match out.2, out.1 with
    | some e, _ => pure !(REFUSED.contains (← gpS e "code"))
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
                 let b ← trackCtx c "retry"
                   (do let rs ← emptyList; newMap #[("attempts", .num 0.0), ("retries", rs)])
                 bumpNum b "attempts" 1.0
                 let record ← newMap #[("attempt", .num (attempt + 1).toFloat), ("wait", .num wait)]
                 if let .num status := (← gp out.1 "status") then sp record "status" (.num status)
                 if let some e := out.2 then sp record "error" (.str (← gpS e "message"))
                 appendCapped b "retries" (← SdkUtility.clean c record) (← optInt o "max" 1000).toNat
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
                 sp f "timeout" (.num ms)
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

/-- One stored response: what it answers, until when, the path a write drops it
    under, and its body's length as text. The response is frozen: the node the
    operation made is released when it returns. -/
structure CacheEntry where
  key : String
  expiry : Float
  scope : String
  size : Nat
  snapshot : SdkUtility.Frozen
  deriving Inhabited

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
    client's key, without those that a feature writes `anew` for each call. -/
def headerDigest (key : ByteArray) (headers : Value) (anew : Array String := #[]) : SIO String := do
  let mut pairs : Array (String × String) := #[]
  if SdkUtility.isMapV headers then
    for k in (← keysof headers) do
      let v ← gp headers k
      if !(isNullish v) && !anew.contains k then
        pairs := pairs.push (lower k, ← SdkUtility.headerValue k v)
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

/-- An entry in place of the one under its key, once the oldest have made room
    for it in number and in size. -/
def cachePut (most : Nat) (bytes : Int) (entry : CacheEntry) (store : Array CacheEntry) :
    Array CacheEntry := Id.run do
  let kept := store.filter (·.key != entry.key)
  let mut total := kept.foldl (fun n e => n + e.size) entry.size
  let mut gone := 0
  while gone < kept.size && (most + gone ≤ kept.size || bytes < (total : Int)) do
    total := total - kept[gone]!.size
    gone := gone + 1
  return (kept.extract gone kept.size).push entry

/-- Whether an answer may be kept: one that was read, of JSON or of no type. -/
def cacheable (out : Value × Option Value) : SIO Bool := do
  let status := numOf (← gp out.1 "status") 0.0
  let ctype ← SdkUtility.headerText (← gp out.1 "headers") "content-type"
  pure (out.2.isNone && status >= 200.0 && status < 300.0 &&
    !(truthy (← gp out.1 "unreadable")) && (ctype == "" || SdkUtility.isJsonMedia ctype))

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
                 let digest ← headerDigest (← secretR.get) (← gp f "headers") (← percall c)
                 let key := meth ++ " " ++ u ++ " " ++ digest
                 let now ← nowMs
                 match (← storeR.get).find? (fun e => e.key == key && e.expiry > now) with
                 | some e => do
                   track c "hit"
                   pure (← SdkUtility.thaw e.snapshot, none)
                 | none => do
                   storeR.modify (·.filter (·.key != key))
                   let out ← inner c u f
                   let most := (← optInt o "max" 256).toNat
                   let bytes ← optInt (← gp o "size") "max" 33554432
                   let ttl ← cacheLifetime (← gp out.1 "headers") (← optNum o "ttl" 5000.0)
                   let held ← gp out.1 "body"
                   let size : Option Nat ← if ttl <= 0.0 || most == 0 || !(← cacheable out) then pure none
                     else if isNullish held then pure (some 0)
                     else do pure (some (← jsonEncode held).length)
                   match size with
                   | some size => do
                     if bytes < (size : Int) then track c "bypass"
                     else do
                       let snapshot ← SdkUtility.freeze out.1
                       storeR.modify (cachePut most bytes
                         { key, expiry := now + ttl, scope := urlScope u, size, snapshot })
                       track c "miss"
                   | none => track c "bypass"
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
                   let key ← randomHex 12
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
             let s ← newMap #[("traceId", .str (← randomHex 16)), ("spanId", .str (← randomHex 8)),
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
               let named := #[← optStr h "trace" "X-Trace-Id", ← optStr h "span" "X-Span-Id",
                 ← optStr h "parent" "traceparent"]
               sp hdrs named[0]! (.str tid)
               sp hdrs named[1]! (.str sid)
               sp hdrs named[2]! (.str ("00-" ++ tid ++ "-" ++ sid ++ "-01"))
               addPercall ctx named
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
               appendCapped t "spans" (← SdkUtility.clean ctx s) (← optInt (← optsR.get) "max" 1000).toNat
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
           if (← sessionR.get) == "" then sessionR.set ("s-" ++ (← randomHex 9))
       , hook := fun stage ctx => do
           if stage == "PreRequest" then do
             let o ← optsR.get
             let nm ← optStr o "clientName" "ProjectName-SDK"
             let ver ← optStr o "clientVersion" "0.0.1"
             let rid := "r-" ++ (← randomHex 9)
             let session ← sessionR.get
             let specV ← gp ctx "spec"
             let hdrs ← SdkUtility.gpMap specV "headers"
             let hopt ← gp o "headers"
             let reqH ← optStr hopt "request" "X-Request-Id"
             let sesH ← optStr hopt "session" "X-Session-Id"
             let cliH ← optStr hopt "client" "X-Client"
             if isNov (← headerCI hdrs reqH) then
               sp hdrs reqH (.str rid)
               addPercall ctx #[reqH]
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

/-- What the next page can be asked for with, best first. -/
def PAGING_PARTS : Array String := #["cursor", "next", "nextPage"]

/-- The places of a next page in a body. A body with one of them, even an
    empty one, says there whether a page follows, and its counts are not read. -/
def PAGING_PLACES : Array String :=
  #["next", "cursor", "nextCursor", "next_cursor", "nextPage", "next_page", "hasMore", "has_more"]

def PAGING_PAGES : Array String :=
  #["totalPages", "total_pages", "pageCount", "page_count", "lastPage", "last_page",
    "numPages", "num_pages", "pages"]

def PAGING_SIZES : Array String :=
  #["pageSize", "page_size", "perPage", "per_page", "itemsPerPage", "items_per_page", "limit"]

/-- A link, a page number or a count is text or a number. A last page often
    holds blank text where the others hold a cursor. -/
def pagingMark (v : Value) : Value :=
  match v with
  | .num n => .num n
  | .str s => if s.all Char.isWhitespace then .noval else .str s
  | _ => .noval

/-- What stands for a next page. A scan that is over holds 0 there. -/
def pagingNext (v : Value) : Value :=
  match pagingMark v with
  | .num n => if n == 0.0 then .noval else .num n
  | .str s => if s == "0" then .noval else .str s
  | _ => .noval

def pagingNum (v : Value) : Value :=
  match pagingMark v with
  | .noval => .noval
  | mark => let n := jsNumber mark; if n.isNaN then .noval else .num n

/-- A whole number, or text of digits alone. -/
def pagingWhole (v : Value) : Option Float :=
  let text := match pagingMark v with
    | .num n => numToString n
    | .str s => s
    | _ => ""
  if text != "" && text.all Char.isDigit then some (jsNumberOfString text) else none

def firstGiven (vals : Array Value) : Value :=
  (vals.find? (fun v => !(isNullish v))).getD .noval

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

/-- A URL's path as it is written, and the pairs of its query decoded. -/
def splitLink (url : String) : String × Array (String × String) :=
  let (path, query) := splitQuery (beforeHash (String.ofList (url.toList.drop (originOf url).length)))
  let pairs := ((query.getD "").splitOn "&").filter (· != "")
  (path, (pairs.map fun pair => match pair.splitOn "=" with
    | k :: rest => (unescapeQuery k, unescapeQuery ("=".intercalate rest))
    | [] => ("", "")).toArray)

/-- The request goes to the link's path and query, on the SDK's own origin,
    keeping the credential's query parameters. A name that the link repeats
    holds a list. -/
def pagingFollow (spec : Value) (next : String) : SIO Unit := do
  let (path, pairs) := splitLink next
  let query ← emptyMap
  for (k, v) in pairs do
    let held ← gp query k
    sp query k (← match held with
      | .noval => pure (.str v)
      | .list _ => do newList ((← listItemsOf held).push (.str v))
      | _ => newList #[held, .str v])
  let oldq ← gp spec "query"
  for k in (← listItemsOf (← gp spec "authquery")) do
    sp query (vs k) (← gp oldq (vs k))
  sp spec "base" (.str (originOf (← gpS spec "base")))
  sp spec "prefix" (.str "")
  sp spec "path" (.str path)
  sp spec "suffix" (.str "")
  sp spec "followed" (.bool true)
  sp spec "query" query

/-- An empty name reads as the default. -/
def pagingName (o : Value) (key dflt : String) : SIO String := do
  let name ← optStr o key dflt
  pure (if name == "" then dflt else name)

def pagingIsGraphql (point : Value) : SIO Bool := do pure ((← gpS point "kind") == "graphql")

/-- Where the model says a list on this point puts the parts of a page. -/
def pagingForm (point : Value) : SIO Value := getpath point (.str "transform.page")

/-- What a node holds at a path the model writes, between backticks or bare. The
    last name can hold dots, as `@odata.nextLink` does. -/
def pagingAt (node path : Value) : SIO Value := do
  let names := (((vs path).replace "`" "").splitOn ".").toArray
  if names == #[""] then return .noval
  let mut held := node
  for i in [0:names.size] do
    let found ← gp held (".".intercalate (names.toList.drop i))
    if !(isNullish found) then return found
    held ← gp held names[i]!
  pure .noval

def pagingInBody (point : Value) (name : String) : SIO Bool := do
  pure ((← listItemsOf (← gp point "fields")).contains (.str name))

def pagingDeclares (point : Value) (name : String) : SIO Bool := do
  let query ← listItemsOf (← getpath point (.str "args.query"))
  let vars ← listItemsOf (← getpath point (.str "graphql.vars"))
  let named ← (query ++ vars).anyM fun arg => do
    pure ((← gpS arg "name") == name || (← gpS arg "orig") == name)
  pure (named || (← pagingInBody point name))

/-- What a route calls a part: an option's name for it, else the model's. -/
def pagingParam (o point : Value) (part : String) : SIO String := do
  if part == "cursor" && (← pagingIsGraphql point) then
    return (← pagingName o "afterVar" "after")
  let kind := if part == "nextPage" then "page" else part
  let named ← pagingName (← gp (← pagingForm point) "param") kind kind
  pagingName o (kind ++ "Param") named

def pagingStart (o point : Value) : SIO Float := do
  optNum o "startPage" (← optNum (← pagingForm point) "start" 1.0)

/-- The link a value holds. HAL writes one as an object. -/
def pagingLink (mode : String) (v : Value) : SIO Value := do
  if SdkUtility.isMapV v then
    let mut texts : Array Value := #[]
    for key in #["href", "url", "uri"] do
      if let .str s := (← gp v key) then texts := texts.push (pagingMark (.str s))
    pure (firstGiven texts)
  else
    let next := pagingNext v
    pure (if pagingIsLink mode next then next else .noval)

/-- Text or a number, and a map or a list too where the body carries it. -/
def pagingCursor (o point v : Value) : SIO Value := do
  if !(isnode v) then return pagingNext v
  let carried ← pagingInBody point (← pagingParam o point "cursor")
  let blank ← isempty v
  pure (if carried && !blank then v else .noval)

/-- Whether a number in `next` is that of a page: the route takes one, and no
    cursor. -/
def pagingByNumber (o point : Value) : SIO Bool := do
  let mode ← pagingName o "next" "auto"
  let paged ← pagingDeclares point (← pagingParam o point "nextPage")
  let cursored ← pagingDeclares point (← pagingParam o point "cursor")
  pure (mode != "cursor" && paged && !cursored)

/-- The parts a route can be asked with, best first. A link holds its own
    request, and a server may ignore a name that its route does not declare. -/
def pagingOrder (o point : Value) : SIO (Array String) := do
  let declared ← PAGING_PARTS.filterM fun part => do
    if part == "next" then pure true
    else pagingDeclares point (← pagingParam o point part)
  if (← pagingIsGraphql point) then return declared.filter (· == "cursor")
  pure (declared ++ PAGING_PARTS.filter (fun part => !(declared.contains part)))

/-- Whether following a link would send the request just answered once more.
    One that names no origin is on the base's own. -/
def pagingRepeats (o point spec : Value) (link : String) : SIO Bool := do
  let url ← gpS spec "url"
  if url == "" then return false
  let limit ← gp o "limit"
  let limitParam ← pagingParam o point "limit"
  let size ← jsString limit
  let auth := (← listItemsOf (← gp spec "authquery")).map vs
  let asked (text : String) : String × String × Array (String × String) :=
    let (path, pairs) := splitLink text
    let origin := urlOrigin text
    let sized := if isNullish limit || pairs.any (fun p => p.1 == limitParam) then pairs
      else pairs.push (limitParam, size)
    let own := sized.filter fun p => !(auth.contains p.1)
    (if origin == "" then urlOrigin url else origin,
      String.ofList (path.toList.dropWhile (· == '/')),
      own.qsort fun a b => strLtB a.1 b.1 || (a.1 == b.1 && strLtB a.2 b.2))
  pure (asked url == asked link)

/-- What the request just answered was asked for with. -/
def pagingAsked (o ctx : Value) (part : String) : SIO Value := do
  let spec ← gp ctx "spec"
  let point ← gp ctx "point"
  let name ← pagingParam o point part
  let body ← gp spec "body"
  if (← pagingIsGraphql point) then return (← gp (← gp body "variables") name)
  if isnode body && (← pagingInBody point name) then return (← gp body name)
  gp (← gp spec "query") name

/-- Whether a part holds what the request just answered was asked for with. -/
def pagingSame (o ctx : Value) (part : String) (v : Value) : SIO Bool := do
  if isNullish v then return false
  if part == "next" then
    return (← pagingRepeats o (← gp ctx "point") (← gp ctx "spec") (vs v))
  let was ← pagingAsked o ctx part
  if isNullish was then return false
  pure ((← stringify was) == (← stringify v))

/-- The walk goes on with the first part that asks for something new, else
    with the cursor of a scroll. A part that comes before it leaves the
    record. -/
def pagingAdvance (o ctx paging : Value) : SIO Unit := do
  let point ← gp ctx "point"
  let order ← pagingOrder o point
  let held ← order.filterM fun part => do pure (!(isNullish (← gp paging part)))
  let fresh ← held.filterM fun part => do
    let same ← pagingSame o ctx part (← gp paging part)
    pure (!same)
  let scroll ← (held.filter (· == "cursor")).filterM fun part => do
    pagingDeclares point (← pagingParam o point part)
  match (fresh ++ scroll)[0]? with
  | some part =>
    sp paging "hasMore" (.bool true)
    for passed in order.takeWhile (· != part) do SdkUtility.dp paging passed
  | none =>
    sp paging "hasMore" (.bool false)
    sp paging "unreachable" (.bool true)

/-- The page after the one asked for, on a route that takes a page number. -/
def pagingPageAfter (o ctx : Value) : SIO (Option Float) := do
  let point ← gp ctx "point"
  if (← pagingIsGraphql point) then return none
  if !(← pagingDeclares point (← pagingParam o point "nextPage")) then return none
  match pagingNum (← pagingAsked o ctx "nextPage") with
  | .num n => pure (some (n + 1.0))
  | _ => pure none

/-- Whether the counts in an answer leave a page after this one: the number of
    pages, else a page's size and the total. -/
def pagingCounts (o ctx answer total : Value) : SIO Bool := do
  let some after ← pagingPageAfter o ctx | return false
  let point ← gp ctx "point"
  let form ← pagingForm point
  let headers ← gp answer "headers"
  let body ← gp answer "body"
  for part in #["cursor", "next", "more"] do
    if !(isNullish (← gp form part)) then return false
  for name in #["link", "x-next-page"] do
    if !(isNullish (← gp headers name)) then return false
  if (← mapEntriesOf body).any (fun e => PAGING_PLACES.contains e.1) then return false
  let count (part : String) (names : Array String) : SIO (Option Float) := do
    let path ← gp form part
    let vals ← if isNullish path then names.mapM (gp body) else do
      pure #[← pagingAt answer path]
    pure ((vals.filterMap pagingWhole)[0]?)
  let asked := after - (← pagingStart o point)
  let pages ← count "pages" PAGING_PAGES
  let size ← count "size" PAGING_SIZES
  match pages, size, total with
  | some n, _, _ => pure (decide (asked < n))
  | none, some n, .num t => pure (decide (0.0 < n) && decide (asked * n < t))
  | _, _, _ => pure false

/-- The number that asks for the first page, where the route declares one or an
    option does. Else none, as a server may refuse what it does not declare. -/
def pagingFirst (o point : Value) : SIO Value := do
  let paged ← pagingDeclares point (← pagingParam o point "nextPage")
  let cursored ← pagingDeclares point (← pagingParam o point "cursor")
  let answered ← gp (← pagingForm point) "cursor"
  let byOption := !(isNullish (firstGiven #[← gp o "pageParam", ← gp o "startPage"]))
  if paged || (byOption && !cursored && isNullish answered) then
    return .num (← pagingStart o point)
  pure .noval

/-- Where a name travels: in the body where the route's body declares it, else
    in the query. -/
def pagingPlace (spec point : Value) (name : String) : SIO Value := do
  if (← pagingInBody point name) then
    let body ← gp spec "body"
    if isNullish body || SdkUtility.isMapV body then return (← SdkUtility.gpMap spec "body")
  SdkUtility.gpMap spec "query"

def pagingFill (spec point : Value) (name : String) (v : Value) : SIO Unit := do
  let place ← pagingPlace spec point name
  if !(isNullish v) && isNullish (← gp place name) then sp place name v

/-- Relay pagination: the cursor is the `after` variable and the page size
    the `first` variable, each bound only where the operation declares it. -/
def pagingVars (o spec point paging : Value) : SIO Unit := do
  let body ← gp spec "body"
  if !(SdkUtility.isMapV body) then return
  let vars ← SdkUtility.gpMap body "variables"
  let afterVar ← pagingName o "afterVar" "after"
  let firstVar ← pagingName o "firstVar" "first"
  let declared ← (← listItemsOf (← gp (← gp point "graphql") "vars")).mapM (fun v => gpS v "name")
  let cur ← gp paging "cursor"
  if !(isNullish cur) && declared.contains afterVar then sp vars afterVar cur
  let lim ← gp o "limit"
  if !(isNullish lim) && isNullish (← gp vars firstVar) && declared.contains firstVar then
    sp vars firstVar lim

/-- Asks for the page that the call's control names. It runs after makeSpec,
    whose prepareQuery would replace the query map. -/
def pagingAsk (o ctx spec : Value) : SIO Unit := do
  let point ← gp ctx "point"
  let paging ← gp (← gp ctx "ctrl") "paging"
  if (← pagingIsGraphql point) then
    pagingVars o spec point paging
    return
  let base ← gpS spec "base"
  let asked ← (← pagingOrder o point).findM? fun part => do
    let v ← gp paging part
    pure (match v with
      | .str link => part != "next" || !(linkForeign link base)
      | _ => part != "next" && !(isNullish v))
  if asked == some "cursor" then
    let name ← pagingParam o point "cursor"
    sp (← pagingPlace spec point name) name (← gp paging "cursor")
  else if asked == some "next" then
    pagingFollow spec (← gpS paging "next")
  else
    -- A record written back by PreResult holds the page just fetched as `page`
    -- and the one to fetch as `nextPage`.
    let page := firstGiven #[← gp paging "nextPage", ← gp paging "page", ← pagingFirst o point]
    pagingFill spec point (← pagingParam o point "nextPage") page
  pagingFill spec point (← pagingParam o point "limit") (← gp o "limit")

def pagingBucket : SIO Value := newMap #[("pages", .num 0.0), ("items", .num 0.0)]

/-- What the answer says of the next page: its headers, a relay page info at
    the path the model records, and the body's own fields. A part the model
    finds in the answer is read at its path alone. -/
def pagingRead (o ctx result : Value) (noRecords : Bool) : SIO Unit := do
  let point ← gp ctx "point"
  let spec ← gp ctx "spec"
  let body ← gp result "body"
  let sent ← mapEntriesOf (← gp result "headers")
  let headers ← newMap (sent.map fun e => (e.1.toLower, e.2))
  let answer ← newMap #[("status", ← gp result "status"), ("headers", headers),
    ("body", body), ("resdata", ← gp result "resdata")]
  let form ← pagingForm point
  let found (part : String) : SIO Value := do pagingAt answer (← gp form part)
  let ownCursor := !(isNullish (← gp form "cursor"))
  let ownNext := !(isNullish (← gp form "next"))
  let ownMore := !(isNullish (← gp form "more"))

  let stated := pagingNum (← gp headers "x-total-count")
  let total ← if isNullish stated then do pure (pagingNum (← found "total")) else pure stated
  let numbered := pagingNext (pagingNum (← gp headers "x-next-page"))
  let linkHeader ← gpS headers "link"
  let linked : Value := match linkNext linkHeader.toList with
    | some l => pagingMark (.str l)
    | none => .noval

  -- The other paths start at the connection, which `connpath` finds.
  let gqlpage ← getpath point (.str "graphql.page")
  let mut endCursor : Value := .noval
  let mut hasNext : Value := .noval
  if SdkUtility.isMapV gqlpage && SdkUtility.isMapV body then
    let sub ← pagingAt body (← gp gqlpage "connpath")
    let conn := if isNullish sub then body else sub
    endCursor := pagingMark (← pagingAt conn (← gp gqlpage "cursor"))
    hasNext ← pagingAt conn (← gp gqlpage "more")

  -- A `next` is a link, the number of a page, a cursor, or whether one follows.
  let mode ← pagingName o "next" "auto"
  let held ← if ownNext then found "next" else gp body "next"
  let next ← pagingCursor o point held
  let href ← pagingLink mode held
  let byNumber ← pagingByNumber o point
  let mut link := linked
  let mut number := numbered
  let mut cursor := endCursor
  if !(isNullish href) then
    link := if ownNext then href else firstGiven #[linked, href]
  else if byNumber && (pagingWhole next).isSome then
    number := firstGiven #[numbered, pagingNum next]
  else
    cursor := firstGiven #[next, endCursor]

  -- Beside a next cursor, even an empty one, `cursor` names the page at hand.
  if ownCursor then
    cursor ← pagingCursor o point (← found "cursor")
  else
    let beside := (← mapEntriesOf body).any fun e => e.1 == "nextCursor" || e.1 == "next_cursor"
    let names := if beside then #["nextCursor", "next_cursor"] else #["cursor"]
    let cursors ← names.mapM fun name => do pagingCursor o point (← gp body name)
    cursor := firstGiven (cursors.push cursor)

  let onward := #[← gp body "nextPage", ← gp body "next_page"]
  let numberOn := firstGiven (onward.map pagingNext)
  let hrefs ← onward.mapM (pagingLink mode)
  let hrefOn : Value := if (pagingWhole numberOn).isSome then .noval else firstGiven hrefs
  if isNullish hrefOn then number := firstGiven #[number, numberOn]
  else if !ownNext then link := firstGiven #[link, hrefOn]

  -- Whether another page follows, where the answer states it.
  let flags ← if ownMore then do pure #[← found "more"]
    else do pure #[held, ← gp body "has_more", ← gp body "hasMore"]
  let mut explicitMore : Option Bool := none
  for flag in #[hasNext] ++ flags do
    if let .bool more := flag then explicitMore := some more

  -- A link to another origin is recorded, never followed.
  let base ← if SdkUtility.isMapV spec then gpS spec "base"
    else do pure (vs (← SdkOption.option ctx "base"))
  let url ← gpS spec "url"
  let resolved : Value := match link with
    | .str l => .str (resolveLink l url)
    | v => v
  let foreign := linkForeign (vs resolved) base

  -- An unchanged cursor is no next one where no record came with it, or where
  -- the link that was followed held it.
  let repeated ← pagingSame o ctx "cursor" cursor
  if repeated && (noRecords || truthy (← gp spec "followed")) then cursor := .noval

  let parts : Array (String × Value) := #[("page", pagingNum (← gp headers "x-page")),
    ("totalCount", total), ("nextPage", number), ("cursor", cursor),
    (if foreign then "foreign" else "next", resolved), ("hasMore", .bool false)]
  let paging ← newMap (parts.filter fun e => !(isNullish e.2))

  -- What the server states wins over what a cursor implies: a last page
  -- normally carries both an end cursor and `hasNextPage: false`.
  let offered := !(isNullish (firstGiven #[resolved, cursor, number]))
  let counted ← if offered || noRecords then pure false else pagingCounts o ctx answer total
  if explicitMore.getD (offered || counted) then
    if !offered then
      if let some after := (← pagingPageAfter o ctx) then sp paging "nextPage" (.num after)
    pagingAdvance o ctx paging

  sp result "paging" paging
  -- The caller's control carries the record once the call returns.
  let ctrl ← gp ctx "ctrl"
  if SdkUtility.isMapV ctrl then sp ctrl "paging" paging
  sp (← trackCtx ctx "paging" pagingBucket) "last" paging

def pagingFeature : SIO Feature := do
  let optsR ← IO.mkRef (← emptyMap)
  pure { name := "paging"
       , init := fun _ opts => do optsR.set (← toOptsMap opts)
       , hook := fun stage ctx => do
           let o ← optsR.get
           if !((← optStrList o "ops" #["list"]).contains (← SdkUtility.opnameOf ctx)) then return
           if stage == "PreRequest" then do
             let spec ← gp ctx "spec"
             if !(SdkUtility.isMapV spec) then return
             pagingAsk o ctx spec
             bumpNum (← trackCtx ctx "paging" pagingBucket) "pages" 1.0
           else if stage == "PreResult" then do
             let result ← gp ctx "result"
             if SdkUtility.isMapV result then pagingRead o ctx result false
           else if stage == "PreDone" then do
             let result ← gp ctx "result"
             let records ← gp result "resdata"
             let items := (← listItemsOf records).size
             bumpNum (← trackCtx ctx "paging" pagingBucket) "items" items.toFloat
             -- Only now are the records of a page final. One without any ends a
             -- scroll.
             let bare ← isempty records
             if bare && SdkUtility.isMapV (← gp result "paging") then
               pagingRead o ctx result true }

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
               -- A price is read from an answer of the API's own origin alone.
               let foreign := linkForeign (← gpS res "url") u
               let (amount, source) ← priceOf c (if foreign then .noval else res)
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
               let record : SIO Unit := do appendCapped b "applied" applied (← optInt o "max" 1000).toNat
               let times (k : String) : SIO Nat := do pure (← optInt o k 0).toNat
               if truthy (← gp o "offline") then do
                 sleepMs (← latency o)
                 sp applied "offline" (.bool true)
                 record
                 let e ← SdkUtility.mkErr "netsim_offline"
                   ("Simulated network offline (URL was: \"" ++ u ++ "\")")
                 return (.noval, some e)
               if call <= (← times "errorTimes") then do
                 sleepMs (← latency o)
                 sp applied "error" (.bool true)
                 record
                 let e ← SdkUtility.mkErr "netsim_conn"
                   ("Simulated connection error (call " ++ toString call ++ ")")
                 return (.noval, some e)
               if call <= (← times "rateLimitTimes") then do
                 sleepMs (← latency o)
                 sp applied "rateLimited" (.bool true)
                 record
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
                 record
                 let resp ← newMap #[("status", .num failStatus),
                                     ("statusText", .str "Simulated Failure"), ("body", ← emptyMap)]
                 return (resp, none)
               let wait ← latency o
               sp applied "latency" (.num wait)
               record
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
