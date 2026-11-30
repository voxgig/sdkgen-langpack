/- ProjectName SDK feature catalog.

   A feature observes and modifies the operation pipeline in two ways:

   - by WRAPPING THE TRANSPORT: `init` replaces the client's fetcher with one
     that calls the previous fetcher (the features whose model declares
     `transport: 'wrap'`, and `test`), so features compose as a middleware
     chain in add order;
   - by HANDLING A HOOK: a pipeline stage (PrePoint, PreSpec, PreRequest,
     PreResponse, PreResult, PreDone, PreUnexpected) dispatched to every active
     feature.

   Lean cannot put closures inside the struct `Value` model, so features and
   fetchers live in module-level registries and the client `Value` carries their
   indices. Timing uses the monotonic clock. Request and session ids come
   from a counter, which keeps generated suites reproducible; trace ids and
   the cache's hash key come from the platform's random source, as W3C trace
   context and the key's purpose require. -/

import VoxgigStruct
import SdkJson
import SdkUtility

open VoxgigStruct

namespace SdkFeature

/-- Transport: ctx -> url -> fetchdef -> (response, error). -/
abbrev Fetcher := Value → String → Value → SIO (Value × Option Value)

structure Feature where
  name : String
  version : String := "0.0.1"
  /-- init ctx options -/
  init : Value → Value → SIO Unit := fun _ _ => pure ()
  /-- hook stage ctx -/
  hook : String → Value → SIO Unit := fun _ _ => pure ()

initialize featureReg : IO.Ref (Array Feature) ← IO.mkRef #[]
initialize fetcherReg : IO.Ref (Array Fetcher) ← IO.mkRef #[]
initialize seqRef : IO.Ref Nat ← IO.mkRef 0

def nextSeq : SIO Nat := do seqRef.modifyGet fun n => (n + 1, n + 1)

def nowMs : SIO Float := do pure (← IO.monoMsNow).toFloat

def sleepMs (ms : Float) : SIO Unit := do
  if ms > 0.0 then IO.sleep (ms.toUInt32) else pure ()

/-- Deterministic id (no RNG: reproducible suites). -/
def genId : SIO String := do pure ("k" ++ toString (← nextSeq))

/-- Two lowercase hex digits. -/
def byteHex (b : UInt8) : String :=
  let s := String.ofList (Nat.toDigits 16 b.toNat)
  if s.length < 2 then "0" ++ s else s

/-- W3C trace context: lowercase hex from the platform's random source,
    `bytes` of it, never all zeros. -/
partial def w3cId (bytes : Nat) : IO String := do
  let bs ← IO.getRandomBytes bytes.toUSize
  let hex := String.join (bs.toList.map byteHex)
  if hex.all (· == '0') then w3cId bytes else pure hex

-- ---------------------------------------------------------------------------
-- option readers
-- ---------------------------------------------------------------------------

def optActive (opts : Value) : SIO Bool := do
  match (← SdkUtility.gp opts "active") with
  | .bool b => pure b
  | _ => pure false

def optNum (opts : Value) (k : String) (d : Float) : SIO Float := do
  match (← SdkUtility.gp opts k) with
  | .num n => pure n
  | _ => pure d

def optInt (opts : Value) (k : String) (d : Int) : SIO Int := do
  match (← SdkUtility.gp opts k) with
  | .num n => pure (fToInt n)
  | _ => pure d

def optStr (opts : Value) (k d : String) : SIO String := do
  let s ← SdkUtility.gpS opts k
  pure (if s == "" then d else s)

def optStrList (opts : Value) (k : String) (d : Array String) : SIO (Array String) := do
  match (← SdkUtility.gp opts k) with
  | .list i => do
    let its ← listItems i
    pure (its.map SdkUtility.vs)
  | _ => pure d

def optNums (opts : Value) (k : String) (d : Array Float) : SIO (Array Float) := do
  match (← SdkUtility.gp opts k) with
  | .list i => do
    let its ← listItems i
    pure (its.filterMap (fun v => match v with | .num n => some n | _ => none))
  | _ => pure d

/-- The feature's own options map (the client passes `{active, ...}`). -/
def toOptsMap (opts : Value) : SIO Value := do
  match opts with
  | .map i => pure (.map i)
  | _ => emptyMap

def upper (s : String) : String := s.toUpper
def lower (s : String) : String := s.toLower

/-- Case-insensitive header lookup. -/
def headerCI (headers : Value) (name : String) : SIO Value := do
  match headers with
  | .map i => do
    let want := lower name
    for k in (← keysof (.map i)) do
      if lower k == want then return (← SdkUtility.gp (.map i) k)
    pure .noval
  | _ => pure .noval

-- ---------------------------------------------------------------------------
-- URLs
-- ---------------------------------------------------------------------------

def isSchemeChar (c : Char) : Bool := c.isAlphanum || c == '+' || c == '.' || c == '-'

/-- The scheme and authority of an absolute URL, as written; "" for any
    other text. -/
def originOf (s : String) : String :=
  let cs := s.toList
  let scheme := cs.takeWhile isSchemeChar
  match scheme, cs.drop scheme.length with
  | c :: _, ':' :: '/' :: '/' :: after =>
    if c.isAlpha then
      String.ofList scheme ++ "://" ++
        String.ofList (after.takeWhile (fun ch => ch != '/' && ch != '?' && ch != '#'))
    else ""
  | _, _ => ""

def urlOrigin (s : String) : String := (originOf s).toLower

def hasScheme (s : String) : Bool :=
  let cs := s.toList
  let scheme := cs.takeWhile isSchemeChar
  match scheme, cs.drop scheme.length with
  | c :: _, ':' :: _ => c.isAlpha
  | _, _ => false

/-- An absolute URL on another origin than `base`. -/
def linkForeign (link base : String) : Bool :=
  let o := urlOrigin link
  o != "" && o != urlOrigin base

def splitQuery (s : String) : String × Option String :=
  match s.splitOn "?" with
  | p :: q :: more => (p, some ("?".intercalate (q :: more)))
  | p :: [] => (p, none)
  | [] => ("", none)

def beforeHash (s : String) : String := String.ofList (s.toList.takeWhile (· != '#'))

def dropLastSegment (out : List Char) : List Char :=
  ((out.reverse.dropWhile (· != '/')).drop 1).reverse

/-- RFC 3986 section 5.2.4. -/
partial def removeDotsL (out : List Char) : List Char → List Char
  | [] => out
  | inp =>
    if inp.take 3 == ['.', '.', '/'] then removeDotsL out (inp.drop 3)
    else if inp.take 2 == ['.', '/'] then removeDotsL out (inp.drop 2)
    else if inp.take 3 == ['/', '.', '/'] then removeDotsL out (inp.drop 2)
    else if inp == ['/', '.'] then removeDotsL out ['/']
    else if inp.take 4 == ['/', '.', '.', '/'] then removeDotsL (dropLastSegment out) (inp.drop 3)
    else if inp == ['/', '.', '.'] then removeDotsL (dropLastSegment out) ['/']
    else if inp == ['.'] || inp == ['.', '.'] then out
    else
      let (lead, r) := if inp.head? == some '/' then (['/'], inp.drop 1) else ([], inp)
      let seg := r.takeWhile (· != '/')
      removeDotsL (out ++ lead ++ seg) (r.drop seg.length)

def removeDots (s : String) : String := String.ofList (removeDotsL [] s.toList)

/-- RFC 3986 reference resolution of `link` against `url`, the request that
    returned it. A link on that URL's origin comes back as its path and
    query; an absolute link is left as written. -/
def resolveLink (link url : String) : String := Id.run do
  if url == "" || hasScheme link then return link
  let base := if originOf url == "" then
      "http://placeholder.invalid" ++ (if url.startsWith "/" then "" else "/") ++ url
    else url
  let origin := originOf base
  let scheme := String.ofList (base.toList.takeWhile (· != ':'))
  let (bpath, bquery) := splitQuery (beforeHash (String.ofList (base.toList.drop origin.length)))
  let ref := beforeHash link
  let (rpath, rquery) := splitQuery ref
  let q (x : Option String) : String := match x with | some v => "?" ++ v | none => ""
  let merged := if bpath == "" then "/" ++ rpath
    else String.ofList (bpath.toList.reverse.dropWhile (· != '/')).reverse ++ rpath
  let full :=
    if ref.startsWith "//" then scheme ++ ":" ++ ref
    else if rpath == "" then origin ++ bpath ++ q (if rquery.isSome then rquery else bquery)
    else if rpath.startsWith "/" then origin ++ removeDots rpath ++ q rquery
    else origin ++ removeDots merged ++ q rquery
  let (fpath, fquery) := splitQuery (String.ofList (full.toList.drop (originOf full).length))
  if urlOrigin full == urlOrigin base then
    return (if fpath == "" then "/" else fpath) ++ q fquery
  return full

-- ---------------------------------------------------------------------------
-- client wiring: fetcher chain + tracking buckets
-- ---------------------------------------------------------------------------

def registerFetcher (f : Fetcher) : SIO Nat := do
  fetcherReg.modifyGet fun a => (a.size, a.push f)

def getFetcher (client : Value) : SIO Fetcher := do
  match (← SdkUtility.gp client "fetcher") with
  | .num n => do
    let reg ← fetcherReg.get
    pure (reg[fToInt n |>.toNat]!)
  | _ => pure (fun _ _ _ => do pure (.noval, none))

def setFetcher (client : Value) (f : Fetcher) : SIO Unit := do
  let id ← registerFetcher f
  SdkUtility.sp client "fetcher" (.num id.toFloat)

/-- The base of the chain, beneath every feature that wraps it: what a
    request a feature makes itself is sent through. -/
def setBaseFetcher (client : Value) (f : Fetcher) : SIO Unit := do
  let id ← registerFetcher f
  SdkUtility.sp client "basefetcher" (.num id.toFloat)

def getBaseFetcher (client : Value) : SIO Fetcher := do
  match (← SdkUtility.gp client "basefetcher") with
  | .num n => do
    let reg ← fetcherReg.get
    pure (reg[fToInt n |>.toNat]!)
  | _ => getFetcher client

/-- The client of a ctx. -/
def clientOf (ctx : Value) : SIO Value := do SdkUtility.gp ctx "client"

/-- A named metrics bucket on the client's `track` map. -/
def trackBucket (client : Value) (name : String) (mk : SIO Value) : SIO Value := do
  let track ← SdkUtility.gpMap client "track"
  match (← SdkUtility.gp track name) with
  | .map i => pure (.map i)
  | _ => do
    let b ← mk
    SdkUtility.sp track name b
    pure b

def bumpNum (bucket : Value) (k : String) (n : Float) : SIO Unit := do
  let cur ← SdkUtility.gp bucket k
  let v := (match cur with | .num x => x | _ => 0.0) + n
  SdkUtility.sp bucket k (.num v)

def trackCtx (ctx : Value) (name : String) (mk : SIO Value) : SIO Value := do
  trackBucket (← clientOf ctx) name mk

-- ---------------------------------------------------------------------------
-- feature registry / dispatch
-- ---------------------------------------------------------------------------

def registerFeature (f : Feature) : SIO Nat := do
  featureReg.modifyGet fun a => (a.size, a.push f)

def clientFeatures (client : Value) : SIO (Array (Nat × Feature)) := do
  let reg ← featureReg.get
  let mut out : Array (Nat × Feature) := #[]
  match (← SdkUtility.gp client "features") with
  | .list i =>
    for fv in (← listItems i) do
      match fv with
      | .num n => do
        let idx := fToInt n |>.toNat
        if h : idx < reg.size then out := out.push (idx, reg[idx])
      | _ => pure ()
  | _ => pure ()
  pure out

/-- Is the named feature active on this client? -/
def isActive (client : Value) (name : String) : SIO Bool := do
  let fo ← SdkUtility.gp (← SdkUtility.gp client "featureopts") name
  optActive fo

/-- Dispatch a pipeline stage to every active feature. -/
def dispatch (client : Value) (stage : String) (ctx : Value) : SIO Unit := do
  for (_, f) in (← clientFeatures client) do
    if (← isActive client f.name) then
      f.hook stage ctx

end SdkFeature
