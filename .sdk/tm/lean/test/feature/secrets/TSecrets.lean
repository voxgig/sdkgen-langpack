/- ProjectName SDK secrets feature test (`lake exe secrets`).

   Behavioural tests for the secrets feature over the vendored @voxgig/sekreto
   port. The contract under test: the credential OPTION keeps its exact old
   meaning and always wins, because SecretsFeature places it FIRST in the
   provider chain (a store named `options`) - explicit-beats-lookup
   falls out of sekreto's first-hit rule rather than from special-case logic.
   With the feature inactive nothing changes at all. With it active and the
   option unset, the chain supplies the credential instead.

   THE SHAPE EVERY FAIL-CLOSED CASE TAKES, and why. Each drives a LIVE client
   whose base transport is a counting stub (keyedClientWith - lean's
   spelling of the `utility: { fetcher }` seam, since a struct Value cannot
   carry a closure), so "sent" is a fact about the wire and not about a mock.
   The refusal is matched on sekreto's OWN message, so an unrelated failure
   (a missing route, a bad match) cannot stand in for it. And each case has a
   CONTROL leg: the same construction with a WORKING provider must reach the
   same transport exactly once, carrying the credential - so a zero means
   REFUSED and not UNWIRED. Delete the init gate in SecretsFeature.transport
   and the construction-failure and malformed-entry cases go RED.

   This file lives in test/feature/secrets/ on purpose: `feature add` trims it,
   with the feature source and the vendored library, for a project whose
   model does not select `secrets`. -/

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import SdkFeatures
import SdkClient
import SdkOption
import TestUtility
import SdkConfig
import Sekreto
import SecretsFeature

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
def sp := SdkUtility.sp

-- ---------------------------------------------------------------------------
-- the scheme these clients use
-- ---------------------------------------------------------------------------

/-- Options at the generator's paths, at this SDK's, pinned to a scheme
    placing a key where the client would sign. -/
def pin (opts : Value) : SIO Value := do
  let placed ← TestUtility.atPath opts
  pure ((← TestUtility.keyed placed).getD placed)

/-- Where a client of these options (at this SDK's paths) sends its
    credential: the placement, the name it goes under, a header's
    lower-cased, and the prefix a header carries. -/
def placement (pinned : Value) : SIO (String × String × String) := do
  let chosen ← TestUtility.schemeOf pinned
  let place ← if isNoval chosen then pure "header" else TestUtility.whereOf chosen
  let held ← TestUtility.atHome (← Sdk.options (← Sdk.testSdk (← emptyMap) (← clone pinned)))
  let auth ← gp held "auth"
  let (given, pfx) ← match auth with
    | .map _ => pure (← gpS auth "name", ← gpS auth "prefix")
    | _ => pure ("", "")
  -- The client's auth.name, else the scheme's declared name.
  let declared ← if isNoval chosen then pure "" else do
    let a ← gp chosen "auth"
    if SdkUtility.isMapV a then gpS a "name" else pure ""
  let name := if given != "" then given else declared
  pure (place, if name == "" then "authorization" else if place == "header" then name.toLower else name,
    if place == "header" then pfx else "")

/-- Where the API's scheme signs, each client is pinned to one placing a key:
    `pinned` is false where no scheme can be. -/
structure Scheme where
  pinned : Bool
  name : String
  kind : String
  ids : Array String
  credential : Array String
  required : Bool
  place : String
  under : String
  pfx : String

def computeScheme : SIO Scheme := do
  let pinned ← TestUtility.keyed (← emptyMap)
  let chosen ← match pinned with
    | some p => TestUtility.schemeOf p
    | none => pure .noval
  let field (k : String) : SIO String := do
    match chosen with
    | .map _ => gpS chosen k
    | _ => pure ""
  let credential ← match chosen with
    | .map _ => do
      let listed ← listItemsOf (← gp chosen "credential")
      pure (listed.filterMap fun | .str n => some n | _ => none)
    | _ => pure #[]
  let (place, under, pfx) ← placement (← match pinned with
    | some p => pure p
    | none => emptyMap)
  pure { pinned := pinned.isSome, name := ← field "name", kind := ← field "kind",
         ids := ← TestUtility.slotIds chosen, credential, required := !credential.isEmpty,
         place, under, pfx }

initialize schemeRef : IO.Ref (Option Scheme) ← IO.mkRef none

def scheme : SIO Scheme := do
  if let some s := (← schemeRef.get) then return s
  let s ← computeScheme
  schemeRef.set (some s)
  pure s

/-- The name a store finds the credential under. -/
def credKey : SIO String := do
  let id := ((← scheme).ids[0]?).getD "apikey"
  pure (String.ofList (id.toList.map fun c => if c == '.' then '_' else c.toUpper))

/-- The options given, with `value` at each option of the credential the
    project requires of the scheme these clients send that they leave unset. -/
def schemeCredential (value : String) (opts : Array (String × Value)) :
    SIO (Array (String × Value)) := do
  let s ← scheme
  if s.name == "" then TestUtility.withCredential value opts
  else
    let mut all := opts
    for n in s.credential do
      let home := TestUtility.homeOf n
      if !(all.any (·.1 == home)) then all := all.push (home, .str value)
    pure all

/-- The credential at its options, for the scheme these clients use. -/
def cred (value : Value) (second : Value := .noval) : SIO (Array (String × Value)) := do
  let ids := (← scheme).ids
  let mut out : Array (String × Value) := #[]
  for i in [0:ids.size] do
    let v := if i == 0 then value else if i == 1 then second else .noval
    if !(isNoval v) then out := out.push (ids[i]!, v)
  pure out

/-- The scheme named `name` in this SDK's config. -/
def schemeNamed (name : String) : SIO Value := do
  for s in (← TestUtility.configSchemes) do
    if (← gpS s "name") == name then return s
  pure .noval

-- ---------------------------------------------------------------------------
-- the wire
-- ---------------------------------------------------------------------------

/-- The credential a request carries at `place` under `name`. A request
    carrying it more than once reads as every copy, joined, so one still
    holding the refused credential fails. -/
def placedWith (place name url : String) (hs : Value) : SIO (Option String) := do
  let found ← TestUtility.carriesAt (url, hs) (place, name)
  pure (if found.isEmpty then none else some (", ".intercalate found.toList))

/-- The credential a request carries where the scheme places it. -/
def placedIn (url : String) (hs : Value) : SIO Value := do
  let s ← scheme
  match (← placedWith s.place s.under url hs) with
  | some v => pure (.str v)
  | none => pure .noval

/-- A transport that records every call it is handed: how many, the
    credential each carried (`none` when absent), and its URL and headers
    as they left, since a retry rewrites the same map. Answers the status in
    `status`, and `next` after the first call when set - the two statuses an
    expiry-then-success needs. -/
structure Wire where
  sent : IO.Ref Nat
  auth : IO.Ref (Array (Option String))
  headers : IO.Ref (Array SdkUtility.Frozen)
  urls : IO.Ref (Array String)
  status : IO.Ref Float
  next : IO.Ref (Option Float)

def mkWire (status : Float := 200.0) (next : Option Float := none) : SIO Wire := do
  pure { sent := ← IO.mkRef 0, auth := ← IO.mkRef #[], headers := ← IO.mkRef #[],
         urls := ← IO.mkRef #[], status := ← IO.mkRef status, next := ← IO.mkRef next }

def wireFetcher (w : Wire) : SdkFeature.Fetcher := fun _ u f => do
  w.sent.modify (· + 1)
  let a ← match (← placedIn u (← gp f "headers")) with
    | .str s => pure (some s)
    | _ => pure none
  w.auth.modify (·.push a)
  let hs ← match (← gp f "headers") with
    | .map _ => SdkUtility.freeze (← gp f "headers")
    | _ => pure (.map #[])
  w.headers.modify (·.push hs)
  w.urls.modify (·.push u)
  let st ← w.status.get
  match ← w.next.get with
  | some n => w.status.set n
  | none => pure ()
  let resp ← newMap #[("status", .num st), ("statusText", .str "OK"),
                      ("body", ← newMap #[("ok", .bool true)]), ("headers", ← emptyMap)]
  pure (resp, none)

/-- The headers each request left with, as fresh nodes. -/
def sentHeaders (w : Wire) : SIO (Array Value) := do
  (← w.headers.get).mapM SdkUtility.thaw

/-- The credential header the LAST request carried. -/
def lastAuth (w : Wire) : SIO (Option String) := do
  let all ← w.auth.get
  pure (if all.isEmpty then none else all[all.size - 1]!)

/-- What went out, for a failure message that names the leak. -/
def onwire (w : Wire) : SIO String := do
  let all ← w.auth.get
  pure (String.intercalate ", " (all.toList.map (fun a => "auth=" ++ (a.getD "<none>"))))

/-- Is `h` the credential `token` in the form prepareAuth writes it for the
    scheme these clients use: under Basic, the encoded `token:secret` pair,
    behind a header's prefix. The query and the cookie take the key as it is. -/
def credentialIs (h : Option String) (token : String) (secret : String := "") : SIO Bool := do
  let s ← scheme
  let value := if s.kind == "basic" then SdkUtility.base64Encode (token ++ ":" ++ secret) else token
  pure (h == some (if s.pfx == "" then value else s.pfx ++ " " ++ value))

/-- The value these options give the scheme's second slot. -/
def secretOf (opts : Array (String × Value)) : SIO String := do
  let some sid := (← scheme).ids[1]? | return ""
  pure (match opts.find? (·.1 == sid) with
    | some (_, .str v) => v
    | _ => "")

def hasText (hay needle : String) : Bool :=
  (hay.splitOn needle).length > 1

-- ---------------------------------------------------------------------------
-- clients
-- ---------------------------------------------------------------------------

/-- A LIVE client over `base`, with the given options pinned. -/
def keyedClientWith (opts : Value) (base : SdkFeature.Fetcher) : SIO Value := do
  SdkRuntime.mkClientWith (← TestUtility.withRequired (← pin opts)) SdkConfig.configJson base

/-- A LIVE client over curl, with the given options pinned. -/
def keyedClient (opts : Value) : SIO Value := do
  SdkRuntime.mkClientV (← TestUtility.withRequired (← pin opts)) SdkConfig.configJson

/-- A LIVE client over `w`, with the given options. -/
def liveClient (w : Wire) (opts : Value) : SIO Value :=
  keyedClientWith opts (wireFetcher w)

/-- Options: the given entries, each at the dotted path its pair names, plus
    `feature.secrets` from `secrets` (an active feature block, or `.noval`
    for none). -/
def optsWith (top : Array (String × Value)) (secrets : Value := .noval) : SIO Value := do
  let o ← TestUtility.nested top
  match secrets with
  | .map _ =>
    let fmap ← newMap #[("secrets", secrets)]
    sp o "feature" fmap
  | _ => pure ()
  pure o

/-- An active secrets block over `providers`, plus extra keys. -/
def secretsOpts (providers : Array Value) (extra : Array (String × Value) := #[])
    : SIO Value := do
  let o ← newMap #[("active", .bool true), ("providers", ← newList providers)]
  for (k, v) in extra do sp o k v
  pure o

/-- A `memory` provider spec holding `values`. -/
def memoryOf (values : Array (String × Value)) (name : String := "vault") : SIO Value := do
  newMap #[("kind", .str "memory"), ("name", .str name), ("values", ← newMap values)]

/-- The first entity with a `list` op whose points carry no path parameter,
    one of them needing no action: a subject the pipeline can drive with an
    empty match. -/
def findListEntity : SIO (Option String) := do
  let config ← SdkJson.jsonRead SdkConfig.configJson
  let ents ← gp config "entity"
  for name in (← keysof ents) do
    let e ← gp ents name
    match (← gp (← gp e "op") "list") with
    | .map _ =>
      let mut plain := true
      let mut reached := false
      match (← gp (← gp (← gp e "op") "list") "points") with
      | .list i =>
        for pt in (← listItems i) do
          if !(← TestUtility.plainPoint pt) then plain := false
          if SdkUtility.isNov (← gp (← gp pt "select") "$action") then reached := true
      | _ => reached := true
      if plain && reached then return some name
    | _ => pure ()
  return none

/-- List with maps of its own: the runtime records a failure on the caller's
    options map, so a reused map filters every later list by `err`. -/
def listAll (c : Value) (ent : String) : SIO Value := do
  SdkRuntime.opList c ent (← emptyMap) (← emptyMap)

/-- Run a list op; the error MESSAGE when it refused, `none` when it went. -/
def attempt (client : Value) (ent : String) : SIO (Option String) := do
  try
    let _ ← listAll client ent
    pure none
  catch e => pure (some (toString e))

/-- The feature's observable bucket. -/
def bucket (client : Value) : SIO Value := do
  gp (← gp client "track") "secrets"

def refreshes (client : Value) : SIO Float := do
  match (← gp (← bucket client) "refreshes") with
  | .num n => pure n
  | _ => pure 0.0

-- A scratch directory for the `file` provider cases, under .lake so a
-- `make clean` removes it.
def SCRATCH : String := ".lake/tsecrets"

def writeSecret (key value : String) : IO Unit := do
  IO.FS.createDirAll SCRATCH
  IO.FS.writeFile (SCRATCH ++ "/" ++ key) value

def dropSecret (key : String) : IO Unit := do
  let p : System.FilePath := SCRATCH ++ "/" ++ key
  if ← p.pathExists then
    if ← p.isDir then IO.FS.removeDirAll p else IO.FS.removeFile p

-- ---------------------------------------------------------------------------
-- the token endpoint
-- ---------------------------------------------------------------------------

/-- A token endpoint the base transport answers itself: what each refresh
    sent, and what the endpoint answers. -/
structure Endpoint where
  refreshed : IO.Ref (Array (String × String × String))
  fetchdefs : IO.Ref (Array SdkUtility.Frozen)
  seq : IO.Ref Nat
  status : IO.Ref Nat
  -- When set, the token URL answers this status and Location instead.
  redirect : IO.Ref (Option (Float × String))
  -- The `expires_in` each token is refreshed with, the refreshes that succeed
  -- before the endpoint answers 500, and what each token starts with.
  expires : IO.Ref (Option Float)
  okFor : IO.Ref (Option Nat)
  tokenPrefix : IO.Ref String
  -- What the nth answer holds beside the token.
  beside : IO.Ref (Nat → List (String × String))

def mkEndpoint : SIO Endpoint := do
  pure { refreshed := ← IO.mkRef #[], fetchdefs := ← IO.mkRef #[], seq := ← IO.mkRef 0,
         status := ← IO.mkRef 200, redirect := ← IO.mkRef none,
         expires := ← IO.mkRef none, okFor := ← IO.mkRef none, tokenPrefix := ← IO.mkRef "AT",
         beside := ← IO.mkRef fun _ => [] }

def resetEndpoint (ep : Endpoint) : SIO Unit := do
  ep.refreshed.set #[]
  ep.fetchdefs.set #[]
  ep.seq.set 0
  ep.status.set 200
  ep.redirect.set none
  ep.expires.set none
  ep.okFor.set none
  ep.tokenPrefix.set "AT"
  ep.beside.set fun _ => []

/-- What each refresh sent, as fresh nodes: the operation's scope
    released the ones the transport was handed. -/
def sentFetchdefs (ep : Endpoint) : SIO (Array Value) := do
  (← ep.fetchdefs.get).mapM SdkUtility.thaw

def endpointFetcher (ep : Endpoint) : SdkFeature.Fetcher := fun _ u f => do
  let shown ← jsonify (← gp f "body") (← newMap #[("indent", .num 0.0)])
  ep.refreshed.modify (·.push ((← gpS f "method"), u, shown))
  ep.fetchdefs.modify (·.push (← SdkUtility.freeze f))
  if let some (st, loc) := (← ep.redirect.get) then
    if u.endsWith "/auth/token" then
      let resp ← newMap #[("status", .num st), ("statusText", .str "Moved"),
                          ("body", ← emptyMap), ("headers", ← newMap #[("Location", .str loc)])]
      return (resp, none)
  if let some ok := (← ep.okFor.get) then
    if ok <= (← ep.seq.get) then
      let resp ← newMap #[("status", .num 500.0), ("statusText", .str "Error"),
                          ("body", ← emptyMap), ("headers", ← emptyMap)]
      return (resp, none)
  let n ← ep.seq.modifyGet (fun n => (n + 1, n + 1))
  let body ← newMap #[("access_token", .str ((← ep.tokenPrefix.get) ++ toString n))]
  if let some e := (← ep.expires.get) then sp body "expires_in" (.num e)
  for (name, value) in (← ep.beside.get) n do sp body name (.str value)
  let resp ← newMap #[("status", .num (← ep.status.get).toFloat), ("statusText", .str "OK"),
                      ("body", body), ("headers", ← emptyMap)]
  pure (resp, none)

/-- A LIVE client whose base transport answers refreshes at this path and
    hands every other request to `w`. -/
def endpointClientAt (path : String) (ep : Endpoint) (w : Wire) (opts : Value) : SIO Value :=
  keyedClientWith opts (fun c u f => do
    if hasText u ("/" ++ path) then endpointFetcher ep c u f else wireFetcher w c u f)

def endpointClient : Endpoint → Wire → Value → SIO Value := endpointClientAt "auth/token"

/-- The path a stub answers refreshes at: the declared exchange's own, else
    the default. -/
def tokenPathOf (url : Option String) : String :=
  match url with
  | some u =>
    if u == "" then "auth/token" else
    let rest := ((u.splitOn "://").drop 1).headD u
    let path := "/".intercalate ((rest.splitOn "/").drop 1)
    let path := ((path.splitOn "?").headD path).splitOn "#" |>.headD path
    String.ofList (path.toList.dropWhile (· == '/'))
  | none => "auth/token"

/-- The first exchange a scheme of the set declares. -/
def exchangeOf (set : Value) : SIO Value := do
  for s in (← TestUtility.setSchemesOf set) do
    let x ← gp s "exchange"
    if SdkUtility.isMapV x then return x
  pure .noval

-- ---------------------------------------------------------------------------
-- the cases
-- ---------------------------------------------------------------------------

/-- With the feature active the auth step leaves no mark, since the
    credential is placed later, at the transport: a refusal reads as the
    server sent it. -/
def bareCases (ent : String) : SIO Unit := do
  let marker := "request: 401: "
  let bare (err : Option String) : Bool :=
    match err with
    | some t =>
      let parts := t.splitOn marker
      1 < parts.length && !((parts.getLastD "").contains ':')
    | none => false

  let w ← mkWire 401.0
  let chain ← memoryOf #[(← credKey, .str "BAREKEY01")]
  let err ← attempt (← liveClient w (← optsWith #[] (← secretsOpts #[chain]))) ent
  let resolved := bare err && (← credentialIs (← lastAuth w) "BAREKEY01")
  check resolved s!"bare: a 401 with a credential the chain resolved reads as sent ({err})"

  let ep ← mkEndpoint
  let w ← mkWire 401.0
  let x ← newMap #[("active", .bool true)]
  let err ← attempt (← endpointClient ep w (← optsWith #[("base", .str "http://api.test")]
    (← secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
      #[("name", .str "refresh_token"), ("exchange", x)]))) ent
  let refreshed := bare err && (← ep.refreshed.get).size == 2 && (← w.sent.get) == 2 &&
    (← credentialIs (← lastAuth w) "AT2")
  check refreshed s!"bare: a 401 after a refresh reads as sent ({err})"

  let w ← mkWire 401.0
  let err ← attempt (← liveClient w (← optsWith #[] (← secretsOpts #[← memoryOf #[] "empty"]))) ent
  let nothing := bare err && (← lastAuth w).isNone
  check nothing s!"bare: a 401 with nothing resolved reads as sent ({err})"

  let count (ok : Bool) : Nat := if ok then 1 else 0
  IO.println (s!"secrets: 401 bare with a resolved credential: {count resolved}, " ++
    s!"after a refresh: {count refreshed}, with none: {count nothing}")

/-- A client holding the credential in each of the ways it can: as its option
    with the feature off, or with the feature on and a chain that resolves
    nothing, the key, or a refresh token that gets one. -/
def ownClient (ep : Endpoint) (w : Wire) (state : String) (extra : Array (String × Value)) :
    SIO Value := do
  let key ← credKey
  let held ← if state == "option" then cred (.str "HELDKEY01") (.str "PASS01") else pure #[]
  let values : Array (String × Value) := if state == "key" then #[(key, .str "HELDKEY01")]
    else if state == "token" then #[("REFRESH_TOKEN", .str "REFRESH01")] else #[]
  let secrets ← secretsOpts #[← memoryOf values]
  if state == "option" then sp secrets "active" (.bool false)
  if state == "token" then
    sp secrets "name" (.str "refresh_token")
    sp secrets "exchange" (← newMap #[("active", .bool true)])
  endpointClient ep w (← optsWith (#[("base", .str "http://own.test/api")] ++ extra ++ held) secrets)

/-- What each request carried under a name. -/
def wireValues (w : Wire) (under : TestUtility.At) : SIO (Array (Array String)) := do
  ((← w.urls.get).zip (← sentHeaders w)).mapM (TestUtility.carriesAt · under)

/-- A value that a call passes under the credential's name, in its control's
    headers, as a header or cookie argument, or in its path's own query, is
    kept. Counts the requests, and those that kept it. -/
def callOwnCases (under : TestUtility.At) (states : Array String) : SIO (Nat × Nat) := do
  let own : Array (String × Value) := #[(under.2, .str "OWN01")]
  let mut asked := 0
  let mut kept := 0
  for state in states do
    for way in (← TestUtility.ways under "OWN01") do
      let ep ← mkEndpoint
      let w ← mkWire 401.0
      let client ← ownClient ep w state #[]
      if under.1 == "query" then
        discard <| TestUtility.operate client (path := "own?" ++ under.2 ++ "=OWN01")
        discard <| TestUtility.operate client (given := #[("key", .str "OWN01")])
          (path := "own?" ++ under.2 ++ "={key}")
      else
        discard <| TestUtility.operate client #[way]
        discard <| TestUtility.operate client #[] (some under) own
      let refreshed := (← ep.refreshed.get).size
      let sent ← wireValues w under
      check (refreshed == 0 && sent.size == 2 && sent.all (· == #["OWN01"]))
        (s!"own: what a call passes goes out as passed, and its refusal refreshes nothing: {state}, " ++
          s!"{under.2} ({refreshed} refreshed, sent {sent})")
      asked := asked + sent.size
      kept := kept + (sent.filter (· == #["OWN01"])).size
  pure (asked, kept)

/-- A value of the client's options under the credential's name gives way to a
    credential the client holds, as an argument sent as a query parameter
    does, and to nothing else. Counts those sent, and those replaced. -/
def clientOwnCases (under : TestUtility.At) (states : Array String) : SIO (Nat × Nat) := do
  let argued : Array (String × Value) := #[(under.2, .str "OWN01")]
  let options := (← TestUtility.ways under "OWN01").map fun way => (#[way], (#[] : Array (String × Value)))
  let settings := if under.1 == "query" then options.push (#[], argued) else options
  let mut sent := 0
  let mut replaced := 0
  for on in #[true, false] do
    for state in states do
      for (extra, given) in settings do
        let ep ← mkEndpoint
        let w ← mkWire 401.0
        let client ← ownClient ep w state (extra ++ (if on then #[] else #[TestUtility.authOff]))
        discard <| TestUtility.operate client #[] (some under) given
        let refreshed := (← ep.refreshed.get).size
        let values ← wireValues w under
        let masked ← TestUtility.registered client "OWN01"
        let holds := on && state != "empty"
        let again := holds && state == "token"
        let mut right := refreshed == (if again then 2 else 0) &&
          values.size == (if again then 2 else 1) && (given.isEmpty || masked != holds)
        for i in [0:values.size] do
          let got := values[i]!
          let token := if again then s!"AT{i + 1}" else "HELDKEY01"
          let mine ← if holds then credentialIs got[0]? token (if state == "option" then "PASS01" else "")
            else pure (got == #["OWN01"])
          right := right && got.size == 1 && mine
        check right
          (s!"own: what the client sets gives way to a credential the client holds, and to nothing else: " ++
            s!"{if on then "on" else "off"}, {state}, {if given.isEmpty then "an option" else "an argument"} " ++
            s!"({refreshed} refreshed, sent {values})")
        if holds then replaced := replaced + values.size else sent := sent + values.size
  pure (sent, replaced)

/-- With the chain asked on every request, what the client sets goes out once
    the chain stops answering. -/
def revokedCase (under : TestUtility.At) : SIO Unit := do
  let key ← credKey
  for way in (← TestUtility.ways under "OWN01") do
    writeSecret key "REVOCABLE01"
    let disk ← newMap #[("kind", .str "file"), ("name", .str "disk"), ("dir", .str SCRATCH)]
    let w ← mkWire
    let client ← liveClient w (← optsWith #[("base", .str "http://own.test/api"), way]
      (← secretsOpts #[disk] #[("cache", .bool false)]))
    discard <| TestUtility.operate client #[] (some under)
    dropSecret key
    for _ in [0:2] do discard <| TestUtility.operate client #[] (some under)
    let values ← wireValues w under
    let masked ← TestUtility.registered client "OWN01"
    let held := (values[0]?).bind fun got => got[0]?
    check (masked && values.map (·.size) == #[1, 1, 1] && (← credentialIs held "REVOCABLE01") &&
        values.extract 1 3 == #[#["OWN01"], #["OWN01"]])
      s!"own: what the client sets goes out where an uncached chain stops answering ({values})"

def ownCases : SIO Unit := do
  let s ← scheme
  let under : TestUtility.At := (s.place, s.under)
  let states := #["option", "empty", "key", "token"]
  let (asked, kept) ← callOwnCases under states
  let (sent, replaced) ← clientOwnCases under states
  revokedCase under
  IO.println s!"secrets: the call's own {under.1} kept on {kept} of {asked} request(s)"
  IO.println s!"secrets: the client's {under.1} sent on {sent} request(s), replaced on {replaced}"

/-- The refresh goes through the base transport: its fetch definition, the
    GET-only guard, and the redirects it follows. A definition of its own, as
    `run` is near the compiler's heartbeat limit. -/
def exchangeTransportCases (ent : String) : SIO Unit := do
  let ep ← mkEndpoint
  let base := "http://api.test"
  let xsecrets (extra : Array (String × Value)) : SIO Value := do
    let x ← newMap #[("active", .bool true)]
    for (k, v) in extra do sp x k v
    secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
      #[("name", .str "refresh_token"), ("exchange", x)]

  (do
    let w ← mkWire
    let c ← endpointClient ep w (← optsWith #[("base", .str base)] (← xsecrets #[]))
    let err ← attempt c ent
    let fds ← sentFetchdefs ep
    let f := fds.getD 0 .noval
    check (err.isNone && fds.size == 1 && (← gpS f "redirect") == "manual" &&
        (← gp f "timeout") == .num 30000.0 &&
        (← gpS (← gp f "headers") "content-type") == "application/json")
      "exchange: the refresh goes through the base transport, bounded at 30 seconds, following no redirect")

  (do
    SdkUtility.getOnlyOverride.set (some "TRUE")
    let c ← keyedClient (← optsWith #[("base", .str base)] (← xsecrets #[]))
    let err ← attempt c ent
    SdkUtility.getOnlyOverride.set none
    check (match err with
        | some m => hasText m "[GET-ONLY GUARD] blocked POST /auth/token"
        | none => false)
      s!"exchange: a GET-only run refuses the refresh with the guard's own error ({err})")

  -- A redirect is followed only under exchange.redirect 'same-origin', only
  -- for a 307 or 308, only on the exchange's origin, and five hops at most.
  let redirected (st : Float) (loc : String) (opt : Bool)
      : SIO (Option String × Array String × Option String) := do
    resetEndpoint ep
    ep.redirect.set (some (st, loc))
    let w ← mkWire
    let extra := if opt then #[("redirect", Value.str "same-origin")] else #[]
    let c ← endpointClient ep w (← optsWith #[("base", .str base)] (← xsecrets extra))
    let err ← attempt c ent
    pure (err, (← ep.refreshed.get).map (·.2.1), ← lastAuth w)
  let failed (r : Option String × Array String × Option String) (st : String) (n : Nat) : Bool :=
    r.2.1.size == n && (match r.1 with
      | some m => hasText m ("token exchange failed: " ++ st)
      | none => false)

  let away := "http://elsewhere.test/auth/token"
  let mut refused := 0
  let mut followed := 0
  for (st, sts, loc) in [(307.0, "307", away), (308.0, "308", away), (302.0, "302", away),
      (307.0, "307", "/auth/token2")] do
    let r ← redirected st loc false
    followed := followed + (r.2.1.size - 1)
    if failed r sts 1 then refused := refused + 1
    else fail s!"exchange: a {sts} to {loc} is a failed refresh by default ({r.1}, {r.2.1})"
  check (refused == 4 && followed == 0)
    s!"exchange: a redirect answering the exchange is a failed refresh, and nothing follows it ({refused}, {followed})"
  IO.println s!"secrets: exchange refused {refused} redirect(s), {followed} followed"

  -- Each case: the Location, and the URL the exchange is asked again at, or
  -- `none` where the redirect is refused.
  let cases : List (Float × String × String × Option String) := [
    (307.0, "307", "/auth/token2", some (base ++ "/auth/token2")),
    (308.0, "308", "token2", some (base ++ "/auth/token2")),
    -- A Location of a query alone keeps the path that answered.
    (307.0, "307", "?step=2", some (base ++ "/auth/token?step=2")),
    (307.0, "307", away, none),
    -- A 302 would drop the token.
    (302.0, "302", "/auth/token2", none),
    -- A redirect to itself stops at the hop limit.
    (307.0, "307", "/auth/token", none)]
  let mut wrong : Array String := #[]
  let mut optFollowed := 0
  let mut optRefused := 0
  let mut elsewhere := 0
  for (st, sts, loc, next) in cases do
    let r ← redirected st loc true
    elsewhere := elsewhere + (r.2.1.filter (fun u => !u.startsWith base)).size
    let seen := s!"{sts} to {loc}: {r.1} {r.2.1}"
    match next with
    | some at2 =>
      if r.1.isNone && r.2.1 == #[base ++ "/auth/token", at2] && (← credentialIs r.2.2 "AT1") then
        optFollowed := optFollowed + 1
      else wrong := wrong.push seen
    | none =>
      if failed r sts (if loc == "/auth/token" then 6 else 1) then optRefused := optRefused + 1
      else wrong := wrong.push seen
  check (wrong.isEmpty && optFollowed == 3 && optRefused == 3 && elsewhere == 0)
    s!"exchange: same-origin follows a 307 or 308 on the exchange's own origin, five hops at most, and no other ({wrong})"
  IO.println s!"secrets: exchange opt-in followed {optFollowed} redirect(s) on its own origin, refused {optRefused}, {elsewhere} elsewhere"

  -- With exchange.url, the own origin is that url's, not the base's.
  let idp := "http://idp.test/auth/token"
  let idpOpts : SIO Value := do
    let x ← newMap #[("active", .bool true), ("url", .str idp), ("redirect", .str "same-origin")]
    optsWith #[("base", .str base)] (← secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
      #[("name", .str "refresh_token"), ("exchange", x)])
  resetEndpoint ep
  ep.redirect.set (some (307.0, "/auth/token2"))
  let err ← attempt (← endpointClient ep (← mkWire) (← idpOpts)) ent
  let asked := (← ep.refreshed.get).map (·.2.1)
  resetEndpoint ep
  ep.redirect.set (some (307.0, base ++ "/auth/token2"))
  let err2 ← attempt (← endpointClient ep (← mkWire) (← idpOpts)) ent
  let asked2 := (← ep.refreshed.get).map (·.2.1)
  check (err.isNone && asked == #[idp, "http://idp.test/auth/token2"] && asked2 == #[idp] &&
      (match err2 with
        | some m => hasText m ("token exchange failed: 307 from " ++ idp)
        | none => false))
    s!"exchange: with exchange.url, the own origin is that url's, not the base's ({asked}, {asked2}, {err2})"

/-- The refresh grant refreshes again when the token it holds is past its
    `expires_in`, before the request rather than on its refusal. -/
def expiryCases (ent : String) : SIO Unit := do
  let ep ← mkEndpoint
  let opts : SIO Value := do
    optsWith #[("base", .str "http://api.test")]
      (← secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
        #[("name", .str "refresh_token"), ("exchange", ← newMap #[("active", .bool true)])])

  ep.expires.set (some 3600.0)
  let lasting ← endpointClient ep (← mkWire) (← opts)
  let _ ← attempt lasting ent
  let _ ← attempt lasting ent
  check ((← ep.refreshed.get).size == 1) "expiry: a token still in its life is not refreshed again"

  resetEndpoint ep
  ep.expires.set (some 1.0)
  let w ← mkWire
  let c ← endpointClient ep w (← opts)
  let _ ← attempt c ent
  let before := (← ep.refreshed.get).size
  SdkFeature.sleepMs 1100.0
  let _ ← attempt c ent
  let b ← ep.refreshed.get
  let renewed := b.size - before
  let auths ← w.auth.get
  check (renewed == 1 && auths.size == 2 && (← credentialIs auths[1]! "AT2") &&
      b.all (fun p => hasText p.2.2 "\"refresh_token\":\"r1\""))
    s!"expiry: a token past its expires_in is renewed before it is sent ({renewed}, {← onwire w})"
  IO.println s!"secrets: refresh grant renewed {renewed} token(s) on expiry"

/-- exchange.url is the token endpoint itself, and construction refuses one
    that is not an absolute http(s) URL. -/
def urlCases (ent : String) : SIO Unit := do
  let ep ← mkEndpoint
  let url := "https://auth.example.com/auth/token"
  let opts (u : String) (extra : Array (String × Value) := #[]) : SIO Value := do
    let x ← newMap (#[("active", .bool true), ("url", .str u)] ++ extra)
    optsWith #[("base", .str "http://api.test")]
      (← secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
        #[("name", .str "refresh_token"), ("exchange", x)])
  let w ← mkWire
  let err ← attempt (← endpointClient ep w (← opts url #[("path", .str "not/here")])) ent
  let asked := (← ep.refreshed.get).map (·.2.1)
  check (err.isNone && asked == #[url] && (← w.sent.get) == 1 && (← credentialIs (← lastAuth w) "AT1"))
    s!"exchange: exchange.url is the token endpoint, and path is not read ({asked}, {err})"
  let mut refused := 0
  for bad in ["auth/token", "/auth/token", "ftp://auth.example.com/token", "https://",
      "auth.example.com/token", "http://?x"] do
    let msg ← try (do
        let _ ← endpointClient ep (← mkWire) (← opts bad)
        pure "")
      catch e => pure (toString e)
    if hasText msg "feature.secrets" && hasText msg ("url:" ++ bad) then refused := refused + 1
    else fail s!"exchange: construction refuses exchange.url {bad} ({msg})"
  check (refused == 6) s!"exchange: construction refuses a url that is not absolute http(s) ({refused})"
  IO.println s!"secrets: exchange.url refreshed {asked.size} token(s) at its endpoint, and construction refused {refused} url(s)"

/-- Where prepareAuth places a client's credential on a blank spec, read as
    the wire reads a request: at `place` under `name`. -/
def placedBy (client : Value) (place name : String) : SIO (Option String) := do
  let spec ← newMap #[("headers", ← emptyMap), ("query", ← emptyMap)]
  let ctx ← newMap #[("spec", spec), ("out", ← emptyMap), ("optable", ← gp client "optable"),
    ("cleancfg", ← gp client "cleancfg"), ("config", ← gp client "config")]
  if (← SdkUtility.prepareAuth ctx).2.isSome then return none
  let query ← gp spec "query"
  let mut pairs : Array String := #[]
  for k in (← keysof query) do
    pairs := pairs.push (k ++ "=" ++ (← gpS query k))
  placedWith place name ("/?" ++ String.intercalate "&" pairs.toList) (← gp spec "headers")

/-- A token refreshed on a refusal is placed as prepareAuth places the
    credential: under auth.name, as the Basic pair with the secret, behind
    the prefix. -/
def placementCases (ent : String) : SIO Unit := do
  let ep ← mkEndpoint
  let base := "http://api.test"
  let refreshOpts (top : Array (String × Value)) : SIO Value := do
    optsWith (#[("base", .str base)] ++ top)
      (← secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
        #[("name", .str "refresh_token"), ("exchange", ← newMap #[("active", .bool true)])])
  let w ← mkWire 401.0 (some 200.0)
  let _ ← attempt (← endpointClient ep w (← refreshOpts (← cred .noval (.str "PASS01")))) ent
  let auths ← w.auth.get
  check (auths.size == 2 && (← credentialIs auths[0]! "AT1" "PASS01") &&
      (← credentialIs auths[1]! "AT2" "PASS01"))
    s!"exchange: a token refreshed on a refusal is placed as prepareAuth places it, the secret kept ({auths})"

  -- Whichever scheme the client chose, the re-placed token is what
  -- prepareAuth places with it as the credential.
  let s ← scheme
  let schemes ← TestUtility.configSchemes
  let primary ← match schemes[0]? with
    | some first => TestUtility.whereOf first
    | none => pure "header"
  let mut choices : Array (Option Value) := #[none]
  for o in schemes do
    let name ← gpS o "name"
    if name != "" && name != s.name && TestUtility.placingKinds.contains (← gpS o "kind") &&
        (← TestUtility.whereOf o) == primary then
      choices := choices.push (some o)
  let mut replaced := 0
  for choice in choices do
    let chosen ← match choice with
      | some o => pure o
      | none => schemeNamed s.name
    let auth ← match choice with
      | some o => newMap #[("scheme", ← gp o "name")]
      | none => emptyMap
    let keys ← TestUtility.credentialPairs (some chosen) .noval (.str "PASS01")
    resetEndpoint ep
    let rw ← mkWire 401.0 (some 200.0)
    let given ← refreshOpts (keys.push ("auth", ← clone auth))
    let _ ← attempt (← endpointClient ep rw given) ent
    let access ← TestUtility.credentialPairs (some chosen) (.str "AT2") (.str "PASS01")
    let pinned ← pin (← TestUtility.nested ((keys.push ("auth", ← clone auth)) ++ access))
    let (place, under, _) ← placement pinned
    let want ← placedBy (← Sdk.testSdk (← emptyMap) pinned) place under
    let urls ← rw.urls.get
    let sent ← sentHeaders rw
    let got ← if 1 < sent.size then placedWith place under urls[1]! sent[1]! else pure none
    let shown ← jsonify auth (← newMap #[("indent", .num 0.0)])
    check (want.isSome && want == got)
      s!"exchange: auth {shown}: the re-placed token is prepareAuth's ({got}, {want})"
    replaced := replaced + 1
  IO.println s!"secrets: re-placed {replaced} refreshed token(s) in the {s.place} as prepareAuth places one"

  -- Held by the feature, never written into the options.
  resetEndpoint ep
  ep.tokenPrefix.set "ACCESS0"
  dropSecret "REFRESH_TOKEN"
  writeSecret "REFRESH_TOKEN" "REFRESH01"
  let fileSpec ← newMap #[("kind", .str "file"), ("name", .str "disk"), ("dir", .str SCRATCH)]
  let w2 ← mkWire 401.0 (some 200.0)
  let c2 ← endpointClient ep w2 (← optsWith #[("base", .str "http://api.test")]
    (← secretsOpts #[fileSpec]
      #[("name", .str "refresh_token"), ("exchange", ← newMap #[("active", .bool true)])]))
  let _ ← attempt c2 ent
  dropSecret "REFRESH_TOKEN"
  let held ← jsonify (← gp c2 "options")
  let said := SdkUtility.vs (← SdkUtility.clean (← newMap #[("client", c2)])
    (.str "refreshed ACCESS01, then ACCESS02, with REFRESH01"))
  check ((← credentialIs (← lastAuth w2) "ACCESS02") &&
      #["REFRESH01", "ACCESS01", "ACCESS02"].all (fun v => !hasText held v && !hasText said v))
    s!"exchange: a refreshed token is held by the feature and registered, never written into the options ({said})"

/-- Under a query or cookie scheme the credential goes there, and in no header
    of its own, whether the chain resolved it or a refresh replaced it. -/
def queryCookieCases (ent : String) : SIO Unit := do
  let url ← SecretsFeature.requery "http://api.test/a?b=1&api_key=old&c=2&api_key=twice#top" "api_key"
    (some "k 1")
  check (url == "http://api.test/a?b=1&api_key=k%201&c=2#top")
    s!"secrets: the credential takes its place in the query once, beside the other pairs ({url})"
  let rest ← #["http://api.test/a?b=1&api_key=old#top", "http://api.test/a?api_key=old", "http://api.test/a?"].mapM
    (SecretsFeature.requery · "api_key" none)
  check (rest == #["http://api.test/a?b=1#top", "http://api.test/a", "http://api.test/a?"])
    s!"secrets: a value that gives way leaves the query, and the rest of the URL stays ({rest})"

  let s ← scheme
  if s.place != "query" && s.place != "cookie" then
    IO.println s!"skip: secrets in the query or a cookie (this SDK's scheme places its credential in the {s.place})"
    return
  let send (refreshes : Bool) : SIO Wire := do
    let top : Array (String × Value) := #[("base", .str "http://api.test")]
    if refreshes then
      let w ← mkWire 401.0 (some 200.0)
      let _ ← attempt (← endpointClient (← mkEndpoint) w (← optsWith top
        (← secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
          #[("name", .str "refresh_token"), ("exchange", ← newMap #[("active", .bool true)])]))) ent
      pure w
    else
      let w ← mkWire
      let _ ← attempt (← liveClient w (← optsWith top
        (← secretsOpts #[← memoryOf #[(← credKey, .str "PLACEKEY01")]]))) ent
      pure w
  let carried (w : Wire) (header : String) : SIO (Array String) := do
    (← sentHeaders w).filterMapM fun h => do
      match (← gp h header) with
      | .str v => pure (some v)
      | _ => pure none
  let queried (w : Wire) : SIO (Array (List String)) := do
    pure ((← w.urls.get).map fun u =>
      (((u.splitOn "?").getD 1 "").splitOn "&").filter (·.startsWith (s.under ++ "=")))
  let pair (v : String) := s.under ++ "=" ++ v

  if s.place == "query" then
    let wq ← send false
    check ((← queried wq) == #[[pair "PLACEKEY01"]] && (← carried wq s.under).isEmpty)
      s!"secrets: a resolved key goes in the query where the scheme places it there ({← wq.urls.get})"
    let wq ← send true
    check ((← queried wq) == #[[pair "AT1"], [pair "AT2"]] && (← carried wq s.under).isEmpty)
      s!"exchange: a token refreshed on a refusal replaces the one in the query ({← wq.urls.get})"
  else
    let wc ← send false
    check ((← carried wc "cookie") == #[pair "PLACEKEY01"] && (← carried wc s.under).isEmpty)
      s!"secrets: a resolved key goes in the cookie where the scheme places it there ({← carried wc "cookie"})"
    let wc ← send true
    check ((← carried wc "cookie") == #[pair "AT1", pair "AT2"] && (← carried wc s.under).isEmpty)
      s!"exchange: a token refreshed on a refusal replaces the one in the cookie ({← carried wc "cookie"})"

/-- An explicit client id and secret refresh with the exchange their set
    declares, in place of the chain's. -/
def grantPairCase (ent : String) (ep : Endpoint) (base : String) (clients : SIO Value)
    (grantOpts : Array Value → Array (String × Value) → SIO Value)
    (granted : String → String → SIO Bool) : SIO Unit := do
  resetEndpoint ep
  let w ← mkWire
  let given : Array (String × Value) :=
    #[("client.id", .str "EXPLICITID01"), ("client.secret", .str "EXPLICITSECRET01")]
  -- The pair can meet a set whose scheme declares its own exchange: the
  -- refresh goes there.
  let exchange ← exchangeOf (← TestUtility.setOf
    (← TestUtility.atPath (← TestUtility.nested (#[("base", .str base)] ++ given))))
  let declared (k : String) : SIO (Option String) := do
    match (← if SdkUtility.isMapV exchange then gp exchange k else pure .noval) with
    | .str t => pure (some t)
    | _ => pure none
  let url ← declared "url"
  let scope ← declared "scope"
  let err ← attempt (← endpointClientAt (tokenPathOf url) ep w (← grantOpts #[← clients] given)) ent
  let form ← granted ("grant_type=client_credentials" ++ (match scope with
      | some sc => "&scope=" ++ SecretsFeature.formPart sc
      | none => ""))
    (SdkUtility.base64Encode "EXPLICITID01:EXPLICITSECRET01")
  let urls := (← ep.refreshed.get).map (·.2.1)
  check (err.isNone && urls.size == 1 && form && (match url with
      | some u => urls == #[u]
      | none => true))
    s!"grant: an explicit client id and secret win over the chain ({err}, {urls})"

/-- The OAuth client credentials grant: a form body with Basic client
    authentication, refreshed again on a refusal and on expiry, refused under
    GET-only, and nothing of the client's credentials carried out. -/
def grantCases (ent : String) : SIO Unit := do
  let ep ← mkEndpoint
  let base := "http://grant.test/api"
  let clientid := "CLIENT01"
  -- Each half is form-encoded before the pair is joined: the colon, the
  -- slash and the space must not reach the Basic value as they are.
  let clientsecret := "S3CR:ET/01 x"
  let pair := SdkUtility.base64Encode "CLIENT01:S3CR%3AET%2F01+x"
  let grantBody := "grant_type=client_credentials"
  let refreshed ← IO.mkRef 0
  let onRefusal ← IO.mkRef 0
  let onExpiry ← IO.mkRef 0
  let getonly ← IO.mkRef 0
  let leaks ← IO.mkRef 0
  let clients : SIO Value :=
    memoryOf #[("CLIENT_ID", .str clientid), ("CLIENT_SECRET", .str clientsecret)]
  let grantOpts (providers : Array Value) (top : Array (String × Value) := #[]) : SIO Value := do
    let x ← newMap #[("active", .bool true), ("grant", .str "client_credentials")]
    optsWith (#[("base", .str base)] ++ top) (← secretsOpts providers #[("exchange", x)])
  -- Every refresh was the grant: this form body, and the client's own
  -- Basic credentials.
  let granted (body : String) (basic : String := pair) : SIO Bool := do
    let fds ← sentFetchdefs ep
    let mut good := true
    for f in fds do
      let h ← gp f "headers"
      good := good && (← gpS f "method") == "POST" &&
        (← gpS h "content-type") == "application/x-www-form-urlencoded" &&
        (← gpS h "authorization") == "Basic " ++ basic &&
        (← gp f "body") == .str body && (← gpS f "redirect") == "manual"
    refreshed.modify (· + fds.size)
    pure good

  (do
    resetEndpoint ep
    let w ← mkWire
    let err ← attempt (← endpointClient ep w
      (← grantOpts #[← clients] #[("client.scope", .str "payments:read accounts")])) ent
    let form ← granted (grantBody ++ "&scope=payments%3Aread+accounts")
    check (err.isNone && (← sentFetchdefs ep).size == 1 && form && (← w.sent.get) == 1 &&
        (← credentialIs (← lastAuth w) "AT1"))
      s!"grant: the refresh posts a form body with Basic client authentication, and the request carries the token ({err})")

  (do
    resetEndpoint ep
    ep.expires.set (some 3600.0)
    let w ← mkWire
    let c ← endpointClient ep w (← grantOpts #[← clients])
    let _ ← attempt c ent
    let _ ← attempt c ent
    let form ← granted grantBody
    check ((← sentFetchdefs ep).size == 1 && form && (← w.sent.get) == 2 &&
        (← credentialIs (← lastAuth w) "AT1"))
      "grant: without a scope the body is the grant alone, and a token with a life serves the next request")

  grantPairCase ent ep base clients (fun ps top => grantOpts ps top) (fun body k => granted body k)

  (do
    resetEndpoint ep
    let w ← mkWire 401.0 (some 200.0)
    let err ← attempt (← endpointClient ep w (← grantOpts #[← clients])) ent
    let form ← granted grantBody
    let auths ← w.auth.get
    let renewed := err.isNone && (← sentFetchdefs ep).size == 2 && form && auths.size == 2 &&
      (← credentialIs auths[1]! "AT2")
    if renewed then onRefusal.modify (· + 1)
    check renewed s!"grant: a 401 refreshes the token with the grant and retries the request ({err})")

  (do
    resetEndpoint ep
    ep.expires.set (some 1.0)
    let w ← mkWire
    let c ← endpointClient ep w (← grantOpts #[← clients])
    let _ ← attempt c ent
    SdkFeature.sleepMs 1100.0
    let _ ← attempt c ent
    let form ← granted grantBody
    let auths ← w.auth.get
    let renewed := (← sentFetchdefs ep).size == 2 && form && auths.size == 2 &&
      (← credentialIs auths[1]! "AT2")
    if renewed then onExpiry.modify (· + 1)
    check renewed s!"grant: a token past its expires_in is renewed before it is sent ({← onwire w})")

  (do
    resetEndpoint ep
    let w ← mkWire
    let err ← attempt (← endpointClient ep w
      (← grantOpts #[← memoryOf #[("CLIENT_ID", .str clientid)]])) ent
    check ((← w.sent.get) == 0 && (← sentFetchdefs ep).size == 0 &&
        (match err with
          | some m => hasText m "no client credentials: the provider chain has no 'client.secret'"
          | none => false))
      s!"grant: no client credentials anywhere is an error, not an unauthenticated call ({err})")

  (do
    SdkUtility.getOnlyOverride.set (some "TRUE")
    let c ← keyedClient (← grantOpts #[← clients])
    let err ← attempt c ent
    SdkUtility.getOnlyOverride.set none
    let refused := match err with
      | some m => hasText m "[GET-ONLY GUARD] blocked POST /api/auth/token"
      | none => false
    if refused then getonly.modify (· + 1)
    check refused s!"grant: a GET-only run refuses the refresh before anything is sent ({err})")

  (do
    -- Out of the options: a file store, not a memory spec.
    writeSecret "CLIENT_ID" clientid
    writeSecret "CLIENT_SECRET" clientsecret
    let fileSpec ← newMap #[("kind", .str "file"), ("name", .str "disk"), ("dir", .str SCRATCH)]
    -- Refreshed, refused, and the second refresh fails: the refusal is the
    -- answer.
    resetEndpoint ep
    ep.okFor.set (some 1)
    let c ← endpointClient ep (← mkWire 401.0) (← grantOpts #[fileSpec])
    let failed ← attempt c ent
    let twice := (← sentFetchdefs ep).size == 2
    -- The first refresh fails: that error is the answer.
    resetEndpoint ep
    ep.okFor.set (some 0)
    let broken ← attempt (← endpointClient ep (← mkWire) (← grantOpts #[fileSpec])) ent
    dropSecret "CLIENT_ID"
    dropSecret "CLIENT_SECRET"
    let surfaces := #[← jsonify (← gp c "options"), failed.getD "", broken.getD "",
      SdkUtility.vs (← SdkUtility.clean (← newMap #[("client", c)])
        (.str ("id " ++ clientid ++ ", secret " ++ clientsecret ++ ", basic " ++ pair)))]
    let leaked := surfaces.filter (fun t => #[clientid, clientsecret, pair].any (hasText t ·))
    leaks.modify (· + leaked.size)
    check (twice && failed.isSome &&
        (match broken with | some m => hasText m "token exchange failed: 500" | none => false) &&
        leaked.isEmpty)
      s!"grant: the client credentials stay in the feature: the options and an error hold none of them ({leaked})")

  IO.println s!"secrets: client credentials grant refreshed {← refreshed.get} token(s), renewed {← onRefusal.get} on a refusal and {← onExpiry.get} on expiry, refused {← getonly.get} under GET-only, {← leaks.get} leak(s)"
  check (0 < (← refreshed.get) && 0 < (← onRefusal.get) && 0 < (← onExpiry.get) &&
      0 < (← getonly.get) && (← leaks.get) == 0)
    "grant: every part of the grant ran"

/-- Read from the config, never from a probe: an SDK whose config declares
    no auth places no credential, and the auth-on cases assert on the one it
    places. -/
def noAuth : SIO Bool := do
  let config ← SdkJson.jsonRead SdkConfig.configJson
  let auth ← getpropRaw (← TestUtility.atHome (← gp config "options")) "auth"
  pure (auth == .noval || auth == .null)

/-- Off by the config where it declares no auth, else by the auth.active
    option: either way the feature places no credential, asks the chain for
    nothing, refreshes no token and retries nothing. -/
def authOffCases (ent : String) (byConfig : Bool) : SIO Unit := do
  let ep ← mkEndpoint
  let secrets := #["OFFKEY01", "OFFKEY02", "OFFREFRESH01"]
  let sent ← IO.mkRef 0
  let carried ← IO.mkRef 0
  -- The credential where prepareAuth places it, or any header or URL
  -- holding one of the secrets.
  let tally (w : Wire) : SIO Unit := do
    let urls ← w.urls.get
    let hs ← sentHeaders w
    for i in [0:hs.size] do
      let h := hs[i]!
      let u := urls.getD i ""
      sent.modify (· + 1)
      let vals ← (← keysof h).mapM fun k => gpS h k
      if (← placedIn u h) != .noval ||
          (vals.push u).any (fun v => secrets.any (hasText v ·)) then
        carried.modify (· + 1)
  let off (top : Array (String × Value)) (secrets : Value) : SIO Value :=
    optsWith (#[("base", .str "http://api.test")] ++
      (if byConfig then #[] else #[TestUtility.authOff]) ++ top) secrets

  (do
    let w ← mkWire
    let _ ← attempt (← endpointClient ep w (← off #[]
      (← secretsOpts #[← memoryOf #[(← credKey, .str "OFFKEY01")]]))) ent
    tally w
    check ((← w.sent.get) == 1) "auth off: a key the chain resolves is not placed")

  -- Off by the config, no client of this SDK asks the chain, so no control
  -- can show the store fails when asked.
  if !byConfig then (do
    -- A store that fails when asked: with auth on the op refuses, so a
    -- request that goes out with auth off is one the chain was not asked for.
    let broken ← newMap #[("kind", .str "dotenv"), ("name", .str "broken"), ("file", .str ".")]
    let cw ← mkWire
    let control ← attempt (← endpointClient ep cw (← optsWith #[("base", .str "http://api.test")]
      (← secretsOpts #[broken]))) ent
    let w ← mkWire
    let err ← attempt (← endpointClient ep w (← off #[] (← secretsOpts #[broken]))) ent
    tally w
    check (control.isSome && (← cw.sent.get) == 0 && err.isNone && (← w.sent.get) == 1)
      s!"auth off: the chain is not asked for a credential nothing will place ({err})")

  (do
    let w ← mkWire
    let _ ← attempt (← endpointClient ep w (← off (← TestUtility.credentialPairs none
      (.str "OFFKEY02") .noval) (← secretsOpts #[]))) ent
    tally w
    check ((← w.sent.get) == 1) "auth off: an explicit credential is not placed")

  (do
    resetEndpoint ep
    let w ← mkWire 401.0
    let _ ← attempt (← endpointClient ep w (← off #[]
      (← secretsOpts #[← memoryOf #[("REFRESH_TOKEN", .str "OFFREFRESH01")]]
        #[("name", .str "refresh_token"), ("exchange", ← newMap #[("active", .bool true)])]))) ent
    tally w
    check ((← ep.refreshed.get).size == 0 && (← w.sent.get) == 1)
      "auth off: a refusal refreshes no token and is not retried")

  -- The secret is named as with auth on, by the scheme's credential option, or
  -- not at all where the API declares no scheme: either way the client is built.
  let unnamed ← IO.mkRef 0
  for (given, exchange) in #[
      (#[("refresh", Value.str "OFFREFRESH01")], #[("active", Value.bool true)]),
      (#[("client.id", .str "OFFKEY01"), ("client.secret", .str "OFFKEY02")],
        #[("active", .bool true), ("grant", .str "client_credentials")])] do
    resetEndpoint ep
    let w ← mkWire 401.0
    let before ← carried.get
    try
      let c ← endpointClient ep w (← off given
        (← secretsOpts #[] #[("exchange", ← newMap exchange)]))
      let err ← attempt c ent
      tally w
      unnamed.modify (· + 1)
      check ((← ep.refreshed.get).size == 0 && (← w.sent.get) == 1 && (← carried.get) == before)
        s!"auth off: an unnamed exchange builds a client that sends no credential ({err})"
    catch e => check false s!"auth off: an unnamed exchange builds a client ({e})"

  let how := if byConfig then "config" else "option"
  IO.println s!"secrets: auth off by {how}: {← sent.get} request(s), {← carried.get} credential(s), {(← ep.refreshed.get).size} token(s)"
  IO.println s!"secrets: auth off with an unnamed exchange: {← unnamed.get} client(s) built"
  check (0 < (← sent.get) && (← carried.get) == 0 && (← ep.refreshed.get).size == 0)
    "auth off: no request carried a credential, and no token was refreshed"

/-- Milliseconds the running context takes to make `n` new maps. -/
def mapsMs (n : Nat) : SIO Nat := do
  let t0 ← IO.monoMsNow
  for _ in [0:n] do
    let _ ← emptyMap
  pure ((← IO.monoMsNow) - t0)

/-- A client with the feature on must leave its context's heap its own: once
    the module-level feature registry reaches the heap, every new node copies
    it. Each leg builds its client in a fresh context and times the same
    count of new maps there, so the ratio is the heap's cost alone. -/
def heapCases : SIO Unit := do
  let n := 10000
  let timed (on : Bool) : IO Nat := do
    let fresh ← mkCtx
    (do
      let secrets ← if on then secretsOpts #[← memoryOf #[("other", .str "HEAPVAL01")]]
        else newMap #[("active", .bool false)]
      let opts ← optsWith (← schemeCredential "HEAPKEY01" (← cred (.str "HEAPKEY01"))) secrets
      let _ ← liveClient (← mkWire) opts
      mapsMs n).run fresh
  let off ← timed false
  let on ← timed true
  if on <= 10 * off + 250 then
    pass s!"secrets: {n} new maps after a client with the feature on cost what they cost with it off"
  else
    fail s!"secrets: {n} new maps took {on} ms after a client with the feature on, {off} ms with it off"

/-- No options for the feature, or it switched off where the project's own
    model starts it. -/
def unstarted : SIO Value := do
  let held ← Sdk.options (← Sdk.testSdk (← emptyMap) (← emptyMap))
  if (← TestUtility.resolver held).isSome then newMap #[("active", .bool false)] else pure .noval

def inactiveCases (ent : String) : SIO Unit := do
  -- ---- inactive: nothing changes ----------------------------------------
  (do
    let w ← mkWire
    let top ← schemeCredential "PLAINKEY01" (← cred (.str "PLAINKEY01"))
    let c ← liveClient w (← optsWith top (← unstarted))
    let _ ← listAll c ent
    check ((← w.sent.get) == 1 &&
        (← credentialIs (← lastAuth w) "PLAINKEY01" (← secretOf top)))
      "inactive: the credential option behaves exactly as before")

  (do
    let w ← mkWire
    let refused ← try
        let c ← liveClient w (← optsWith #[] (← unstarted))
        let _ ← listAll c ent
        pure ""
      catch e => pure (toString e)
    if !(← scheme).required then
      check (refused == "" && (← w.sent.get) == 1 && (← lastAuth w).isNone)
        "inactive: no credential option means no credential placed"
    else
      check (hasText refused "the API requires a credential" && (← w.sent.get) == 0)
        "inactive: no credential where it is required means no client")

  (do
    let w ← mkWire
    let off ← newMap #[("active", .bool false)]
    let top ← schemeCredential "PLAINKEY01" (← cred (.str "PLAINKEY01"))
    let c ← liveClient w (← optsWith top off)
    let _ ← listAll c ent
    let installed := (← SdkFeature.clientFeatures c).any (fun (_, f) => f.name == "secrets")
    check (!installed &&
        (← credentialIs (← lastAuth w) "PLAINKEY01" (← secretOf top)))
      "inactive: a declared-off feature is not installed and touches nothing")

def chainCases (ent : String) : SIO Unit := do
  -- ---- active: the chain and the explicit option ------------------------
  let chain : SIO Value := do secretsOpts #[← memoryOf #[(← credKey, .str "from-chain")]]
  (do
    let w ← mkWire
    let c ← liveClient w (← optsWith (← cred (.str "explicit")) (← chain))
    let _ ← listAll c ent
    check ((← credentialIs (← lastAuth w) "explicit"))
      "active: the credential option still wins over the chain")

  (do
    let w ← mkWire
    let c ← liveClient w (← optsWith #[] (← chain))
    let _ ← listAll c ent
    check ((← credentialIs (← lastAuth w) "from-chain"))
      "active: an OMITTED credential defers to the chain")

  (do
    let w ← mkWire
    let c ← liveClient w (← optsWith (← cred (.str "")) (← chain))
    let _ ← listAll c ent
    check ((← credentialIs (← lastAuth w) "from-chain"))
      "active: an explicitly EMPTY credential also defers to the chain")

  (do
    let w ← mkWire
    let c ← liveClient w (← optsWith #[TestUtility.authOff] (← chain))
    let _ ← listAll c ent
    check ((← w.sent.get) == 1 && (← lastAuth w).isNone)
      "active: auth switched off suppresses the credential, chain or no chain")

  (do
    let w ← mkWire
    let c ← liveClient w (← optsWith (#[TestUtility.authOff] ++ (← cred (.str "explicit"))) (← chain))
    let _ ← listAll c ent
    check ((← w.sent.get) == 1 && (← lastAuth w).isNone)
      "active: auth switched off suppresses an EXPLICIT credential too")

  (do
    let w ← mkWire
    let s ← secretsOpts #[← memoryOf #[]]
    let c ← liveClient w (← optsWith #[] s)
    let err ← attempt c ent
    check (err.isNone && (← w.sent.get) == 1 && (← lastAuth w).isNone)
      "active: a miss everywhere leaves the header off, and the op proceeds")

  (do
    let w ← mkWire
    let s ← secretsOpts #[← memoryOf #[("CUSTOM_KEY", .str "named01")]] #[("name", .str "custom.key")]
    let c ← liveClient w (← optsWith #[] s)
    let _ ← listAll c ent
    check ((← credentialIs (← lastAuth w) "named01")) "active: secret name is configurable")

def refusalCases (ent : String) : SIO Unit := do
  -- ---- active: a provider ERROR refuses, a construction failure refuses,
  --      a malformed entry refuses - each with its CONTROL leg ------------
  --
  -- The error-at-lookup provider: `dotenv` pointed at a DIRECTORY. readmaybe
  -- reads it, the read fails with something other than ENOENT, the parent
  -- IS a directory, so this is an ERROR (a store that could not answer),
  -- never a miss - and sekreto names it: "sekreto: dotenv provider cannot
  -- read .: ...".
  let broken ← newMap #[("kind", .str "dotenv"), ("name", .str "broken"), ("file", .str ".")]
  let working ← memoryOf #[(← credKey, .str "RAWKEY01")] "working"

  (do
    -- CONTROL FIRST, so the zero below is known to be observable at all.
    let cw ← mkWire
    let cc ← liveClient cw (← optsWith #[] (← secretsOpts #[working]))
    let cerr ← attempt cc ent
    check (cerr.isNone && (← cw.sent.get) == 1 && (← credentialIs (← lastAuth cw) "RAWKEY01"))
      "control: a working provider reaches the transport exactly once, carrying the credential"

    -- THE RULE.
    let w ← mkWire
    let c ← liveClient w (← optsWith #[] (← secretsOpts #[broken]))
    let err ← attempt c ent
    check ((← w.sent.get) == 0)
      ("active: a provider ERROR fails the op rather than sending (went out: " ++ (← onwire w) ++ ")")
    check (match err with
      | some m => hasText m "sekreto: dotenv provider cannot read"
      | none => false)
      ("active: the refusal carries sekreto's own message, got: " ++ (err.getD "<no error>")))

  (do
    -- A kind sekreto has never heard of: the constructor refuses, and the
    -- gate must refuse every request with the constructor's message.
    let cw ← mkWire
    let cc ← liveClient cw (← optsWith #[] (← secretsOpts #[working]))
    let _ ← attempt cc ent
    check ((← cw.sent.get) == 1) "control: the construction-failure case can observe a request"

    let w ← mkWire
    let unknown ← newMap #[("kind", .str "nosuchkind")]
    let c ← liveClient w (← optsWith #[] (← secretsOpts #[unknown]))
    -- The feature must still be INSTALLED: a construction failure that
    -- silently uninstalled it would be the same fail-open by another route.
    let installed ← SdkFeature.isActive c "secrets"
    let err ← attempt c ent
    check installed "active: the feature stays installed on a construction failure"
    check ((← w.sent.get) == 0)
      ("active: an unbuildable chain REFUSES rather than sending (went out: " ++ (← onwire w) ++ ")")
    check (match err with
      | some m => hasText m "sekreto: unknown provider kind: nosuchkind"
      | none => false)
      ("active: the construction refusal is sekreto's own, got: " ++ (err.getD "<no error>")))

  (do
    -- A kind NAME where a spec belongs - the natural slip for a reader of
    -- the ts docs. Refused with the constructor's wording, never DROPPED:
    -- a dropped entry shortens the chain and the shortened chain sends.
    let cw ← mkWire
    let cc ← liveClient cw (← optsWith #[] (← secretsOpts #[working]))
    let _ ← attempt cc ent
    check ((← cw.sent.get) == 1) "control: the malformed-entry case can observe a request"

    let w ← mkWire
    let c ← liveClient w (← optsWith #[] (← secretsOpts #[.str "hashicorp", working]))
    let err ← attempt c ent
    check ((← w.sent.get) == 0)
      ("active: a malformed providers entry REFUSES, it is never dropped (went out: " ++ (← onwire w) ++ ")")
    check (match err with
      | some m => hasText m "sekreto: not a provider or a provider spec"
      | none => false)
      ("active: the malformed-entry refusal carries sekreto's wording, got: " ++ (err.getD "<no error>")))

def recoveryCases (ent : String) : SIO Unit := do
  -- ---- active: recovery, and the cache ---------------------------------
  let fileSpec ← newMap #[("kind", .str "file"), ("name", .str "disk"), ("dir", .str SCRATCH)]

  (do
    -- A `file` provider whose entry is a DIRECTORY reads as an ERROR (not
    -- ENOENT, parent is a directory); replaced by a file it is a HIT. The
    -- failure must not poison the client: the next op asks again.
    let key ← credKey
    dropSecret key
    IO.FS.createDirAll (SCRATCH ++ "/" ++ key)
    let w ← mkWire
    let c ← liveClient w (← optsWith #[] (← secretsOpts #[fileSpec]))
    let first ← attempt c ent
    dropSecret key
    writeSecret key "RECOVERED01"
    let second ← attempt c ent
    check (first.isSome && second.isNone && (← w.sent.get) == 1 &&
        (← credentialIs (← lastAuth w) "RECOVERED01"))
      "active: a provider recovers after a transient failure"
    dropSecret key)

  (do
    let key ← credKey
    dropSecret key
    writeSecret key "one"
    let w ← mkWire
    let c ← liveClient w (← optsWith #[] (← secretsOpts #[fileSpec] #[("cache", .bool false)]))
    let _ ← attempt c ent
    let a1 ← lastAuth w
    writeSecret key "two"
    let _ ← attempt c ent
    let a2 ← lastAuth w
    dropSecret key
    let e3 ← attempt c ent
    let a3 ← lastAuth w
    check ((← credentialIs a1 "one") && (← credentialIs a2 "two"))
      "active: cache false asks the chain on every resolve"
    check (e3.isNone && (← w.sent.get) == 3 && a3.isNone)
      "active: cache false, a miss after a hit RETRACTS the credential (nothing stale goes out)")

  (do
    let key ← credKey
    dropSecret key
    writeSecret key "one"
    let w ← mkWire
    let c ← liveClient w (← optsWith #[] (← secretsOpts #[fileSpec]))
    let _ ← attempt c ent
    writeSecret key "two"
    let _ ← attempt c ent
    check ((← credentialIs (← lastAuth w) "one")) "active: cache true keeps the first answer"
    dropSecret key)

def vocabularyCases (ent : String) : SIO Unit := do
  -- ---- active: the plugin vocabulary -----------------------------------
  (do
    match SecretsFeature.featurePlugins with
    | [] => IO.println "skip - a selected plugin kind is in the SDK vocabulary (no plugin group selected)"
    | first :: _ =>
      -- With the definition passed, the kind is KNOWN: construction goes
      -- through (it contacts nothing). Without it, the same spec is refused
      -- with the message that names the fix. Both halves, so the test cannot
      -- pass on a chain that was never built.
      let spec : Sekreto.ProviderSpec := {
        kind := first.name, addr := "https://vault.invalid:8200", token := "t",
        project := "p", vault := "v", region := "eu-west-1", keyid := "k", secret := "s",
        command := "nosuchcommand", clientid := "c", clientsecret := "cs", tenant := "t" }
      let known ← try (do
          let _ ← Sekreto.sekreto { providers := [spec], plugins := SecretsFeature.featurePlugins }
          pure (Except.ok ()))
        catch e => pure (Except.error (Sekreto.why e))
      let unknown ← try (do
          let _ ← Sekreto.sekreto { providers := [spec], plugins := [] }
          pure (Except.ok ()))
        catch e => pure (Except.error (Sekreto.why e))
      check (match known, unknown with
        | .ok (), .error m => hasText m "is a sekreto plugin, not built in"
        | _, _ => false)
        ("active: a selected plugin kind (" ++ first.name ++ ") is in the SDK vocabulary"))

  -- A vault provider's own login, a POST of sekreto's, meets the guard too.
  (do
    if !(SecretsFeature.featurePlugins.any (·.name == "hashicorp")) then
      IO.println "skip - a GET-only run refuses a vault provider's login (no vault plugin group)"
    else
      let creds ← newMap #[("method", .str "approle"), ("roleid", .str "ROLE01"),
        ("secretid", .str "SECRET01")]
      let vault ← newMap #[("kind", .str "hashicorp"), ("addr", .str "http://127.0.0.1:9"),
        ("auth", creds)]
      SdkUtility.getOnlyOverride.set (some "TRUE")
      let c ← keyedClient
        (← optsWith #[("base", .str "http://127.0.0.1:9")] (← secretsOpts #[vault]))
      let ctrl ← newMap #[("throw", .bool false)]
      let _ ← SdkRuntime.opList c ent (← emptyMap) ctrl
      SdkUtility.getOnlyOverride.set none
      let err ← gp ctrl "err"
      let code ← gpS err "code"
      let msg ← gpS err "message"
      check (code == "fetch_getonly_block" &&
          hasText msg "[GET-ONLY GUARD] blocked POST /v1/auth/approle/login")
        s!"active: a GET-only run refuses a vault provider's login with the guard's own error ({code}: {msg})")

def xopts (extra : Array (String × Value) := #[]) : SIO Value := do
  let x ← newMap #[("active", .bool true)]
  for (k, v) in extra do sp x k v
  pure x

def xsecrets (providers : Array Value) (x : Value) (extra : Array (String × Value) := #[])
    : SIO Value := do
  secretsOpts providers (#[("name", .str "refresh_token"), ("exchange", x)] ++ extra)

def exchangeCases (ent : String) (ep : Endpoint) (refreshChain : Value) : SIO Unit := do
  let refreshed := ep.refreshed
  let xClient := endpointClient ep
  let resetExchange : SIO Unit := resetEndpoint ep
  (do
    resetExchange
    let w ← mkWire
    let c ← xClient w (← optsWith #[("base", .str "http://api.test/v1/")]
      (← xsecrets #[refreshChain] (← xopts)))
    let err ← attempt c ent
    let b ← refreshed.get
    check (err.isNone && b.size == 1 && (← credentialIs (← lastAuth w) "AT1"))
      "exchange: the refresh token refreshes an access token, and the request carries it"
    let shown := if b.isEmpty then "<no refresh>" else b[0]!.1 ++ " " ++ b[0]!.2.1 ++ " " ++ b[0]!.2.2
    check (b.size == 1 && b[0]!.2.1 == "http://api.test/v1/auth/token" && b[0]!.1 == "POST" &&
        hasText b[0]!.2.2 "\"refresh_token\":\"r1\"")
      ("exchange: the refresh POSTs the refresh token to exchange.path under the base (got: " ++ shown ++ ")"))

  (do
    resetExchange
    let w ← mkWire
    -- Pinned, since a scheme holding `refresh` is exchanged where its definition says.
    let c ← xClient w (← optsWith #[("base", .str "http://api.test"), ("refresh", .str "r-explicit")]
      (← xsecrets #[refreshChain] (← xopts #[("url", .str "http://api.test/auth/token")])))
    let _ ← attempt c ent
    let b ← refreshed.get
    check (b.size == 1 && hasText b[0]!.2.2 "r-explicit")
      "exchange: an explicit refresh option wins over the chain")

  (do
    resetExchange
    let w ← mkWire
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts)))
    let _ ← attempt c ent
    let _ ← attempt c ent
    let _ ← attempt c ent
    check ((← refreshed.get).size == 1 && (← w.sent.get) == 3)
      "exchange: one refresh serves many requests")

  (do
    resetExchange
    let w ← mkWire 401.0 (some 200.0)
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts)))
    let err ← attempt c ent
    let auths ← w.auth.get
    check (err.isNone && (← w.sent.get) == 2 && (← refreshed.get).size == 2 &&
        auths.size == 2 && (← credentialIs auths[0]! "AT1") && (← credentialIs auths[1]! "AT2"))
      "exchange: a 401 refreshes the token and retries the SAME request with it"
    check ((← refreshes c) == 2.0) "exchange: refreshes are counted in track.secrets")

  (do
    resetExchange
    let w ← mkWire 401.0
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts)))
    let _ ← attempt c ent
    check ((← w.sent.get) == 2 && (← refreshed.get).size == 2)
      "exchange: the retry happens once, not in a loop")

  (do
    resetExchange
    let w ← mkWire 403.0
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts)))
    let _ ← attempt c ent
    check ((← w.sent.get) == 1 && (← refreshed.get).size == 1)
      "exchange: a status outside exchange.statuses is not an expiry")

  (do
    resetExchange
    let w ← mkWire 403.0 (some 200.0)
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts #[("statuses", ← newList #[.num 403.0])])))
    let _ ← attempt c ent
    check ((← w.sent.get) == 2 && (← refreshed.get).size == 2)
      "exchange: exchange.statuses is configurable")

def exchangeEdgeCases (ent : String) (ep : Endpoint) (refreshChain : Value) : SIO Unit := do
  let refreshed := ep.refreshed
  let endpointStatus := ep.status
  let xClient := endpointClient ep
  let resetExchange : SIO Unit := resetEndpoint ep
  (do
    resetExchange
    let w ← mkWire
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts #[("request", .str "rt"), ("response", .str "at")])))
    -- The endpoint answers `access_token`, which is no longer the field
    -- asked for: the refresh fails and the op refuses with the named field.
    let err ← attempt c ent
    let b ← refreshed.get
    let shown := (if b.isEmpty then "<no refresh>" else b[0]!.2.2) ++ " / " ++ (err.getD "<no error>")
    check (b.size == 1 && hasText b[0]!.2.2 "\"rt\":\"r1\"" && (← w.sent.get) == 0 &&
        (match err with | some m => hasText m "returned no 'at' field" | none => false))
      ("exchange: the request and response field names are configurable (got: " ++ shown ++ ")"))

  (do
    resetExchange
    let w ← mkWire
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[← memoryOf #[]] (← xopts)))
    let err ← attempt c ent
    check ((← w.sent.get) == 0 && (← refreshed.get).size == 0 &&
        (match err with | some m => hasText m "secrets: no refresh token" | none => false))
      "exchange: no refresh token anywhere is an error, not an unauthenticated call")

  (do
    resetExchange
    let w ← mkWire 401.0 (some 200.0)
    let c ← xClient w (← optsWith (#[("base", .str "http://api.test")] ++ (← cred (.str "held-access")))
      (← xsecrets #[refreshChain] (← xopts)))
    let _ ← attempt c ent
    let auths ← w.auth.get
    check (auths.size == 2 && (← credentialIs auths[0]! "held-access") && (← credentialIs auths[1]! "AT1") &&
        (← refreshed.get).size == 1)
      "exchange: an explicit credential is used before anything is refreshed, then falls through on expiry")

  (do
    resetExchange
    let w ← mkWire 401.0
    let c ← xClient w (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts)))
    let _ ← attempt c ent
    endpointStatus.set 500
    let w2 ← mkWire 401.0
    let c2 ← xClient w2 (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts)))
    -- The first refresh (at resolve) fails: the op refuses with the
    -- exchange's message rather than sending unauthenticated.
    let err ← attempt c2 ent
    check ((← w2.sent.get) == 0 &&
        (match err with | some m => hasText m "secrets: token exchange failed: 500" | none => false))
      "exchange: a failing token endpoint at first resolve refuses, never sends"
    -- And a refresh that fails on RETRY surfaces the API's own refusal.
    endpointStatus.set 200
    let w3 ← mkWire 401.0
    let c3 ← xClient w3 (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts)))
    let _ ← attempt c3 ent
    check ((← w3.sent.get) == 2) "exchange: control - a working endpoint retries once"
    let before ← refreshed.get
    endpointStatus.set 500
    let w4 ← mkWire 401.0
    let c4 ← xClient w4 (← optsWith #[("base", .str "http://api.test"), ("refresh", .str "r-held")]
      (← xsecrets #[refreshChain] (← xopts #[("url", .str "http://api.test/auth/token")])))
    -- resolve: no credential, so it refreshes, and the endpoint is down.
    let err4 ← attempt c4 ent
    check ((← w4.sent.get) == 0 && err4.isSome && (← refreshed.get).size == before.size + 1)
      "exchange: a failing token endpoint surfaces the refusal, not a spin")

  (do
    resetExchange
    let w ← mkWire 401.0
    let c ← xClient w (← optsWith #[("base", .str "http://api.test"), TestUtility.authOff]
      (← xsecrets #[refreshChain] (← xopts)))
    -- The op raises on the API's 401; the contract is what reached the wire.
    let _ ← attempt c ent
    check ((← w.sent.get) == 1 && (← lastAuth w).isNone)
      "exchange: auth switched off suppresses the credential, refusal or not - and never retries")

  (do
    resetExchange
    let w ← mkWire
    let c ← xClient w (← optsWith (#[("base", .str "http://api.test")] ++ (← cred (.str "PLAINKEY01")))
      (← secretsOpts #[refreshChain] #[("name", .str "refresh_token"),
        ("exchange", ← newMap #[("active", .bool false)])]))
    let _ ← attempt c ent
    check ((← refreshed.get).size == 0 && (← lastAuth w).isNone == false &&
        (← credentialIs (← lastAuth w) "PLAINKEY01"))
      "exchange: exchange off leaves the feature exactly as it was")

  (do
    resetExchange
    -- TEST MODE REFRESHES NOTHING: a test-mode client with the exchange on runs
    -- an op without the endpoint ever being called, and the deterministic
    -- token is what the feature recorded as refreshed.
    let seed ← emptyMap
    let c ← Sdk.testSdk seed (← pin (← optsWith #[("base", .str "http://api.test")]
      (← xsecrets #[refreshChain] (← xopts))))
    let err ← attempt c ent
    check (err.isNone && (← refreshed.get).size == 0 && (← refreshes c) == 1.0)
      "exchange: test mode refreshes nothing and needs no token endpoint")

/-- A new refresh token an answer gives is the one sent next, until the store
    changes its own. Each call is refused once, and so refreshes the token. -/
def rotationCases (ent : String) : SIO Unit := do
  let ep ← mkEndpoint
  let base := ("base", Value.str "http://api.test")
  let asks (name token : String) : String := "{\"" ++ name ++ "\":\"" ++ token ++ "\"}"
  let sent : SIO (Array String) := do pure ((← ep.refreshed.get).map (·.2.2))
  let fileSpec ← newMap #[("kind", .str "file"), ("name", .str "disk"), ("dir", .str SCRATCH)]
  let mut held := 0
  let mut uncached := 0
  let mut changed := 0
  for cache in [true, false] do
    resetEndpoint ep
    ep.beside.set fun n => [("refresh_token", "ROTATED0" ++ toString n)]
    writeSecret "REFRESH_TOKEN" "REFRESH01"
    let w ← mkWire 401.0 (some 200.0)
    let c ← endpointClient ep w (← optsWith #[base]
      (← xsecrets #[fileSpec] (← xopts) #[("cache", .bool cache)]))
    let call : SIO (Option String) := do
      w.status.set 401.0
      attempt c ent
    let outs := #[← call, ← call]
    let bodies ← sent
    let next := outs.all Option.isNone &&
      bodies == #["REFRESH01", "ROTATED01", "ROTATED02"].map (asks "refresh_token")
    check next
      s!"exchange: a new refresh token an answer gives is the one sent next, cache {cache} ({outs}, {bodies})"
    if next then
      if cache then held := held + 2 else uncached := uncached + 2
    let said := SdkUtility.vs (← SdkUtility.clean (← newMap #[("client", c)])
      (.str "sent ROTATED01, then ROTATED02"))
    check (!hasText said "ROTATED0") s!"exchange: a new refresh token is registered ({said})"
    if !cache then
      writeSecret "REFRESH_TOKEN" "REFRESH02"
      let out ← call
      let later := (← sent).extract 3
      let taken := out.isNone && later == #[asks "refresh_token" "REFRESH02"]
      check taken s!"exchange: a store that changes its refresh token has the new one sent ({out}, {later})"
      if taken then changed := changed + 1
    dropSecret "REFRESH_TOKEN"

  -- What each kind of request sends next, by what the answer holds.
  let mut kept := 0
  for (request, answer, next) in [
      ("refresh", [("refresh", "NEXT01")], "NEXT01"),
      ("refreshToken", [("refreshToken", "NEXT01"), ("refresh_token", "OTHER01")], "NEXT01"),
      ("refreshToken", [("refresh_token", "NEXT01")], "NEXT01"),
      ("refresh_token", [("refresh_token", "")], "r1"),
      ("api_key", [("api_key", "OTHER01"), ("refresh_token", "OTHER01")], "r1")] do
    resetEndpoint ep
    ep.beside.set fun _ => answer
    let w ← mkWire 401.0 (some 200.0)
    let _ ← attempt (← endpointClient ep w (← optsWith #[base]
      (← xsecrets #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]]
        (← xopts #[("request", .str request)])))) ent
    let bodies ← sent
    let right := bodies == #[asks request "r1", asks request next]
    check right s!"exchange: {request} answered {answer} sends {next} next ({bodies})"
    if right && next == "r1" then kept := kept + 1
  IO.println s!"secrets: rotated refresh tokens: sent next {held} of 2, with cache off {uncached} of 2, a changed store's {changed} of 1, another kind's kept {kept} of 2"

/-- A call the transport makes while it holds a request refreshes the token:
    the refusal of the one that request carries takes the new one. -/
def carriedCase (ent : String) : SIO Unit := do
  let ep ← mkEndpoint
  let w ← mkWire
  let nested ← IO.mkRef false
  let c ← keyedClientWith (← optsWith (#[("base", .str "http://api.test")] ++ (← cred (.str "STALE01")))
      (← xsecrets #[← memoryOf #[("REFRESH_TOKEN", .str "r1")]] (← xopts))) fun ctx u f => do
    if hasText u "/auth/token" then return ← endpointFetcher ep ctx u f
    let stale ← match (← placedIn u (← gp f "headers")) with
      | .str s => credentialIs (some s) "STALE01"
      | _ => pure false
    if !(← nested.get) then
      nested.set true
      let _ ← attempt (← gp ctx "client") ent
    w.status.set (if stale then 401.0 else 200.0)
    wireFetcher w ctx u f
  let err ← attempt c ent
  let auths ← w.auth.get
  let refreshed := (← ep.refreshed.get).size
  check (err.isNone && refreshed == 1 && auths.size == 4 && (← credentialIs auths[2]! "STALE01") &&
      (← credentialIs auths[3]! "AT1"))
    s!"exchange: a refusal is about the token the request carried, not one another request refreshed since ({refreshed}, {auths}, {err})"

-- ---------------------------------------------------------------------------
-- sets of schemes
-- ---------------------------------------------------------------------------

/-- What a request carries under one scheme of a set, where it places it. -/
def setCarried (url : String) (hs sch : Value) : SIO (Option String) := do
  let (at', name) ← TestUtility.atOf sch
  placedWith at' name url hs

def formed (sch : Value) (value : String) : SIO String := do
  let (at', _) ← TestUtility.atOf sch
  let pfx ← gpS (← gp sch "auth") "prefix"
  pure (if at' == "header" && pfx != "" then pfx ++ " " ++ value else value)

/-- The name a store keyed like the environment finds an option's record under. -/
def envKey (id : String) : String :=
  String.ofList (id.toList.map fun c => if c == '.' then '_' else c.toUpper)

/-- Options at this SDK's paths choosing the set, holding each value at its
    option, with the secrets feature as given. A lone scheme can have no name
    to choose it by. -/
def setOptions (set : Value) (held secrets : Array (String × Value)) : SIO Value := do
  let sv ← newMap (#[("active", .bool true)] ++ secrets)
  let opts ← TestUtility.atPath (← newMap #[("base", .str "http://grant.test/api"),
    ("feature", ← newMap #[("secrets", sv)])])
  let name ← gpS set "name"
  if name != "" then TestUtility.placeAt opts (TestUtility.pathOf "auth.scheme") (.str name)
  for (id, v) in held do TestUtility.placeAt opts (TestUtility.pathOf id) v
  pure opts

/-- A live client of these options, its requests answered by the wire and
    its refreshes at this path by the endpoint. -/
def setClient (w : Wire) (ep : Endpoint) (path : String) (opts : Value) : SIO Value := do
  SdkRuntime.mkClientWith (← TestUtility.withRequired opts) SdkConfig.configJson (fun c u f => do
    if hasText u ("/" ++ path) then endpointFetcher ep c u f else wireFetcher w c u f)

/-- What each request carried under a scheme. -/
def setSent (w : Wire) (sch : Value) : SIO (Array (Option String)) := do
  let urls ← w.urls.get
  let hss ← sentHeaders w
  (urls.zip hss).mapM fun (u, h) => setCarried u h sch

/-- The first set of this SDK the predicate holds for, with its schemes. -/
def firstWhere (p : Value → Array Value → SIO Bool) : SIO (Option (Value × Array Value)) := do
  for set in (← TestUtility.configSets) do
    let schemes ← TestUtility.setSchemesOf set
    if (← p set schemes) then return some (set, schemes)
  pure none

def kinds (schemes : Array Value) : SIO (Array String) := schemes.mapM (gpS · "kind")

/-- The kinds of scheme that send a key as given, and those that refresh a token. -/
def rawKinds : Array String := #["apikey", "bearer"]
def refreshingKinds : Array String := #["client", "refresh"]

/-- Whether two of these records meet as environment names. -/
def envMeet (ids : Array String) : Bool := (ids.map envKey).toList.eraseDups.length < ids.size

def skipCase (name reason : String) : SIO Unit := IO.println s!"skip: {name} ({reason})"

def setCases (ent : String) : SIO Unit := do
  let mut records := 0
  let mut several := 0
  let mut basics := 0
  let signing := 0
  let mut firsts := 0

  let severalName := "secrets sets: each record of a set of several schemes is asked of the chain by its own id"
  -- Records that meet as environment names are one variable there.
  match (← firstWhere fun set schemes => do
      pure (1 < schemes.size && (← kinds schemes).all rawKinds.contains &&
        !envMeet (← TestUtility.setIds set))) with
  | none => skipCase severalName "no set of this SDK sends several schemes that each place a key"
  | some (set, schemes) =>
    let ids ← TestUtility.setIds set
    let chain ← memoryOf (ids.mapIdx fun i id => (envKey id, Value.str ("CHAINED0" ++ toString i)))
    let ep ← mkEndpoint
    let w ← mkWire
    let err ← attempt (← setClient w ep "auth/token"
      (← setOptions set #[] #[("providers", ← newList #[chain])])) ent
    let mut good := err.isNone
    let mut shown : Array String := #[]
    for sch in schemes do
      let sids ← TestUtility.slotIds sch
      let i := match sids[0]? with
        | some sid => (ids.findIdx? (· == sid)).getD ids.size
        | none => ids.size
      let want ← formed sch ("CHAINED0" ++ toString i)
      let got := ((← setSent w sch)[0]?).join
      good := good && got == some want
      shown := shown.push s!"{← gpS sch "name"}={got}"
    check good s!"{severalName} ({err}, {shown})"
    records := records + ids.size
    several := several + 1

  let nameName := "secrets sets: feature.secrets.name is refused where the chosen set asks for several records"
  match (← firstWhere fun _ schemes => pure (1 < schemes.size)) with
  | none => skipCase nameName "every set of this SDK holds one scheme"
  | some (set, _) =>
    let name ← gpS set "name"
    let opts ← setOptions set #[] #[("name", .str "zzname"), ("providers", ← newList #[])]
    let r ← try (do let _ ← Sdk.testSdk (← emptyMap) opts; pure none)
      catch e => pure (some (toString e))
    match r with
    | some msg =>
      check (hasText msg ("'" ++ name ++ "'") && hasText msg "asks the secrets feature for each of its credentials")
        s!"{nameName} ({msg})"
    | none => check false s!"{nameName}: a client naming one secret for a set of several was built"

  let basicName := "secrets sets: a Basic set asks the chain for its user and its password by their ids"
  match (← firstWhere fun _ schemes => do pure ((← kinds schemes) == #["basic"])) with
  | none => skipCase basicName "no set of this SDK sends HTTP Basic alone"
  | some (set, schemes) =>
    let sch := (schemes[0]?).getD .noval
    match (← TestUtility.slotIds sch).toList with
    | user :: pass :: _ =>
      let chain ← memoryOf #[(envKey user, .str "CHAINUSER01"), (envKey pass, .str "CHAINPASS01")]
      let ep ← mkEndpoint
      let w ← mkWire
      let err ← attempt (← setClient w ep "auth/token"
        (← setOptions set #[] #[("providers", ← newList #[chain])])) ent
      let want ← formed sch (SdkUtility.base64Encode "CHAINUSER01:CHAINPASS01")
      let got := ((← setSent w sch)[0]?).join
      check (err.isNone && got == some want) s!"{basicName} ({err}, {got})"
      records := records + 2
      basics := basics + 1
    | _ => check false s!"{basicName}: the Basic scheme binds no user and password"

  let signerName := "secrets sets: the signer asks the chain for its key by each record's id"
  let signer ← firstWhere fun _ schemes => do pure ((← kinds schemes) == #["hmac"])
  let hmac ← gp (← gp (← SdkJson.jsonRead SdkConfig.configJson) "feature") "hmac"
  if signer.isSome && SdkUtility.isMapV hmac then
    check false s!"{signerName}: this SDK carries an hmac feature, which no lean secrets case drives"
  else skipCase signerName "no set of this SDK signs alone with the hmac feature generated"

  let clientName := "secrets sets: a client scheme spends the caller's token first, then refreshes with its declared exchange"
  match (← firstWhere fun _ schemes => do
      match schemes with
      | #[sch] => pure ((← gpS sch "kind") == "client" && SdkUtility.isMapV (← gp sch "exchange"))
      | _ => pure false) with
  | none => skipCase clientName "no set of this SDK sends a client credentials scheme with a declared exchange"
  | some (set, schemes) =>
    let sch := (schemes[0]?).getD .noval
    let exchange ← gp sch "exchange"
    let url ← gpS exchange "url"
    let slot ← gp sch "slot"
    let tokenId ← gpS slot "token"
    let idId ← gpS slot "id"
    let secretId ← gpS slot "secret"
    let ep ← mkEndpoint
    ep.tokenPrefix.set "ACCESS0"
    let w ← mkWire 401.0 (some 200.0)
    let err ← attempt (← setClient w ep (tokenPathOf (some url))
      (← setOptions set #[(tokenId, .str "CALLER01"), (idId, .str "CLIENT01"), (secretId, .str "SECRET01")]
        #[("providers", ← newList #[]), ("exchange", ← xopts)])) ent
    let sent ← setSent w sch
    let caller ← formed sch "CALLER01"
    let access ← formed sch "ACCESS01"
    let refreshed ← ep.refreshed.get
    let fds ← sentFetchdefs ep
    let basic ← match fds[0]? with
      | some fd => gpS (← gp fd "headers") "authorization"
      | none => pure ""
    let good := err.isNone && sent == #[some caller, some access] && refreshed.size == 1 &&
      refreshed.all (fun (_, u, body) => (url == "" || u == url) && body.startsWith "\"grant_type=client_credentials") &&
      basic == "Basic " ++ SdkUtility.base64Encode "CLIENT01:SECRET01"
    check good s!"{clientName} ({err}, {sent}, {refreshed})"
    firsts := firsts + 1

  IO.println s!"secrets: sets asked the chain for {records} record(s) of {several} set(s) of several schemes, {basics} Basic set(s) and {signing} signing set(s), and spent the caller's token first in {firsts} client set(s)"

/-- A refresh scheme's refresh sends the refresh token the chain holds by
    that record's id, else under the credential's name. -/
def setRefreshCases (ent : String) : SIO Unit := do
  let mut refreshed := 0
  let mut credname := 0
  let refreshName := "secrets sets: a refresh scheme asks the chain for its refresh token by that record's id"
  match (← firstWhere fun _ schemes => do
      match schemes with
      | #[sch] => pure ((← gpS sch "kind") == "refresh" && SdkUtility.isMapV (← gp sch "exchange") &&
          (← gpS (← gp sch "slot") "refresh") != "")
      | _ => pure false) with
  | none => skipCase refreshName "no set of this SDK sends a refresh scheme with a declared exchange"
  | some (set, schemes) =>
    let sch := (schemes[0]?).getD .noval
    let exchange ← gp sch "exchange"
    let url ← gpS exchange "url"
    let field := match (← gpS exchange "request") with
      | "" => "refresh_token"
      | f => f
    let slot ← gp sch "slot"
    let tokenId ← gpS slot "token"
    let refreshId ← gpS slot "refresh"
    let caller ← formed sch "CALLER01"
    let access ← formed sch "ACCESS01"
    -- The refresh token the one refresh sent, the chain holding these.
    let sentWith (held : Array (String × Value)) : SIO (Bool × Option String × Array (String × String × String)) := do
      let chain ← memoryOf held
      let ep ← mkEndpoint
      ep.tokenPrefix.set "ACCESS0"
      let w ← mkWire 401.0 (some 200.0)
      let err ← attempt (← setClient w ep (tokenPathOf (some url))
        (← setOptions set #[(tokenId, .str "CALLER01")] #[("providers", ← newList #[chain]),
          ("exchange", ← xopts)])) ent
      let sent ← setSent w sch
      let refreshed ← ep.refreshed.get
      pure (err.isNone && sent == #[some caller, some access] && refreshed.size == 1, err, refreshed)
    let carries (value : String) (r : Bool × Option String × Array (String × String × String)) : Bool :=
      r.1 && match r.2.2.toList with
        | [(_, u, body)] => (url == "" || u == url) && hasText body ("\"" ++ field ++ "\":\"" ++ value ++ "\"")
        | _ => false
    let byId ← sentWith #[(envKey refreshId, .str "CHAINREFRESH01"), (envKey tokenId, .str "WRONGREFRESH01")]
    check (carries "CHAINREFRESH01" byId) s!"{refreshName} ({byId.2.1}, {byId.2.2})"
    refreshed := refreshed + 1
    -- Where the chain holds it under the credential's name alone, as 5.1.0
    -- asked for it, the exchange still finds it.
    let byName ← sentWith #[(envKey tokenId, .str "OLDREFRESH01")]
    check (carries "OLDREFRESH01" byName) s!"{refreshName}: by the credential's name ({byName.2.1}, {byName.2.2})"
    credname := credname + 1

  IO.println s!"secrets: refresh sets asked the chain for the refresh token by its own id in {refreshed} set(s), and by the credential's name where that held none in {credname}"

def setSignOnlyCase (ent : String) : SIO Unit := do
  -- A set with no scheme to place a refreshed token refreshes none, with the
  -- exchange on: its request goes out as without it.
  let signOnlyName := "secrets sets: a set with no scheme to place a refreshed token refreshes none"
  match (← firstWhere fun _ schemes => do
      pure (!schemes.isEmpty && (← kinds schemes).all (· == "hmac"))) with
  | none => skipCase signOnlyName "no set of this SDK signs alone"
  | some (set, schemes) =>
    let required ← match (← gp set "credential") with
      | .list i => pure !(← listItems i).isEmpty
      | _ => pure false
    if required then
      skipCase signOnlyName "no set of this SDK signs alone without requiring the hmac feature"
    else
      let mut held : Array (String × Value) := #[("refresh", .str "REFRESH01")]
      for sch in schemes do
        let sids ← TestUtility.slotIds sch
        for i in [0:sids.size] do
          held := held.push (sids[i]!, .str (if i == 0 then "SIGNID01" else "SIGNSECRET01"))
      let ep ← mkEndpoint
      let w ← mkWire
      let err ← attempt (← setClient w ep "auth/token"
        (← setOptions set held #[("providers", ← newList #[]), ("exchange", ← xopts)])) ent
      let sent ← w.sent.get
      let refreshed := (← ep.refreshed.get).size
      check (err.isNone && sent == 1 && refreshed == 0)
        s!"{signOnlyName}, and its request goes out ({err}, sent {sent}, refreshed {refreshed})"
      IO.println s!"secrets: a set with no scheme to place a refreshed token sent {sent} request(s) with the exchange on and refreshed {refreshed} token(s)"

/-- Each value given in code reaches its own scheme where two records meet
    as environment names. -/
def setGivenCase (ent : String) : SIO Nat := do
  let name := "secrets sets: each value given in code reaches its own scheme where two records meet as environment names"
  match (← firstWhere fun set schemes => do
      pure (1 < schemes.size && (← kinds schemes).all rawKinds.contains && envMeet (← TestUtility.setIds set))) with
  | none =>
    skipCase name "no set of this SDK sends two keys whose records meet as environment names"
    pure 0
  | some (set, schemes) =>
    let ids ← TestUtility.setIds set
    let ep ← mkEndpoint
    let w ← mkWire
    let err ← attempt (← setClient w ep "auth/token"
      (← setOptions set (ids.mapIdx fun i id => (id, Value.str ("GIVEN0" ++ toString i)))
        #[("providers", ← newList #[])])) ent
    let mut good := err.isNone
    let mut shown : Array String := #[]
    for sch in schemes do
      let sids ← TestUtility.slotIds sch
      let i := match sids[0]? with
        | some sid => (ids.findIdx? (· == sid)).getD ids.size
        | none => ids.size
      let want ← formed sch ("GIVEN0" ++ toString i)
      let got := ((← setSent w sch)[0]?).join
      good := good && got == some want
      shown := shown.push s!"{← gpS sch "name"}={got}"
    check good s!"{name} ({err}, {shown})"
    pure ids.size

/-- Each client scheme asks for its token with the scope its own exchange
    declares. -/
def setScopeCases (ent : String) : SIO Nat := do
  let name := "secrets sets: each client scheme asks for its token with the scope its own exchange declares"
  let mut count := 0
  for set in (← TestUtility.configSets) do
    let schemes ← TestUtility.setSchemesOf set
    let sch := (schemes[0]?).getD .noval
    let exchange ← gp sch "exchange"
    let scope ← gpS exchange "scope"
    if schemes.size != 1 || (← gpS sch "kind") != "client" || scope == "" then continue
    let slot ← gp sch "slot"
    let idId ← gpS slot "id"
    let secretId ← gpS slot "secret"
    let ep ← mkEndpoint
    let w ← mkWire
    let err ← attempt (← setClient w ep (tokenPathOf (some (← gpS exchange "url")))
      (← setOptions set #[(idId, .str "CLIENT01"), (secretId, .str "SECRET01")]
        #[("providers", ← newList #[]), ("exchange", ← xopts)])) ent
    let bodies ← (← sentFetchdefs ep).mapM (gp · "body")
    let field (body : Value) : Array String := match body with
      | .str b => ((b.splitOn "&").filter (·.startsWith "scope=")).toArray.map fun p => (p.drop 6).toString
      | _ => #[]
    check (err.isNone && bodies.map field == #[#[SecretsFeature.formPart scope]])
      s!"{name}: {← gpS set "name"} ({err}, {← ep.refreshed.get})"
    count := count + 1
  if count == 0 then
    skipCase name "no set of this SDK sends a client scheme whose exchange declares a scope"
  pure count

/-- A set the chain resolves in part is asked again on the next request: its
    key is missing from the chain at first, and held after. -/
def setAgainCases (ent : String) : SIO Nat := do
  let name := "secrets sets: a set the chain resolves in part is asked again on the next request"
  let mut count := 0
  for set in (← TestUtility.configSets) do
    let schemes ← TestUtility.setSchemesOf set
    let ks ← kinds schemes
    let mut refresher : Option Value := none
    let mut key : Option Value := none
    for (sch, k) in schemes.zip ks do
      if refreshingKinds.contains k && refresher.isNone && SdkUtility.isMapV (← gp sch "exchange") then
        refresher := some sch
      if rawKinds.contains k && key.isNone then key := some sch
    match schemes.size, refresher, key with
    | 2, some payer, some keySch =>
      let slot ← gp payer "slot"
      let kind ← gpS payer "kind"
      let idId ← gpS slot "id"
      let secretId ← gpS slot "secret"
      let refreshId ← gpS slot "refresh"
      let held : Array (String × Value) := if kind == "client" then
          #[(idId, .str "CLIENT01"), (secretId, .str "SECRET01")]
        else #[(refreshId, .str "REFRESH01")]
      let keyFile := envKey (((← TestUtility.slotIds keySch)[0]?).getD "")
      dropSecret keyFile
      let disk ← newMap #[("kind", .str "file"), ("name", .str "disk"), ("dir", .str SCRATCH)]
      let ep ← mkEndpoint
      ep.tokenPrefix.set "ACCESS0"
      let w ← mkWire
      let client ← setClient w ep (tokenPathOf (some (← gpS (← gp payer "exchange") "url")))
        (← setOptions set held #[("providers", ← newList #[disk]), ("exchange", ← xopts)])
      let first ← attempt client ent
      writeSecret keyFile "LATEKEY01"
      let second ← attempt client ent
      dropSecret keyFile
      let keySent ← setSent w keySch
      let refresherSent ← setSent w payer
      let late ← formed keySch "LATEKEY01"
      let access ← formed payer "ACCESS01"
      check (first.isNone && second.isNone && keySent == #[none, some late] &&
          refresherSent.extract 1 2 == #[some access])
        s!"{name}: {← gpS set "name"} ({first}, {second}, {keySent}, {refresherSent})"
      count := count + 1
    | _, _, _ => pure ()
  if count == 0 then
    skipCase name "no set of this SDK sends a key beside a scheme that refreshes its token"
  pure count

/-- As the auth step has it for the options' own credentials: what the caller
    sets stands in for the scheme it names, and under the first set's name
    gives way to another set the chain resolves. -/
def setCallerCases : SIO Unit := do
  let name := "secrets sets: what the caller sets goes out beside a set the chain resolves in part, and not beside another"
  -- Where a scheme sends, whatever a header's case.
  let named (sch : Value) : SIO TestUtility.At := do
    let (at', under) ← TestUtility.atOf sch
    pure (at', if at' == "header" then under.toLower else under)
  let callers (sch : Value) : SIO (Array (String × Value)) := do
    TestUtility.ways (← TestUtility.atOf sch) "CALLER01"
  let send (set sch : Value) (way : String × Value) (ids : Array String) :
      SIO (String × String × Value × Option String) := do
    let chain ← memoryOf (ids.map fun id => (envKey id, Value.str "CHAINED01"))
    let ep ← mkEndpoint
    let w ← mkWire
    let client ← setClient w ep "auth/token" (← setOptions set #[way]
      #[("providers", ← newList #[chain])])
    let under ← TestUtility.atOf sch
    discard <| TestUtility.operate client #[] (some under)
    let seen := s!"{name}: {← gpS set "name"}, {under.2}"
    let urls ← w.urls.get
    let hs ← sentHeaders w
    if urls.size != 1 || hs.size != 1 then
      return (s!"{seen} ({urls.size} requests)", "", .noval, some "?")
    pure (s!"{seen} ({urls[0]!})", urls[0]!, hs[0]!, ← setCarried urls[0]! hs[0]! sch)
  let sets ← TestUtility.configSets
  let first := (sets[0]?).getD .noval
  let firstName ← gpS first "name"
  let placing ← (← TestUtility.setSchemesOf first).filterM fun sch => do
    pure ((← gpS sch "kind") != "hmac")
  let taken ← placing.mapM named
  let mut several : Array Value := #[]
  let mut others : Array Value := #[]
  for set in sets do
    let schemes ← TestUtility.setSchemesOf set
    if !(← kinds schemes).all rawKinds.contains || envMeet (← TestUtility.setIds set) then continue
    if 1 < schemes.size then several := several.push set
    let theirs ← schemes.mapM named
    if (← gpS set "name") != firstName && !taken.isEmpty && !(theirs.any taken.contains) then
      others := others.push set
  if several.isEmpty && others.isEmpty then
    skipCase name "no set of this SDK leaves a name for the caller to set"
  let mut beside := 0
  for set in several do
    let schemes ← TestUtility.setSchemesOf set
    for i in [0:schemes.size] do
      let mut rest : Array Value := #[]
      let mut ids : Array String := #[]
      for j in [0:schemes.size] do
        if i != j then
          rest := rest.push schemes[j]!
          ids := ids ++ (← TestUtility.slotIds schemes[j]!)
      for way in (← callers schemes[i]!) do
        let (seen, url, hs, value) ← send set schemes[i]! way ids
        let wanted ← rest.mapM (formed · "CHAINED01")
        let got ← rest.mapM (setCarried url hs ·)
        check (value == some "CALLER01" && got == wanted.map some) s!"{seen}: {value}, {got}"
        beside := beside + 1
  let mut gave := 0
  for set in others do
    let ids ← TestUtility.setIds set
    for sch in placing do
      for way in (← callers sch) do
        let (seen, _, _, resolved) ← send set sch way ids
        check resolved.isNone s!"{seen}: resolved, {resolved}"
        let (alone, _, _, value) ← send set sch way #[]
        check (value == some "CALLER01") s!"{alone}: none resolved, {value}"
        gave := gave + 1
  IO.println (s!"secrets: the caller's credential went out beside {beside} set(s) resolved in part, " ++
    s!"gave way to {gave} other set(s), and went out for {gave} that resolved none")

def setResolveCases (ent : String) : SIO Unit := do
  let given ← setGivenCase ent
  let scopes ← setScopeCases ent
  let again ← setAgainCases ent
  IO.println s!"secrets: {given} value(s) given in code reached their own scheme, {scopes} token request(s) carried their scheme's scope, and {again} set(s) resolved in part were asked again"

def run (ent : String) : SIO Unit := do
  inactiveCases ent
  chainCases ent
  refusalCases ent
  recoveryCases ent
  vocabularyCases ent
  -- ---- the exchange ----------------------------------------------------
  --
  -- A LIVE client whose base transport answers the token endpoint itself and
  -- hands every other request to the counting wire: every refresh is
  -- recorded, and the tokens are numbered so a retry's header can be told
  -- from the first.
  let ep ← mkEndpoint
  let refreshChain ← memoryOf #[("REFRESH_TOKEN", .str "r1")]
  exchangeCases ent ep refreshChain
  exchangeEdgeCases ent ep refreshChain
  exchangeTransportCases ent
  expiryCases ent
  urlCases ent
  placementCases ent
  rotationCases ent
  carriedCase ent
  queryCookieCases ent
  grantCases ent
  bareCases ent
  setCases ent
  setRefreshCases ent
  setSignOnlyCase ent
  setResolveCases ent

def main : IO UInt32 := do
  let sctx ← mkCtx
  let go : SIO Unit := do
    match (← findListEntity) with
    | none => fail "secrets: no entity with a parameterless list op to drive - the suite cannot run"
    | some ent =>
      let noauth ← noAuth
      if noauth then
        IO.println "skip: secrets with auth on (this SDK's config declares no auth, so it places no credential)"
      else if !(← scheme).pinned then
        IO.println s!"skip: secrets with auth on ({TestUtility.unkeyedReason})"
      else
        run ent
        ownCases
        setCallerCases
      authOffCases ent noauth
    heapCases
  go.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"secrets: PASS {p}  FAIL {f}"
  if f > 0 || p == 0 then return 1 else return 0
