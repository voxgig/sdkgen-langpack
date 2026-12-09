/- ProjectName SDK construction test.

   How construction treats a client's credential, as this SDK's config
   describes it: a client built outside test mode with none of it, or only
   part of it where the project requires it, is refused; otherwise it is
   created, and its one request carries what it was given. -/

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import SdkFeatures
import SdkClient

open VoxgigStruct

initialize npass : IO.Ref Nat ← IO.mkRef 0
initialize nfail : IO.Ref Nat ← IO.mkRef 0

def gp := SdkUtility.gp
def gpS := SdkUtility.gpS

def ensure (cond : Bool) (msg : String) : SIO Unit := do
  unless cond do throw (IO.userError msg)

def hasSub (hay needle : String) : Bool := 1 < (hay.splitOn needle).length

def names (v : Value) : SIO (Array String) := do
  match v with
  | .list i => pure ((← listItems i).filterMap fun | .str n => some n | _ => none)
  | _ => pure #[]

def valueOf (name : String) : String := if name == "secret" then "s1" else "k1"

-- A base of its own, so no server variable is needed.
def keylessBase : String := "https://keyless.example.test"

def answer (status : Float) (text : String) : SIO (Value × Option Value) := do
  let resp ← newMap #[("status", .num status), ("statusText", .str text),
    ("body", ← emptyMap), ("headers", ← newMap #[("content-type", .str "application/json")])]
  pure (resp, none)

abbrev Sent := IO.Ref (Array (String × Value))

def recorder (calls : Sent) : SdkFeature.Fetcher := fun _ u f => do
  calls.modify (·.push (u, f))
  answer 200.0 "OK"

def optionsWith (extra : Array (String × Value)) : SIO Value :=
  newMap (#[("base", .str keylessBase)] ++ extra)

/-- The refusal's message, or "" where the client was created. -/
def refusal (opts : Value) (calls : Sent) : SIO String := do
  try
    let _ ← SdkRuntime.mkClientWith opts SdkConfig.configJson (recorder calls)
    pure ""
  catch e => pure (toString e)

/-- A `list` over a point of its own, through every stage an operation takes,
    with its failure kept on the call's context rather than thrown. -/
def listCall (client : Value) : SIO Value := do
  let ctrl ← newMap #[("throw", .bool false)]
  let ctx ← SdkRuntime.opContext client "keyless" "list" (← emptyMap) (← emptyMap) ctrl
  let point ← SdkJson.jsonRead r#"{"kind": "http", "method": "GET", "parts": ["keyless"],
    "args": {}, "select": {}, "transform": {"req": "`reqdata`", "res": "`body`"}}"#
  SdkUtility.sp (← gp ctx "out") "point" point
  let _ ← SdkRuntime.runOpStages client ctx (← IO.mkRef false)
  pure ctx

/-- The one request a client built from `opts` sends: its url and headers. -/
def oneRequest (opts : Value) : SIO (String × Array (String × String)) := do
  let calls : Sent ← IO.mkRef #[]
  let client ← SdkRuntime.mkClientWith opts SdkConfig.configJson (recorder calls)
  let result ← gp (← listCall client) "result"
  ensure (SdkUtility.truthy (← gp result "ok"))
    s!"the request failed: {← gpS (← gp result "err") "message"}"
  let sent ← calls.get
  ensure (1 == sent.size) s!"requests: {sent.size}"
  let (url, fd) := sent[0]!
  let headers ← gp fd "headers"
  let mut seen : Array (String × String) := #[]
  if SdkUtility.isMapV headers then
    for k in (← keysof headers) do
      match (← gp headers k) with
      | .str v => seen := seen.push (k.toLower, v)
      | _ => pure ()
  pure (url, seen)

/-- Where the scheme puts the credential, and under which name. -/
def placement (config : Value) : SIO (String × String) := do
  let auth ← gp (← gp config "options") "auth"
  let place := match (← gpS auth "in").toLower with
    | "" => "header"
    | p => p
  pure (place, ← gpS auth "name")

def queryParam (name url : String) : Option String :=
  match url.splitOn "?" with
  | _ :: q :: _ =>
    (q.splitOn "&").findSome? fun p =>
      match p.splitOn "=" with
      | k :: rest => if k == name then some ("=".intercalate rest) else none
      | _ => none
  | _ => none

def carriesNone (config : Value) (req : String × Array (String × String)) : SIO Unit := do
  let (url, seen) := req
  let (place, given) ← placement config
  let shown := s!"{url} {seen}"
  let named := if "header" == place && given != "" then #[given.toLower] else #[]
  for h in #["authorization", "cookie"] ++ named do
    ensure (!(seen.any (·.1 == h))) s!"{h} was sent: {shown}"
  let scheme (v : String) := ((v.toLower.splitOn " ").headD "")
  ensure (!(seen.any fun (_, v) => scheme v == "basic" || scheme v == "bearer"))
    s!"a credential header was sent: {shown}"
  if "query" == place && given != "" then
    ensure (queryParam given url).isNone s!"the credential parameter was sent: {shown}"

def carried (config : Value) (req : String × Array (String × String)) : SIO String := do
  let (url, seen) := req
  let (place, given) ← placement config
  if "query" == place then
    pure (match queryParam given url with
      | some v => given ++ "=" ++ v ++ " in the query"
      | none => "")
  else
    let name := if "cookie" == place then "cookie"
      else if given == "" then "authorization" else given.toLower
    pure (match seen.find? (·.1 == name) with
      | some (_, v) => name ++ ": " ++ v
      | none => "")

def keyless (config : Value) (credential : Array String) : SIO Unit := do
  let opts ← optionsWith #[]
  if !credential.isEmpty then
    let calls : Sent ← IO.mkRef #[]
    let msg ← refusal opts calls
    ensure (msg != "") "a client with no credential was created"
    for n in credential do ensure (hasSub msg n) s!"{n}: {msg}"
    ensure (hasSub msg "(\"auth\", .null)") msg
    ensure ((← calls.get).isEmpty) "a request was sent"
    IO.println ("keyless: refused without " ++ ", ".intercalate credential.toList)
    return
  carriesNone config (← oneRequest opts)
  IO.println "keyless: sent 1 request, no credential"

def authNull (config : Value) : SIO Unit := do
  carriesNone config (← oneRequest (← optionsWith #[("auth", .null)]))
  IO.println "keyless: with auth null, sent 1 request, no credential"

def partlySet (credential : Array String) : SIO Unit := do
  for missing in credential do
    let given := credential.filter (· != missing)
    let calls : Sent ← IO.mkRef #[]
    let msg ← refusal (← optionsWith (given.map fun n => (n, Value.str (valueOf n)))) calls
    ensure (msg != "") s!"a client without {missing} was created"
    ensure (hasSub msg ("set the " ++ missing ++ " option,")) msg
    ensure ((← calls.get).isEmpty) "a request was sent"
    IO.println ("keyless: refused without " ++ missing ++ ", given " ++ ", ".intercalate given.toList)

def keyedClient (config : Value) (credential : Array String) : SIO Unit := do
  let set := if credential.isEmpty then #["apikey"] else credential
  let req ← oneRequest (← optionsWith (set.map fun n => (n, Value.str (valueOf n))))
  let what ← carried config req
  ensure (what != "") s!"no credential was sent: {req.1} {req.2}"
  IO.println ("keyed: " ++ ", ".intercalate set.toList ++ " set, sent 1 request with " ++ what)

/-- The keyless client's request answered 401, through the stages an
    operation takes: the error names the options the scheme takes that the
    client has not set, and only those. With auth switched off it says that,
    and with a credential it reads as it always has. -/
def keyless401 (config : Value) (credential needs : Array String) : SIO Unit := do
  let lastSent : IO.Ref (Array (String × String)) ← IO.mkRef #[]
  let respond (extra : Array (String × Value)) : SIO String := do
    let stub : SdkFeature.Fetcher := fun _ _ f => do
      let headers ← gp f "headers"
      let mut seen : Array (String × String) := #[]
      if SdkUtility.isMapV headers then
        for k in (← keysof headers) do
          match (← gp headers k) with
          | .str v => seen := seen.push (k.toLower, v)
          | _ => pure ()
      lastSent.set seen
      answer 401.0 "Unauthorized"
    let client ← SdkRuntime.mkClientWith (← optionsWith extra) SdkConfig.configJson stub
    let result ← gp (← listCall client) "result"
    let err ← gp result "err"
    let code ← gpS err "code"
    let msg ← gpS err "message"
    ensure ("request_status" == code) s!"{code}: {msg}"
    ensure ((← gp result "status") == .num 401.0) s!"status: {← stringify (← gp result "status")}"
    pure msg
  let expect (got want : String) : SIO Unit :=
    ensure (got == want) s!"expected: {want}\n  actual:   {got}"
  let bare := "request: 401: Unauthorized"
  let unset (ns : Array String) : String :=
    ": the " ++ " and ".intercalate ns.toList ++
      (if 1 < ns.size then " options are" else " option is") ++ " not set"
  if credential.isEmpty then
    expect (← respond #[]) (if needs.isEmpty then bare else bare ++ unset needs)
    IO.println ("keyless: 401 names " ++
      (if needs.isEmpty then "no option" else " and ".intercalate needs.toList))
    if 1 < needs.size then
      let set := needs.extract 1 needs.size
      expect (← respond (set.map fun n => (n, Value.str "k1"))) (bare ++ unset (needs.extract 0 1))
      IO.println ("keyless: 401 with " ++ " and ".intercalate set.toList ++ " set names " ++ needs[0]!)
  if !needs.isEmpty then
    expect (← respond #[("auth", .null)]) (bare ++ ": auth is switched off for this client")
    IO.println "keyless: 401 with auth off says so"
  let keys := if needs.isEmpty then #["apikey"] else needs
  let keyed ← respond (keys.map fun n => (n, Value.str "k1"))
  expect keyed bare
  IO.println ("keyless: 401 with a credential reads " ++ keyed)
  if !credential.isEmpty then return

  -- The caller's own header under the scheme's name, its first letter upper
  -- case: where it went out, the refusal names no option.
  let (place, name) ← placement config
  let lower := (if name == "" then (if needs.isEmpty then "" else "authorization") else name).toLower
  if "header" != place || lower == "" then
    IO.println "keyless: 401 with the caller's own header: none, the scheme places no header"
    return
  let own := lower.capitalize
  let mut sent := 0
  let mut read := 0
  let mut removed := 0
  for off in #[(#[] : Array (String × Value)), #[("auth", .null)]] do
    let said ← respond (#[("headers", ← newMap #[(own, .str "OWN01")])] ++ off)
    if (← lastSent.get).any (· == (lower, "OWN01")) then
      sent := sent + 1
      ensure (said == bare) s!"{own} went out, yet the refusal reads: {said}"
      read := read + 1
    else
      removed := removed + 1
      ensure (needs.isEmpty || (said.startsWith (bare ++ ": "))) said
  IO.println (s!"keyless: 401 with the caller's own header: sent {sent}, bare {read}" ++
    (if 0 < removed then s!", removed {removed}" else ""))

def run (name : String) (act : SIO Unit) : SIO Unit := do
  try
    act
    npass.modify (· + 1)
  catch e =>
    nfail.modify (· + 1)
    IO.println s!"FAIL - {name}: {e}"

def main : IO UInt32 := do
  let sctx ← mkCtx
  let go : SIO Unit := do
    let config ← SdkJson.jsonRead SdkConfig.configJson
    let credential ← names (← gp config "credential")
    let mut keyed := false
    for n in #["apikey", "secret"] do
      if (← gpS (← gp config "options") n) != "" then keyed := true
    if keyed then
      IO.println "keyless: skipped, this SDK's config sets a credential"
    else
      run "keyless" (keyless config credential)
      run "keyless with auth null" (authNull config)
      if 1 < credential.size then run "credential partly set" (partlySet credential)
      else IO.println "keyless: partly set skipped, the config names fewer than two options"
      if SdkUtility.isMapV (← gp (← gp config "options") "auth") then
        run "credential set" (keyedClient config credential)
      else IO.println "keyed: skipped, this SDK's config declares no auth"
      run "keyless 401" (keyless401 config credential (← names (← gp config "needs")))
  go.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"construction: PASS {p}  FAIL {f}"
  if f > 0 then return 1 else return 0
