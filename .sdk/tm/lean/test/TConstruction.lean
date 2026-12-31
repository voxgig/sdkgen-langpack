/- ProjectName SDK construction test.

   How construction treats a client's options, as this SDK's config describes
   them: a client built outside test mode with none of its credential, or only
   part of it where the project requires it, is refused; otherwise it is
   created, and its one request carries what it was given. An option at a key
   it has left, in a form it had, retired, or a credential no scheme reads is
   refused before anything else, naming the deepest such key. A write into the
   options a caller can reach changes no request.

   A construction error here is an IO error, which holds its message alone:
   these tests read its words, and the SDK's name it begins with marks it as
   the SDK's own refusal rather than another failure. -/

import VoxgigStruct
import SdkJson
import SdkTypes
import SdkOption
import SdkUtility
import SdkFeature
import SdkFeatures
import SdkClient
import TestUtility

open VoxgigStruct
open SdkTypes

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

-- A base of its own, so the client takes the first scheme, not a server's.
def keylessBase : String := "https://keyless.example.test"

def answer (status : Float) (text : String) : SIO (Value × Option Value) := do
  let resp ← newMap #[("status", .num status), ("statusText", .str text),
    ("body", ← emptyMap), ("headers", ← newMap #[("content-type", .str "application/json")])]
  pure (resp, none)

abbrev Sent := IO.Ref (Array (String × Value))

def recorder (calls : Sent) : SdkFeature.Fetcher := fun _ u f => do
  calls.modify (·.push (u, f))
  answer 200.0 "OK"

/-- The headers a transport was given, by lower-cased name. -/
def headersOf (headers : Value) : SIO (Array (String × String)) := do
  let mut seen : Array (String × String) := #[]
  if SdkUtility.isMapV headers then
    for k in (← keysof headers) do
      match (← gp headers k) with
      | .str v => seen := seen.push (k.toLower, v)
      | _ => pure ()
  pure seen

/-- The options the first scheme reads its credential from. -/
def bound : SIO (Array String) := do pure ((← TestUtility.boundIds).extract 0 2)

/-- Options holding a value at each of these paths. -/
def holding (paths : Array String) (v : Value) : SIO Value := do
  let out ← emptyMap
  for p in paths do TestUtility.placeAt out p v
  pure out

/-- These options with auth switched off, at the path this SDK sets it. -/
def offWith (opts : Value) : SIO Value := do
  let out ← match opts with
    | .map _ => clone opts
    | _ => emptyMap
  TestUtility.placeAt out (TestUtility.pathOf "auth.active") (.bool false)
  pure out

def off : SIO Value := offWith .noval

/-- Options switching a feature on or off. -/
def featureSwitch (name : String) (on : Bool) : SIO Value :=
  TestUtility.nested #[("feature." ++ name ++ ".active", .bool on)]

def secretsSwitch : Bool → SIO Value := featureSwitch "secrets"

/-- The name of the probe config's first server: the example of a required
    `server.name`, which the suite fills in. -/
def firstServer : SIO String := do
  let e := SdkOption.entry "server.name"
  if !e.required then return "production"
  match (← TestUtility.sampleOf e) with
  | .str name => pure name
  | _ => pure "production"

/-- A config of its own: a credential required, two servers, one templated. -/
def probeConfig : SIO Value := do
  let options ← TestUtility.filled (← TestUtility.atPath (← TestUtility.nested #[
    ("base", .str "https://{region}.api.example.test"), ("server.variable.region", .str "eu")]))
  let production ← newMap #[("name", .str (← firstServer)),
    ("url", .str "https://{region}.api.example.test"), ("variables", ← newMap #[("region", .str "eu")])]
  let sandbox ← newMap #[("name", .str "sandbox"), ("url", .str "https://sandbox.example.test")]
  newMap #[("main", ← newMap #[("name", .str "Probe")]),
    ("feature", ← newMap #[("secrets", ← emptyMap), ("test", ← emptyMap)]),
    ("options", options), ("servers", ← newList #[production, sandbox]),
    ("credential", ← newList ((← bound).map fun id => .str (SdkOption.path id)))]

/-- The same with station generated beside secrets. -/
def stationConfig : SIO Value := do
  let config ← probeConfig
  SdkUtility.sp (← gp config "feature") "station" (← emptyMap)
  pure config

/-- What resolving gives options at this SDK's paths, under the probe config. -/
def made (opts : Value) : SIO Value := do
  pure (← SdkUtility.resolveOptions (← probeConfig) opts).opts

/-- The same for options a test writes where the generator sets them. A base or
    a scheme filled in here would replace the config's. -/
def construct (opts : Value) : SIO Value := do
  let left := #["base", "auth.scheme"].map TestUtility.pathOf
  TestUtility.atHome (← made (← TestUtility.filled (← TestUtility.atPath opts) left))

/-- The refusal's message, or none where nothing was refused. -/
def thrown (act : SIO Unit) : SIO (Option String) := do
  try
    act
    pure none
  catch e => pure (some (toString e))

/-- Construction under the probe config refused, in these words. The
    validator's own message is the one refusal not prefixed with the SDK's name. -/
def refused (opts : Value) (code : String) (words : Array String) : SIO Unit := do
  let shown ← stringify opts
  match (← thrown (do let _ ← construct opts)) with
  | none => throw (IO.userError s!"construction was not refused ({code}): {shown}")
  | some msg =>
    if code != "options_invalid" then
      ensure (msg.startsWith "Probe: ") s!"{code}: not the SDK's own refusal: {msg}"
    for w in words do ensure (hasSub msg w) s!"{code}: {w}: {msg}"

/-- Options as a caller sets them: a base, and these pairs at their paths. -/
def optionsWith (extra : Array (String × Value)) : SIO Value := do
  TestUtility.atPath (← TestUtility.nested (#[("base", .str keylessBase)] ++ extra))

/-- A live client of options at this SDK's paths, over a transport of the
    test's own. -/
def liveOver (opts : Value) (base : SdkFeature.Fetcher) : SIO Value := do
  SdkRuntime.mkClientWith (← TestUtility.withRequired opts) SdkConfig.configJson base

/-- The refusal's message, or "" where the client was created. -/
def refusal (opts : Value) (calls : Sent) : SIO String := do
  pure ((← thrown (do let _ ← liveOver opts (recorder calls))).getD "")

/-- What the one request of a call carried: its URL, and its headers as they
    are, each spelling of a name an entry. -/
def wireOf (calls : Sent) (ctx : Value) : SIO (String × Value) := do
  let result ← gp ctx "result"
  ensure (SdkUtility.truthy (← gp result "ok"))
    s!"the request failed: {← gpS (← gp result "err") "message"}"
  let sent ← calls.get
  ensure (1 == sent.size) s!"requests: {sent.size}"
  let (url, fd) := sent[0]!
  pure (url, ← gp fd "headers")

def shownWire (wire : String × Value) : SIO String := do
  pure s!"{wire.1} {← stringify wire.2}"

/-- The one request a client sent for a call: its url and headers. -/
def requestOf (client : Value) (calls : Sent) (headers : Value := .noval) :
    SIO (String × Array (String × String)) := do
  let own := if SdkUtility.isMapV headers then #[("headers", headers)] else #[]
  let (url, given) ← wireOf calls (← TestUtility.operate client own)
  pure (url, ← headersOf given)

def oneRequest (opts : Value) : SIO (String × Array (String × String)) := do
  let calls : Sent ← IO.mkRef #[]
  requestOf (← liveOver opts (recorder calls)) calls

/-- What one request of a client of these pairs carried. -/
def sentWith (pairs : Array (String × Value)) : SIO (String × Array (String × String)) := do
  oneRequest (← optionsWith pairs)

/-- A client of these options, and what its one request carried, the call as
    `TestUtility.operate` makes it. -/
def wireGiven (opts : Value) (ctrl : Array (String × Value) := #[])
    (named : Option TestUtility.At := none) (given : Array (String × Value) := #[])
    (path : String := "probe") : SIO (Value × String × Value) := do
  let calls : Sent ← IO.mkRef #[]
  let client ← liveOver opts (recorder calls)
  let wire ← wireOf calls (← TestUtility.operate client ctrl named given path)
  pure (client, wire)

/-- Why a config that starts a feature resolving the credential leaves the
    keyless tests nothing to prove. -/
def resolvedWhy : SIO (Option String) := do
  let calls : Sent ← IO.mkRef #[]
  let client ← liveOver (← optionsWith #[TestUtility.authOff]) (recorder calls)
  let found ← TestUtility.resolver (← Sdk.options client)
  pure (found.map fun name => "keyless: skipped, the " ++ name ++ " feature resolves the credential")

/-- A list the first scheme gives, else the config's. -/
def schemeNames (first config : Value) (key : String) : SIO (Array String) := do
  match (← if SdkUtility.isMapV first then gp first key else pure .noval) with
  | l@(.list _) => names l
  | _ => names (← gp config key)

/-- The first scheme's placement, else the config's. -/
def authOf (first config : Value) : SIO Value := do
  let v ← if SdkUtility.isMapV first then gp first "auth" else pure .noval
  if SdkUtility.isMapV v then return v
  let a ← SdkOption.readIn (← gp config "options") "auth"
  if SdkUtility.isMapV a then pure a else emptyMap

/-- Where a placement puts the credential, and under which name. -/
def whereOf (auth : Value) : SIO String := do
  match (← if SdkUtility.isMapV auth then gp auth "in" else pure .noval) with
  | .str s => pure (if s == "" then "header" else s.toLower)
  | _ => pure "header"

def givenOf (auth : Value) : SIO String := do
  if SdkUtility.isMapV auth then gpS auth "name" else pure ""

/-- Where each scheme that places a credential puts it: a signer signs. -/
def placersOf (schemes : Array Value) : SIO (Array TestUtility.At) := do
  (← schemes.filterM fun s => do pure ((← gpS s "kind") != "hmac")).mapM TestUtility.atOf

def alike (one two : TestUtility.At) : Bool :=
  let fold (under : TestUtility.At) : TestUtility.At :=
    (under.1, if under.1 == "header" then under.2.toLower else under.2)
  fold one == fold two

/-- Which of these places a set sends a credential at: of those alike, the last. -/
def sending (places : Array TestUtility.At) : Array Nat :=
  (Array.range places.size).filter fun i =>
    !((places.extract (i + 1) places.size).any (alike places[i]!))

/-- Which of these places are alike to no other. -/
def unshared (places : Array TestUtility.At) : Array Nat :=
  (sending places).filter fun i => !((places.extract 0 i).any (alike places[i]!))

def queryParam (name url : String) : Option String :=
  match url.splitOn "?" with
  | _ :: q :: _ =>
    (q.splitOn "&").findSome? fun p =>
      match p.splitOn "=" with
      | k :: rest => if k == name then some ("=".intercalate rest) else none
      | _ => none
  | _ => none

def carriesNone (auth : Value) (req : String × Array (String × String)) : SIO Unit := do
  let (url, seen) := req
  let at' ← whereOf auth
  let given ← givenOf auth
  let shown := s!"{url} {seen}"
  let named := if "header" == at' && given != "" then #[given.toLower] else #[]
  for h in #["authorization", "cookie"] ++ named do
    ensure (!(seen.any (·.1 == h))) s!"{h} was sent: {shown}"
  let scheme (v : String) := ((v.toLower.splitOn " ").headD "")
  ensure (!(seen.any fun (_, v) => scheme v == "basic" || scheme v == "bearer"))
    s!"a credential header was sent: {shown}"
  if "query" == at' && given != "" then
    ensure (queryParam given url).isNone s!"the credential parameter was sent: {shown}"

/-- Where the scheme puts the credential, and what went there. -/
def carried (auth : Value) (req : String × Array (String × String)) : SIO String := do
  let (url, seen) := req
  let at' ← whereOf auth
  let given ← givenOf auth
  if "query" == at' then
    pure (match queryParam given url with
      | some v => given ++ "=" ++ v ++ " in the query"
      | none => "")
  else
    let name := if "cookie" == at' then "cookie"
      else if given == "" then "authorization" else given.toLower
    pure (match seen.find? (·.1 == name) with
      | some (_, v) => name ++ ": " ++ v
      | none => "")

def noCredential : SIO Unit := do
  let credential := (← bound).map SdkOption.path
  refused (← emptyMap) "auth_required"
    #["set the " ++ " and ".intercalate credential.toList ++ " option",
      "set " ++ SdkOption.path "auth.active" ++ " to false"]
  if 1 < credential.size then
    let lastOne := "the " ++ credential.back! ++ " option"
    refused (← holding credential.pop (.str "k1")) "auth_required" #[lastOne]
    let blank ← holding credential.pop (.str "k1")
    TestUtility.placeAt blank credential.back! (.str "")
    refused blank "auth_required" #[lastOne]
  refused (← secretsSwitch false) "auth_required" #[]

def exemptions : SIO Unit := do
  let cases := #[← TestUtility.nested (← TestUtility.credentialPairs none (.str "k1") (.str "s1")),
    ← off, ← TestUtility.nested #[("test.active", .bool true)],
    ← TestUtility.nested #[("feature.test.active", .bool true)], ← secretsSwitch true]
  for opts in cases do
    let _ ← construct opts

/-- Station places the credential at the transport, as secrets does. -/
def stationExempts : SIO Unit := do
  let resolved (opts : Value) : SIO Unit := do
    let _ ← SdkUtility.resolveOptions (← stationConfig) opts
  let on ← TestUtility.filled (← TestUtility.atPath (← featureSwitch "station" true))
  let sleeping ← TestUtility.filled (← TestUtility.atPath (← featureSwitch "station" false))
  resolved on
  let msg := (← thrown (resolved sleeping)).getD "no refusal"
  ensure (hasSub msg "the API requires a credential") msg
  refused (← featureSwitch "station" false) "auth_required" #["the API requires a credential"]
  refused (← featureSwitch "station" true) "feature_unknown" #["no feature is named 'station'"]
  let found ← #[on, sleeping].mapM TestUtility.resolver
  ensure (found == #[some "station", none]) s!"{found}"

def namesServer : SIO Unit := do
  let expect (pairs : Array (String × Value)) (want : String) : SIO Unit := do
    let opts ← offWith (← TestUtility.nested pairs)
    let shown ← stringify opts
    let base ← gpS (← construct opts) "base"
    ensure (want == base) s!"{shown}: {base}"
  let first ← firstServer
  expect #[("server.name", .str "sandbox")] "https://sandbox.example.test"
  expect #[("server.name", .str first)] "https://eu.api.example.test"
  expect #[("server.name", .str "sandbox"), ("base", .str "http://localhost:9000")] "http://localhost:9000"
  expect #[] "https://eu.api.example.test"
  expect #[("server.variable", ← newMap #[("region", .str "us")])] "https://us.api.example.test"
  refused (← offWith (← TestUtility.nested #[("server.name", .str "prod")])) "server_unknown"
    #["'prod'", first ++ ", sandbox"]
  refused (← offWith (← TestUtility.nested #[("server.name", .str "prod"), ("test.active", .bool true)]))
    "server_unknown" #[]

def serverVariable : SIO Unit := do
  refused (← offWith (← TestUtility.nested #[("server.variable.region", .str "")])) "server_var_required"
    #["the server variable 'region' is required", "https://{region}.api.example.test",
      "pass { server: { variable: { region: '...' } } } in the SDK options"]
  let out ← construct (← TestUtility.nested #[("server.variable.region", .str ""), ("test.active", .bool true)])
  let base ← gpS out "base"
  ensure ("https://test-region.api.example.test" == base) base

def invalidOption : SIO Unit := do
  refused (← offWith (← TestUtility.nested #[("base", ← newMap #[("zz", .str "ZZVALUE1")])]))
    "options_invalid" #["base", "ZZVALUE1"]
  -- The value is a credential where the SDK takes one, else a value to clean.
  let mut secret ← TestUtility.credentialPairs none (.str "ZZSECRET1") (.str "s1")
  if secret.isEmpty then secret := #[("clean.values", ← newList #[.str "ZZSECRET1"])]
  let given ← TestUtility.nested (secret ++ #[("base", ← newMap #[("zz", .str "ZZSECRET1")])])
  match (← thrown (do let _ ← construct given)) with
  | none => throw (IO.userError "an invalid base was taken")
  | some msg => ensure (!(hasSub msg "ZZSECRET1")) msg

def featureUnknown : SIO Unit := do
  refused (← offWith (← TestUtility.nested #[("feature.nosuch.active", .bool true)])) "feature_unknown"
    #["no feature is named 'nosuch'", "the SDK generates secrets, test"]
  let item ← newMap #[("active", .bool true), ("name", .str "nosuch")]
  refused (← offWith (← TestUtility.nested #[("feature", ← newList #[item])])) "feature_unknown"
    #["'nosuch'"]
  refused (← TestUtility.nested #[("feature.nosuch.active", .bool true),
    ("feature.secrets.active", .bool true)]) "feature_unknown" #["'nosuch'"]
  refused (← offWith (← TestUtility.nested #[("clean.values", ← newList #[.str "nosuch"]),
    ("feature.nosuch.active", .bool true)])) "feature_unknown" #["no feature is named '[redacted]'"]
  let _ ← construct (← offWith (← TestUtility.nested #[("feature.nosuch.active", .bool false)]))
  let _ ← construct (← offWith (← TestUtility.nested #[("feature.nosuch", ← emptyMap)]))
  let carrier ← offWith (← TestUtility.nested #[("feature.nosuch.active", .bool true),
    ("extend", ← newList #[← newMap #[("name", .str "nosuch")]])])
  match (SdkOption.entry "extend").retired with
  | none => let _ ← construct carrier
  | some _ => refused carrier "option_retired" #["the extend option is retired"]

def keyless (placing : Array Value) (required : Array String) : SIO Unit := do
  let opts ← optionsWith #[]
  if required.isEmpty then
    let req ← oneRequest opts
    for auth in placing do carriesNone auth req
    IO.println "keyless: sent 1 request, no credential"
    return
  let calls : Sent ← IO.mkRef #[]
  let msg ← refusal opts calls
  ensure (msg != "") "a client with no credential was created"
  for n in required do ensure (hasSub msg n) s!"{n}: {msg}"
  ensure (hasSub msg ("set " ++ SdkOption.path "auth.active" ++ " to false")) msg
  ensure ((← calls.get).isEmpty) "a request was sent"
  IO.println ("keyless: refused without " ++ ", ".intercalate required.toList)

def keylessOff (auth : Value) : SIO Unit := do
  carriesNone auth (← oneRequest (← optionsWith #[TestUtility.authOff]))
  IO.println "keyless: with auth off, sent 1 request, no credential"

/-- The first set named, so that the refusal names only its options. -/
def partlySet (name : String) (required : Array String) : SIO Unit := do
  for missing in required do
    let given := required.filter (· != missing)
    let calls : Sent ← IO.mkRef #[]
    let named : Array (String × Value) := if name == "" then #[] else #[("auth.scheme", .str name)]
    let msg ← refusal (← optionsWith (given.map (fun n => (n, Value.str "k1")) ++ named)) calls
    ensure (msg != "") s!"a client without {missing} was created"
    ensure (hasSub msg ("set the " ++ missing ++ " option,")) msg
    ensure ((← calls.get).isEmpty) "a request was sent"
    IO.println ("keyless: refused without " ++ missing ++ ", given " ++ ", ".intercalate given.toList)

def keyedClient (auth : Value) (required : Array String) : SIO Unit := do
  let ids ← bound
  let set := if required.isEmpty then (ids.extract 0 1).map SdkOption.path else required
  let second := ids[1]?.map SdkOption.path
  let placed ← optionsWith #[]
  for n in set do
    TestUtility.placeAt placed n (.str (if second == some n then "s1" else "k1"))
  let calls : Sent ← IO.mkRef #[]
  let req ← requestOf (← liveOver placed (recorder calls)) calls
  let what ← carried auth req
  ensure (what != "") s!"no credential was sent: {req.1} {req.2}"
  IO.println ("keyed: " ++ ", ".intercalate set.toList ++ " set, sent 1 request with " ++ what)

/-- What an unauthorized answer says where these schemes lack these options, and
    the feature that would place a credential for one of them. -/
def unsetSaid (schemes : Array Value) (lacked : Array String) : SIO String := do
  let many : Bool := 1 < lacked.size
  let mut inactive := ""
  for scheme in schemes do
    let lacks := (← TestUtility.slotIds scheme).any fun id => lacked.contains (SdkOption.path id)
    if let .str f := (← gp scheme "feature") then
      if lacks && inactive == "" then
        inactive := (if many then ", and" else " and") ++ " the " ++ f ++ " feature is not active"
  let listed := if many then
      ", ".intercalate lacked.toList.dropLast ++ " and " ++ (lacked.back?).getD ""
    else (lacked[0]?).getD ""
  pure (": the " ++ listed ++ (if many then " options are" else " option is") ++ " not set" ++ inactive)

/-- The keyless client's request answered 401, through the stages an
    operation takes: the error names the options the scheme takes that the
    client has not set, and only those. With auth switched off it says that,
    and with a credential it reads as it always has. -/
def keyless401 (schemes : Array Value) (auth : Value) (required needs : Array String) : SIO Unit := do
  let under ← TestUtility.authAt auth
  let lastSent : IO.Ref (String × Value) ← IO.mkRef ("", Value.noval)
  let respond (pairs : Array (String × Value)) : SIO String := do
    let stub : SdkFeature.Fetcher := fun _ u f => do
      lastSent.set (u, ← gp f "headers")
      answer 401.0 "Unauthorized"
    let placed ← optionsWith #[]
    for (p, v) in pairs do TestUtility.placeAt placed p v
    let client ← liveOver placed stub
    let result ← gp (← TestUtility.operate client #[] (some under)) "result"
    let err ← gp result "err"
    let code ← gpS err "code"
    let msg ← gpS err "message"
    ensure ("request_status" == code) s!"{code}: {msg}"
    ensure ((← gp result "status") == .num 401.0) s!"status: {← stringify (← gp result "status")}"
    pure msg
  let expect (got want : String) : SIO Unit :=
    ensure (got == want) s!"expected: {want}\n  actual:   {got}"
  let bare := "request: 401: Unauthorized"
  let authoff := #[(SdkOption.path "auth.active", Value.bool false)]
  let k1 (ns : Array String) : Array (String × Value) := ns.map fun n => (n, .str "k1")
  if required.isEmpty then
    let hint ← if needs.isEmpty then pure "" else unsetSaid schemes needs
    expect (← respond #[]) (bare ++ hint)
    IO.println ("keyless: 401 names " ++
      (if needs.isEmpty then "no option" else " and ".intercalate needs.toList))
    if 1 < needs.size then
      let set := needs.extract 1 needs.size
      expect (← respond (k1 set)) (bare ++ (← unsetSaid schemes (needs.extract 0 1)))
      IO.println ("keyless: 401 with " ++ " and ".intercalate set.toList ++ " set names " ++ needs[0]!)
  if !needs.isEmpty then
    expect (← respond authoff) (bare ++ ": auth is switched off for this client")
    IO.println "keyless: 401 with auth off says so"
  let mut keys := k1 needs
  if needs.isEmpty then
    keys := (← TestUtility.credentialPairs none (.str "k1") .noval).map fun (id, v) => (SdkOption.path id, v)
  let keyed ← respond keys
  expect keyed bare
  IO.println ("keyless: 401 with a credential reads " ++ keyed)
  if !required.isEmpty then return

  -- What the caller sets under the scheme's name goes out where the client
  -- places no credential and gives way to the one it places, once either way,
  -- and the refusal names no option. A set of several schemes has no one name.
  if 1 < schemes.size || ((← givenOf auth) == "" && needs.isEmpty) then
    IO.println "keyless: 401 with the caller's own credential: none, the first set has no one name"
    return
  let beside : Array (String × Array (String × Value) × Bool) :=
    #[("no credential", #[], false), ("auth off", authoff, false), ("a credential", keys, true)]
  let mut sent := 0
  let mut replaced := 0
  for (option, own) in (← TestUtility.ways under "OWN01") do
    for (what, pairs, held) in beside do
      let said ← respond (#[(SdkOption.path option, own)] ++ pairs)
      let wire ← lastSent.get
      let values ← TestUtility.carriesAt wire under
      let seen := s!"{what}: {← shownWire wire}"
      ensure (if held then values.size == 1 && !(values.any (hasSub · "OWN01"))
        else values == #["OWN01"]) seen
      ensure (said == bare) s!"{seen}, yet the refusal reads: {said}"
      if held then replaced := replaced + 1 else sent := sent + 1
  IO.println (s!"keyless: 401 with the caller's own {under.1}: sent {sent}, replaced {replaced}, " ++
    s!"bare {sent + replaced}")

/-- A case the constructor refuses before it validates anything: the
    options, the code, the key it names and the words after it. -/
structure Case where
  opts : SIO Value
  code : String
  at' : String
  text : String

def movedCases : Array Case := Id.run do
  let mut taken : Array (String × Array String) := #[]
  for e in SdkOption.entries do
    if e.active then
      for was in e.was do
        match taken.findIdx? (·.1 == was) with
        | some i => taken := taken.modify i fun (w, ps) => (w, ps.push e.path)
        | none => taken := taken.push (was, #[e.path])
  return (taken.qsort (fun a b => a.1 < b.1)).map fun (was, paths) =>
    { opts := holding #[was] (.str "sample"), code := "option_moved", at' := was,
      text := "has moved: set " ++ " or ".intercalate (paths.qsort (· < ·)).toList ++ " instead" }

/-- The form a value had, as the option's record writes it. -/
def literal (text : String) : Value :=
  let digits := if text.startsWith "-" then String.ofList (text.toList.drop 1) else text
  if text == "null" then .null
  else if !digits.isEmpty && digits.all Char.isDigit then
    .num (match text.toInt? with
      | some n => Float.ofInt n
      | none => 0.0)
  else if 2 <= text.length && (text.startsWith "'" || text.startsWith "\"") then
    .str (String.ofList (text.toList.drop 1).dropLast)
  else .str text

def sample (kind : String) : SIO Value := do
  match kind with
  | "string" => pure (.str "prod")
  | "map" => newMap #[("region", .str "eu")]
  | _ => pure .null

def earlierCases : Array Case := Id.run do
  let mut out : Array Case := #[]
  for e in SdkOption.entries do
    if e.active then
      if let some ea := e.earlier then
        let value : SIO Value := if ea.code == "option_retyped" then
            pure (literal (((ea.text.splitOn " in place of ").getLast?).getD ""))
          else sample ea.kind
        out := out.push { opts := do holding #[ea.path] (← value), code := ea.code,
                          at' := ea.path, text := ea.text }
  return out

def retiredCases : Array Case :=
  SdkOption.entries.filterMap fun e => e.retired.map fun why =>
    { opts := holding #[e.path] (.bool true), code := "option_retired", at' := e.path,
      text := "is retired: " ++ why }

/-- A credential no scheme reads, at its path or at a former path that only
    such options list, the first of them in the table giving the reason. -/
def unusedCases : Array Case := Id.run do
  let listed := (SdkOption.entries.filter (·.active)).flatMap (·.was)
  let mut seen : Array String := #[]
  let mut out : Array Case := #[]
  for e in SdkOption.entries.insertionSort (fun a b => a.slot < b.slot) do
    if let some why := e.unused then
      for at' in #[e.path] ++ e.was do
        if !(listed.contains at') && !(seen.contains at') then
          seen := seen.push at'
          out := out.push { opts := holding #[at'] (.str "sample"), code := "option_unused",
                            at' := at', text := "is not used: " ++ why }
  return out

/-- A path an active option lists is refused as moved, though an unused
    option sits at it. -/
def unusedTaken : Array Case :=
  SdkOption.entries.filterMap fun e =>
    if e.unused.isSome then movedCases.find? (·.at' == e.path) else none

def refusedMsg (opts : Value) : SIO String := do
  pure ((← thrown (do let _ ← made opts)).getD "")

def checkCases (cases : Array Case) : SIO Unit := do
  let mut failed : Array String := #[]
  for k in cases do
    let opts ← k.opts
    let shown ← stringify opts
    let wording := ": the " ++ k.at' ++ " option " ++ k.text
    let msg ← refusedMsg opts
    if !(msg.startsWith "Probe: ") || !(msg.endsWith wording) then
      failed := failed.push s!"{shown}: wanted {k.code} ending {wording}, got {msg}"
  ensure failed.isEmpty ("\n".intercalate failed.toList)

def movedTest : SIO Unit := do
  let cases := movedCases ++ earlierCases.filter (·.code == "option_moved")
  ensure (!cases.isEmpty) "this SDK's table moves no option"
  checkCases cases
  let twice := (cases.filter fun k => hasSub k.text " or ").size
  IO.println s!"moved: refused {cases.size} key(s), {twice} naming more than one option"

def retypedTest : SIO Unit := do
  let cases := earlierCases.filter (·.code == "option_retyped")
  ensure (!cases.isEmpty) "this SDK's table retypes no option"
  let mut forms : Array String := #[]
  for k in cases do
    forms := forms.push (SdkOption.kindOf (← SdkOption.walkKeys (← k.opts) (k.at'.splitOn ".").toArray))
  ensure (forms.contains "string" && forms.contains "null") s!"{forms}"
  checkCases cases
  IO.println s!"retyped: refused {cases.size} value(s)"

def retiredTest : SIO Unit := do
  ensure (!retiredCases.isEmpty) "this SDK's table retires no option"
  checkCases retiredCases
  IO.println s!"retired: refused {retiredCases.size} option(s)"

def unusedTest : SIO Unit := do
  checkCases (unusedCases ++ unusedTaken)
  IO.println s!"unused: refused {unusedCases.size} key(s), {unusedTaken.size} an active option took over"

/-- Given several keys it refuses, the constructor names the deepest, and of
    keys as deep, the first in the option table. -/
def deepestTest : SIO Unit := do
  let ending (k : Case) : String := ": the " ++ k.at' ++ " option " ++ k.text
  let all := movedCases ++ retiredCases
  let shownAll := all.map (·.at')
  let some pre := movedCases.find? (·.at' == "prefix") | throw (IO.userError s!"{shownAll}")
  let some suf := movedCases.find? (·.at' == "suffix") | throw (IO.userError s!"{shownAll}")
  let some basic := retiredCases.find? (·.at' == "auth.basic") | throw (IO.userError s!"{shownAll}")
  let msg ← refusedMsg (← TestUtility.nested #[("prefix", .str "x"), ("auth.basic", .bool true)])
  ensure (msg.endsWith (ending basic)) msg
  let slotOf (at' : String) : Int := Id.run do
    let mut found : Int := 0
    for e in SdkOption.entries do
      if e.retired.isSome && e.path == at' then found := e.slot
      if e.active && e.was.contains at' then found := e.slot
    return found
  -- A shallow key early in the table and a deeper one after it: the first
  -- in the table alone would name the shallow one.
  let cases := all.insertionSort fun a b => slotOf a.at' < slotOf b.at'
  let some shallow := cases.find? (fun k => !(k.at'.contains '.')) | throw (IO.userError s!"{shownAll}")
  let some deep := cases.find? (fun k => k.at'.contains '.' && slotOf k.at' > slotOf shallow.at' &&
      (k.at'.splitOn ".").headD "" != shallow.at') | throw (IO.userError s!"{shownAll}")
  let both ← shallow.opts
  for (k, v) in (← mapEntriesOf (← deep.opts)) do
    let _ ← setprop both (.str k) v
  let msg2 ← refusedMsg both
  ensure (msg2.endsWith (ending deep)) msg2
  let firstOne := if slotOf "prefix" < slotOf "suffix" then pre else suf
  let msg3 ← refusedMsg (← TestUtility.nested #[("suffix", .str "y"), ("prefix", .str "x")])
  ensure (msg3.endsWith (ending firstOne)) msg3

def activeAt (name : String) : String := TestUtility.pathOf ("feature." ++ name ++ ".active")

/-- The config as a model that turns a feature on leaves it. -/
def switchedOn (name : String) : SIO Value := do
  let config ← SdkJson.jsonRead SdkConfig.configJson
  let inside := TestUtility.pathOf "feature" ++ "." ++ name ++ "."
  let path := activeAt name
  TestUtility.placeAt config (if path.startsWith inside
    then "feature." ++ name ++ ".options." ++ (path.drop inside.length).toString
    else "options." ++ path) (.bool true)
  pure config

/-- A client outside test mode has to set a required option, and one of a
    feature only while the feature is on, by the caller or by the model. -/
def requiredTest : SIO Unit := do
  let config ← SdkJson.jsonRead SdkConfig.configJson
  let given (paths : Array String) : SIO Value := do
    let opts ← TestUtility.atPath (← offWith (← TestUtility.nested #[("base", .str keylessBase)]))
    for path in paths do TestUtility.placeAt opts path (.bool true)
    pure opts
  let resolve (cfg opts : Value) : SIO Value := do pure (← SdkUtility.resolveOptions cfg opts).opts
  let mut names : Array String := #[]
  for e in TestUtility.asked do
    if let some name := e.feature then
      if name != "test" && !names.contains name then names := names.push name
  -- A test client is refused for none, and shows which start with no value.
  let testAt := SdkOption.path "test.active"
  let held ← resolve config (← given ((names.map activeAt).push testAt))
  let unset ← TestUtility.asked.filterM fun e => do
    let v ← SdkOption.walkKeys held e.keys
    pure (isNullish v || v == .str "")
  let started ← resolve config (← given #[testAt])
  let own ← names.filterM fun name => do
    pure ((← SdkOption.walkKeys started (TestUtility.keysOf (activeAt name))) == .bool true)
  let counts : IO.Ref (Nat × Nat) ← IO.mkRef (0, 0)
  let judge (cfg opts : Value) (on : Array String) : SIO Unit := do
    let msg := (← thrown (do let _ ← resolve cfg opts)).getD ""
    match unset.find? (fun e => e.feature.all on.contains) with
    | none =>
      ensure (msg == "") msg
      counts.modify fun (refusals, built) => (refusals, built + 1)
    | some e =>
      ensure (msg.endsWith (": the " ++ e.path ++ " option is required")) s!"{e.path}: {msg}"
      counts.modify fun (refusals, built) => (refusals + 1, built)
  judge config (← given #[]) own
  for name in names do
    let others := own.filter (· != name)
    let switched ← switchedOn name
    let sleeping ← given #[]
    TestUtility.placeAt sleeping (activeAt name) (.bool false)
    judge config (← given #[activeAt name]) (others.push name)
    judge switched (← given #[]) (others.push name)
    judge config sleeping others
    judge switched sleeping others
    if TestUtility.pathOf "feature" ++ "." ++ name ++ ".active" == activeAt name then
      let listed ← given #[]
      let item ← newMap #[("name", .str name), ("active", .bool true)]
      TestUtility.placeAt listed (TestUtility.pathOf "feature") (← newList #[item]) (replace := true)
      judge config listed (others.push name)
  let (refusals, built) ← counts.get
  IO.println s!"required: refused {refusals} client(s), created {built} with its feature off"

/-- A feature that starts has the settings the model gives it, whether its
    switch alone is given or the model starts it, and wherever this SDK sets
    the switch. -/
def featureSettings : SIO Unit := do
  let config ← SdkJson.jsonRead SdkConfig.configJson
  let cfgfeature ← gp config "feature"
  let features ← keysof cfgfeature
  let switch (name : String) : String := TestUtility.pathOf ("feature." ++ name ++ ".active")
  let mut held := 0
  for on in #[""] ++ features do
    let given ← offWith (← TestUtility.atPath (← TestUtility.nested #[("base", .str keylessBase)]))
    if on != "" then TestUtility.placeAt given (switch on) (.bool true)
    let opts ← TestUtility.filled given
    let out := (← SdkUtility.resolveOptions config opts).opts
    for name in features do
      if !(SdkUtility.truthy (← SdkOption.walkKeys out (TestUtility.keysOf (switch name)))) then continue
      let settings ← gp (← gp cfgfeature name) "options"
      for key in (← keysof settings) do
        let keys := TestUtility.keysOf (TestUtility.pathOf "feature") ++ #[name, key]
        if key == "active" || !(isNullish (← SdkOption.walkKeys opts keys)) then continue
        let want ← stringify (← gp settings key)
        let got ← stringify (← SdkOption.walkKeys out keys)
        ensure (got == want) s!"{on}: {".".intercalate keys.toList} is {got}, not the model's {want}"
        held := held + 1
  IO.println s!"features: a client held {held} setting(s) of the model"

/-- `test.active` is kept, and switches on the test feature where the model
    has one, in what resolving gives and in the client's copy. -/
def testActiveTest : SIO Unit := do
  let testOn : SIO Value := do TestUtility.atPath (← TestUtility.nested #[("test.active", .bool true)])
  let featureAt := ((SdkOption.featurePath "test" "active").splitOn ".").toArray
  let out ← made (← testOn)
  ensure (SdkUtility.truthy (← SdkOption.readIn out "test.active")) "test.active was not kept"
  ensure (SdkUtility.truthy (← SdkOption.walkKeys out featureAt)) "the test feature was not switched on"
  let held ← Sdk.options (← SdkRuntime.mkClientV (← testOn) SdkConfig.configJson)
  ensure (SdkUtility.truthy (← SdkOption.walkKeys held featureAt)) "the client's test feature is off"

/-- `test.active` builds the client `testSdk` builds: its operations are
    answered from its store, seeded with the test feature's own entity
    records, and send no request, not even to a transport the caller gave;
    unless the caller switched the feature off. -/
def testClientTest : SIO Unit := do
  let seeded : SIO Value := do
    let seed ← newMap #[("probe", ← newMap #[("k01", ← newMap #[("note", .str "seeded")])])]
    optionsWith #[("test.active", .bool true), ("feature.test.entity", seed)]
  let calls : Sent ← IO.mkRef #[]
  let clients := #[("newSdk", ← Sdk.newSdk (← seeded)),
    ("mkClientWith", ← SdkRuntime.mkClientWith (← seeded) SdkConfig.configJson (recorder calls))]
  for (how, client) in clients do
    let result ← gp (← TestUtility.operate client) "result"
    ensure (SdkUtility.truthy (← gp result "ok"))
      s!"{how}: the test client's list failed: {← gpS (← gp result "err") "message"}"
    let listed ← match (← gp result "resdata") with
      | .list i => (← listItems i).mapM (gpS · "id")
      | _ => pure #[]
    ensure (listed == #["k01"]) s!"{how}: the test client listed {listed}, not its seeded record"
  ensure (← calls.get).isEmpty s!"the test client sent its transport {(← calls.get).size} request(s)"
  let offOpts : SIO Value := optionsWith #[("test.active", .bool true), ("feature.test.active", .bool false)]
  let off ← Sdk.newSdk (← offOpts)
  ensure ((← gpS off "mode") == "live") "a client whose caller switched the test feature off is a test client"
  let _ ← requestOf (← SdkRuntime.mkClientWith (← offOpts) SdkConfig.configJson (recorder calls)) calls
  IO.println "test: test.active built a test client, which answered from its store, over a transport too"

def listTest : SIO Unit := do
  let e := SdkOption.entry "clean.keys"
  let dflt ← names (← SdkOption.dfltOf e)
  ensure (1 < dflt.size) "clean.keys has no default of several keys"
  let given ← names (← SdkOption.walkKeys (← made (← TestUtility.atPath (← offWith
    (← TestUtility.nested #[("clean.keys", ← newList #[.str "zzkey"])])))) e.keys)
  ensure (given == #["zzkey"]) s!"{given}"
  let kept ← names (← SdkOption.walkKeys (← made (← TestUtility.atPath (← off))) e.keys)
  ensure (kept == dflt) s!"{kept}"

/-- Each map an option with a default sits in: an empty one is filled, and a
    value of another kind is refused, never replaced by the defaults. So is
    one in place of the feature map that test mode switches the mock on in. -/
def mapTest : SIO Unit := do
  let typed := SdkOption.entries.filter fun e => e.active && e.dflt.isSome
  let mut maps : Array String := #[]
  for e in typed do
    let keys := e.path.splitOn "."
    for i in [1:keys.length] do
      let path := ".".intercalate (keys.take i)
      if !maps.contains path then maps := maps.push path
  maps := maps.qsort (· < ·)
  ensure (!maps.isEmpty) "this SDK's table has no option with a default inside a map"
  for path in maps do
    let given ← TestUtility.nested #[(path, ← emptyMap)]
    TestUtility.placeAt given (TestUtility.pathOf "auth.active") (.bool false)
    let out ← made given
    for e in typed.filter (·.path.startsWith (path ++ ".")) do
      let got ← SdkOption.walkKeys out e.keys
      ensure (← deepEqual got (← SdkOption.dfltOf e)) s!"{e.path}: {← stringify got}"
  let testmode (opts : Value) : SIO Value := do
    TestUtility.placeAt opts (SdkOption.entry "test.active").path (.bool true)
    pure opts
  let mut cases : Array Value := #[]
  for path in maps do
    for v in #[Value.num 123.0, .str "x"] do
      cases := cases.push (← TestUtility.nested #[(path, v)])
  for path in #[(SdkOption.entry "feature").path, TestUtility.pathOf "feature.test"] do
    cases := cases.push (← testmode (← TestUtility.nested #[(path, .num 5.0)]))
  -- The validator's message is the one refusal not prefixed with the SDK's name.
  for opts in cases do
    let shown ← stringify opts
    match (← thrown (do let _ ← made opts)) with
    | none => throw (IO.userError s!"not refused: {shown}")
    | some msg => ensure (!msg.startsWith "Probe: " && hasSub msg "to be map") s!"{shown}: {msg}"
  IO.println s!"construction: refused {cases.size} value(s) given where a map is expected"

/-- Each scheme of this SDK reads its credential from the options its kind
    binds, wherever this SDK sets them, and switching auth off sends none. -/
def schemeTest (schemes : Array Value) : SIO Unit := do
  for scheme in schemes do
    let keys ← TestUtility.credentialPairs (some scheme) (.str "ZZKEY01") (.str "ZZPASS01")
    ensure (!keys.isEmpty) "a scheme binds no option"
    let mut given := keys
    let name ← gpS scheme "name"
    if name != "" then given := given.push ("auth.scheme", .str name)
    let wire ← sentWith given
    let seen := s!"{wire.1} {wire.2}"
    let kind ← gpS scheme "kind"
    if "basic" == kind then
      let pair := SdkUtility.base64Encode "ZZKEY01:ZZPASS01"
      ensure (wire.2.any fun (_, v) => hasSub v pair) seen
    else ensure (hasSub seen "ZZKEY01") seen
    let offWire ← sentWith (keys.push TestUtility.authOff)
    let offSeen := s!"{offWire.1} {offWire.2}"
    ensure (!(hasSub offSeen "ZZKEY01") && !(hasSub offSeen "ZZPASS01")) offSeen
    IO.println ("credential: " ++ kind ++ " through " ++ ", ".intercalate (keys.map (·.1)).toList ++
      ", none with auth off")

/-- What a caller can write into: the client's options at any depth, or a new
    map in their place. None of it reaches a request or `Sdk.options`. A lean
    client has no root context, so its options are the one map a caller holds. -/
def optionWrites : SIO Unit := do
  let before := "http://before.example.test"
  let after := "http://after.example.test"
  let at' (id : String) : Array String := (SdkOption.entry id).keys
  let cases : Array (String × (Value → SIO Unit)) := #[
    ("a header added inside the headers map", fun c => do
      SdkUtility.sp (← SdkOption.walkKeys (← gp c "options") (at' "headers")) "x-written" (.str "written")),
    ("base replaced", fun c => do
      SdkOption.place (← gp c "options") (at' "base") (.str after)),
    ("a new map assigned", fun c => do
      SdkUtility.sp c "options" (← TestUtility.atPath (← TestUtility.nested
        #[("base", .str after), ("headers", ← newMap #[("x-written", .str "written")])])))]
  for (write, act) in cases do
    let label := "options: " ++ write
    let calls : Sent ← IO.mkRef #[]
    let opts ← TestUtility.atPath (← TestUtility.nested #[TestUtility.authOff, ("base", .str before),
      ("headers", ← newMap #[("x-kept", .str "kept")])])
    let client ← liveOver opts (recorder calls)
    act client
    let (url, headers) ← requestOf client calls
    ensure (url.startsWith (before ++ "/")) s!"{label}: the request went to {url}"
    ensure (headers.any (· == ("x-kept", "kept"))) s!"{label}: the header built with was not sent"
    ensure (!(headers.any (·.1 == "x-written"))) s!"{label}: a header written in was sent"
    let read ← TestUtility.atHome (← Sdk.options client)
    let base ← gpS read "base"
    ensure (before == base) s!"{label}: Sdk.options reads the base {base}"
    let hs ← gp read "headers"
    ensure (!SdkUtility.isMapV hs || isNoval (← gp hs "x-written"))
      s!"{label}: Sdk.options reads a header written in"
  IO.println "options: 3 writes into the client's options, no request changed"

/-- A call's own headers, in its control, reach that call alone: a name in
    any case replaces the client's, null removes one, and a credential is
    masked. Where the scheme places its credential in a header, a call's own
    goes in its place. -/
def callHeadersTest (auth : Value) (lone ready : Bool) : SIO Unit := do
  let probes (seen : Array (String × String)) : String :=
    " ".intercalate ((seen.filter (·.1.startsWith "x-probe-")).map (fun (k, v) => k ++ "=" ++ v)
      |>.qsort (· < ·)).toList
  let calls : Sent ← IO.mkRef #[]
  let opts ← optionsWith #[TestUtility.authOff,
    ("headers", ← newMap #[("x-probe-a", .str "1"), ("x-probe-b", .str "2")])]
  let client ← liveOver opts (recorder calls)
  let token := "call-token-k3v8"
  let mut got : Array String := #[]
  for headers in #[← newMap #[("X-Probe-A", .str "9"), ("x-probe-b", .null), ("x-probe-c", .str "3")],
      .noval, ← newMap #[("Authorization", .str ("Bearer " ++ token))]] do
    calls.set #[]
    let (_, seen) ← requestOf client calls headers
    got := got.push (probes seen)
  ensure (got[0]? == some "x-probe-a=9 x-probe-c=3") s!"{got}"
  ensure (got[1]? == some "x-probe-a=1 x-probe-b=2") s!"{got}"
  let masked ← SdkUtility.cleanWithCfg (← gp client "cleancfg") (.str ("sent Bearer " ++ token))
  ensure (!(hasSub (SdkUtility.vs masked) token)) s!"a call's credential header is masked: {SdkUtility.vs masked}"
  if "header" != (← whereOf auth) || (← bound).isEmpty then
    IO.println "construction: no scheme sends a credential header, so a call's own goes unpinned"
    return
  if !lone then
    IO.println "construction: the first set sends several schemes, so a call's own credential header goes unpinned"
    return
  if !ready then
    IO.println "construction: a client of the first set is refused without the hmac feature, so a call's own credential header goes unpinned"
    return
  let creds ← TestUtility.credentialPairs none (.str "client-key-q7") (.str "client-pass-q7")
  let keyedOpts ← optionsWith (creds ++
    #[("auth.name", .str "x-probe-key"), ("feature.secrets.active", .bool false)])
  let keyedCalls : Sent ← IO.mkRef #[]
  let keyed ← liveOver keyedOpts (recorder keyedCalls)
  let (_, seen) ← requestOf keyed keyedCalls (← newMap #[("X-Probe-Key", .str "call-key-w2")])
  ensure (probes seen == "x-probe-key=call-key-w2") s!"{seen}"

/-- auth.name moves the credential of a set of one scheme. What the caller
    sets under either name goes out where the client places none, and is a
    value to clean; both names give way to a credential the client places. -/
def renamedPlace (declared : TestUtility.At) (required : Array String) : SIO Unit := do
  let named : TestUtility.At := (declared.1, "X-App-Id")
  let keys ← TestUtility.credentialPairs none (.str "KEYED01") (.str "KEYED02")
  let bare : Array (Array (String × Value)) :=
    if required.isEmpty then #[#[TestUtility.authOff], #[]] else #[#[TestUtility.authOff]]
  let mut sent := 0
  let mut gave := 0
  for under in #[declared, named] do
    for way in (← TestUtility.ways under "RENAMED01") do
      let given := #[way, ("auth.name", Value.str named.2)]
      for more in bare do
        let (client, wire) ← wireGiven (← optionsWith (given ++ more)) #[] (some under)
        let seen ← shownWire wire
        ensure ((← TestUtility.carriesAt wire under) == #["RENAMED01"]) seen
        ensure (← TestUtility.registered client "RENAMED01") s!"went out unregistered: {seen}"
        sent := sent + 1
      let (_, wire) ← wireGiven (← optionsWith (given ++ keys)) #[] (some under)
      let placed ← TestUtility.carriesAt wire named
      let seen ← shownWire wire
      ensure (!(hasSub seen "RENAMED01") && placed.size == 1) s!"beside the credential: {seen}"
      gave := gave + 1
  IO.println s!"renamed: the caller's {declared.1} went out {sent} time(s) and gave way {gave} time(s)"

/-- A client's header replaces the default of the same name, so one goes out. -/
def defaultHeaders (defaults : Array String) : SIO Unit := do
  for name in defaults do
    for own in TestUtility.spellings name do
      let (_, _, given) ← wireGiven (← optionsWith #[TestUtility.authOff,
        ("headers", ← newMap #[(own, .str "CLIENT01")])])
      let values ← TestUtility.valuesOf given own
      ensure (values == #["CLIENT01"]) s!"{own}: {values}"

/-- The options a client of this SDK's own config makes, where the generator
    sets each. A base of its own leaves the set to the caller and the values. -/
def chose (given : Value) : SIO Value := do
  let opts ← match given with
    | .map _ => clone given
    | _ => emptyMap
  SdkUtility.sp opts "base" (.str keylessBase)
  TestUtility.atHome (← SdkUtility.resolveOptions (← SdkJson.jsonRead SdkConfig.configJson)
    (← TestUtility.filled (← TestUtility.atPath opts))).opts

/-- A client of this SDK's own config refused, in these words. -/
def refusedBy (opts : Value) (code : String) (words : Array String) : SIO Unit := do
  let shown ← stringify opts
  match (← thrown (do let _ ← chose opts)) with
  | none => throw (IO.userError s!"construction was not refused ({code}): {shown}")
  | some msg => for w in words do ensure (hasSub msg w) s!"{code}: {w}: {msg}"

def choseSet (opts : Value) : SIO String := do
  pure (SdkUtility.vs (← SdkOption.walkKeys (← chose opts) #["auth", "scheme"]))

def setName (set : Value) : SIO String := gpS set "name"

def setCredential (set : Value) : SIO (Array String) := do names (← gp set "credential")

def setSchemeNames (set : Value) : SIO (Array String) := do
  (← TestUtility.setSchemesOf set).mapM (gpS · "name")

def setSigns (set : Value) : SIO Bool := do
  (← TestUtility.setSchemesOf set).anyM fun s => do pure ((← gpS s "kind") == "hmac")

def carries (name : String) : SIO Bool := do
  let feature ← gp (← SdkJson.jsonRead SdkConfig.configJson) "feature"
  pure (SdkUtility.isMapV feature && !(isNoval (← gp feature name)))

/-- These options naming a set, with more of the auth option's keys. -/
def naming (opts : Value) (name : String) (more : Array (String × Value)) : SIO Value := do
  let out ← match opts with
    | .map _ => clone opts
    | _ => emptyMap
  SdkUtility.sp out "auth" (← newMap (#[("scheme", .str name)] ++ more))
  pure out

/-- A value for each option a set's schemes read, and the signer on where the
    set signs and this SDK carries it. -/
def setKeys (set : Value) : SIO Value := do
  let keys ← holding ((← TestUtility.setIds set).map SdkOption.path) (.str "v1")
  if (← setSigns set) && (← carries "hmac") then
    TestUtility.placeAt keys (TestUtility.pathOf "feature.hmac.active") (.bool true)
  pure keys

/-- The options with the secrets and station features off, where this SDK
    carries them: a model that switches one on exempts every client from the
    refusal. -/
def quietly (opts : Value) : SIO Value := do
  let out ← match opts with
    | .map _ => clone opts
    | _ => emptyMap
  for name in #["secrets", "station"] do
    if (← carries name) then
      TestUtility.placeAt out (TestUtility.pathOf ("feature." ++ name ++ ".active")) (.bool false)
  pure out

/-- What a call passes under a name, in its control's headers, as its
    operation's header or cookie argument, or in its path's own query, goes out
    in place of the client's and of the credential. A query argument gives way
    to a credential. -/
def callPasses (lone : Bool) (declared : Array TestUtility.At) : SIO Unit := do
  let bare : Array (String × Value) := #[TestUtility.authOff]
  let keyed ← TestUtility.credentialPairs none (.str "KEYED01") (.str "KEYED02")
  let cases : Array (TestUtility.At × Array (String × Value) × Bool) :=
    #[(("header", "x-probe-a"), bare, false)] ++ declared.map (·, bare, false) ++
      (if lone then declared.map (·, keyed, true) else #[])
  let own : Array (String × Value) := #[("key", .str "CALL01")]
  let mut sent := 0
  let mut gave := 0
  for (under, given, held) in cases do
    let (place, name) := under
    let client ← TestUtility.ways under "CLIENT01"
    -- A call as its control, its match and its path.
    let calls : Array (Array (String × Value) × Array (String × Value) × String) ←
      if place == "query" then
        pure #[(#[], #[], s!"probe?{name}=CALL01"), (#[], own, "probe?" ++ name ++ "={key}")]
      else do pure ((← TestUtility.ways under "CALL01").reverse.map fun way => (#[way], #[], "probe"))
    for i in [0:calls.size] do
      let (ctrl, reqmatch, path) := calls[i]!
      let pairs := #[("base", Value.str keylessBase), client[i % client.size]!]
      let opts ← TestUtility.atPath (← quietly (← TestUtility.nested (pairs ++ given)))
      let (passing, wire) ← wireGiven opts ctrl none reqmatch path
      let seen ← shownWire wire
      ensure ((← TestUtility.carriesAt wire under) == #["CALL01"]) s!"{name}: {seen}"
      ensure ((← TestUtility.registered passing "CALL01") || !(declared.contains under))
        s!"went out unregistered: {seen}"
      let (arguing, argued) ← wireGiven opts #[] (some under) #[(name, .str "CALL01")]
      let values ← TestUtility.carriesAt argued under
      let left ← TestUtility.registered arguing "CALL01"
      let gives := held && place == "query"
      ensure (if gives then values.size == 1 && values.all (hasSub · "KEYED01") && !left
        else values == #["CALL01"]) s!"{name} as an argument: {values}, {left}"
      sent := sent + (if gives then 1 else 2)
      if gives then gave := gave + 1
  IO.println s!"call: what a call passed went out {sent} time(s) and gave way {gave} time(s)"

/-- Whether a client of a set can be built outside test mode. -/
def buildable (set : Value) : SIO Bool := do
  pure (!(← setSigns set) || (← carries "hmac") || (← setCredential set).isEmpty)

/-- The message of a request the server refused as unauthorized, for a client
    of these options, and what it carried. Its operation declares the name as
    an argument. -/
def answer401 (given : Value) (named : Option TestUtility.At := none) :
    SIO (String × String × Value) := do
  let opts ← match given with
    | .map _ => clone given
    | _ => emptyMap
  SdkUtility.sp opts "base" (.str keylessBase)
  let sent : IO.Ref (String × Value) ← IO.mkRef ("", Value.noval)
  let stub : SdkFeature.Fetcher := fun _ u f => do
    sent.set (u, ← gp f "headers")
    answer 401.0 "Unauthorized"
  let client ← liveOver (← TestUtility.atPath opts) stub
  let result ← gp (← TestUtility.operate client #[] named) "result"
  let msg ← gpS (← gp result "err") "message"
  ensure ((← gp result "status") == .num 401.0) s!"status: {← stringify (← gp result "status")}: {msg}"
  pure (msg, ← sent.get)

/-- A set is named by its schemes' declared names joined by +, in any order;
    a set of one scheme by that name, or by a kind no other scheme has. A name
    no set sends alone, an unknown name and a shared kind are refused, listing
    the sets. -/
def namesSet (sets named : Array Value) : SIO Unit := do
  let mut schemes : Array (String × String) := #[]
  for st in sets do
    for s in (← TestUtility.setSchemesOf st) do
      let n ← gpS s "name"
      if !(schemes.any (·.1 == n)) then schemes := schemes.push (n, ← gpS s "kind")
  let snames := schemes.map (·.1)
  let kinds := schemes.map (·.2)
  let mut bykind := 0
  for set in named do
    let sname ← setName set
    let members ← setSchemeNames set
    for name in #[sname, "+".intercalate members.reverse.toList] do
      let got ← choseSet (← naming (← setKeys set) name #[])
      ensure (sname == got) s!"{name}: {got}"
    let kind ← gpS (((← TestUtility.setSchemesOf set)[0]?).getD .noval) "kind"
    if members.size == 1 && (kinds.filter (· == kind)).size == 1 && !snames.contains kind then
      let got ← choseSet (← naming (← setKeys set) kind #[])
      ensure (sname == got) s!"{kind}: {got}"
      bykind := bykind + 1
  let setNames ← sets.mapM setName
  refusedBy (← naming (← emptyMap) "zznoset" #[]) "scheme_unknown"
    #["'zznoset'", ", ".intercalate setNames.toList]
  let mut alone : Array String := #[]
  for st in sets do
    if let #[one] := (← setSchemeNames st) then alone := alone.push one
  let mut inner := 0
  if let some n := snames.find? (!alone.contains ·) then
    let holders ← sets.filterM fun st => do pure ((← setSchemeNames st).contains n)
    refusedBy (← naming (← emptyMap) n #[]) "scheme_unknown"
      #["'" ++ n ++ "'", ← setName ((holders[0]?).getD .noval)]
    inner := 1
  let mut shared := 0
  if let some k := kinds.find? (fun k => 1 < (kinds.filter (· == k)).size && !snames.contains k) then
    refusedBy (← naming (← emptyMap) k #[]) "scheme_ambiguous" #["'" ++ k ++ "'"]
    shared := 1
  IO.println s!"sets: named {named.size} set(s), {bykind} by kind, refused {1 + inner + shared} name(s)"

/-- With none named, the server in use names the set; else the first set
    whose every option has a value; else the first, sent with what it has. -/
def chosenSet (sets usable : Array Value) (firstSet : Value) : SIO Unit := do
  let ids ← sets.mapM TestUtility.setIds
  let mut met := 0
  for set in usable do
    let given ← TestUtility.setIds set
    let sname ← setName set
    let expected := ((sets.zip ids).find? (fun (_, sids) => sids.all given.contains)).map (·.1)
    let ename ← setName (expected.getD .noval)
    let got ← choseSet (← setKeys set)
    ensure (ename == got) s!"{sname}: {got}"
    if ename == sname then met := met + 1
  let inTest ← choseSet (← TestUtility.nested #[("test.active", .bool true)])
  let firstName ← setName firstSet
  ensure (firstName == inTest) s!"in test mode: {inTest}"
  let servers ← match (← gp (← SdkJson.jsonRead SdkConfig.configJson) "servers") with
    | l@(.list _) => listItemsOf l
    | _ => pure #[]
  let mut byserver := 0
  for server in servers do
    let sset ← gp server "set"
    let sname ← gpS server "name"
    let found ← sets.filterM fun st => do pure ((← setName st) == SdkUtility.vs sset)
    if let (.str _, some set) := (sset, found[0]?) then
      if (← buildable set) then
        let keys ← setKeys set
        SdkUtility.sp keys "server" (← newMap #[("name", .str sname)])
        let got ← choseSet keys
        let want ← setName set
        ensure (want == got) s!"{sname}: {got}"
        byserver := byserver + 1
  IO.println s!"sets: chose {met} of {usable.size} set(s) by their values, {byserver} by the server"

/-- Where the project requires its credential, a client no set of which it
    can send is refused, naming every set that needs one, sets by or and
    options by and; a set the caller names is refused without its own
    options, by path. -/
def refusesSets (required : Array Value) (firstSet : Value) : SIO Unit := do
  let paths ← required.mapM fun st => do pure ((← setCredential st).map SdkOption.path)
  let firstPaths := (← setCredential firstSet).map SdkOption.path
  let words := if 1 < required.size then
      "set " ++ ", or ".intercalate (paths.toList.map fun ps =>
        " and ".intercalate (ps.toList.map fun p => "`" ++ p ++ "`"))
    else "set the " ++ " and ".intercalate firstPaths.toList ++ " option"
  refusedBy (← quietly .noval) "auth_required"
    #[words, "set " ++ TestUtility.pathOf "auth.active" ++ " to false"]
  let mut named := 0
  for set in required do
    let sname ← setName set
    if sname != "" && (← buildable set) then
      let cred := (← setCredential set).map SdkOption.path
      refusedBy (← naming (← quietly .noval) sname #[]) "auth_required"
        #["set the " ++ " and ".intercalate cred.toList ++ " option"]
      let _ ← chose (← naming (← quietly (← setKeys set)) sname #[])
      named := named + 1
  IO.println s!"sets: refused naming {required.size} set(s), and {named} named set(s) without their own options"

/-- auth.name and auth.prefix place the credential of a set of one scheme; a
    set of several places each where the API declares it, and refuses either. -/
def severalPlaced (several : Array Value) : SIO Unit := do
  for set in several do
    let sname ← setName set
    for key in #["name", "prefix"] do
      refusedBy (← naming (← setKeys set) sname #[(key, .str "zz")]) "set_placement"
        #["'" ++ sname ++ "'", TestUtility.pathOf ("auth." ++ key)]
  IO.println s!"sets: refused auth.name and auth.prefix for {several.size} set(s) of several schemes"

/-- What a scheme sends for a value: under its prefix in a header. -/
def formed (scheme : Value) (value : String) : SIO String := do
  let (place, _) ← TestUtility.atOf scheme
  let pre ← gpS (← gp scheme "auth") "prefix"
  pure (if place == "header" && pre != "" then pre ++ " " ++ value else value)

/-- With no feature placing it, each scheme of a set of several sends its own
    options where the API declares it, whether the set is named or chosen by
    its values. Of schemes that share a place the last one's credential is
    there. -/
def placesEach (joined : Array Value) : SIO Unit := do
  let mut placed := 0
  for set in joined do
    let sname ← setName set
    let schemes ← TestUtility.setSchemesOf set
    let places ← schemes.mapM TestUtility.atOf
    let keys ← emptyMap
    for i in [0:schemes.size] do
      let ids ← TestUtility.slotIds schemes[i]!
      for n in [0:ids.size] do
        TestUtility.placeAt keys (SdkOption.path ids[n]!) (.str s!"ZZSET{i}{n}")
    let given : Array Value := #[← naming keys sname #[]] ++
      (if (← choseSet keys) == sname then #[keys] else #[])
    for opts in given do
      let own ← quietly opts
      SdkUtility.sp own "base" (.str keylessBase)
      let (_, wire) ← wireGiven (← TestUtility.atPath own)
      for i in sending places do
        let scheme := schemes[i]!
        let key := s!"ZZSET{i}"
        let value := if (← gpS scheme "kind") == "basic" then
          SdkUtility.base64Encode (key ++ "0:" ++ key ++ "1") else key ++ "0"
        ensure ((← TestUtility.carriesAt wire places[i]!) == #[← formed scheme value])
          s!"{sname}, {places[i]!.2}: {← shownWire wire}"
        placed := placed + 1
  IO.println (s!"sets: placed {placed} credential(s) of {joined.size} set(s) of several schemes, " ++
    "each where its scheme declares it")

/-- In a set of several, what the caller sets stands in for the one scheme it
    names and goes out beside the credentials of the others. Under the first
    set's name it gives way to another set, and goes out where that one sends
    nothing. -/
def callerBeside (together apart : Array Value) (declared : Array TestUtility.At) : SIO Unit := do
  let send (set : Value) (under : TestUtility.At) (way : String × Value) (ids : Array String) :
      SIO (String × String × Array String × String × Value) := do
    let name ← setName set
    let opts ← naming (← holding (ids.map SdkOption.path) (.str "SETKEY01")) name #[]
    SdkUtility.sp opts way.1 way.2
    let (said, wire) ← answer401 opts (some under)
    pure (s!"{name}, {under.2}: {← shownWire wire}: {said}", said, ← TestUtility.carriesAt wire under, wire)
  let mut beside := 0
  for set in together do
    let schemes ← TestUtility.setSchemesOf set
    let places ← schemes.mapM TestUtility.atOf
    for i in unshared places do
      let under := places[i]!
      let mut ids : Array String := #[]
      let mut others : Array TestUtility.At := #[]
      for j in [0:schemes.size] do
        if i != j then
          ids := ids ++ (← TestUtility.slotIds schemes[j]!)
          others := others.push places[j]!
      for way in (← TestUtility.ways under "CALLER01") do
        let (seen, said, values, wire) ← send set under way ids
        ensure (values == #["CALLER01"] && said == "request: 401: Unauthorized") seen
        let placed ← others.mapM (TestUtility.carriesAt wire ·)
        ensure (placed.all (·.size == 1)) s!"{seen}, beside {placed}"
        beside := beside + 1
  let mut gave := 0
  for set in apart do
    let ids ← TestUtility.setIds set
    for under in declared do
      for way in (← TestUtility.ways under "CALLER01") do
        let (seen, _, none', _) ← send set under way ids
        ensure none'.isEmpty seen
        let (kept, _, values, _) ← send set under way #[]
        ensure (values == #["CALLER01"]) kept
        gave := gave + 1
  IO.println (s!"sets: the caller's credential went out beside {beside} credential(s), gave way to {gave} " ++
    s!"other set(s), and went out for {gave} that sent none")

/-- A set whose scheme needs a feature that is off, the signer or the secrets
    feature that refreshes a token the caller does not hold, constructs where the
    project does not require its credential, and an unauthorized answer
    names it. What the caller sets under the scheme's name goes out in its
    place. -/
def featureNamed (needing : Array Value) : SIO Unit := do
  let mut constructed := 0
  let mut refusals := 0
  let mut stood := 0
  for set in needing do
    let signing ← setSigns set
    let keys ← if signing then holding ((← TestUtility.setIds set).map SdkOption.path) (.str "v1")
      else emptyMap
    let mut features : Array String := #[]
    for s in (← TestUtility.setSchemesOf set) do
      if let .str f := (← gp s "feature") then features := features.push f
    for f in features do
      if (← carries f) then
        TestUtility.placeAt keys (TestUtility.pathOf ("feature." ++ f ++ ".active")) (.bool false)
    let opts ← naming keys (← setName set) #[]
    if !(← setCredential set).isEmpty then
      refusedBy opts (if signing then "hmac_inactive" else "auth_required")
        #[if signing then "signs every request" else "requires a credential"]
      refusals := refusals + 1
    else
      let (said, _) ← answer401 opts
      for f in features do ensure (hasSub said ("the " ++ f ++ " feature is not active")) said
      constructed := constructed + 1
      let places : Array TestUtility.At ← match (← TestUtility.setSchemesOf set).toList with
        | [scheme] => do
          let signature ← gpS (← gp scheme "hmac") "header"
          if !signing then pure #[← TestUtility.atOf scheme]
          else pure (if signature == "" then #[] else #[("header", signature)])
        | _ => pure #[]
      for under in places do
        for way in (← TestUtility.ways under "CALLER01") do
          SdkUtility.sp opts way.1 way.2
          let (msg, wire) ← answer401 opts (some under)
          let values ← TestUtility.carriesAt wire under
          ensure (msg == "request: 401: Unauthorized" && values == #["CALLER01"])
            s!"{← setName set}, {under.2}: {values}: {msg}"
          stood := stood + 1
  IO.println (s!"features: {constructed} set(s) constructed with a feature off and a 401 named it, " ++
    s!"{refusals} refused, the caller's credential sent for one on {stood} request(s)")

def run (name : String) (act : SIO Unit) : SIO Unit := do
  try
    act
    npass.modify (· + 1)
  catch e =>
    nfail.modify (· + 1)
    IO.println s!"FAIL - {name}: {e}"

def skipped (name why : String) : SIO Unit := do
  IO.println s!"skip: {name} ({why})"

/-- What the caller sets under the names this SDK's schemes and defaults use. -/
def callerTests (config : Value) (lone configured : Bool) (declared : Array TestUtility.At)
    (required : Array String) (why : Option String) : SIO Unit := do
  if !lone || configured || declared.size != 1 then
    skipped "construction.renamed" "the first set of this SDK places no one credential a client could rename"
  else if let some reason := why then skipped "construction.renamed" reason
  else run "construction.renamed" (renamedPlace declared[0]! required)
  let defaults ← match (← SdkOption.readIn (← gp config "options") "headers") with
    | h@(.map _) => keysof h
    | _ => pure #[]
  if defaults.isEmpty then skipped "construction.default_headers" "this SDK sends no header by default"
  else run "construction.default_headers" (defaultHeaders defaults)
  run "construction.call_passes" (callPasses lone (declared.extract 0 1))

def besideTest (sets : Array Value) (firstSet : Value) (declared : Array TestUtility.At)
    (why : Option String) : SIO Unit := do
  let firstName ← setName firstSet
  let mut together : Array Value := #[]
  let mut apart : Array Value := #[]
  for set in sets do
    let schemes ← TestUtility.setSchemesOf set
    let kinds ← schemes.mapM (gpS · "kind")
    if !(← setCredential set).isEmpty || !kinds.all TestUtility.placingKinds.contains then continue
    if 1 < schemes.size && !(unshared (← schemes.mapM TestUtility.atOf)).isEmpty then
      together := together.push set
    let theirs ← placersOf schemes
    if (← setName set) != firstName && !declared.isEmpty &&
        !(theirs.any fun under => declared.any (alike under)) then apart := apart.push set
  if together.isEmpty && apart.isEmpty then
    skipped "construction.sets_caller" "no set of this SDK leaves a name for the caller to set"
  else if let some reason := why then skipped "construction.sets_caller" reason
  else run "construction.sets_caller" (callerBeside together apart declared)

def setTests (sets : Array Value) (firstSet : Value) : SIO Unit := do
  let named ← sets.filterM fun st => do pure ((← setName st) != "" && (← buildable st))
  if named.isEmpty then skipped "construction.sets_named" "this SDK declares no named set"
  else run "construction.sets_named" (namesSet sets named)
  let usable ← sets.filterM buildable
  if sets.size < 2 || usable.size < 2 then skipped "construction.sets_chosen" "this SDK declares one set"
  else run "construction.sets_chosen" (chosenSet sets usable firstSet)
  let required ← sets.filterM fun st => do pure !(← setCredential st).isEmpty
  let firstRequired ← if isNoval firstSet then pure #[] else setCredential firstSet
  if required.isEmpty || firstRequired.isEmpty then
    skipped "construction.sets_refused" "this SDK's project requires no credential of its first set"
  else run "construction.sets_refused" (refusesSets required firstSet)
  let several ← sets.filterM fun st => do
    pure (1 < (← TestUtility.setSchemesOf st).size && (← buildable st))
  if several.isEmpty then skipped "construction.sets_placement" "every set of this SDK holds one scheme"
  else run "construction.sets_placement" (severalPlaced several)
  let joined ← sets.filterM fun st => do
    let schemes ← TestUtility.setSchemesOf st
    pure (1 < schemes.size && (← schemes.mapM (gpS · "kind")).all TestUtility.placingKinds.contains)
  if joined.isEmpty then
    skipped "construction.sets_places" "this SDK declares no set of several schemes that each place a credential"
  else run "construction.sets_places" (placesEach joined)
  let needing ← sets.filterM fun st => do
    let fs ← (← TestUtility.setSchemesOf st).mapM (gp · "feature")
    pure ((← setName st) != "" && fs.any (!isNoval ·))
  if needing.isEmpty then skipped "construction.sets_feature" "no set of this SDK needs a feature"
  else run "construction.sets_feature" (featureNamed needing)

def main : IO UInt32 := do
  let sctx ← mkCtx
  let go : SIO Unit := do
    let config ← SdkJson.jsonRead SdkConfig.configJson
    let first ← TestUtility.firstScheme
    let sets ← TestUtility.configSets
    let firstSet := (sets[0]?).getD .noval
    -- What the first set is refused without, the options that set it, and
    -- its schemes, by path.
    let firstSchemes ← if isNoval firstSet then pure (if isNoval first then #[] else #[first])
      else TestUtility.setSchemesOf firstSet
    let required ← if isNoval firstSet then schemeNames first config "credential"
      else pure ((← names (← gp firstSet "credential")).map SdkOption.path)
    let needs ← if isNoval firstSet then schemeNames first config "needs"
      else pure ((← names (← gp firstSet "option")).map SdkOption.path)
    let auth ← authOf ((firstSchemes[0]?).getD .noval) config
    let placing ← if isNoval firstSet then pure #[auth] else
      (← firstSchemes.filterM fun s => do pure ((← gpS s "kind") != "hmac")).mapM fun s => do
        let a ← gp s "auth"
        if SdkUtility.isMapV a then pure a else emptyMap
    let ids ← bound
    -- Whether the config itself sets a credential the first scheme reads.
    let mut configured := false
    for id in ids.extract 0 1 do
      match (← SdkOption.readIn (← gp config "options") id) with
      | .str s => if s != "" then configured := true
      | _ => pure ()
    let signs ← firstSchemes.anyM fun s => do pure ((← gpS s "kind") == "hmac")
    let lone : Bool := firstSchemes.size ≤ 1
    let firstName ← if isNoval firstSet then pure "" else setName firstSet
    let firstReady ← if isNoval firstSet then pure true else buildable firstSet
    let declared ← placersOf firstSchemes
    let why ← resolvedWhy
    let keyedWhy := "this SDK's config sets a credential"
    let keylessly (name : String) (act : SIO Unit) : SIO Unit :=
      if signs then skipped name "the first scheme signs, which the hmac feature does"
      else if let some reason := why then skipped name reason
      else if configured then skipped name keyedWhy
      else run name act
    if ids.isEmpty then
      skipped "construction.no_credential" "this SDK declares no scheme, so no credential is required"
    else run "construction.no_credential" noCredential
    run "construction.exemptions" exemptions
    if ids.isEmpty then
      skipped "construction.station" "this SDK declares no scheme, so no credential is required"
    else run "construction.station" stationExempts
    run "construction.names_a_server" namesServer
    run "construction.server_variable" serverVariable
    run "construction.invalid_option" invalidOption
    run "construction.feature_unknown" featureUnknown
    keylessly "construction.keyless" (keyless placing required)
    if configured then skipped "construction.keyless_auth_off" keyedWhy
    else run "construction.keyless_auth_off" (keylessOff auth)
    if configured || required.size < 2 then
      skipped "construction.partly_set" "the scheme requires fewer than two options"
    else if let some reason := why then skipped "construction.partly_set" reason
    else run "construction.partly_set" (partlySet firstName required)
    if configured || ids.isEmpty then
      skipped "construction.keyed" "this SDK's config sets a credential or no scheme reads one"
    else if signs then skipped "construction.keyed" "the first scheme signs, which the hmac feature does"
    else run "construction.keyed" (keyedClient auth required)
    keylessly "construction.keyless_401" (keyless401 firstSchemes auth required needs)
    run "construction.moved" movedTest
    run "construction.retyped" retypedTest
    run "construction.retired" retiredTest
    if unusedCases.isEmpty && unusedTaken.isEmpty then
      skipped "construction.unused" "this SDK reads every credential its table holds"
    else run "construction.unused" unusedTest
    run "construction.deepest" deepestTest
    if TestUtility.asked.isEmpty then
      skipped "construction.required" "this SDK requires no option"
    else run "construction.required" requiredTest
    run "construction.feature_settings" featureSettings
    run "construction.test_active" testActiveTest
    run "construction.test_client" testClientTest
    run "construction.list_replaces" listTest
    run "construction.map_expected" mapTest
    let mut placingAlone : Array Value := #[]
    for st in sets do
      if let #[one] := (← TestUtility.setSchemesOf st) then
        if TestUtility.placingKinds.contains (← gpS one "kind") then placingAlone := placingAlone.push one
    if placingAlone.isEmpty then
      skipped "construction.scheme_credential"
        "this SDK declares no scheme placing a credential that a set sends alone"
    else run "construction.scheme_credential" (schemeTest placingAlone)
    run "construction.option_writes" optionWrites
    run "construction.call_headers" (callHeadersTest auth lone firstReady)
    callerTests config lone configured declared required why
    setTests sets firstSet
    besideTest sets firstSet declared why
  go.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"construction: PASS {p}  FAIL {f}"
  if f > 0 then return 1 else return 0
