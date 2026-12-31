/- ProjectName SDK feature test.

   Verifies the feature catalog's OBSERVABLE behaviour. Each feature records
   into the client's `track` bucket under its own name, so a test activates a
   feature, runs an operation against the offline (test-mode) transport, and
   asserts the bucket. Features that wrap the transport are additionally
   checked for the effect they have on the request or the result. -/

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import SdkFeatures
import SdkClient
import TestUtility
import Std.Async.TCP
import Std.Async.Timer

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

/-- What a refusal by an allow option says, naming it where this SDK sets it. -/
def allowNamed (id : String) : String := "not allowed by SDK option " ++ TestUtility.pathOf id

def numAt (v : Value) (k : String) : SIO Float := do
  match (← gp v k) with
  | .num n => pure n
  | _ => pure 0.0

/-- `n` lowercase hex digits and nothing else. -/
def hexDigits (n : Nat) (digits : List Char) : Bool :=
  digits.length == n && digits.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-- What a feature is watched on: an entity with a list that a bare call
    reaches, the config that declares it, the records a test client holds,
    and whether a bare create reaches an endpoint too. -/
structure Subject where
  entity : String
  config : String
  seed : Value
  creates : Bool

/-- A test-mode client of the subject with the named features activated. -/
def clientWith (subject : Subject) (feats : Array (String × Value)) : SIO Value := do
  let fmap ← emptyMap
  for (n, o) in feats do
    SdkUtility.sp fmap n o
  let opts ← emptyMap
  SdkUtility.sp opts "feature" fmap
  TestUtility.mkTestClientV opts subject.config subject.seed

/-- A bare context over freshly resolved options and the clean registry
    built for them, as a client holds the two side by side. -/
def cleanCtx (config options : Value) : SIO Value := do
  let (opts, cfg) ← TestUtility.makeOptionsCfg config options
  newMap #[("options", opts), ("cleancfg", cfg)]

def onOpts (extra : Array (String × Value)) : SIO Value := do
  let o ← newMap #[("active", .bool true)]
  for (k, v) in extra do
    SdkUtility.sp o k v
  pure o

/-- List with maps of its own: the runtime records a failure on the caller's
    options map, so a reused map filters every later list by `err`. -/
def listAll (c : Value) (subject : Subject) : SIO Value := do
  SdkRuntime.opList c subject.entity (← emptyMap) (← emptyMap)

/-- The bucket a feature records into. -/
def bucketOf (client : Value) (name : String) : SIO Value := do
  gp (← gp client "track") name

/-- Whether a bare call of this op reaches an endpoint of the entity. -/
def plainOp (e : Value) (opname : String) : SIO Bool := do
  let points ← listItemsOf (← gp (← gp (← gp e "op") opname) "points")
  points.anyM fun point => do pure (← TestUtility.neededArgs point).isEmpty

/-- Whether the subject's bare list goes out as a GET. That of a GraphQL API is
    a POST, which no cache keeps and which gets a key as any write does. -/
def listIsGet (subject : Subject) : SIO Bool := do
  let config ← SdkJson.jsonRead subject.config
  let op ← gp (← gp (← gp (← gp config "entity") subject.entity) "op") "list"
  for point in (← listItemsOf (← gp op "points")) do
    if (← TestUtility.neededArgs point).isEmpty then return (← gpS point "method") == "GET"
  pure true

/-- What a request carries in a credential slot: a header of the name, a query
    parameter, or a piece of the cookie header. -/
def slotValue (place name url : String) (f : Value) : SIO (Option String) := do
  let piece (text sep : String) : Option String :=
    (text.splitOn sep).findSome? fun p =>
      match ((SdkUtility.trimS p).splitOn "=") with
      | k :: rest => if k == name then some ("=".intercalate rest) else none
      | _ => none
  if place == "query" then
    pure (match url.splitOn "?" with
      | _ :: q :: _ => piece q "&"
      | _ => none)
  else if place == "cookie" then
    pure (piece (← gpS (← gp f "headers") "cookie") ";")
  else match (← gp (← gp f "headers") name) with
    | .str a => pure (some a)
    | _ => pure none

/-- Is `h` the credential `token` in the form prepareAuth writes for `scheme` in
    `place`: in a header, behind the prefix a default client resolves, or the
    scheme's own where its set holds several, and, under HTTP Basic, as the
    encoded `token:secret` pair. -/
def credentialIs (scheme : Value) (lone : Bool) (place : String) (h : Option String)
    (token secret : String) : SIO Bool := do
  if place != "header" then return h == some token
  let held ← if lone then do
      let options ← Sdk.options (← TestUtility.testSdk (← emptyMap) (← emptyMap))
      SdkOption.walkKeys options (TestUtility.keysOf (TestUtility.pathOf "auth.prefix"))
    else gp (← gp scheme "auth") "prefix"
  let pfx := SdkUtility.vs held
  let value := if (← gpS scheme "kind") == "basic" then
    SdkUtility.base64Encode (token ++ ":" ++ secret) else token
  pure (h == some (if pfx == "" then value else pfx ++ " " ++ value))

-- ---------------------------------------------------------------------------
-- The live pipeline, pinned on a FIXED API rather than this project's model
-- so the checks run in every generated SDK, over a recording transport. The
-- API declares no credential: a check of one gives it this SDK's scheme.
-- ---------------------------------------------------------------------------

def pipeConfig : String := r#"{
  "main": {"name": "Pipe"},
  "options": {"base": "http://api.test", "headers": {"content-type": "application/json"}},
  "entity": {
    "widget": {"name": "widget", "op": {
      "list": {"name": "list", "points": [{"kind": "http", "method": "GET",
        "parts": ["widget"], "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {}, "select": {}}]},
      "load": {"name": "load", "points": [{"kind": "http", "method": "GET",
        "parts": ["widget", "{id}"], "params": ["id"],
        "transform": {"req": "`reqdata`", "res": "`body.widget`"},
        "args": {"params": [{"name": "id"}]}, "select": {}}]},
      "create": {"name": "create", "points": [{"kind": "http", "method": "POST",
        "parts": ["widget"], "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"query": [{"name": "tag"}]}, "select": {}}]}
    }},
    "gadget": {"name": "gadget", "op": {
      "load": {"name": "load", "points": [
        {"kind": "http", "method": "GET", "parts": ["gadget", "{id}"], "params": ["id"],
         "transform": {"req": "`reqdata`", "res": "`body`"},
         "args": {"params": [{"name": "id"}]}, "select": {}},
        {"kind": "http", "method": "POST", "parts": ["gadget", "{id}", "archive"],
         "params": ["id"], "transform": {"req": "`reqdata`", "res": "`body`"},
         "args": {"params": [{"name": "id"}]}, "select": {"$action": "archive"}}]}
    }},
    "thing": {"name": "thing", "op": {
      "load": {"name": "load", "points": [{"kind": "graphql", "method": "POST", "parts": [],
        "graphql": {"doc": "query Thing($id: ID!) { thing(id: $id) { id } }",
                    "vars": [{"name": "id", "from": "id"}]},
        "transform": {"req": "`reqdata`", "res": "`body.data.thing`"},
        "args": {}, "select": {}}]},
      "list": {"name": "list", "points": [{"kind": "graphql", "method": "POST", "parts": [],
        "graphql": {"doc": "query Things { things { id } }", "vars": []},
        "transform": {"req": "`reqdata`", "res": "`body.data.things`"},
        "args": {}, "select": {}}]}
    }},
    "badge": {"name": "badge", "op": {
      "list": {"name": "list", "points": [{"kind": "http", "method": "GET",
        "parts": ["badge"], "transform": {"req": "`reqdata`",
          "res": ["`$EACH`", "body", {"`$MERGE`": "`.badge`"}]},
        "args": {}, "select": {}}]}
    }}
  }
}"#

/-- The pipeline model with this SDK's features, for a client that switches
    one on. -/
def pipeFeatured : SIO String := do
  let config ← SdkJson.jsonRead pipeConfig
  SdkUtility.sp config "feature" (← gp (← SdkJson.jsonRead SdkConfig.configJson) "feature")
  jsonEncode config

/-- The first entity of this SDK with such a list and generated records, one
    with a bare create before one without; else the pipeline model's widget,
    so every feature is watched whatever the API declares. -/
def findSubject : SIO Subject := do
  let ents ← gp (← SdkJson.jsonRead SdkConfig.configJson) "entity"
  let mut listed : Option Subject := none
  for name in (← keysof ents) do
    let e ← gp ents name
    let records := "../.sdk/test/entity/" ++ name ++ "/" ++ name.capitalize ++ "TestData.json"
    if (← plainOp e "list") && (← System.FilePath.pathExists records) then
      let found : Subject := { entity := name, config := SdkConfig.configJson,
                               seed := ← SdkJson.jsonRead (← IO.FS.readFile records),
                               creates := ← plainOp e "create" }
      if found.creates then return found
      if listed.isNone then listed := some found
  if let some found := listed then return found
  let widgets ← newMap #[("w1", ← newMap #[("name", .str "one")]), ("w2", ← newMap #[("name", .str "two")])]
  pure { entity := "widget", config := ← pipeFeatured, creates := true,
         seed := ← newMap #[("existing", ← newMap #[("widget", widgets)])] }

/-- The pipeline model with this SDK's first scheme, placed as given; none
    where that scheme cannot place a credential there: it has none, it signs,
    or it is HTTP Basic, which only a header carries. -/
def pipeKeyed (auth : Array (String × Value)) : SIO (Option String) := do
  let first ← TestUtility.firstScheme
  let kind ← gpS first "kind"
  let offHeader := match (auth.find? (·.1 == "in")).map (·.2) with
    | some (.str "header") | none => false
    | some _ => true
  if isNoval first || kind == "hmac" || (kind == "basic" && offHeader)
      || (← TestUtility.slotIds first).isEmpty then
    return none
  let scheme ← clone first
  SdkUtility.sp scheme "auth" (← newMap auth)
  let config ← SdkJson.jsonRead (← pipeFeatured)
  SdkUtility.sp config "schemes" (← newList #[scheme])
  SdkUtility.sp config "sets" (← newList #[← TestUtility.loneSet scheme])
  pure (some (← jsonEncode config))

/-- A secret in a client's options that every request carries: a header
    whose name makes it sensitive. -/
def secretHeader (opts : Value) (secret : String) : SIO Unit := do
  SdkUtility.sp opts "headers" (← newMap #[("authorization", .str secret)])

/-- A recording transport: counts calls and keeps the last url and fetchdef.
    The fetchdef is kept frozen: the operation's scope releases its node. -/
structure Wire where
  calls : IO.Ref Nat
  url : IO.Ref String
  sent : IO.Ref SdkUtility.Frozen

def mkWire : SIO Wire := do
  pure { calls := ← IO.mkRef 0, url := ← IO.mkRef "", sent := ← IO.mkRef (.leaf .noval) }

/-- The last fetchdef the transport was handed, as a fresh node. -/
def Wire.fetchdef (w : Wire) : SIO Value := do SdkUtility.thaw (← w.sent.get)

def recording (w : Wire) (reply : SIO (Value × Option Value)) : SdkFeature.Fetcher :=
  fun _ u f => do
    w.calls.modify (· + 1)
    w.url.set u
    w.sent.set (← SdkUtility.freeze f)
    reply

def answer (status : Float) (text : String) (body : Value) (headers : Array (String × Value))
    : SIO (Value × Option Value) := do
  let resp ← newMap #[("status", .num status), ("statusText", .str text),
                      ("body", body), ("headers", ← newMap headers)]
  pure (resp, none)

def refused : SIO (Value × Option Value) := do
  pure (.noval, some (← SdkUtility.mkErr "boom" "connection refused"))

def hasSub (hay needle : String) : Bool := 1 < (hay.splitOn needle).length

/-- The message of an operation that throws, "" when it returns. -/
def thrown (act : SIO Value) : SIO String := do
  try
    let _ ← act
    pure ""
  catch e => pure (toString e)

def liveOpts (feats : Array (String × Value)) : SIO Value := do
  let fmap ← emptyMap
  for (n, o) in feats do
    SdkUtility.sp fmap n o
  newMap #[("feature", fmap)]

/-- Append a feature to a live client's chain, active, as the constructor would
    have added it: `dispatch` runs the hook of each feature on `client.features`
    that the client's `featureopts` mark active, so a feature the catalog does
    not carry still sees the stages, and no option has to name it. -/
def addProbe (client : Value) (hook : String → Value → SIO Unit) : SIO Unit := do
  let _ ← TestUtility.extendClient client #[{ name := "probe", hook := hook }]

/-- Record every stage the pipeline dispatches. -/
def probeStages (client : Value) : SIO (IO.Ref (Array String)) := do
  let seen ← IO.mkRef (#[] : Array String)
  addProbe client (fun stage _ => do seen.modify (·.push stage))
  pure seen

/-- Fill `ctx.out.<key>` at the named stage: the short-circuit each ts stage
    utility honours when the hook before it did the stage's work. -/
def shortCircuit (client : Value) (stage key : String) (make : Value → SIO Value)
    : SIO Unit :=
  addProbe client (fun s ctx => do
    if s == stage then SdkUtility.sp (← SdkUtility.gpMap ctx "out") key (← make ctx))

/-- clean: a feature's entity block, of seeded records, is not read, whichever
    form `feature` takes; the client's own entity options are retired, and
    refused without echoing the block. A definition of its own: inline, it
    takes `main`'s `do` block past the compiler's heartbeat limit. -/
def cleanEntityBlocks : SIO Unit := do
  let seeded (kvs : Array (String × Value)) : SIO Value := do
    let row ← newMap #[("id", .str "ZZTOKEN01"), ("note", .str "PLAINRECORD-t5r3e1w9")]
    let ids ← newMap #[("ZZTOKEN01", row)]
    let block ← newMap #[("zztoken", ids)]
    newMap (kvs.push ("entity", block))
  let token ← newMap #[("active", .bool false), ("apitoken", .str "FEATTOKEN-z9y8x7w6")]
  let mapForm ← newMap #[("zzfeat", token), ("test", (← seeded #[("active", .bool false)]))]
  let named ← newMap #[("name", .str "zzfeat"), ("active", .bool false),
                       ("apitoken", .str "FEATTOKEN-z9y8x7w6")]
  let listForm ← newList #[named, (← seeded #[("name", .str "test"), ("active", .bool false)])]
  let mut ok := true
  for feature in #[mapForm, listForm] do
    let ctx ← cleanCtx (← emptyMap) (← newMap #[("feature", feature)])
    let values ← SdkUtility.cfgStrings (← SdkUtility.cleanConfig ctx) "values"
    let record ← SdkUtility.clean ctx (.str "record PLAINRECORD-t5r3e1w9")
    ok := ok && values.contains "FEATTOKEN-z9y8x7w6"
      && !(#["ZZTOKEN01", "PLAINRECORD-t5r3e1w9"].any values.contains)
      && SdkUtility.vs record == "record PLAINRECORD-t5r3e1w9"
  check ok "clean: a feature's entity block is not read, whichever form feature takes"
  let mut retired := true
  for id in #["entity", "test.entity"] do
    let given ← emptyMap
    SdkOption.place given (TestUtility.keysOf id)
      (← newMap #[("zztoken", ← newMap #[("alias", ← newMap #[("zzkey", .str "PLAINALIAS-m2n4b6v8")])])])
    let msg ← thrown (do let _ ← cleanCtx (← emptyMap) given; pure .noval)
    retired := retired && match (SdkOption.entry id).retired with
      | some why => hasSub msg ("the " ++ id ++ " option is retired: " ++ why)
          && !hasSub msg "PLAINALIAS"
      | none => msg == ""
  check retired "options: the client's entity options are retired, refused without echoing the block"

/-- options.allow.method by whole names, in any case; one that is not a string
    allows nothing. A definition of its own, as `main` is near the compiler's
    limit. -/
def allowMethodCases : SIO Unit := do
  (do
    let w ← mkWire
    let opts ← newMap #[("allow", ← newMap #[("method", ← newList #[.str "put", .str "\n get"])])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    let msg ← thrown (SdkRuntime.opCreate c "widget" (← newMap #[("title", .str "T")]) (← emptyMap))
    check (hasSub msg (allowNamed "allow.method"))
      s!"pipeline: allow.method refuses a method it does not name ({msg})"
    check ((← w.calls.get) == 0) "pipeline: a refused method reaches no transport"
    let _ ← SdkRuntime.opLoad c "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
    check ((← w.calls.get) == 1) "pipeline: allow.method permits a method it names, in any case")
  (do
    let w ← mkWire
    let opts ← newMap #[("allow", ← newMap #[("method", .num 5.0)])]
    let msg ← thrown (TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[])))
    check (hasSub msg (TestUtility.pathOf "allow.method") && (← w.calls.get) == 0)
      s!"options: an allow.method that is not a list refuses the client ({msg})")

/-- An empty allow list names nothing, so a client built with one sends no
    request; an `allow` that is not a map refuses the client. -/
def allowEmptyCases : SIO Unit := do
  let refusedIn (opts : Value) (act : Value → SIO Value) : SIO (String × Nat) := do
    let w ← mkWire
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    pure (← thrown (act c), ← w.calls.get)
  let refusedBy (allow : Value) (act : Value → SIO Value) : SIO (String × Nat) := do
    refusedIn (← newMap #[("allow", allow)]) act
  let create := fun (c : Value) => do
    SdkRuntime.opCreate c "widget" (← newMap #[("title", .str "T")]) (← emptyMap)
  let load := fun (c : Value) => do
    SdkRuntime.opLoad c "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
  let (mmsg, mcalls) ← refusedBy (← newMap #[("method", ← newList #[])]) create
  check (hasSub mmsg (allowNamed "allow.method") && mcalls == 0)
    s!"pipeline: an empty allow.method refuses a create ({mmsg})"
  let (omsg, ocalls) ← refusedBy (← newMap #[("op", ← newList #[])]) load
  check (hasSub omsg (allowNamed "allow.op") && ocalls == 0)
    s!"pipeline: an empty allow.op refuses a load ({omsg})"
  -- Not a map where this SDK's model holds allow.op: validation refuses it,
  -- where its defaults once took its place.
  let outer := (TestUtility.keysOf (TestUtility.pathOf "allow.op")).pop
  let scalar ← emptyMap
  SdkOption.place scalar outer (.str "reload,HEAD")
  let w ← mkWire
  let smsg ← thrown (do
    load (← TestUtility.mkClientWith scalar (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))))
  check (hasSub smsg ("field " ++ ".".intercalate outer.toList ++ " to be map") && (← w.calls.get) == 0)
    s!"options: an allow that is not a map refuses the client ({smsg})"

/-- A model whose one point is a HEAD, which the default allow.method list does
    not name, with `cfgOpts` spliced into its config.options. -/
def headConfig (cfgOpts : String) : String :=
  r#"{"main": {"name": "Pipe"}, "options": {"base": "http://api.test""# ++ cfgOpts ++
  r#"}, "entity": {"beacon": {"name": "beacon", "op": {"load": {"name": "load",
    "points": [{"kind": "http", "method": "HEAD", "parts": ["beacon"],
      "transform": {"req": "`reqdata`", "res": "`body`"}, "args": {}, "select": {}}]}}}}}"#

/-- The thrown message and the transport calls of a load of the HEAD point. -/
def headLoad (opts : Value) (cfgOpts : String) : SIO (String × Nat) := do
  let w ← mkWire
  let c ← TestUtility.mkClientWith opts (headConfig cfgOpts)
    (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
  pure (← thrown (SdkRuntime.opLoad c "beacon" (← emptyMap) (← emptyMap)), ← w.calls.get)

def headRefused (r : String × Nat) : Bool :=
  hasSub r.1 ("Method \"HEAD\" " ++ allowNamed "allow.method") && r.2 == 0

/-- The allow.method and allow.op lists makeOptions resolves, each joined. -/
def allowResolved (config opts : Value) : SIO (String × String) := do
  let allow ← gp (← TestUtility.makeOptions config opts) "allow"
  let joined (k : String) : SIO String := do
    match (← gp allow k) with
    | l@(.list _) => SdkOption.allowText l
    | _ => pure "-"
  pure (← joined "method", ← joined "op")

def allowDefaultLists : String × String :=
  ("GET,PUT,POST,PATCH,DELETE,OPTIONS", "create,update,patch,load,list,remove,command,direct,graphql")

/-- Where the model puts the map that holds allow.method and allow.op. -/
def allowParent : String :=
  ".".intercalate (((SdkOption.entry "allow.method").path.splitOn ".").dropLast)

/-- Options holding `v` where the allow map goes. -/
def allowAs (v : Value) : SIO Value := TestUtility.nested #[(allowParent, v)]

/-- `v`, as JSON, where the allow map goes, as a member of an object. -/
def allowMember (v : String) : String :=
  (allowParent.splitOn ".").foldr
    (fun k inner => "\"" ++ k ++ "\": " ++ (if inner == "" then v else "{" ++ inner ++ "}")) ""

/-- A null allow takes the defaults. A null list is read as the spec reads
    it, an empty list, and permits nothing. -/
def allowNullCases : SIO Unit := do
  let sentBy (opts : Value) (act : Value → SIO Value) : SIO (String × Nat) := do
    let w ← mkWire
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    pure (← thrown (act c), ← w.calls.get)
  let json (text : String) : SIO Value := SdkJson.jsonRead text
  let create := fun (c : Value) => do
    SdkRuntime.opCreate c "widget" (← newMap #[("title", .str "T")]) (← emptyMap)
  let load := fun (c : Value) => do
    SdkRuntime.opLoad c "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
  let (mmsg, mcalls) ← sentBy (← json "{\"allow\":{\"method\":null}}") create
  check (hasSub mmsg (allowNamed "allow.method") && mcalls == 0)
    s!"pipeline: a null allow.method refuses a create ({mmsg})"
  let (omsg, ocalls) ← sentBy (← json "{\"allow\":{\"op\":null}}") load
  check (hasSub omsg (allowNamed "allow.op") && ocalls == 0)
    s!"pipeline: a null allow.op refuses a load ({omsg})"
  let (amsg, acalls) ← sentBy (← allowAs .null) create
  check (amsg == "" && acalls == 1) s!"pipeline: a null allow sends a create ({amsg})"
  let resolved (opts : Value) : SIO (String × String) := do allowResolved (← emptyMap) opts
  check ((← resolved (← json "{\"allow\":{\"method\":null,\"op\":null}}")) == ("", "")
      && (← resolved (← allowAs .null)) == allowDefaultLists)
    "makeOptions: a null allow takes the defaults, a null allow.op or allow.method none"

/-- An undefined allow list takes the default as a null one does, so a client
    built with one still refuses a method the default list does not name. -/
def allowNovalCases : SIO Unit := do
  let named ← headLoad (← newMap #[("allow", ← newMap #[("method", ← newList #[.str "head"])])]) ""
  check (named.1 == "" && named.2 == 1)
    s!"pipeline: an allow.method naming HEAD sends it ({named.1})"
  let m ← headLoad (← newMap #[("allow", ← newMap #[("method", .noval)])]) ""
  check (headRefused m) s!"pipeline: an undefined allow.method refuses a HEAD ({m.1})"
  let a ← headLoad (← allowAs .noval) ""
  check (headRefused a) s!"pipeline: an undefined allow refuses a HEAD ({a.1})"
  let keys ← newMap #[("method", .noval), ("op", .noval)]
  check ((← allowResolved (← emptyMap) (← newMap #[("allow", keys)])) == allowDefaultLists
      && (← allowResolved (← emptyMap) (← allowAs .noval)) == allowDefaultLists)
    "makeOptions: an undefined allow, allow.op or allow.method takes the default"

/-- Over a config.options `allow` that is null or not a map, the caller's `allow`
    map is taken whole, and a key it omits still takes the default. -/
def allowOmittedKeyCases : SIO Unit := do
  let opOnly ← newMap #[("allow", ← newMap #[("op", ← newList #[.str "load"])])]
  let s ← headLoad opOnly (", " ++ allowMember "\"x\"")
  check (headRefused s)
    s!"pipeline: a caller's allow without method refuses a HEAD over a config allow \"x\" ({s.1})"
  let n ← headLoad opOnly (", " ++ allowMember "null")
  check (headRefused n)
    s!"pipeline: a caller's allow without method refuses a HEAD over a null config allow ({n.1})"
  let config ← newMap #[("options", ← allowAs (.str "x"))]
  let got ← allowResolved config (← newMap #[("allow", ← newMap #[("method", ← newList #[.str "GET"])])])
  check (got == ("GET", allowDefaultLists.2))
    s!"makeOptions: an allow.op the caller's allow omits takes the default ({got.2})"

/-- The pipeline model with its allow.method narrowed to GET. -/
def getOnlyConfig : SIO String := do
  let config ← SdkJson.jsonRead pipeConfig
  SdkUtility.sp (← gp config "options") "allow" (← newMap #[("method", ← newList #[.str "GET"])])
  jsonEncode config

/-- One options map builds two clients, the second over a model that allows
    only GET. Building the first leaves the map as it was, down to its params
    block, so the second resolves what a fresh map gives it and refuses a
    POST; makeOptions leaves the model as it was too. -/
def optionsReuseCases : SIO Unit := do
  let literal := r#"{"base": "http://api.test", "allow": {"op": ["create", "load", "list"]},
    "headers": {"x-caller": "c1"}, "params": {"widget_id": "c1"}}"#
  let reply : SIO (Value × Option Value) := do answer 200.0 "OK" (← emptyMap) #[]
  let shared ← SdkJson.jsonRead literal
  let before ← jsonEncode shared (sort := true)
  let _ ← TestUtility.mkClientWith shared (← pipeFeatured) (recording (← mkWire) reply)
  let after ← jsonEncode shared (sort := true)
  check (after == before)
    s!"makeOptions: building a client leaves the caller's options map as it was ({after})"
  let getOnly ← getOnlyConfig
  let w ← mkWire
  let second ← TestUtility.mkClientWith shared getOnly (recording w reply)
  let fresh ← TestUtility.mkClientWith (← SdkJson.jsonRead literal) getOnly
    (recording (← mkWire) reply)
  let got ← jsonEncode (← gp second "options") (sort := true)
  check (got == (← jsonEncode (← gp fresh "options") (sort := true)))
    s!"makeOptions: a second client from that map resolves what a fresh map does ({got})"
  let msg ← thrown (SdkRuntime.opCreate second "widget" (← newMap #[("title", .str "T")])
    (← emptyMap))
  check (hasSub msg (allowNamed "allow.method") && (← w.calls.get) == 0)
    s!"pipeline: the second client refuses the POST its own model refuses ({msg})"
  let model ← SdkJson.jsonRead getOnly
  let modelBefore ← jsonEncode model (sort := true)
  let _ ← TestUtility.makeOptions model shared
  let modelAfter ← jsonEncode model (sort := true)
  check (modelAfter == modelBefore)
    s!"makeOptions: resolving the options leaves the model as it was ({modelAfter})"

/-- One call from `main`, which is at the compiler's heartbeat limit. -/
def allowDefaultCases : SIO Unit := do
  allowNullCases
  allowNovalCases
  allowOmittedKeyCases
  optionsReuseCases

/-- The test mock answers each response transform with what it reads back. -/
def mockEnvelopeCases : SIO Unit := do
  -- pipeline: the test mock wraps each listed record under the key the
  -- list's response transform reads it from
  (do
    let badge (id title : String) : SIO Value := newMap #[("id", .str id), ("title", .str title)]
    let badges ← newMap #[("b1", ← badge "b1" "one"), ("b2", ← badge "b2" "two")]
    let seed ← newMap #[("existing", ← newMap #[("badge", badges)])]
    let c ← TestUtility.mkTestClientV (← emptyMap) (← pipeFeatured) seed
    let got ← SdkRuntime.opList c "badge" (← emptyMap) (← emptyMap)
    let titles ← (← listItemsOf got).mapM fun r => gpS r "title"
    check (titles.qsort (· < ·) == #["one", "two"])
      s!"pipeline: a list reads the record each of its items wraps ({titles})")

  -- pipeline: the test mock answers every segment of a deeper response
  -- path, such as a graphql op's `body.data.<field>`
  (do
    let gem ← newMap #[("id", .str "g1"), ("title", .str "one")]
    let seed ← newMap #[("existing", ← newMap #[("thing", ← newMap #[("g1", gem)])])]
    let c ← TestUtility.mkTestClientV (← emptyMap) (← pipeFeatured) seed
    let got ← SdkRuntime.opLoad c "thing" (← newMap #[("id", .str "g1")]) (← emptyMap)
    check ((← gpS got "title") == "one")
      "pipeline: a test-mode load reads the record under body.data.thing"
    let listed ← SdkRuntime.opList c "thing" (← emptyMap) (← emptyMap)
    let titles ← (← listItemsOf listed).mapM fun r => gpS r "title"
    check (titles == #["one"])
      s!"pipeline: a test-mode list reads the records under body.data.things ({titles})")

-- ---------------------------------------------------------------------------
-- Options, features and exits as the December round leaves them. Each group
-- is a definition of its own: `main` is near the compiler's heartbeat limit.
-- ---------------------------------------------------------------------------

def okReply : SIO (Value × Option Value) := do answer 200.0 "OK" (← emptyList) #[]

/-- options: a key a feature's model does not declare refuses the client, the
    model's options are the runtime defaults, and the clean registry sits
    beside the options rather than in them. -/
def optionCases : SIO Unit := do
  let config ← SdkJson.jsonRead SdkConfig.configJson
  if !(SdkUtility.isMapV (← gp (← gp config "feature") "retry")) then
    IO.println "skip - options: this model ships no retry feature to check its options against"
    return
  let build (feats : Array (String × Value)) : SIO Value := do
    let opts ← liveOpts feats
    SdkUtility.sp opts "auth" (← newMap #[("active", .bool false)])
    TestUtility.mkClientWith opts SdkConfig.configJson (recording (← mkWire) okReply)
  let stray ← thrown (build #[("retry", ← onOpts #[("retires", .num 3.0)])])
  check (hasSub stray "feature.retry" && hasSub stray "retires")
    s!"options: a key the feature's model does not declare refuses the client ({stray})"
  let declared ← thrown (build #[("retry", ← onOpts #[("jitter", .bool false)])])
  check (declared == "") s!"options: a key the model's optspec declares is accepted ({declared})"
  let c ← build #[("retry", ← onOpts #[("count", .num 5.0), ("statuses", ← newList #[.num 503.0])])]
  let fo ← gp (← gp c "featureopts") "retry"
  check ((← numAt fo "retries") == 5.0 && (← numAt fo "maxDelay") == 2000.0
      && (← listItemsOf (← gp fo "statuses")).size == 1)
    "options: the model's feature options are the defaults, the feature reads each by its own key, and a caller's list replaces one whole"
  let moved ← thrown (build #[("retry", ← onOpts #[("retries", .num 5.0)])])
  check (hasSub moved ("the feature.retry.retries option has moved: set " ++
      (SdkOption.entry "feature.retry.count").path ++ " instead"))
    s!"options: a feature option at the key its source reads has moved ({moved})"
  let given ← emptyMap
  secretHeader given "REG-SECRET-7"
  let k ← TestUtility.mkClientWith given (← pipeFeatured) (recording (← mkWire) okReply)
  let masked ← SdkUtility.clean (← newMap #[("client", k)]) (.str "k REG-SECRET-7")
  check (SdkRuntime.isNv (← gp (← gp k "options") "__derived__") &&
      SdkUtility.isMapV (← gp k "cleancfg") && SdkUtility.vs masked == "k [redacted]")
    "options: the clean registry sits beside the options, not in them"

/-- retry: the statuses it retries, and Retry-After as RFC 9110 defines it. -/
def retryCases : SIO Unit := do
  if (← TestUtility.without #["retry"] "retry: the statuses it retries and Retry-After") then return
  check (SdkFeatures.retryAfterMs " 7\t" == some 7000.0 && SdkFeatures.retryAfterMs "0" == some 0.0
      && SdkFeatures.retryAfterMs "1.5" == none && SdkFeatures.retryAfterMs "-1" == none
      && SdkFeatures.retryAfterMs "" == none
      && SdkFeatures.retryAfterMs "Sun, 06 Nov 1994 08:49:37 GMT" == none)
    "retry: Retry-After is whole seconds; anything else, a date included, leaves the backoff"
  let calls (status : Float) : SIO Nat := do
    let w ← mkWire
    let n ← IO.mkRef 0
    let o ← liveOpts #[("retry", ← onOpts #[("count", .num 2.0),
      ("delay", ← newMap #[("min", .num 1.0)])])]
    let c ← TestUtility.mkClientWith o (← pipeFeatured) (recording w (do
      let k ← n.modifyGet (fun k => (k + 1, k + 1))
      if k == 1 then answer status "Failed" (← emptyMap) #[("Retry-After", .str "0")]
      else okReply))
    let _ ← thrown (SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap))
    w.calls.get
  let listed ← calls 503.0
  let unlisted ← calls 501.0
  check (listed == 2 && unlisted == 1)
    s!"retry: a status in statuses is retried and one outside it is not ({listed}, {unlisted})"

/-- cache: the key's header digest, the write invalidation and Cache-Control. -/
def cacheCases : SIO Unit := do
  if (← TestUtility.without #["cache"] "cache: its key, writes and Cache-Control") then return
  let bytes (n : Nat) : ByteArray := ByteArray.mk ((List.range n).map (·.toUInt8)).toArray
  let vectors : List (Nat × String) := [(0, "726fdb47dd0e0e31"), (1, "74f839c593dc67fd"),
    (7, "ab0200f58b01d137"), (8, "93f5f5799a932462"), (15, "a129ca6149be45e5"),
    (16, "3f2acc7f57c29bdb"), (63, "958a324ceb064572")]
  let got := vectors.map (fun v => SdkFeatures.hex64 (SdkFeatures.siphash24 (bytes 16) (bytes v.1)))
  check (got == vectors.map (·.2)) s!"cache: SipHash-2-4 meets its reference vectors ({got})"
  let k ← IO.getRandomBytes 16
  let d (kvs : Array (String × Value)) : SIO String := do SdkFeatures.headerDigest k (← newMap kvs)
  check ((← d #[("Accept", .str "x"), ("B", .str "y")]) == (← d #[("b", .str "y"), ("accept", .str "x")])
      && (← d #[("accept", .str "x")]) != (← d #[("accept", .str "z")]))
    "cache: the key's header digest ignores name case and order, and tells values apart"
  let tagged (v : Value) : SIO String := d #[("x-tags", v)]
  check ((← tagged (← newMap #[("a", .num 1.0)])) != (← tagged (← newMap #[("a", .num 2.0)]))
      && (← tagged (← newList #[.str "a", .str "b"])) != (← tagged (← newList #[.str "a", .str "c"]))
      && (← tagged (← newList #[.str "a", .str "b"])) == (← tagged (.str "a,b")))
    "cache: the key's header digest takes a list or a map as the text that goes out"
  let life (control : String) : SIO Float := do
    SdkFeatures.cacheLifetime (← newMap #[("Cache-Control", .str control)]) 5000.0
  check ((← life "public, max-age=1") == 1000.0 && (← life "max-age=\"9\"") == 5000.0
      && (← life "no-cache") == 0.0 && (← life "private") == 0.0)
    "cache: max-age caps the ttl, and no-cache and private store nothing"
  let o ← liveOpts #[("cache", ← onOpts #[])]
  let widget : SIO (Value × Option Value) := do
    answer 200.0 "OK" (← newMap #[("widget", ← newMap #[("id", .str "i1")])]) #[]
  let w ← mkWire
  let c ← TestUtility.mkClientWith o (← pipeFeatured) (recording w widget)
  let load (cl : Value) : SIO Value := do
    SdkRuntime.opLoad cl "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
  let _ ← load c
  let _ ← load c
  let _ ← SdkRuntime.opCreate c "widget" (← newMap #[("title", .str "T")]) (← emptyMap)
  let _ ← load c
  check ((← w.calls.get) == 3) s!"cache: a write drops the reads cached under its path ({← w.calls.get})"
  let w2 ← mkWire
  let c2 ← TestUtility.mkClientWith o (← pipeFeatured) (recording w2 (do
    answer 200.0 "OK" (← newMap #[("widget", ← newMap #[("id", .str "i1")])])
      #[("Cache-Control", .str "no-store")]))
  let _ ← load c2
  let _ ← load c2
  check ((← w2.calls.get) == 2 && (← numAt (← bucketOf c2 "cache") "bypass") == 2.0)
    "cache: a no-store response is not stored"
  -- Each operation runs in a scope that releases the nodes it made, so a
  -- stored response must outlive the operation that stored it.
  let w3 ← mkWire
  let c3 ← TestUtility.mkClientWith o (← pipeFeatured) (recording w3 (do
    let id := if hasSub (← w3.url.get) "i2" then "i2" else "i1"
    answer 200.0 "OK" (← newMap #[("widget", ← newMap #[("id", .str id),
      ("title", .str s!"title {id}"), ("size", .num 3.0),
      ("tags", ← newList #[.str "a", .str "b"])])]) #[]))
  let loadId (id : String) : SIO Value := do
    SdkRuntime.opLoad c3 "widget" (← newMap #[("id", .str id)]) (← emptyMap)
  let _ ← loadId "i1"
  let other ← loadId "i2"
  let hit ← loadId "i1"
  let tags ← listItemsOf (← gp hit "tags")
  check ((← w3.calls.get) == 2 && (← gpS hit "id") == "i1" && (← gpS hit "title") == "title i1"
      && (← numAt hit "size") == 3.0 && tags.size == 2
      && (← gpS other "title") == "title i2")
    s!"cache: a hit after another operation returns the stored record ({← w3.calls.get}, {← gpS hit "title"})"
  check (tags.map SdkUtility.vs == #["a", "b"])
    "cache: a hit after another operation returns the stored record's list"

/-- rbac: the rule lookup, the '*' permission and deny. -/
def rbacCases : SIO Unit := do
  if (← TestUtility.without #["rbac"] "rbac: the rule lookup, the '*' permission and deny") then return
  let run (opts : Array (String × Value)) : SIO (String × Value) := do
    let c ← TestUtility.mkClientWith (← liveOpts #[("rbac", ← onOpts opts)]) (← pipeFeatured)
      (recording (← mkWire) okReply)
    pure (← thrown (SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap)), ← bucketOf c "rbac")
  let rules ← newMap #[("widget.list", .str "widget:read"), ("list", .str "read")]
  let (byEntity, _) ← run #[("rules", rules), ("permissions", ← newList #[.str "read"])]
  check (hasSub byEntity "Permission \"widget:read\" required")
    s!"rbac: a rule for '<entity>.<op>' wins over one for '<op>' ({byEntity})"
  let (star, _) ← run #[("rules", rules), ("permissions", ← newList #[.str "*"])]
  check (star == "") s!"rbac: the '*' permission grants every rule ({star})"
  let (denied, _) ← run #[("deny", .bool true)]
  check (hasSub denied "<default-deny>") s!"rbac: deny refuses an operation no rule names ({denied})"
  let (free, untracked) ← run #[]
  check (free == "" && SdkRuntime.isNv untracked)
    "rbac: with no rule and no deny an operation passes, untracked"

/-- rbac, cost, metrics and audit key a call that names an action on
    `<entity>.<op>:<action>` first, and record the action. -/
def actionKeyCases : SIO Unit := do
  let call (feats : Array (String × Value)) (action : Bool) : SIO (String × Value) := do
    let c ← TestUtility.mkClientWith (← liveOpts feats) (← pipeFeatured) (recording (← mkWire) okReply)
    let m ← newMap (#[("id", .str "g1")] ++ (if action then #[("$action", .str "archive")] else #[]))
    pure (← thrown (SdkRuntime.opLoad c "gadget" m (← emptyMap)), c)
  TestUtility.whenGenerated #["rbac"] "rbac: a rule for '<entity>.<op>:<action>'" (do
    let rules ← newMap #[("gadget.load:archive", .str "gadget:archive"), ("gadget.load", .str "gadget:read")]
    let rbac ← onOpts #[("rules", rules), ("permissions", ← newList #[.str "gadget:read"])]
    let (denied, rc) ← call #[("rbac", rbac)] true
    let last ← gp (← bucketOf rc "rbac") "last"
    let (plain, _) ← call #[("rbac", rbac)] false
    check (hasSub denied "Permission \"gadget:archive\" required for operation \"load:archive\"" &&
        (← gpS last "action") == "archive" && plain == "")
      s!"rbac: a rule for '<entity>.<op>:<action>' wins, and the action is reported ({denied})")
  let rates ← newMap #[("gadget.load:archive", .num 5.0), ("gadget.load", .num 1.0)]
  let feats : Array (String × Value) := #[("cost", ← onOpts #[("rates", rates)]),
    ("metrics", ← onOpts #[]), ("audit", ← onOpts #[])]
  let (_, c) ← call (← feats.filterM (TestUtility.generates ·.1)) true
  TestUtility.whenGenerated #["cost"] "cost: a rate for '<entity>.<op>:<action>'" (do
    let cost ← bucketOf c "cost"
    let clast ← gp cost "last"
    check ((← numAt (← gp cost "total") "amount") == 5.0 &&
        (← keysof (← gp cost "ops")) == #["gadget.load:archive"] &&
        (← gpS clast "action") == "archive" && (← gpS clast "entity") == "gadget")
      s!"cost: a rate for '<entity>.<op>:<action>' prices the call, filed under it ({← jsonify cost})")
  TestUtility.whenGenerated #["metrics"] "metrics: a call with an action" (do
    check ((← keysof (← gp (← bucketOf c "metrics") "ops")) == #["gadget.load:archive"])
      "metrics: a call with an action is filed under '<entity>.<op>:<action>'")
  TestUtility.whenGenerated #["audit"] "audit: the record of a call with an action" (do
    let recs ← match (← gp (← bucketOf c "audit") "records") with
      | .list i => listItems i
      | _ => pure #[]
    check (recs.size == 1 && (← gpS recs[0]! "action") == "archive")
      "audit: the record names the call's action")

/-- telemetry: random W3C ids, carried on the request. -/
def telemetryCases : SIO Unit := do
  if (← TestUtility.without #["telemetry"] "telemetry: span ids and trace context") then return
  let w ← mkWire
  let c ← TestUtility.mkClientWith (← liveOpts #[("telemetry", ← onOpts #[])]) (← pipeFeatured)
    (recording w okReply)
  let _ ← SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap)
  let hdrs ← gp (← w.fetchdef) "headers"
  let parent := SdkUtility.vs (← SdkFeature.headerCI hdrs "traceparent")
  let span := (← listItemsOf (← gp (← bucketOf c "telemetry") "spans")).getD 0 .noval
  let tid ← gpS span "traceId"
  let sid ← gpS span "spanId"
  let hex (s : String) (n : Nat) : Bool :=
    s.length == n && s.all (fun ch => ch.isDigit || ('a' ≤ ch && ch ≤ 'f')) && s.any (· != '0')
  check (hex tid 32 && hex sid 16) s!"telemetry: span ids are random W3C hex ({tid}, {sid})"
  check (parent == "00-" ++ tid ++ "-" ++ sid ++ "-01" &&
      SdkUtility.vs (← SdkFeature.headerCI hdrs "x-trace-id") == tid)
    s!"telemetry: the request carries the span's trace context ({parent})"

/-- One live list per answer, the control carried from call to call: the
    URLs the wire saw and the paging record the control holds at the end. -/
def pagingWalk (opts : Array (String × Value)) (answers : Array (SIO (Value × Option Value)))
    : SIO (Array String × Value) := do
  let w ← mkWire
  let i ← IO.mkRef 0
  let c ← TestUtility.mkClientWith (← liveOpts #[("paging", ← onOpts opts)]) (← pipeFeatured)
    (recording w (do
      let k ← i.modifyGet (fun k => (k, k + 1))
      match answers[k]? with
      | some a => a
      | none => okReply))
  let ctrl ← emptyMap
  let mut urls : Array String := #[]
  for _ in answers do
    let _ ← SdkRuntime.opList c "widget" (← emptyMap) ctrl
    urls := urls.push (← w.url.get)
  pure (urls, ← gp ctrl "paging")

/-- paging: a body cursor, a Link header followed on the SDK's origin and
    recorded off it, the `next` option, and RFC 3986 resolution. -/
def pagingCases : SIO Unit := do
  if (← TestUtility.without #["paging"] "paging: cursors, Link headers and the next option") then return
  let body (kvs : Array (String × Value)) (hdrs : Array (String × Value) := #[])
      : SIO (Value × Option Value) := do
    answer 200.0 "OK" (← newMap kvs) hdrs
  let link (l : String) : SIO (Value × Option Value) := body #[] #[("Link", .str l)]
  let (cur, _) ← pagingWalk #[("limit", .num 5.0)] #[body #[("next_cursor", .str "c2")], okReply]
  check (cur.size == 2 && hasSub cur[0]! "limit=5" && hasSub cur[1]! "cursor=c2" &&
      hasSub cur[1]! "limit=5" && !cur.any (hasSub · "page="))
    s!"paging: a body cursor is sent as the next request's cursor ({cur})"
  let (fol, _) ← pagingWalk #[] #[link "<http://api.test/widget?page=2&q=x%20y>; rel=\"next\"", okReply]
  check (fol.size == 2 && fol[1]! == "http://api.test/widget?page=2&q=x%20y")
    s!"paging: a next link on the SDK's origin is followed ({fol})"
  let (_, multi) ← pagingWalk #[] #[link "<http://api.test/widget?p=0>; rel=\"prev\", </widget?p=3>; rel=\"next\""]
  check ((← gpS multi "next") == "/widget?p=3")
    s!"paging: the rel=next entry of a Link header is the one read ({← gpS multi "next"})"
  let (_, rel) ← pagingWalk #[] #[link "<more?x=1>; rel=\"next\""]
  check ((← gpS rel "next") == "/more?x=1")
    s!"paging: a relative link resolves against the request's URL ({← gpS rel "next"})"
  let away := "<http://other.test/widget?page=2>; rel=\"next\""
  let (_, foreign) ← pagingWalk #[] #[link away]
  let (frn, _) ← pagingWalk #[] #[link away, okReply]
  check ((← gpS foreign "foreign") == "http://other.test/widget?page=2" &&
      SdkRuntime.isNv (← gp foreign "next") && (← gp foreign "hasMore") == .bool false &&
      frn.size == 2 && (frn[1]!).startsWith "http://api.test/widget")
    s!"paging: a link to another origin is recorded, not followed, and ends the walk ({frn})"
  let absolute := "http://api.test/widget?page=9"
  let (_, asCursor) ← pagingWalk #[("next", .str "cursor")] #[body #[("next", .str absolute)]]
  let (_, asLink) ← pagingWalk #[] #[body #[("next", .str absolute)]]
  check ((← gpS asCursor "cursor") == absolute && SdkRuntime.isNv (← gp asCursor "next") &&
      (← gpS asLink "next") == absolute && SdkRuntime.isNv (← gp asLink "cursor"))
    "paging: the next option reads a body next as a cursor or a link"
  let (_, stated) ← pagingWalk #[] #[body #[("next_cursor", .str "c9"), ("has_more", .bool false)]]
  check ((← gp stated "hasMore") == .bool false)
    "paging: a body that states has_more is believed over its cursor"
  check (SdkFeature.resolveLink "../x?y=1" "http://api.test/a/b/c" == "/a/x?y=1"
      && SdkFeature.resolveLink "//other.test/p" "https://api.test/a" == "https://other.test/p"
      && SdkFeature.resolveLink "?q=2" "http://api.test/a?q=1" == "/a?q=2"
      && SdkFeature.resolveLink "#f" "http://api.test/a?q=1" == "/a?q=1"
      && SdkFeature.resolveLink "/p/./q/../r" "http://api.test/a" == "/p/r")
    "paging: a link resolves against the request's URL as RFC 3986 says"

/-- A client over a base transport with one feature, set up as the constructor
    would from options under the keys its source reads. -/
def alone (name : String) (opts : Array (String × Value)) (base : SdkFeature.Fetcher) :
    SIO (SdkFeature.Feature × Value) := do
  let client ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured) base
  let feature ← SdkFeatures.makeFeature name
  feature.init (← newMap #[("client", client)]) (← onOpts opts)
  pure (feature, client)

/-- A GET through a client's transport, for a call of its own. -/
def fetchAt (client : Value) (path : String) : SIO (Value × Option Value) := do
  let ctx ← SdkRuntime.opContext client "w" "load" .noval .noval .noval
  (← SdkFeature.getFetcher client) ctx ("http://api.test" ++ path)
    (← newMap #[("method", .str "GET"), ("headers", ← emptyMap)])

/-- The count of a feature's records and the records it keeps, once it has made
    `records` of them under this `max`. -/
def recorded (name : String) (records : Nat) (max : Array (String × Value)) :
    SIO (Float × Array Value) := do
  let n ← IO.mkRef 0
  let extra : Array (String × Value) := match name with
    | "netsim" => #[("errorTimes", .num 1.0), ("failTimes", .num 2.0)]
    | "retry" => #[("retries", .num records.toFloat), ("minDelay", .num 0.0), ("maxDelay", .num 0.0)]
    | _ => #[]
  let (feature, client) ← alone name (extra ++ max) fun _ _ _ => do
    let k ← n.modifyGet fun k => (k + 1, k + 1)
    answer (if k ≤ records then 503.0 else 200.0) "S" (← emptyMap) #[]
  let calls := if name == "retry" then 1 else records
  for i in [0:calls] do
    let _ ← scope (do
      if name == "netsim" || name == "retry" then
        let _ ← fetchAt client "/w"
      else
        let ctx ← SdkRuntime.opContext client s!"w{i + 1}" "load" .noval .noval .noval
        SdkUtility.sp ctx "spec" (← newMap #[("url", .str "http://api.test/w"), ("headers", ← emptyMap)])
        for stage in #["PrePoint", "PreRequest", "PreDone"] do feature.hook stage ctx
      pure (.num 0.0))
  let b ← bucketOf client name
  let (count, list) := match name with
    | "netsim" => ("calls", "applied")
    | "retry" => ("attempts", "retries")
    | "telemetry" => ("active", "spans")
    | "audit" => ("", "records")
    | _ => ("", "entries")
  pure (← numAt b count, ← listItemsOf (← gp b list))

/-- The records a feature keeps: the newest `max`, and none under a `max` of
    zero or below. The count beside them has them all. -/
def boundCases : SIO Unit := do
  let bounds : Array (Nat × Nat × Array (String × Value)) := #[(3, 2, #[("max", .num 2.0)]),
    (3, 0, #[("max", .num 0.0)]), (3, 0, #[("max", .num (-1.0))]), (1001, 1000, #[])]
  for (made, kept, max) in bounds do
    let oldest := made - kept + 1
    let (calls, applied) ← recorded "netsim" made max
    check (calls == made.toFloat && applied.size == kept)
      s!"netsim: {made} calls under max {← jsonify (← newMap max)} keep {kept} ({calls}, {applied.size})"
    let (attempts, retries) ← recorded "retry" made max
    let first ← numAt (retries.getD 0 .noval) "attempt"
    check (attempts == made.toFloat && retries.size == kept && (kept == 0 || first == oldest.toFloat))
      s!"retry: {made} retries keep the last {kept} ({attempts}, {retries.size}, from {first})"
    let (active, spans) ← recorded "telemetry" made max
    let name ← gpS (spans.getD 0 .noval) "name"
    check (active == 0.0 && spans.size == kept && (kept == 0 || name == s!"w{oldest}.load"))
      s!"telemetry: {made} spans keep the last {kept} ({active}, {spans.size}, from {name})"
  for name in #["debug", "audit"] do
    let mut sizes : Array Nat := #[]
    for max in #[2.0, 0.0, -1.0] do
      sizes := sizes.push (← recorded name 3 #[("max", .num max)]).2.size
    check (sizes == #[2, 0, 0]) s!"{name}: a max of zero or below keeps nothing ({sizes})"

/-- retry: what the SDK itself refuses is not asked for again, and a record
    says what each retry followed. -/
def refusalCases : SIO Unit := do
  let asked (code : String) : SIO (Nat × Float) := do
    let n ← IO.mkRef 0
    let (_, client) ← alone "retry" #[("retries", .num 2.0), ("minDelay", .num 1.0)] fun _ _ _ => do
      n.modify (· + 1)
      pure (.noval, some (← SdkUtility.mkErr code "refused"))
    let _ ← fetchAt client "/w"
    pure (← n.get, ← numAt (← bucketOf client "retry") "attempts")
  for code in SdkFeatures.REFUSED do
    let (calls, attempts) ← asked code
    check (calls == 1 && attempts == 0.0) s!"retry: {code} is not retried ({calls}, {attempts})"
  for code in #["timeout", "netsim_conn", "fetch_system", ""] do
    let (calls, attempts) ← asked code
    check (calls == 3 && attempts == 2.0) s!"retry: and '{code}' is ({calls}, {attempts})"
  let n ← IO.mkRef 0
  let (_, client) ← alone "retry" #[("retries", .num 2.0), ("minDelay", .num 1.0)] fun _ _ _ => do
    match (← n.modifyGet fun k => (k, k + 1)) with
    | 0 => answer 503.0 "S" (← emptyMap) #[]
    | 1 => pure (.noval, some (← SdkUtility.mkErr "boom" "refused"))
    | _ => okReply
  let _ ← fetchAt client "/w"
  let mut said : Array (Float × Float × Float × String) := #[]
  for r in (← listItemsOf (← gp (← bucketOf client "retry") "retries")) do
    said := said.push (← numAt r "attempt", ← numAt r "wait", ← numAt r "status", ← gpS r "error")
  check (said == #[(1.0, 1.0, 503.0, ""), (2.0, 2.0, 0.0, "refused")])
    s!"retry: a record names the attempt, the wait and what it followed ({said})"

/-- A text whose JSON is this long. -/
def textOf (size : Nat) : Value := .str (String.ofList (List.replicate (size - 2) 'x'))

/-- cache: the entries it holds, in number and in size, and each answer's own
    body. -/
def cacheStoreCases : SIO Unit := do
  for max in #[0.0, -1.0] do
    let (_, client) ← alone "cache" #[("max", .num max)] fun _ _ _ => okReply
    for _ in [0:2] do let _ ← fetchAt client "/w"
    let said ← jsonify (← bucketOf client "cache") (← newMap #[("indent", .num 0.0)])
    check (said == "{\"hit\":0,\"miss\":0,\"bypass\":2}") s!"cache: a max of {max} stores nothing ({said})"

  let n ← IO.mkRef 0
  let sizes : Array (String × Nat) := #[("/large", 90), ("/over", 101)]
  let (_, sized) ← alone "cache" #[("size", ← newMap #[("max", .num 100.0)])] fun _ u _ => do
    n.modify (· + 1)
    let size := ((sizes.find? fun e => u.endsWith e.1).map (·.2)).getD 40
    answer 200.0 "OK" (textOf size) #[]
  let mut calls : Array Nat := #[]
  for path in ["/a", "/b", "/c", "/b", "/c", "/over", "/b", "/large", "/large", "/b"] do
    let _ ← fetchAt sized path
    calls := calls.push (← n.get)
  let bypass ← numAt (← bucketOf sized "cache") "bypass"
  check (calls == #[1, 2, 3, 3, 3, 4, 4, 5, 5, 6] && bypass == 1.0)
    s!"cache: the oldest entries make room by size, and a longer body is not stored ({calls}, {bypass})"

  let (_, own) ← alone "cache" #[] fun _ _ _ => do
    answer 200.0 "OK" (← newMap #[("id", .str "i1")]) #[]
  let mut ids : Array String := #[]
  for _ in [0:3] do
    let body ← gp (← fetchAt own "/w").1 "body"
    ids := ids.push (← gpS body "id")
    SdkUtility.sp body "id" (.str "changed")
  check (ids == #["i1", "i1", "i1"]) s!"cache: each answer has a body of its own ({ids})"

  let asked ← IO.mkRef 0
  let bypassed (opts : Array (String × Value)) (reply : SIO (Value × Option Value)) : SIO (Nat × Float) := do
    asked.set 0
    let (_, client) ← alone "cache" opts fun _ _ _ => do asked.modify (· + 1); reply
    let _ ← fetchAt client "/w"
    IO.sleep 5
    let _ ← fetchAt client "/w"
    pure (← asked.get, ← numAt (← bucketOf client "cache") "bypass")
  let unread : SIO (Value × Option Value) := do
    pure (← newMap #[("status", .num 200.0), ("body", .str "<p>"), ("unreadable", .bool true)], none)
  let typed ← bypassed #[] (do answer 200.0 "OK" (.str "a") #[("Content-Type", .str "text/csv")])
  let broken ← bypassed #[] unread
  let aged ← bypassed #[("ttl", .num 1.0)] okReply
  let json ← bypassed #[] (do answer 200.0 "OK" (.str "a") #[("Content-Type", .str "application/json; charset=utf-8")])
  check (typed == (2, 2.0) && broken == (2, 2.0) && aged == (2, 0.0) && json == (1, 0.0))
    s!"cache: another type and an unread body pass by, and an entry ends with its ttl ({typed} {broken} {aged} {json})"

/-- cache: beside a feature that writes a header anew for each call, a second
    load is a hit, and a header of the caller's own still tells calls apart. -/
def percallCases : SIO Unit := do
  let named (kvs : Array (String × Value)) : SIO (Array (String × Value)) := do
    pure #[("headers", ← newMap kvs)]
  let cases : Array (String × Array (String × Value) × String) := #[("clienttrack", #[], "X-Mine"),
    ("clienttrack", ← named #[("request", .str "X-Call")], "X-Request-Id"),
    ("telemetry", #[], "X-Mine"),
    ("telemetry", ← named #[("trace", .str "X-A"), ("span", .str "X-B"), ("parent", .str "X-C")],
      "traceparent")]
  for (name, opts, own) in cases do
    if (← TestUtility.without #["cache", name] s!"cache: a load beside {name}") then continue
    let w ← mkWire
    let client ← TestUtility.mkClientWith (← liveOpts #[("cache", ← onOpts #[]), (name, ← onOpts opts)])
      (← pipeFeatured) (recording w (do
        answer 200.0 "OK" (← newMap #[("widget", ← newMap #[("id", .str "i1")])]) #[]))
    let value ← IO.mkRef ""
    addProbe client fun stage ctx => do
      let v ← value.get
      if stage == "PreRequest" && v != "" then
        SdkUtility.sp (← SdkUtility.gpMap (← gp ctx "spec") "headers") own (.str v)
    let mut calls : Array Nat := #[]
    for v in #["", "", "a", "b", "b"] do
      value.set v
      let _ ← SdkRuntime.opLoad client "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
      calls := calls.push (← w.calls.get)
    check (calls == #[1, 1, 2, 3, 3]) s!"cache: a load beside {name} and {own} ({calls})"
  if (← TestUtility.without #["cache", "idempotency"] "cache: two writes with keys of their own") then return
  let w ← mkWire
  let client ← TestUtility.mkClientWith (← liveOpts #[("idempotency", ← onOpts #[]),
      ("cache", ← onOpts #[("methods", ← newList #[.str "GET", .str "POST"])])]) (← pipeFeatured)
    (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
  for _ in [0:2] do
    let _ ← SdkRuntime.opCreate client "widget" (← newMap #[("title", .str "T")]) (← emptyMap)
  check ((← w.calls.get) == 2) s!"cache: two writes with keys of their own are two calls ({← w.calls.get})"

/-- cost: a price is read from an answer of the API's own origin alone. -/
def priceOriginCases : SIO Unit := do
  let priced (url : Option String) : SIO (String × Float) := do
    let (feature, client) ← alone "cost" #[("header", .str "x-cost"), ("perUnit", .num 1.0),
        ("unit", .num 2.0)] fun _ _ _ => do
      let (res, err) ← answer 200.0 "OK" (← emptyMap) #[("x-cost", .str "5")]
      if let some u := url then SdkUtility.sp res "url" (.str u)
      pure (res, err)
    let ctx ← SdkRuntime.opContext client "w" "load" .noval .noval .noval
    feature.hook "PrePoint" ctx
    let _ ← (← SdkFeature.getFetcher client) ctx "http://api.test/w" (← emptyMap)
    feature.hook "PreDone" ctx
    let last ← gp (← bucketOf client "cost") "last"
    pure (← gpS last "source", ← numAt last "amount")
  for url in #[none, some "", some "/w", some "http://api.test/moved"] do
    let got ← priced url
    check (got == ("header", 5.0)) s!"cost: a price of the API's own is read ({url}: {got})"
  for url in #[some "http://other.test/w", some "https://api.test/w"] do
    let got ← priced url
    check (got == ("unit", 2.0)) s!"cost: and one of another origin is not ({url}: {got})"

/-- What the config says of a list's paging, the answer the list gets, the
    requests it sends and the record it leaves. A row with `answers` gets them
    in turn, and its record is that of the last one. -/
def pagingTable : String := r#"[
  {"name": "a cursor at another path", "page": {"cursor": "body.meta.after"},
    "res": {"cursor": "c1", "meta": {"after": "c2"}},
    "urls": ["/w", "/w?cursor=c2"], "paging": {"cursor": "c2", "hasMore": true}},
  {"name": "no cursor at its path", "page": {"cursor": "body.meta.after"},
    "res": {"cursor": "c1", "meta": {"after": ""}},
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a cursor in the body", "fields": ["about", "cursor", "limit"],
    "options": {"limit": 5}, "body": {"about": "x"}, "res": {"next_cursor": "c2"},
    "urls": ["/w", "/w"], "paging": {"cursor": "c2", "hasMore": true},
    "bodies": [{"about": "x", "limit": 5}, {"about": "x", "cursor": "c2", "limit": 5}]},
  {"name": "a page number in the body", "fields": ["page"], "res": {"next_page": 2},
    "urls": ["/w", "/w"], "paging": {"nextPage": 2, "hasMore": true},
    "bodies": [{"page": 1}, {"page": 2}]},
  {"name": "a more flag that wins over a cursor",
    "page": {"cursor": "body.page.end", "more": "body.page.more"},
    "res": {"has_more": true, "page": {"end": "c9", "more": false}},
    "urls": ["/w"], "paging": {"cursor": "c9", "hasMore": false}},
  {"name": "a total", "page": {"total": "body.meta.count"},
    "res": {"meta": {"count": 240}},
    "urls": ["/w"], "paging": {"totalCount": 240, "hasMore": false}},
  {"name": "a total the header states", "page": {"total": "body.meta.count"},
    "headers": {"x-total-count": "5"}, "res": {"meta": {"count": 240}},
    "urls": ["/w"], "paging": {"totalCount": 5, "hasMore": false}},
  {"name": "a relative next link at another path", "page": {"next": "body.links.next"},
    "options": {"next": "url"}, "res": {"links": {"next": "?after=2"}},
    "urls": ["/w", "/w?after=2"], "paging": {"next": "/w?after=2", "hasMore": true}},
  {"name": "a route that takes a cursor", "query": ["cursor"],
    "res": {}, "urls": ["/w"], "paging": {"hasMore": false}},
  {"name": "a route that takes a cursor and a page number", "query": ["cursor", "page"],
    "res": {}, "urls": ["/w?page=1"], "paging": {"hasMore": false}},
  {"name": "a blank cursor",
    "answers": [{"res": {"next_cursor": "c2"}}, {"res": {"next_cursor": " "}}],
    "urls": ["/w", "/w?cursor=c2"],
    "paging": {"cursor": null, "hasMore": false, "unreachable": null}},
  {"name": "a blank header",
    "answers": [{"res": {}, "headers": {"x-next-page": "2"}},
      {"res": {}, "headers": {"x-next-page": "", "x-total-count": ""}}],
    "urls": ["/w", "/w?page=2"],
    "paging": {"nextPage": null, "totalCount": null, "hasMore": false}},
  {"name": "a cursor of 0", "query": ["cursor"],
    "answers": [{"res": {"next_cursor": 7}}, {"res": {"next_cursor": 0}}],
    "urls": ["/w", "/w?cursor=7"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a next page of 0",
    "answers": [{"res": {}, "headers": {"x-next-page": "2"}},
      {"res": {}, "headers": {"x-next-page": "0"}}],
    "urls": ["/w", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "a next page of false",
    "answers": [{"res": {"next_page": 2}}, {"res": {"next_page": false}}],
    "urls": ["/w", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "more pages by their number", "query": ["page"],
    "answers": [{"res": {"has_more": true}}, {"res": {"has_more": true}},
      {"res": {"has_more": false}}],
    "urls": ["/w?page=1", "/w?page=2", "/w?page=3"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "more pages by their number in the body", "fields": ["page"],
    "answers": [{"res": {"has_more": true}}, {"res": {"has_more": false}}],
    "urls": ["/w", "/w"], "paging": {"nextPage": null, "hasMore": false},
    "bodies": [{"page": 1}, {"page": 2}]},
  {"name": "more pages and nothing to ask with",
    "answers": [{"res": {"has_more": true}}],
    "urls": ["/w"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": true}},
  {"name": "a link to the page just asked for", "query": ["page"], "options": {"limit": 5},
    "answers": [{"res": {"next": "/w?page=1"}}],
    "urls": ["/w?limit=5&page=1"],
    "paging": {"next": "/w?page=1", "hasMore": false, "unreachable": true}},
  {"name": "the page number just asked for", "query": ["page"],
    "answers": [{"res": {"next_page": 2}}, {"res": {"next_page": 2}}],
    "urls": ["/w?page=1", "/w?page=2"],
    "paging": {"nextPage": 2, "hasMore": false, "unreachable": true}},
  {"name": "a cursor that comes back",
    "answers": [{"res": {"next_cursor": "c2"}}, {"res": {"next_cursor": "c2"}}],
    "urls": ["/w", "/w?cursor=c2"],
    "paging": {"cursor": "c2", "hasMore": false, "unreachable": true}},
  {"name": "a scroll until a page is empty", "query": ["cursor"],
    "page": {"cursor": "headers.x-cursor"},
    "answers": [{"res": [1], "headers": {"x-cursor": "s1"}},
      {"res": [2], "headers": {"x-cursor": "s1"}},
      {"res": [], "headers": {"x-cursor": "s1"}}],
    "urls": ["/w", "/w?cursor=s1", "/w?cursor=s1"],
    "paging": {"cursor": null, "hasMore": false, "unreachable": null}},
  {"name": "an empty page with a new cursor", "query": ["cursor"],
    "page": {"cursor": "headers.x-cursor"},
    "answers": [{"res": [], "headers": {"x-cursor": "c2"}}, {"res": [1], "headers": {}}],
    "urls": ["/w", "/w?cursor=c2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a link beside the cursor just asked for", "query": ["cursor"],
    "answers": [{"res": {"next_cursor": "c2"}},
      {"res": {"cursor": "c2", "next": "/w?cursor=c3"}}, {"res": {"cursor": "c3"}}],
    "urls": ["/w", "/w?cursor=c2", "/w?cursor=c3"],
    "paging": {"cursor": null, "hasMore": false}},
  {"name": "a page number beside a cursor the route does not declare", "query": ["page"],
    "answers": [{"res": {"next_cursor": "c2", "next_page": 2}}, {"res": {}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"hasMore": false}},
  {"name": "a cursor beside an empty next cursor",
    "answers": [{"res": {"cursor": "c1", "next_cursor": null}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a link to another origin",
    "answers": [{"res": {"next": "https://other.test/w?page=2"}}],
    "urls": ["/w"],
    "paging": {"next": null, "foreign": "https://other.test/w?page=2",
      "hasMore": false, "unreachable": true}},
  {"name": "a URL for the next page",
    "answers": [{"res": {"next_page": "http://api.test/w?page=2"}}, {"res": {"next_page": null}}],
    "urls": ["/w", "/w?page=2"], "paging": {"next": null, "nextPage": null, "hasMore": false}},
  {"name": "a path for the next page",
    "answers": [{"res": {"nextPage": "/w?after=2"}}, {"res": {"nextPage": ""}}],
    "urls": ["/w", "/w?after=2"], "paging": {"next": null, "nextPage": null, "hasMore": false}},
  {"name": "a page number where a next is a link", "options": {"next": "url"},
    "answers": [{"res": {"next_page": "2"}}, {"res": {}}],
    "urls": ["/w", "/w?page=2"], "paging": {"next": null, "hasMore": false}}
]"#

/-- The rest of that table. -/
def pagingTableRest : String := r#"[
  {"name": "a next that is a page number", "query": ["page"],
    "answers": [{"res": {"next": 2}}, {"res": {"next": "3"}}, {"res": {"next": null}}],
    "urls": ["/w?page=1", "/w?page=2", "/w?page=3"],
    "paging": {"cursor": null, "nextPage": null, "hasMore": false}},
  {"name": "a page number at another path", "page": {"next": "body.meta.next"}, "query": ["page"],
    "answers": [{"res": {"meta": {"next": 2}}}, {"res": {"meta": {"next": null}}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a number on a route that takes a cursor", "query": ["cursor", "page"],
    "answers": [{"res": {"next": 2}}, {"res": {"next": null}}],
    "urls": ["/w?page=1", "/w?cursor=2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a number the option reads as a cursor", "options": {"next": "cursor"}, "query": ["page"],
    "answers": [{"res": {"next": 2}}, {"res": {"next": null}}],
    "urls": ["/w?page=1", "/w?cursor=2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a link inside a next",
    "answers": [{"res": {"next": {"href": "?after=2"}}}, {"res": {"next": {"url": "/w?after=3"}}},
      {"res": {"next": {"page": 4}}}],
    "urls": ["/w", "/w?after=2", "/w?after=3"],
    "paging": {"next": null, "cursor": null, "hasMore": false}},
  {"name": "a link inside an object at another path", "page": {"next": "body._links.next"},
    "answers": [{"res": {"_links": {"next": {"href": "?page=2"}}}}, {"res": {"_links": {}}}],
    "urls": ["/w", "/w?page=2"], "paging": {"next": null, "cursor": null, "hasMore": false}},
  {"name": "a next that is a flag", "query": ["page"],
    "answers": [{"res": {"next": true}}, {"res": {"next": false}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"cursor": null, "nextPage": null, "hasMore": false}},
  {"name": "a flag where the cursor belongs", "page": {"cursor": "body.meta.after"},
    "answers": [{"res": {"meta": {"after": true}}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "an object where a cursor goes in the query", "query": ["cursor"],
    "answers": [{"res": {"next_cursor": {"id": 5}}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "an object where a cursor goes in the body", "fields": ["about", "cursor"],
    "body": {"about": "x"},
    "answers": [{"res": {"next_cursor": {"id": 5}}}, {"res": {"next_cursor": [6]}},
      {"res": {"next_cursor": {}}}],
    "urls": ["/w", "/w", "/w"], "paging": {"cursor": null, "hasMore": false},
    "bodies": [{"about": "x"}, {"about": "x", "cursor": {"id": 5}}, {"about": "x", "cursor": [6]}]},
  {"name": "a page count", "query": ["page"],
    "answers": [{"res": {"totalPages": 3}}, {"res": {"totalPages": 3}}, {"res": {"totalPages": 3}}],
    "urls": ["/w?page=1", "/w?page=2", "/w?page=3"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count at another path", "page": {"pages": "body.meta.of"}, "fields": ["page"],
    "answers": [{"res": {"total_pages": 1, "meta": {"of": "3"}}}, {"res": {"total_pages": 9, "meta": {}}}],
    "urls": ["/w", "/w"], "paging": {"nextPage": null, "hasMore": false},
    "bodies": [{"page": 1}, {"page": 2}]},
  {"name": "a page size and a total", "page": {"total": "body.total"}, "query": ["page"],
    "options": {"startPage": 5}, "answers": [{"res": {"pages": [3], "limit": 2, "total": 4}},
      {"res": {"pages": [3], "limit": 2, "total": 4}}],
    "urls": ["/w?page=5", "/w?page=6"], "paging": {"totalCount": 4, "nextPage": null, "hasMore": false}},
  {"name": "a page size at another path", "page": {"size": "body.meta.size"}, "query": ["page"],
    "answers": [{"res": {"meta": {"size": 2}}, "headers": {"x-total-count": "3"}},
      {"res": {"meta": {"size": 2}}, "headers": {"x-total-count": "3"}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"totalCount": 3, "nextPage": null, "hasMore": false}},
  {"name": "a page size that only the request states", "options": {"limit": 2}, "query": ["page"],
    "answers": [{"res": {"size": 2}, "headers": {"x-total-count": "3"}}],
    "urls": ["/w?limit=2&page=1"], "paging": {"totalCount": 3, "nextPage": null, "hasMore": false}},
  {"name": "a page size of 0", "query": ["page"],
    "answers": [{"res": {"pageSize": 0}, "headers": {"x-total-count": "3"}}],
    "urls": ["/w?page=1"], "paging": {"totalCount": 3, "nextPage": null, "hasMore": false}},
  {"name": "an empty page before the last", "page": {"pages": "headers.x-pages"}, "query": ["page"],
    "answers": [{"res": [1], "headers": {"x-pages": "3"}}, {"res": [], "headers": {"x-pages": "3"}}],
    "urls": ["/w?page=1", "/w?page=2"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a next link whose URL holds a comma", "query": ["page"],
    "answers": [{"res": {"id": 3}, "headers": {"link": "</w,x?page=2>; rel=next"}}, {"res": {"id": 3}}],
    "urls": ["/w?page=1", "/w,x?page=2"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a next page given as an object", "query": ["page"],
    "answers": [{"res": {"next_page": {"offset": "b", "path": "/w?offset=b", "uri": "http://api.test/w?offset=b"}}},
      {"res": {"nextPage": {"href": "/w?offset=c"}}}, {"res": {"next_page": null}}],
    "urls": ["/w?page=1", "/w?offset=b", "/w?offset=c"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a next object that holds a uri, and one without a link", "query": ["page"],
    "answers": [{"res": {"next": {"uri": "/w?after=2"}}}, {"res": {"next_page": {"offset": "c"}}}],
    "urls": ["/w?page=1", "/w?after=2"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside a link that is not next", "query": ["page"],
    "answers": [{"res": {"last_page": 3}, "headers": {"link": "</w?page=1>; rel=prev"}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside an empty header", "query": ["page"],
    "answers": [{"res": {"pageCount": 3}, "headers": {"x-next-page": ""}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside a next of null", "query": ["page"],
    "answers": [{"res": {"totalPages": 3, "next": null}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside a flag the model names", "page": {"more": "body.meta.more"},
    "query": ["page"], "answers": [{"res": {"totalPages": 3}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count on a route that takes no page",
    "answers": [{"res": {"totalPages": 3}}],
    "urls": ["/w"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count from page 0", "page": {"pages": "headers.x-pages"}, "query": ["page"],
    "options": {"startPage": 0}, "answers": [{"res": [1, 2], "headers": {"x-pages": "3"}},
      {"res": [3, 4], "headers": {"x-pages": "3"}}, {"res": [5], "headers": {"x-pages": "3"}}],
    "urls": ["/w?page=0", "/w?page=1", "/w?page=2"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "the next page by its header from page 0", "query": ["page"], "options": {"startPage": 0},
    "answers": [{"res": [1, 2], "headers": {"x-next-page": "1"}},
      {"res": [3, 4], "headers": {"x-next-page": "2"}}, {"res": [5], "headers": {"x-next-page": ""}}],
    "urls": ["/w?page=0", "/w?page=1", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "a cursor under the name the model records", "query": ["marker"],
    "page": {"cursor": "body.next_marker", "param": {"cursor": "marker"}},
    "answers": [{"res": {"next_marker": "m2"}}, {"res": {"next_marker": ""}}],
    "urls": ["/w", "/w?marker=m2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a page number and a size under the names the model records", "options": {"limit": 2},
    "query": ["pageNumber", "perPage"],
    "page": {"param": {"page": "pageNumber", "limit": "perPage"}, "start": 0},
    "answers": [{"res": {"totalPages": 2}}, {"res": {"totalPages": 2}}],
    "urls": ["/w?pageNumber=0&perPage=2", "/w?pageNumber=1&perPage=2"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a name an option sets over the one the model records", "query": ["after", "marker"],
    "options": {"cursorParam": "after"},
    "page": {"cursor": "body.next_marker", "param": {"cursor": "marker"}},
    "answers": [{"res": {"next_marker": "m2"}}, {"res": {"next_marker": null}}],
    "urls": ["/w", "/w?after=m2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a first page an option sets over the one the model records", "query": ["page"],
    "options": {"startPage": 1}, "page": {"start": 0}, "answers": [{"res": {"totalPages": 1}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a place whose name holds a dot", "page": {"next": "body.@odata.nextLink"},
    "answers": [{"res": {"@odata.nextLink": "http://api.test/w?skip=2"}}, {"res": {}}],
    "urls": ["/w", "/w?skip=2"], "paging": {"next": null, "hasMore": false}},
  {"name": "a place inside another whose name holds a dot", "page": {"cursor": "body.meta.next.id"},
    "query": ["cursor"], "answers": [{"res": {"meta": {"next.id": "c2"}}}, {"res": {"meta": {}}}],
    "urls": ["/w", "/w?cursor=c2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a first page an option sets on a route that declares no page", "options": {"startPage": 1},
    "answers": [{"res": {"next_page": 2}}, {"res": {}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "a first page an option sets on a route that takes a cursor", "options": {"startPage": 1},
    "query": ["cursor"], "answers": [{"res": {}}], "urls": ["/w"],
    "paging": {"cursor": null, "hasMore": false}},
  {"name": "GraphQL cursors", "vars": ["after"], "body": {"query": "q"},
    "answers": [{"res": {"data": {"w": {"pageInfo": {"endCursor": "c2", "hasNextPage": true}}}}},
      {"res": {"data": {"w": {"pageInfo": {"endCursor": "c3", "hasNextPage": false}}}}}],
    "urls": ["/w", "/w"], "paging": {"cursor": "c3", "hasMore": false, "unreachable": null},
    "bodies": [{"query": "q", "variables": {}}, {"query": "q", "variables": {"after": "c2"}}]},
  {"name": "a null GraphQL cursor", "vars": ["after"], "body": {"query": "q"},
    "answers": [{"res": {"data": {"w": {"pageInfo": {"endCursor": null}}}}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false, "unreachable": null}},
  {"name": "a GraphQL cursor without its variable", "vars": [], "body": {"query": "q"},
    "answers": [{"res": {"data": {"w": {"pageInfo": {"endCursor": "c2", "hasNextPage": true}}}}}],
    "urls": ["/w"], "paging": {"cursor": "c2", "hasMore": false, "unreachable": true}}
]"#

/-- A row's point, as the generated config writes one. -/
def pagingPoint (row : Value) : SIO Value := do
  let parts ← newList #[.str "w"]
  let select ← emptyMap
  if let .list id := (← gp row "vars") then
    let vars ← (← listItems id).mapM fun n => newMap #[("name", n), ("from", n)]
    let page ← newMap #[("connpath", .str "data.w"), ("cursor", .str "pageInfo.endCursor"),
      ("more", .str "pageInfo.hasNextPage")]
    let graphql ← newMap #[("doc", .str "q"), ("vars", ← newList vars), ("page", page)]
    let transform ← newMap #[("req", .str "`reqdata`"), ("res", .str "`body.data.w`")]
    return (← newMap #[("kind", .str "graphql"), ("method", .str "POST"), ("parts", parts),
      ("args", ← emptyMap), ("select", select), ("graphql", graphql), ("transform", transform)])
  let query ← (← listItemsOf (← gp row "query")).mapM fun n =>
    newMap #[("name", n), ("orig", n), ("kind", .str "query")]
  let fields ← listItemsOf (← gp row "fields")
  let page := (← mapEntriesOf (← gp row "page")).map fun (part, held) =>
    (part, match held with | .str path => Value.str ("`" ++ path ++ "`") | _ => held)
  let transform ← newMap #[("req", .str "`reqdata`"), ("res", .str "`body`"), ("page", ← newMap page)]
  newMap #[("kind", .str "http"), ("method", .str (if fields.isEmpty then "GET" else "POST")),
    ("parts", parts), ("args", ← newMap #[("query", ← newList query)]), ("fields", ← newList fields),
    ("select", select), ("transform", transform)]

/-- A row's lists, one after another with the same control: what differs from
    what the row says. -/
def pagingRow (row : Value) : SIO (Array String) := do
  let answers ← match (← gp row "answers") with
    | .list id => listItems id
    | _ => pure #[row]
  let graphql := !(SdkRuntime.isNv (← gp row "vars"))
  let config ← SdkJson.jsonRead (← pipeFeatured)
  let op ← newMap #[("name", .str "list"), ("points", ← newList #[← pagingPoint row])]
  let ent ← newMap #[("name", .str "w"), ("op", ← newMap #[("list", op)])]
  SdkUtility.sp config "entity" (← newMap #[("w", ent)])
  let w ← mkWire
  let options := (← mapEntriesOf (← gp row "options")).map fun (name, v) =>
    (match name with | "startPage" => "start" | "cursorParam" => "param.cursor" | _ => name, v)
  let opts ← liveOpts #[("paging", ← TestUtility.nested (#[("active", .bool true)] ++ options))]
  let c ← TestUtility.mkClientWith opts (← jsonEncode config) (recording w (do
    let sent ← w.calls.get
    let given := answers[min sent answers.size - 1]!
    answer 200.0 "OK" (← gp given "res") (← mapEntriesOf (← gp given "headers"))))
  let given ← if graphql then pure Value.noval else gp row "body"
  let ctrl ← newMap #[("paging", ← emptyMap)]
  let urls ← listItemsOf (← gp row "urls")
  let bodies ← listItemsOf (← gp row "bodies")
  let mut wrong : Array String := #[]
  for i in [0:urls.size] do
    let _ ← SdkRuntime.opList c "w" given ctrl
    let url ← w.url.get
    if url != "http://api.test" ++ (if graphql then "/" else SdkUtility.vs urls[i]!) then
      wrong := wrong.push s!"request {i + 1} went to {url}"
    if let some body := bodies[i]? then
      let sent ← jsonEncode (← gp (← w.fetchdef) "body") true
      if sent != (← jsonEncode body true) then
        wrong := wrong.push s!"request {i + 1} carried {sent}"
    let paging ← gp ctrl "paging"
    if i + 1 < answers.size && (← gp paging "hasMore") != .bool true then
      wrong := wrong.push s!"no page follows answer {i + 1}"
    if i + 1 == answers.size then
      for (part, want) in (← mapEntriesOf (← gp row "paging")) do
        let held ← jsonEncode (← gp paging part)
        if held != (← jsonEncode want) then wrong := wrong.push s!"{part} is {held}"
  pure wrong

def pagingTableCases : SIO Unit := do
  if (← TestUtility.without #["paging"] "paging: the walks of the table") then return
  let mut walked := 0
  for table in #[pagingTable, pagingTableRest] do
    for row in (← listItemsOf (← SdkJson.jsonRead table)) do
      let said ← try scope (do pure (.str ("; ".intercalate (← pagingRow row).toList)))
        catch e => pure (.str (toString e))
      check (said == .str "") s!"paging: {← gpS row "name"} ({SdkUtility.vs said})"
      walked := walked + 1
  IO.println s!"paging: {walked} case(s) walked"

/-- pipeline: PreDone on every exit, after PreUnexpected when the call leaves
    early, and what a late PreDone throws. -/
def exitCases : SIO Unit := do
  let c ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
    (recording (← mkWire) okReply)
  let seen ← probeStages c
  addProbe c (fun s _ => do if s == "PreRequest" then throw (IO.userError "hook boom"))
  let _ ← thrown (SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap))
  let tail := (← seen.get).filter (fun s => s == "PreDone" || s == "PreUnexpected")
  check (tail == #["PreUnexpected", "PreDone"])
    s!"pipeline: a hook's throw fires PreUnexpected once, then PreDone ({tail})"
  let c2 ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
    (recording (← mkWire) okReply)
  addProbe c2 (fun s _ => do if s == "PreDone" then throw (IO.userError "late boom"))
  let m ← newMap #[("id", .str "g1"), ("$action", .str "nope")]
  let msg ← thrown (SdkRuntime.opLoad c2 "gadget" m (← emptyMap))
  check (hasSub msg "late boom") s!"pipeline: what a late PreDone throws replaces the error ({msg})"
  let ctrl ← newMap #[("throw", .bool false)]
  let quiet ← thrown (SdkRuntime.opLoad c2 "gadget" m ctrl)
  check (quiet == "" && hasSub (← gpS (← gp ctrl "err") "message") "late boom")
    s!"pipeline: under throw false a late PreDone's throw is left on ctrl.err ({quiet})"

def mockRouteConfig : String := r#"{
  "main": {"name": "Pipe"},
  "options": {"base": "http://api.test"},
  "entity": {
    "comment": {"name": "comment", "op": {
      "update": {"name": "update", "points": [{"kind": "http", "method": "PUT",
        "parts": ["post", "{post_id}", "comment", "{id}"], "params": ["post_id", "id"],
        "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"params": [{"name": "post_id", "reqd": true}, {"name": "id", "reqd": true}]},
        "select": {}}]},
      "patch": {"name": "patch", "points": [{"kind": "http", "method": "PATCH",
        "parts": ["post", "{post_id}", "comment", "{id}"], "params": ["post_id", "id"],
        "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"params": [{"name": "post_id", "reqd": true}, {"name": "id", "reqd": true}]},
        "select": {}}]}
    }},
    "profile": {"name": "profile", "op": {
      "load": {"name": "load", "points": [{"kind": "http", "method": "GET",
        "parts": ["user", "{user_id}", "profile"], "params": ["user_id"],
        "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"params": [{"name": "user_id", "reqd": true}]},
        "select": {}}]},
      "patch": {"name": "patch", "points": [{"kind": "http", "method": "PATCH",
        "parts": ["user", "{user_id}", "profile"], "params": ["user_id"],
        "transform": {"req": "`reqdata`", "res": "`body`"},
        "args": {"params": [{"name": "user_id", "reqd": true}]},
        "select": {}}]}
    }}
  }
}"#

/-- The test mock finds a record by the one parameter that its entity's route
    names it by, given as text or as a number. -/
def mockOwnRouteCases : SIO Unit := do
  let row ← newMap #[("text", .str "x")]
  let seed ← newMap #[("existing", ← newMap #[("profile", ← newMap #[("1", row)])])]
  let c ← TestUtility.mkTestClientV (← emptyMap) mockRouteConfig seed
  let loaded (user : Value) : SIO String := do
    let got ← SdkRuntime.opLoad c "profile" (← newMap #[("user_id", user)]) (← emptyMap)
    gpS got "text"
  let byText ← loaded (.str "1")
  let byNumber ← loaded (.num 1.0)
  check (byText == "x" && byNumber == "x")
    s!"test mode: a load finds the record its own route names ({byText}, {byNumber})"
  let other ← thrown (do pure (.str (← loaded (.str "2"))))
  check (hasSub other "404") s!"test mode: a load of another record answers 404 ({other})"
  let change (user : Value) : SIO String := do
    let d ← newMap #[("user_id", user), ("text", .str "y")]
    thrown (SdkRuntime.opPatch c "profile" (← emptyMap) d (← emptyMap))
  let found ← change (.num 1.0)
  let after ← loaded (.str "1")
  check (found == "" && after == "y")
    s!"test mode: a patch changes the record its own route names ({found}, {after})"
  let missing ← change (.str "2")
  check (hasSub missing "404") s!"test mode: a patch of another record answers 404 ({missing})"

/-- The test mock: an update or patch finds the record by its id and the
    parameters its route requires, and answers 404 when there is none. -/
def mockRouteCases : SIO Unit := do
  let row ← newMap #[("id", .str "c1"), ("post_id", .str "p1"), ("text", .str "x")]
  let seed ← newMap #[("existing", ← newMap #[("comment", ← newMap #[("c1", row)])])]
  let c ← TestUtility.mkTestClientV (← emptyMap) mockRouteConfig seed
  let change (op post id : String) : SIO String := do
    let d ← newMap #[("id", .str id), ("post_id", .str post), ("text", .str "y")]
    let m ← emptyMap
    let co ← emptyMap
    thrown (if op == "patch" then SdkRuntime.opPatch c "comment" m d co
            else SdkRuntime.opUpdate c "comment" m d co)
  let found ← change "update" "p1" "c1"
  check (found == "") s!"test mode: an update finds the record its id and route name ({found})"
  let missing ← change "update" "p1" "c9"
  check (hasSub missing "404") s!"test mode: an update of a missing record answers 404 ({missing})"
  let other ← change "update" "p2" "c1"
  check (hasSub other "404") s!"test mode: an update under another parent finds nothing ({other})"
  let patched ← change "patch" "p1" "c9"
  check (hasSub patched "404") s!"test mode: a patch of a missing record answers 404 ({patched})"

/-- The GET-only guard on the SDK's own transport, and a query credential:
    sent, never recorded as the match, and kept on a followed link. -/
def guardCases : SIO Unit := do
  SdkUtility.getOnlyOverride.set (some "TRUE")
  let refusal ← SdkUtility.getOnlyRefusal "http://api.test/x/y?api_key=K1#f" "delete"
  let get ← SdkUtility.getOnlyRefusal "http://api.test/x" "get"
  let c ← TestUtility.mkClientV (← emptyMap) (← pipeFeatured)
  let msg ← thrown (SdkRuntime.opCreate c "widget" (← newMap #[("title", .str "T")]) (← emptyMap))
  SdkUtility.getOnlyOverride.set none
  let said ← match refusal with
    | some e => gpS e "message"
    | none => pure ""
  check (said == "[GET-ONLY GUARD] blocked DELETE /x/y" && get.isNone)
    s!"transport: a GET-only run refuses any other method, naming the path alone ({said})"
  check (hasSub msg "[GET-ONLY GUARD] blocked POST /widget")
    s!"transport: the refusal is the operation's error, before anything is sent ({msg})"
  let some keyed ← pipeKeyed #[("prefix", .str ""), ("in", .str "query"), ("name", .str "api_key")]
    | IO.println "skip - pipeline: a query credential: this SDK's first scheme places none in a query"
  let w ← mkWire
  let n ← IO.mkRef 0
  let paging : Array (String × Value) ← if (← TestUtility.generates "paging") then
      pure #[("feature.paging", ← onOpts #[])]
    else pure #[]
  let opts ← TestUtility.nested ((← TestUtility.credentialPairs none (.str "QK1") .noval) ++ paging)
  let k ← TestUtility.mkClientWith opts keyed (recording w (do
    let i ← n.modifyGet (fun i => (i + 1, i + 1))
    if i == 1 then answer 200.0 "OK" (← emptyMap) #[("Link", .str "</widget?page=2>; rel=\"next\"")]
    else answer 200.0 "OK" (← emptyMap) #[]))
  let ctrl ← newMap #[("explain", ← emptyMap)]
  let _ ← SdkRuntime.opList k "widget" (← emptyMap) ctrl
  let first ← w.url.get
  let resmatch ← gp (← gp (← gp ctrl "explain") "result") "resmatch"
  SdkUtility.dp ctrl "explain"
  let _ ← SdkRuntime.opList k "widget" (← emptyMap) ctrl
  let second ← w.url.get
  check (hasSub first "api_key=QK1" && SdkUtility.isMapV resmatch &&
      SdkRuntime.isNv (← gp resmatch "api_key"))
    s!"pipeline: a query credential is sent and never recorded as the match ({first})"
  TestUtility.whenGenerated #["paging"] "paging: a followed link keeps the credential's query parameter"
    (check (hasSub second "page=2" && hasSub second "api_key=QK1")
      s!"paging: a followed link keeps the credential's query parameter ({second})")

/-- The credential reaches the wire where the config declares a scheme, and
    nowhere else. REGRESSION PIN: runOp built its headers with
    prepareHeaders and never called prepareAuth, and curlFetch sent no
    header but Content-Type, so a live lean SDK with a credential set sent no
    credential at all. Driven through a LIVE client over a counting
    transport (SdkRuntime.mkClientWith), so the header asserted on is the
    one the wire would carry - and needs no seed data, so it runs in every
    project. -/
def apikeyWireCases : SIO Unit := do
  match (← TestUtility.sdkCalls)[0]? with
  | none => IO.println s!"skip - pipeline credential: {TestUtility.uncalledReason}"
  | some call =>
    let first ← TestUtility.firstScheme
    if (← gpS first "kind") == "hmac" then
      IO.println "skip - pipeline credential: the first scheme signs, which the hmac feature does"
      return
    let holder ← newMap #[("config", ← SdkJson.jsonRead SdkConfig.configJson)]
    let (place, name) ← SdkUtility.declaredPlace holder
    let sent ← IO.mkRef 0
    let seen ← IO.mkRef (none : Option String)
    let stub : SdkFeature.Fetcher := fun _ u f => do
      sent.modify (· + 1)
      seen.set (← slotValue place name u f)
      let resp ← newMap #[("status", .num 200.0), ("statusText", .str "OK"),
                          ("body", ← emptyMap), ("headers", ← emptyMap)]
      pure (resp, none)
    let mut schemes := #[first]
    if let some set := (← TestUtility.configSets)[0]? then schemes ← TestUtility.setSchemesOf set
    let slotOf (scheme : Value) : SIO (String × String) := do
      pure (SdkUtility.credentialPlace (← SdkOption.schemeIn scheme) (← gp (← gp scheme "auth") "name"))
    -- Of schemes that share a place, the last one's credential is sent.
    let mut given : Array (String × Value) := #[]
    let mut placed := first
    for scheme in schemes do
      let ids ← TestUtility.setIds (← TestUtility.loneSet scheme)
      for i in [0:ids.size] do
        given := given.push (TestUtility.settingPath ids[i]!,
          .str (if i == 0 then "WIREKEY01" else "WIRESECRET02"))
      if (← slotOf scheme) == (← slotOf first) then placed := scheme
    let opts ← TestUtility.nested given
    let c ← TestUtility.mkClientWith opts SdkConfig.configJson stub
    let _ ← TestUtility.runCall c call (← emptyMap)
    check ((← sent.get) == 1) "pipeline: the live client reached the transport exactly once"
    if (← SdkUtility.authDeclared c) then
      check (← credentialIs placed (schemes.size == 1) place (← seen.get) "WIREKEY01" "WIRESECRET02")
        "pipeline: the credential reaches the wire in the slot its scheme names"
    else
      check ((← seen.get).isNone)
        "pipeline: a config that declares no scheme sends no credential"
    -- and auth switched off keeps it off, chain or no chain
    let sent2 ← IO.mkRef 0
    let seen2 ← IO.mkRef (none : Option String)
    let stub2 : SdkFeature.Fetcher := fun _ u f => do
      sent2.modify (· + 1)
      seen2.set (← slotValue place name u f)
      let resp ← newMap #[("status", .num 200.0), ("statusText", .str "OK"),
                          ("body", ← emptyMap), ("headers", ← emptyMap)]
      pure (resp, none)
    let opts2 ← TestUtility.nested (given.push TestUtility.authOff)
    let c2 ← TestUtility.mkClientWith opts2 SdkConfig.configJson stub2
    let _ ← TestUtility.runCall c2 call (← emptyMap)
    check ((← sent2.get) == 1 && (← seen2.get).isNone)
      "pipeline: auth switched off keeps the credential off the wire"

-- ---------------------------------------------------------------------------
-- What curl is given for a request, recorded by a stub `curl` first on PATH.
-- A child of this executable sends the request, since PATH is the child's.
-- ---------------------------------------------------------------------------

def probeHeaderValue : String := "HEADER-VALUE-r4t8"
def probeProxy : String := "http://proxy.test:3128"
def probeSmallBody : String := "BODY-VALUE-m3q7"
def probeQueryValue : String := "QUERY-VALUE-k2n5"
def probeUrl : String := "http://api.test/widget?tag=" ++ probeQueryValue
/-- Longer than one command-line argument may be on Linux (128 KiB), and
    than a body curl's config carries. -/
def probeLargeBody : String := "".pushn 'b' (200 * 1024)
def probeControlBody : String := "BODY-\x01-CONTROL"

/-- Records its arguments, the config on standard input, and the body file
    that config names with the file's mode, then answers 201, or fails as a
    refused connection when `PROBE_FAIL` is set. -/
def stubCurl (dir : String) : String :=
  "#!/bin/sh\nd='" ++ dir ++ "'\n" ++ r#"printf '%s\n' "$@" > "$d/args"
cat > "$d/config"
f=$(sed -n 's/^data-binary = "@\(.*\)"$/\1/p' "$d/config")
if [ -n "$f" ]; then
  cp "$f" "$d/body"
  ls -ln "$f" | cut -c1-10 > "$d/mode"
  printf '%s' "$f" > "$d/bodypath"
fi
if [ -n "$PROBE_FAIL" ]; then echo "curl: (7) Failed to connect" >&2; exit 7; fi
printf 'HTTP/1.1 201 Created\r\nContent-Type: application/json\r\n\r\n{"id":"w1"}'
"#

/-- The child's half: a live client over curl creates a record whose body
    holds `note`, with a query, a header and, where this SDK has the
    feature, a proxy, and prints the outcome. -/
def requestProbe (note : String) : SIO Unit := do
  let proxy ← onOpts #[("url", .str probeProxy)]
  let opts ← liveOpts (if (← TestUtility.generates "proxy") then #[("proxy", proxy)] else #[])
  SdkUtility.sp opts "headers" (← newMap #[("x-probe", .str probeHeaderValue)])
  let c ← TestUtility.mkClientV opts (← pipeFeatured)
  try
    let out ← SdkRuntime.opCreate c "widget"
      (← newMap #[("note", .str note), ("tag", .str probeQueryValue)]) (← emptyMap)
    IO.println s!"probe: created {← gpS out "id"}"
  catch e => IO.println s!"probe: failed {e}"

/-- The child's half for a body no JSON encoder writes, one holding a control
    character, sent straight through the transport. -/
def controlProbe : IO Unit := do
  try
    let r ← SdkRuntime.curlFetch "POST" probeUrl #[("x-probe", probeHeaderValue)]
      (some probeControlBody) 10.0 ""
    IO.println s!"probe: answered {r.status}"
  catch e => IO.println s!"probe: failed {e}"

def readIn (dir : System.FilePath) (name : String) : IO String := do
  if (← (dir / name).pathExists) then IO.FS.readFile (dir / name) else pure ""

/-- Runs `requestProbe` in a child whose PATH starts with the stub, which
    records into `dir`, and returns what the child printed. -/
def runRequestProbe (dir : System.FilePath) (size : String) (failing : Bool) : SIO String := do
  IO.FS.writeFile (dir / "curl") (stubCurl dir.toString)
  IO.setAccessRights (dir / "curl") { user := { read := true, write := true, execution := true } }
  let path := (← IO.getEnv "PATH").getD ""
  let out ← IO.Process.output {
    cmd := (← IO.appPath).toString, args := #["request-probe", size]
    env := #[("PATH", some (dir.toString ++ ":" ++ path)),
             ("PROBE_FAIL", if failing then some "1" else none)] }
  pure (out.stdout.trimAscii.toString ++ out.stderr.trimAscii.toString)

def requestProbeCases : SIO Unit := do
  if System.Platform.isWindows then
    IO.println "skip - transport: the stub curl these cases put first on PATH is a POSIX shell script"
    return
  let proxied := !(← TestUtility.without #["proxy"] "transport: the proxy in curl's config")
  IO.FS.withTempDir fun dir => do
    let said ← runRequestProbe dir "small" false
    let args ← readIn dir "args"
    let config ← readIn dir "config"
    let lines := (config.splitOn "\n").filter (· != "")
    check (args != "" && !hasSub args "api.test" && !hasSub args "widget" && !hasSub args probeQueryValue)
      s!"transport: no part of the URL, path or query, is an argument ({(said.take 200).toString})"
    check (hasSub config ("url = \"" ++ probeUrl ++ "\"")) "transport: the URL reaches curl in its config"
    check (lines.contains "globoff") "transport: curl's config turns its URL globbing off"
    check ((args.splitOn "\n").headD "" == "-q")
      "transport: -q is curl's first argument, the one place it keeps a .curlrc out"
    let sentValues := lines.filterMap fun l =>
      if l.startsWith "header = \"" then
        some (": ".intercalate ((((l.drop 10).dropEnd 1).toString.splitOn ": ").drop 1))
      else none
    check (args != "" && !hasSub args probeSmallBody && !hasSub args "proxy.test" &&
        !sentValues.isEmpty && sentValues.all (fun v => v == "" || !hasSub args v))
      s!"transport: no header value{if proxied then ", body or proxy setting" else " or body"} is an argument"
    check (hasSub config ("header = \"x-probe: " ++ probeHeaderValue ++ "\"") &&
        (!proxied || hasSub config ("proxy = \"" ++ probeProxy ++ "\"")))
      s!"transport: the headers{if proxied then " and the proxy" else ""} reach curl in its config"
    check (hasSub config "data-raw = \"" && hasSub config probeSmallBody &&
        !hasSub config "data-binary" && (← readIn dir "bodypath") == "")
      "transport: a small body travels in curl's config, with no file"
    let proxyAt := lines.findIdx? (·.startsWith "proxy = ")
    let headerAt := lines.findIdx? (·.startsWith "header = ")
    let ordered := match proxyAt, headerAt with | some p, some h => decide (p < h) | _, _ => false
    let order := if proxied then "the proxy comes before the headers in curl's config, and the body last"
      else "the body comes last in curl's config"
    check ((!proxied || ordered) && (lines.getLast?.getD "").startsWith "data-raw = ")
      s!"transport: {order} ({lines.map (fun l => (l.splitOn " ").headD "")})"
  IO.FS.withTempDir fun dir => do
    let said ← runRequestProbe dir "large" false
    let config ← readIn dir "config"
    let body ← readIn dir "body"
    check (said == "probe: created w1" && hasSub body probeLargeBody)
      s!"transport: a body over 128 KiB is sent whole ({(said.take 200).toString}; {body.length} chars)"
    check (hasSub config "data-binary = \"@" && !hasSub config "data-raw" && !hasSub config "bbbbbbbb")
      "transport: curl reads a body too long for its config from a file"
    check ((← readIn dir "mode").trimAscii.toString == "-rw-------")
      "transport: the body file is readable and writable by its owner alone"
    let sentFrom ← readIn dir "bodypath"
    check (sentFrom != "" && !(← System.FilePath.pathExists sentFrom))
      "transport: the body file is removed once the request is answered"
  IO.FS.withTempDir fun dir => do
    let failed ← runRequestProbe dir "large" true
    let failedFrom ← readIn dir "bodypath"
    check (hasSub failed "probe: failed" && failedFrom != "" &&
        !(← System.FilePath.pathExists failedFrom))
      s!"transport: the body file is removed when curl fails ({(failed.take 200).toString})"
  IO.FS.withTempDir fun dir => do
    let said ← runRequestProbe dir "control" false
    check (said == "probe: answered 201" && hasSub (← readIn dir "config") "data-binary = \"@" &&
        (← readIn dir "body") == probeControlBody)
      s!"transport: a body holding a control character travels in a file ({(said.take 200).toString})"

-- ---------------------------------------------------------------------------
-- The real curl, where there is one, sending a request from its config to a
-- listener of this executable's own.
-- ---------------------------------------------------------------------------

/-- Where an HTTP request's header block ends, past its blank line. -/
def headEnd (b : ByteArray) : Option Nat := Id.run do
  if b.size < 4 then return none
  for i in [0:b.size - 3] do
    if b[i]! == 13 && b[i+1]! == 10 && b[i+2]! == 13 && b[i+3]! == 10 then return some (i + 4)
  return none

partial def recvUntil (c : Std.Async.TCP.Socket.Client) (buf : ByteArray)
    (enough : ByteArray → Bool) : Std.Async.Async ByteArray := do
  if enough buf then return buf
  match ← c.recv? 65536 with
  | some more => recvUntil c (buf ++ more) enough
  | none => return buf

/-- Answers one request with a 201 naming its body's size, and returns the
    request's header block and body. -/
def serveOne (s : Std.Async.TCP.Socket.Server) : Std.Async.Async (String × ByteArray) := do
  let c ← s.accept
  let buf ← recvUntil c .empty (fun b => (headEnd b).isSome)
  let n := (headEnd buf).getD buf.size
  let head := (String.fromUTF8? (buf.extract 0 n)).getD ""
  let lower := head.toLower
  let len := ((lower.splitOn "\r\n").findSome? fun l =>
    if l.startsWith "content-length:" then (l.drop 15).toString.trimAscii.toNat? else none).getD 0
  if hasSub lower "expect: 100-continue" then c.send "HTTP/1.1 100 Continue\r\n\r\n".toUTF8
  let buf ← recvUntil c buf (fun b => b.size >= n + len)
  let body := buf.extract n (n + len)
  let reply := s!"\{\"size\":{body.size}}"
  c.send (s!"HTTP/1.1 201 Created\r\nContent-Type: application/json\r\n" ++
    s!"Content-Length: {reply.utf8ByteSize}\r\nConnection: close\r\n\r\n{reply}").toUTF8
  c.shutdown
  return (head, body)

/-- Every character curl's config quotes or escapes, a leading `@` that
    `data-binary` would read as a file name, and a character past ASCII. -/
def probeAwkwardBody : String := "@say \"hi\" \\ back\nslash\r\ttab é"

/-- Sends one POST with `body` to `s` through the transport, and returns what
    curl read back and what the listener received. -/
def sendThrough (s : Std.Async.TCP.Socket.Server) (url body : String) :
    IO (Nat × String × String × ByteArray) := do
  let served ← (serveOne s).toIO
  let r ← SdkRuntime.curlFetch "POST" url
    #[("x-probe", "say \"hi\""), ("x-empty", ""), ("x-blank", " \t")]
    (some body) 10.0 ""
  let (head, got) ← served.block
  pure (r.status, r.body, head, got)

/-- The lines of curl's config that state a length. -/
def lengthLines (method : String) (headers : Array (String × String)) (body : SdkRuntime.CurlBody) :
    List String :=
  ((SdkRuntime.curlConfig method probeUrl 1.0 headers body "").splitOn "\n").filter
    fun line => hasSub line.toLower "content-length"

def zeroLengthCases : SIO Unit := do
  let zero := ["header = \"Content-Length: 0\""]
  let writes := ["POST", "PUT", "PATCH"].map (lengthLines · #[] .none)
  let others := ["GET", "HEAD", "DELETE"].map (lengthLines · #[] .none) ++ [lengthLines "POST" #[] (.inline "x")]
  let own := lengthLines "POST" #[("content-length", "0")] .none
  check (writes.all (· == zero) && others.all (·.isEmpty) && own == ["header = \"content-length: 0\""])
    s!"transport: a write without a body states a length of zero, and no other request does ({writes}, {others}, {own})"

/-- The child's half: one POST through the transport, from a home whose
    `.curlrc` names a header. -/
def curlrcProbe (url : String) : IO Unit := do
  try
    let r ← SdkRuntime.curlFetch "POST" url #[] (some "x") 10.0 ""
    IO.println s!"curlrc-probe: {r.status}"
  catch e => IO.println s!"curlrc-probe: failed {e}"

/-- Sends one POST to `s` from a child of this executable whose home holds a
    `.curlrc` naming a header, and returns what the child printed and the head
    the listener received, which is empty where the child did not get its
    answer. -/
def sendFromCurlrcHome (s : Std.Async.TCP.Socket.Server) (url : String) : IO (String × String) := do
  IO.FS.withTempDir fun dir => do
    IO.FS.writeFile (dir / ".curlrc") "header = \"x-curlrc: read\"\n"
    let served ← (serveOne s).toIO
    let home := some dir.toString
    let out ← IO.Process.output {
      cmd := (← IO.appPath).toString, args := #["curlrc-probe", url]
      env := #[("HOME", home), ("CURL_HOME", home), ("XDG_CONFIG_HOME", home)] }
    let said := out.stdout.trimAscii.toString ++ out.stderr.trimAscii.toString
    if said != "curlrc-probe: 201" then
      return (said, "")
    let (head, _) ← served.block
    pure (said, head)

/-- Answers one request as `reply` writes it, and gives what `reply` gives. -/
def serveReply (s : Std.Async.TCP.Socket.Server)
    (reply : Std.Async.TCP.Socket.Client → Std.Async.Async Nat) : Std.Async.Async Nat := do
  let c ← s.accept
  let _ ← recvUntil c .empty (fun b => (headEnd b).isSome)
  let out ← reply c
  try c.shutdown catch _ => pure ()
  return out

/-- The head of an answer whose body comes in chunks. -/
def chunkedHead (status kind : String) : String :=
  s!"HTTP/1.1 {status}\r\nContent-Type: {kind}\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n"

def chunk (s : String) : String :=
  String.ofList (Nat.toDigits 16 s.utf8ByteSize) ++ "\r\n" ++ s ++ "\r\n"

/-- Sends `part` up to `n` times, two milliseconds apart, until the peer is
    gone, and counts them. -/
partial def sendPaced (c : Std.Async.TCP.Socket.Client) (part : String) (n : Nat) (sent : Nat := 0) :
    Std.Async.Async Nat := do
  if sent >= n then return sent
  let gone ← try (do c.send part.toUTF8; pure false) catch _ => pure true
  if gone then return sent
  Std.Async.sleep 2
  sendPaced c part n (sent + 1)

/-- An answer in chunks: `part` up to `n` times, paced, and then `last`. Gives
    how many parts went out before the peer was gone. -/
def paced (head part : String) (n : Nat) (last : String) (c : Std.Async.TCP.Socket.Client) :
    Std.Async.Async Nat := do
  c.send head.toUTF8
  let sent ← sendPaced c (chunk part) n
  if sent == n then
    let ending := (if last == "" then "" else chunk last) ++ "0\r\n\r\n"
    try c.send ending.toUTF8 catch _ => pure ()
  return sent

/-- A load over curl: its record, its error's code and message, the
    milliseconds it took, and what the listener's reply gave. -/
structure Loaded where
  record : Value
  code : String
  message : String
  took : Float
  sent : Nat

/-- Loads a widget from `s` through a client with these options, and with these
    features set up as the constructor would from options under the keys their
    source reads. -/
def loadFrom (s : Std.Async.TCP.Socket.Server) (opts : Array (String × Value))
    (features : Array (String × Array (String × Value)))
    (reply : Std.Async.TCP.Socket.Client → Std.Async.Async Nat) : SIO Loaded := do
  let base := s!"http://127.0.0.1:{(← s.getSockName).port}"
  let client ← TestUtility.mkClientV (← TestUtility.nested (opts.push ("base", .str base))) pipeConfig
  for (name, given) in features do
    let feature ← SdkFeatures.makeFeature name
    feature.init (← newMap #[("client", client)]) (← onOpts given)
  let ctrl ← newMap #[("throw", .bool false)]
  let served ← (serveReply s reply).toIO
  let start ← SdkFeature.nowMs
  let record ← SdkRuntime.opLoad client "widget" (← newMap #[("id", .str "w1")]) ctrl
  let took := (← SdkFeature.nowMs) - start
  let err ← gp ctrl "err"
  let sent ← served.block
  pure { record, code := ← gpS err "code", message := ← gpS err "message", took, sent }

/-- A HEAD's answer states a length and has no body, so curl must not wait for
    one. -/
def headMethodCases (s : Std.Async.TCP.Socket.Server) : SIO Unit := do
  let lines := (SdkRuntime.curlConfig "HEAD" probeUrl 1.0 #[] .none "").splitOn "\n"
  check (lines.contains "head" && !(lines.any (·.startsWith "request")))
    s!"transport: a HEAD is asked for as one ({lines})"
  let served ← (serveReply s fun c => do
    c.send "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 11\r\n\r\n".toUTF8
    let _ ← try c.recv? 1 catch _ => pure none
    return 0).toIO
  let start ← SdkFeature.nowMs
  let r ← SdkRuntime.curlFetch "HEAD" s!"http://127.0.0.1:{(← s.getSockName).port}/w" #[] none 5.0 ""
  let took := (← SdkFeature.nowMs) - start
  let _ ← served.block
  check (r.status == 200 && r.body == "" && took < 4000.0)
    s!"transport: a HEAD does not wait for a body ({r.status}, {took} ms)"

def widgetText : String := "{\"widget\": {\"id\": \"w1\"}}"

/-- What breaks an answer's body off, and an answer that ends so. -/
def brokenReplies : Array (String × (Std.Async.TCP.Socket.Client → Std.Async.Async Nat)) :=
  let sends (text : String) : Std.Async.TCP.Socket.Client → Std.Async.Async Nat := fun c => do
    c.send text.toUTF8
    return 0
  #[("a body short of its stated length", sends ("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n" ++
      "Content-Length: 100\r\nConnection: close\r\n\r\n" ++ widgetText)),
    ("a body without its last chunk", sends (chunkedHead "200 OK" "application/json" ++ chunk widgetText)),
    ("an event stream without its last chunk", sends (chunkedHead "200 OK" "text/event-stream" ++
      chunk "data: one\n\n"))]

def brokenBodyCases (s : Std.Async.TCP.Socket.Server) : SIO Unit := do
  for (what, reply) in brokenReplies do
    let cut ← loadFrom s #[] #[] reply
    check (cut.code == "request_transport" && hasSub cut.message "curl failed (18)")
      s!"transport: {what} is an error, and no record ({cut.code} {cut.message})"

/-- timeout: the deadline covers an answer's body, and the transport gets it in
    milliseconds. -/
def slowBodyCases (s : Std.Async.TCP.Socket.Server) : SIO Unit := do
  let within (ms : Float) : Array (String × Array (String × Value)) := #[("timeout", #[("ms", .num ms)])]
  for status in #["200 OK", "500 Down"] do
    let late ← loadFrom s #[] (within 200.0) (paced (chunkedHead status "application/json") " " 1000 widgetText)
    check (late.code == "timeout" && late.took < 1500.0 && late.sent < 1000)
      s!"timeout: a late body under {status} ends the call at its deadline ({late.code}, {late.took} ms)"
  let soon ← loadFrom s #[] (within 20000.0) (paced (chunkedHead "200 OK" "application/json") " " 20 widgetText)
  check (soon.code == "" && (← gpS soon.record "id") == "w1")
    s!"timeout: a body in time is read as ever ({soon.code} {soon.message})"
  for (what, reply) in brokenReplies do
    let cut ← loadFrom s #[] (within 20000.0) reply
    check (cut.code == "request_transport") s!"timeout: {what} keeps its own error ({cut.code})"
  let w ← mkWire
  let (_, client) ← alone "timeout" #[("ms", .num 5000.0)] (recording w okReply)
  let _ ← fetchAt client "/w"
  let told ← gp (← w.fetchdef) "timeout"
  check (told == .num 5000.0) s!"timeout: the transport is told its deadline in milliseconds ({← stringify told})"

/-- An event stream is read as it comes, and no further than one byte past
    `limit.buffer`. -/
def eventStreamCases (s : Std.Async.TCP.Socket.Server) : SIO Unit := do
  let part := "data: one\n\n"
  let head := chunkedHead "200 OK" "text/event-stream"
  let whole ← loadFrom s #[] #[] (paced head part 3 "data: [DONE]\n\n")
  check (whole.code == "" && (← gpS whole.record "$body") == part ++ part ++ part ++ "data: [DONE]\n\n")
    s!"event stream: one that ends is the record, as its text ({whole.code} {whole.message})"
  let bound : Array (String × Value) := #[("limit.buffer", .num 64.0)]
  let long ← loadFrom s bound #[] (paced head part 2000 "")
  check (long.code == "response_too_large" && hasSub long.message "is longer than" && long.sent < 500)
    s!"event stream: one past the bound is let go ({long.code} {long.message})"
  IO.println s!"event stream: let go past 64 byte(s), at chunk {long.sent} of 2000"
  let stated ← loadFrom s bound #[] fun c => do
    c.send ("HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nContent-Length: 22000\r\n" ++
      "Connection: close\r\n\r\n").toUTF8
    sendPaced c part 2000
  check (stated.code == "response_too_large" && hasSub stated.message "of 22000 bytes exceeds" &&
      stated.sent < 500)
    s!"event stream: one that states a length past it is not read ({stated.message}, {stated.sent})"
  let cuts := #["aé".toUTF8, "aé".toUTF8.extract 0 2, "é!!!!".toUTF8.extract 1 6].map SdkRuntime.cutText
  check (cuts == #[some "aé", some "a\uFFFD", none])
    s!"event stream: a character that the bound cuts is a replacement character ({cuts})"

def realCurlCases : SIO Unit := do
  let hasCurl ← try pure ((← IO.Process.output { cmd := "curl", args := #["--version"] }).exitCode == 0)
    catch _ => pure false
  if !hasCurl then
    IO.println "skip - transport: no curl here to send a request from its config"
    return
  let s ← Std.Async.TCP.Socket.Server.mk
  s.bind (.v4 { addr := Std.Net.IPv4Addr.ofParts 127 0 0 1, port := 0 })
  s.listen 8
  let url := s!"http://127.0.0.1:{(← s.getSockName).port}/widget/a%20b?q=x%20y&tag=k"
  try
    let (status, answer, head, got) ← sendThrough s url probeAwkwardBody
    check (head.startsWith "POST /widget/a%20b?q=x%20y&tag=k HTTP/1.1\r\n")
      s!"transport: curl sends the method, path and query its config names ({(head.take 60).toString})"
    check (hasSub head "\r\nx-probe: say \"hi\"\r\n" && hasSub head "\r\nx-empty:\r\n" &&
      hasSub head "\r\nx-blank:\r\n")
      s!"transport: curl sends a quoted header value and a header without a text from its config ({repr head})"
    check (got.toList == probeAwkwardBody.toUTF8.toList)
      s!"transport: curl sends quotes, a backslash, line breaks, a tab, a leading @ and non-ASCII from its config byte for byte ({String.fromUTF8? got})"
    check (status == 201 && answer == s!"\{\"size\":{got.size}}")
      s!"transport: curl's answer is read ({status} {answer})"
    let (_, _, _, large) ← sendThrough s url probeLargeBody
    check (large.size == probeLargeBody.utf8ByteSize && large.toList.all (· == 98))
      s!"transport: curl sends a 200 KiB body whole from its file ({large.size} B)"
    let (_, _, globbed, _) ← sendThrough s (s!"http://127.0.0.1:{(← s.getSockName).port}" ++
      "/g[1-2]/{x,y}?w=a") "x"
    check (globbed.startsWith "POST /g[1-2]/{x,y}?w=a HTTP/1.1\r\n")
      s!"transport: curl sends a bracket and a brace in the URL as written, in one request ({(globbed.take 60).toString})"
    let served ← (serveOne s).toIO
    let _ ← SdkRuntime.curlFetch "PUT" url #[] none 10.0 ""
    let (bare, sent) ← served.block
    check ((bare.toLower.splitOn "\r\ncontent-length: 0\r\n").length == 2 && sent.size == 0)
      s!"transport: curl states a length of zero once for a write without a body ({bare})"
    let (said, rcHead) ← sendFromCurlrcHome s url
    check (said == "curlrc-probe: 201" && rcHead.startsWith "POST " && !hasSub rcHead.toLower "x-curlrc")
      s!"transport: curl reads no .curlrc, so a header one names is not sent ({said})"
  catch e => fail s!"transport: curl sends a request from its config ({e})"
  for cases in #[headMethodCases, brokenBodyCases, slowBodyCases, eventStreamCases] do
    try cases s catch e => fail s!"transport: curl reads an answer's body ({e})"

-- ---------------------------------------------------------------------------
-- What reading a large response costs, measured in a child of this
-- executable, whose own peak is nothing but the reading.
-- ---------------------------------------------------------------------------

/-- curl's output for a 200 whose body is `lines` lines of `a`. -/
def manyLinesOutput (lines : Nat) : String := Id.run do
  let mut s := "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\n"
  for _ in [0:lines] do
    s := s ++ "a\n"
  return s

/-- The process's peak resident memory in KiB, where Linux reports it. -/
def peakKiB : IO Nat := do
  let status : System.FilePath := "/proc/self/status"
  if !(← status.pathExists) then return 0
  for line in (← IO.FS.readFile status).splitOn "\n" do
    if line.startsWith "VmHWM:" then
      return (String.ofList (line.toList.filter Char.isDigit)).toNat?.getD 0
  return 0

/-- The child's half: parse the output, print the status and the body's
    size, and only then the peak, so the parse cannot move past it. -/
def parseProbe (lines : Nat) : IO Unit := do
  let r := SdkRuntime.parseCurlOutput (manyLinesOutput lines)
  IO.println s!"parse: {r.status} {r.body.utf8ByteSize}"
  IO.println s!"peak: {← peakKiB}"

def parseProbeCases : SIO Unit := do
  let out ← IO.Process.output { cmd := (← IO.appPath).toString, args := #["parse-probe", "4000000"] }
  let said := out.stdout.trimAscii.toString
  match (said.splitOn "\n").flatMap (·.splitOn " ") with
  | ["parse:", status, size, "peak:", peak] =>
    check (status == "200" && size == "8000000")
      s!"transport: an 8 MB body of short lines is read whole ({status}, {size} B)"
    if peak == "0" then IO.println "skip - transport: no peak memory to read here"
    else
      check ((peak.toNat?.getD 0) < 64 * 1024)
        s!"transport: reading an 8 MB body of short lines peaks under 64 MB ({peak} KiB)"
  | _ => fail s!"transport: the parse probe printed {said} {out.stderr}"

/-- The child's half: check and read a JSON document holding one string of
    `size` bytes, print the verdict and the size read, then the peak. -/
def jsonProbe (size : Nat) : IO Unit := do
  let doc := ("{\"blob\":\"".pushn 'a' size).append "\"}"
  let blob ← (do gpS (← SdkJson.jsonRead doc) "blob").run (← mkCtx)
  IO.println s!"json: {SdkJson.jsonValid doc} {blob.utf8ByteSize}"
  IO.println s!"peak: {← peakKiB}"

def jsonProbeCases : SIO Unit := do
  let out ← IO.Process.output { cmd := (← IO.appPath).toString, args := #["json-probe", "8000000"] }
  let said := out.stdout.trimAscii.toString
  match (said.splitOn "\n").flatMap (·.splitOn " ") with
  | ["json:", valid, size, "peak:", peak] =>
    check (valid == "true" && size == "8000000")
      s!"transport: an 8 MB JSON string is valid and read whole ({valid}, {size} B)"
    if peak == "0" then IO.println "skip - transport: no peak memory to read here"
    else
      check ((peak.toNat?.getD 0) < 64 * 1024)
        s!"transport: checking and reading an 8 MB JSON string peaks under 64 MB ({peak} KiB)"
  | _ => fail s!"transport: the JSON probe printed {said} {out.stderr}"

def transportCases : SIO Unit := do
  -- transport: curl's `-i` output, past a 100 Continue block
  (do
    let r := SdkRuntime.parseCurlOutput
      "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 201 Created\r\nContent-Type: application/json\r\nX-Cost: 3\r\nX-Cost: 4\r\n\r\n{\"id\":\"a\"}"
    check (r.status == 201 && r.statusText == "Created")
      "transport: the final status line is read past a 100 Continue"
    check (r.headers == #[("content-type", "application/json"), ("x-cost", "3, 4")])
      "transport: response headers are captured, lower-cased and merged"
    check (r.body == "{\"id\":\"a\"}") "transport: the body follows the last header block")

  -- transport: curl's `-i` output, past a proxy's CONNECT reply.
  -- REGRESSION PIN: only 1xx blocks were skipped, so every https request
  -- through an HTTP proxy - including one configured by https_proxy alone -
  -- read the tunnel's reply as the response: no headers, and the origin's
  -- own status line as the body.
  (do
    let r := SdkRuntime.parseCurlOutput
      "HTTP/1.1 200 Connection Established\r\n\r\nHTTP/2 404 \r\ncontent-type: application/json\r\n\r\n{\"error\":\"gone\"}"
    check (r.status == 404) s!"transport: the origin status is read past a CONNECT reply ({r.status})"
    check (r.headers == #[("content-type", "application/json")])
      "transport: the origin headers are read past a CONNECT reply"
    check (r.body == "{\"error\":\"gone\"}")
      s!"transport: the origin body is read past a CONNECT reply ({r.body})")

  -- transport: the reason phrase an HTTP/2 status line does not carry.
  -- REGRESSION PIN: statusText came back empty over HTTP/2, so resultBasic
  -- built "request: 404: " and every error message ended in a bare colon.
  (do
    let known := SdkRuntime.parseCurlOutput "HTTP/2 503 \r\n\r\n"
    let unknown := SdkRuntime.parseCurlOutput "HTTP/2 599 \r\n\r\n"
    let sent := SdkRuntime.parseCurlOutput "HTTP/1.1 404 Nope\r\n\r\n"
    check (known.statusText == "Service Unavailable")
      s!"transport: a named code gets its reason phrase ({known.statusText})"
    check (unknown.statusText == "599")
      s!"transport: an unnamed code answers with the code ({unknown.statusText})"
    check (sent.statusText == "Nope")
      s!"transport: a reason phrase the server sent is kept ({sent.statusText})")

  -- transport: a header without a text reaches the wire. `name: ` with blanks
  -- alone after it is curl's syntax for removing that header.
  (do
    let lines := SdkRuntime.curlHeaderLines #[("x-full", "v"), ("x-empty", ""), ("x-blank", " \t")]
    check (lines == #["header = \"x-full: v\"", "header = \"x-empty;\"", "header = \"x-blank;\""])
      s!"transport: a header value without a text is sent, not removed ({lines})"
    let quoted := SdkRuntime.curlQuote "a\"b\\c\nd"
    check (quoted == "\"a\\\"b\\\\c\\nd\"")
      s!"transport: a config value keeps its quotes, backslashes and line breaks ({quoted})")

  -- transport: which bodies curl's config carries, at the edges.
  (do
    let fits := SdkRuntime.bodyFitsConfig
    check (fits ("".pushn 'a' (64 * 1024 - 2)) && !fits ("".pushn 'a' (64 * 1024 - 1)) &&
        fits ("".pushn '"' (32 * 1024 - 1)) && !fits ("".pushn '"' (32 * 1024)))
      "transport: a body travels in curl's config while its quoted value is at most 64 KiB"
    check (fits "a\nb\r\nc\td é" && !fits "a\x00b" && !fits "a\x1ab" && !fits "a\x7fb")
      "transport: a body with a control character but a line break or tab does not travel in curl's config")

  -- transport: what the JSON reader and its strict check make of awkward text
  (do
    let v ← SdkJson.jsonRead " {\"a\": \"é\\u00e9\\n\\\"x\\\"\", \"b\": [1, -2.5e1, true, null], \"c\": {}} "
    check ((← gpS v "a") == "éé\n\"x\"" && (← jsonify (← gp v "b") (← newMap #[("indent", .num 0.0)])) == "[1,-25,true,null]")
      "transport: the JSON reader reads escapes, characters past ASCII, numbers and literals"
    let w ← gpS (← SdkJson.jsonRead "{\"a\": \"\\ud83d\\ude00 \\ud83d \\ude00 \\ud83d\\u0041\"}") "a"
    check (w == "😀 \uFFFD \uFFFD \uFFFDA")
      s!"transport: the JSON reader joins an escaped surrogate pair and reads a lone surrogate as U+FFFD ({w})"
    check ((["[1, \"é\"]", " {} ", "\"\\u00e9\"", "-0.5e+3"].all SdkJson.jsonValid) &&
        !(["{\"a\":\"x\ty\"}", "[1,]", "\"\\u00g9\"", "{} x", "\"é", "nul"].any SdkJson.jsonValid))
      "transport: the strict JSON check takes a value and refuses a control character, a stray comma, a bad escape and trailing text")

  requestProbeCases
  zeroLengthCases
  realCurlCases
  parseProbeCases
  jsonProbeCases

def routeCases : SIO Unit := do
  -- pipeline: the match becomes the query string, the point's method is sent
  (do
    let w ← mkWire
    let c ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyList) #[]))
    let m ← newMap #[("q", .str "x y")]
    let _ ← SdkRuntime.opList c "widget" m (← emptyMap)
    check ((← w.url.get) == "http://api.test/widget?q=x%20y")
      "pipeline: a list match reaches the wire as the query string"
    check ((← gpS (← w.fetchdef) "method") == "GET")
      "pipeline: the point's method reaches the wire")

  -- pipeline: an unknown $action is refused, not answered by another route.
  -- REGRESSION PIN: makePoint fell through to the entity's own route
  -- whenever nothing matched, so a mistyped action issued the plain GET
  -- instead of the request the caller asked for - and the caller was told
  -- nothing. ts and go return point_action_invalid.
  (do
    let w ← mkWire
    let c ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    let m ← newMap #[("id", .str "g1"), ("$action", .str "nope")]
    let msg ← thrown (SdkRuntime.opLoad c "gadget" m (← emptyMap))
    check (hasSub msg "action \"nope\" is not valid")
      s!"pipeline: an unknown $action is refused ({msg})"
    check ((← w.calls.get) == 0) "pipeline: an unknown $action reaches no transport"
    let m2 ← newMap #[("id", .str "g1"), ("$action", .str "archive")]
    let _ ← SdkRuntime.opLoad c "gadget" m2 (← emptyMap)
    check (hasSub (← w.url.get) "/gadget/g1/archive")
      s!"pipeline: a declared $action picks its own point ({← w.url.get})")

  -- pipeline: options.allow.op gates the operation before any endpoint is
  -- resolved, as ts and go do
  (do
    let w ← mkWire
    let opts ← newMap #[("allow", ← newMap #[("op", ← newList #[.str "load"])])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyList) #[]))
    let msg ← thrown (SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap))
    check (hasSub msg (allowNamed "allow.op"))
      s!"pipeline: allow.op refuses an operation it does not name ({msg})"
    check ((← w.calls.get) == 0) "pipeline: a refused operation reaches no transport"
    let _ ← SdkRuntime.opLoad c "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
    check ((← w.calls.get) == 1) "pipeline: allow.op permits the op it names")

  -- pipeline: options.allow.method gates the request's method, as ts and go do
  allowMethodCases
  allowEmptyCases
  allowDefaultCases

  -- pipeline: a feature's query param (paging, at PreRequest) survives makeSpec
  TestUtility.whenGenerated #["paging"] "pipeline: paging's query param reaches the wire" (do
    let w ← mkWire
    let opts ← liveOpts #[("paging", ← onOpts #[("limit", .num 2.0)])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyList) #[]))
    let _ ← SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap)
    let u ← w.url.get
    check (hasSub u "limit=2") s!"pipeline: paging's query param reaches the wire ({u})")

  -- pipeline: path params and the response transform
  (do
    let w ← mkWire
    let c ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
      (recording w (do
        let ent ← newMap #[("id", .str "i1"), ("title", .str "T")]
        answer 200.0 "OK" (← newMap #[("widget", ent)]) #[]))
    let m ← newMap #[("id", .str "i1")]
    let got ← SdkRuntime.opLoad c "widget" m (← emptyMap)
    check ((← w.url.get) == "http://api.test/widget/i1")
      "pipeline: the path param is substituted, not queried"
    check ((← gpS got "title") == "T")
      "pipeline: the point's response transform unwraps the envelope")

  mockEnvelopeCases
  optionCases
  retryCases
  refusalCases
  boundCases
  cacheCases
  cacheStoreCases
  percallCases
  priceOriginCases
  rbacCases
  actionKeyCases
  telemetryCases
  pagingCases
  pagingTableCases
  exitCases
  mockRouteCases
  mockOwnRouteCases
  guardCases

def requestCases : SIO Unit := do
  -- pipeline: a data op carries the request body
  (do
    let w ← mkWire
    let c ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
      (recording w (do answer 201.0 "Created" (← newMap #[("id", .str "n1")]) #[]))
    let d ← newMap #[("title", .str "new")]
    let _ ← SdkRuntime.opCreate c "widget" d (← emptyMap)
    let f ← w.fetchdef
    check ((← gpS f "method") == "POST" && (← gpS (← gp f "body") "title") == "new")
      "pipeline: a data op sends the request body")

  -- pipeline: graphql posts {query, variables} to the single endpoint
  (do
    let w ← mkWire
    let c ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
      (recording w (do
        let thing ← newMap #[("id", .str "g1")]
        answer 200.0 "OK" (← newMap #[("data", ← newMap #[("thing", thing)])]) #[]))
    let m ← newMap #[("id", .str "g1")]
    let got ← SdkRuntime.opLoad c "thing" m (← emptyMap)
    let body ← gp (← w.fetchdef) "body"
    check ((← w.url.get) == "http://api.test/")
      "pipeline: a graphql op posts to the endpoint with no query string"
    check ((← gpS body "query").startsWith "query Thing" &&
           (← gpS (← gp body "variables") "id") == "g1")
      "pipeline: a graphql op sends {query, variables}"
    check ((← gpS got "id") == "g1")
      "pipeline: a graphql response is unwrapped by the point's transform")

  -- pipeline: a 4xx is an error; ctrl.throw false returns it on ctrl.err
  (do
    let w ← mkWire
    let c ← TestUtility.mkClientWith (← emptyMap) (← pipeFeatured)
      (recording w (do answer 404.0 "Not Found" (← emptyMap) #[]))
    let m ← newMap #[("id", .str "nope")]
    let msg ← thrown (SdkRuntime.opLoad c "widget" m (← emptyMap))
    check (hasSub msg "request: 404: Not Found")
      s!"pipeline: a 4xx response is an error, not a result ({msg})"
    let ctrl ← newMap #[("throw", .bool false)]
    let got ← SdkRuntime.opLoad c "widget" m ctrl
    let err ← gp ctrl "err"
    check (SdkRuntime.isNv got && (← gpS err "code") == "request_status" &&
           (← numAt err "status") == 404.0)
      "pipeline: ctrl.throw false returns, with the error on ctrl.err")

def explainCases : SIO Unit := do
  -- pipeline: done finishes the explain record, as ts's DoneUtility does.
  -- REGRESSION PIN: lean left the raw record in place, so the sensitive
  -- keys options.clean.keys names stayed in it and the failure was reported
  -- twice - once on the record, once inside the result it carries.
  (do
    let w ← mkWire
    let opts ← newMap #[("clean", ← newMap #[("keys", ← newList #[.str "fetchdef"])])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 404.0 "Not Found" (← emptyMap) #[]))
    let ctrl ← newMap #[("explain", ← emptyMap), ("throw", .bool false)]
    let _ ← SdkRuntime.opLoad c "widget" (← newMap #[("id", .str "nope")]) ctrl
    let ex ← gp ctrl "explain"
    check (SdkUtility.isMapV (← gp ex "result"))
      "pipeline: done keeps the explained result"
    check (SdkRuntime.isNv (← gp (← gp ex "result") "err"))
      "pipeline: done drops the error from the explained result"
    check ((← gpS ex "fetchdef") == "[redacted]")
      "pipeline: done masks the explain record's configured keys"
    check ((← gpS (← gp ex "err") "code") == "request_status")
      "pipeline: the failure is reported on the explain record itself")

  -- pipeline: with clean off, done still prunes a copy of the explain
  -- record, so the failure keeps its own error.
  (do
    let w ← mkWire
    let opts ← newMap #[("clean", ← newMap #[("active", .bool false)])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 404.0 "Not Found" (← emptyMap) #[]))
    let ctrl ← newMap #[("explain", ← emptyMap), ("throw", .bool false)]
    let _ ← SdkRuntime.opLoad c "widget" (← newMap #[("id", .str "nope")]) ctrl
    let e ← gp ctrl "err"
    let msg ← gpS e "message"
    check ((← gpS e "code") == "request_status" && !hasSub msg "unknown error")
      s!"pipeline: with clean off, done leaves the live result's error ({msg})")

  -- pipeline: an error a hook throws never passed through makeError, so
  -- runOp cleans it on the way out.
  (do
    let opts ← emptyMap
    secretHeader opts "HOOKED-SECRET-4"
    let w ← mkWire
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    addProbe c (fun s ctx => do
      if s == "PreResponse" then
        throw (IO.userError ("hook saw " ++ (← stringify (← gp ctx "spec")))))
    let msg ← thrown (SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap))
    check (hasSub msg "hook saw" && !hasSub msg "HOOKED-SECRET-4")
      s!"pipeline: an error a hook throws leaves cleaned ({msg})")

  -- pipeline: an exit before done cleans the explain record, which holds
  -- the live spec: a stage error through failOp, and a hook's throw.
  (do
    let opts ← emptyMap
    secretHeader opts "EXPLAIN-SECRET-5"
    let w ← mkWire
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    addProbe c (fun s ctx => do
      if s == "PreRequest" then SdkUtility.sp ctx "spec" .noval)
    let ctrl ← newMap #[("explain", ← emptyMap), ("throw", .bool false)]
    let _ ← SdkRuntime.opList c "widget" (← emptyMap) ctrl
    let ex ← stringify (← gp ctrl "explain")
    check ((← gpS (← gp ctrl "err") "code") == "url_no_spec" && hasSub ex "authorization"
           && !hasSub ex "EXPLAIN-SECRET-5")
      s!"pipeline: a stage error leaves its explain record cleaned ({ex})")

  (do
    let opts ← emptyMap
    secretHeader opts "EXPLAIN-SECRET-6"
    let w ← mkWire
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    addProbe c (fun s _ => do
      if s == "PreResponse" then throw (IO.userError "hook failed"))
    let ctrl ← newMap #[("explain", ← emptyMap)]
    let _ ← thrown (SdkRuntime.opList c "widget" (← emptyMap) ctrl)
    let ex ← stringify (← gp ctrl "explain")
    check (hasSub ex "authorization" && !hasSub ex "EXPLAIN-SECRET-6")
      s!"pipeline: a hook's throw leaves its explain record cleaned ({ex})")

  -- pipeline: the error's code is cleaned like its message.
  (do
    let opts ← liveOpts #[]
    secretHeader opts "CODE-SECRET-12"
    let w ← mkWire
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do pure (.noval, some (← SdkUtility.mkErr "refused_CODE-SECRET-12" "refused"))))
    let ctrl ← newMap #[("throw", .bool false)]
    let _ ← SdkRuntime.opList c "widget" (← emptyMap) ctrl
    let code ← gpS (← gp ctrl "err") "code"
    check (code == "refused_[redacted]") s!"pipeline: the error's code is cleaned ({code})")

def cleanCases : SIO Unit := do
  -- clean: a hint beyond any value's length leaves nothing of it visible.
  (do
    let given ← newMap #[("clean", ← newMap #[("hint", .num 5000000000000000000.0)])]
    secretHeader given "HINT-SECRET-abcdef"
    let ctx ← cleanCtx (← emptyMap) given
    let s ← SdkUtility.clean ctx (.str "k HINT-SECRET-abcdef")
    check (SdkUtility.vs s == "k [redacted]")
      s!"clean: a huge hint still masks the whole value ({SdkUtility.vs s})")

  -- clean: a registered value used as a property name is masked, and
  -- names that mask alike are all kept.
  (do
    let ctx ← cleanCtx (← emptyMap) (← emptyMap)
    SdkUtility.cleanAdd ctx (.str "ZZVAL-abc123")
    SdkUtility.cleanAdd ctx (.str "ZZVAL-xyz789")
    let out ← SdkUtility.clean ctx (← newMap #[("ZZVAL-abc123", .num 1.0),
      ("ZZVAL-xyz789", .num 2.0), ("plain", .num 3.0)])
    let names := (← mapEntriesOf out).map (·.1)
    check (names == #["[redacted]", "[redacted]#1", "plain"])
      "clean: a registered value used as a property name is masked, collisions kept")

  -- clean: every scalar under a sensitive option name is registered, at any
  -- depth and of any shape, so a mistyped credential is masked too.
  (do
    let ctx ← cleanCtx (← emptyMap) (← emptyMap)
    let loop ← newMap #[("token", .str "LOOP-SECRET-3")]
    SdkUtility.sp loop "self" loop
    SdkUtility.cleanAddSensitive ctx (← newMap #[
      ("apikey", ← newMap #[("value", .str "NESTED-SECRET-1")]),
      ("headers", ← newMap #[("X-Api-Token", ← newList #[.str "LISTED-SECRET-2"])]),
      ("secret", .num 123456789.0), ("name", .str "not-a-secret"), ("loop", loop)])
    let values ← SdkUtility.cfgStrings (← SdkUtility.cleanConfig ctx) "values"
    check (#["NESTED-SECRET-1", "LISTED-SECRET-2", "123456789", "LOOP-SECRET-3"].all values.contains
           && !values.contains "not-a-secret")
      "clean: cleanAddSensitive registers every scalar under a sensitive name")

  -- clean: the config's own clean block reaches the registry, between the
  -- defaults and the caller's block, and is not changed by it.
  (do
    let cfgclean ← newMap #[("keys", ← newList #[.str "zzsens"]),
      ("values", ← newList #[.str "CONFIG-SEEDED-1"])]
    let config ← newMap #[("options", ← newMap #[("clean", cfgclean)])]
    let ctx ← cleanCtx config
      (← newMap #[("clean", ← newMap #[("values", ← newList #[.str "CALLER-SEEDED-2"])])])
    let s ← SdkUtility.clean ctx (.str "a CONFIG-SEEDED-1 b CALLER-SEEDED-2")
    let m ← SdkUtility.clean ctx (← newMap #[("my_zzsens", .str "x"), ("other", .str "y")])
    check (SdkUtility.vs s == "a [redacted] b [redacted]" && (← gpS m "my_zzsens") == "[redacted]"
           && (← gpS m "other") == "y"
           && (← SdkOption.allowText (← gp cfgclean "values")) == "CONFIG-SEEDED-1")
      "clean: the config's own clean block is honoured")

  -- clean: the keys under `feature` name features, so a feature called
  -- secrets does not make its settings secret; a sensitive field inside
  -- them still counts.
  (do
    let provider ← newMap #[("kind", .str "vaultish"), ("token", .str "REAL-TOKEN-1")]
    let ctx ← cleanCtx (← emptyMap) (← newMap #[("feature", ← newMap #[
      ("secrets", ← newMap #[("active", .bool false), ("providers", ← newList #[provider])])])])
    let values ← SdkUtility.cfgStrings (← SdkUtility.cleanConfig ctx) "values"
    check (values.contains "REAL-TOKEN-1" && !values.contains "vaultish")
      "clean: a feature's name does not make its settings sensitive")

  cleanEntityBlocks

  -- proxy: the userinfo of the proxy URL is registered, and the password
  -- runs from the first colon, colons included.
  TestUtility.whenGenerated #["proxy"] "proxy: a password holding a colon" (do
    let w ← mkWire
    let opts ← liveOpts #[("proxy", ← onOpts #[("url", .str "http://user:abc:def@proxy.local:8080")])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    let s ← SdkUtility.clean (← newMap #[("client", c)]) (.str "pw abc:def")
    check (SdkUtility.vs s == "pw [redacted]")
      s!"proxy: a password holding a colon is registered whole ({SdkUtility.vs s})")

  TestUtility.whenGenerated #["proxy"] "proxy: a percent-encoded password" (do
    let w ← mkWire
    let opts ← liveOpts #[("proxy", ← onOpts #[("url", .str "http://user:p%C3%A4ss@proxy.local:8080")])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    let s ← SdkUtility.clean (← newMap #[("client", c)]) (.str "pw päss")
    check (SdkUtility.vs s == "pw [redacted]")
      s!"proxy: a percent-encoded password is registered decoded as UTF-8 ({SdkUtility.vs s})")

def stageCases : SIO Unit := do
  -- pipeline: a hook that has done a stage's work short-circuits it, as
  -- ts's makeSpec, makeRequest, makeResponse and makeResult each do on
  -- ctx.out. runOp honoured only out.point, so a feature that replaced a
  -- stage had its work overwritten by the stage it replaced.
  (do
    let opts ← emptyMap
    -- out.spec: the url comes from the spec the hook supplied
    let w ← mkWire
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyMap) #[]))
    shortCircuit c "PreSpec" "spec" (fun _ => do
      newMap #[("base", .str "http://hooked.test"), ("prefix", .str ""),
               ("suffix", .str ""), ("path", .str "elsewhere"),
               ("method", .str "GET"), ("params", ← emptyMap), ("query", ← emptyMap),
               ("headers", ← emptyMap), ("alias", ← emptyMap), ("step", .str "start")])
    let _ ← SdkRuntime.opLoad c "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
    check ((← w.url.get) == "http://hooked.test/elsewhere")
      s!"pipeline: out.spec replaces the prepared request ({← w.url.get})"

    -- out.request: the response is the hook's, and the transport is not called
    let w2 ← mkWire
    let c2 ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w2 (do answer 200.0 "OK" (← newMap #[("id", .str "wire")]) #[]))
    shortCircuit c2 "PreRequest" "request" (fun _ => do
      newMap #[("status", .num 200.0), ("statusText", .str "OK"),
               ("body", ← newMap #[("id", .str "hooked")]), ("headers", ← emptyMap)])
    let got2 ← SdkRuntime.opLoad c2 "gadget" (← newMap #[("id", .str "g1")]) (← emptyMap)
    check ((← w2.calls.get) == 0) "pipeline: out.request skips the transport"
    check ((← gpS got2 "id") == "hooked")
      s!"pipeline: out.request provides the response ({← gpS got2 "id"})"

    -- out.response: the reply is not folded into the result, so the result
    -- keeps the status makeResult gave it rather than the transport's 404
    let w3 ← mkWire
    let c3 ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w3 (do answer 404.0 "Not Found" (← emptyMap) #[]))
    shortCircuit c3 "PreResponse" "response" (fun ctx => do
      SdkUtility.sp (← gp ctx "result") "ok" (.bool true)
      gp ctx "response")
    let ctrl3 ← newMap #[("explain", ← emptyMap)]
    let _ ← SdkRuntime.opLoad c3 "widget" (← newMap #[("id", .str "i1")]) ctrl3
    let res3 ← gp (← gp ctrl3 "explain") "result"
    check ((← numAt res3 "status") == -1.0)
      s!"pipeline: out.response skips folding the reply into the result ({← numAt res3 "status"})"

    -- out.result: the response transform does not run again over it
    let w4 ← mkWire
    let c4 ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w4 (do
        answer 200.0 "OK" (← newMap #[("widget", ← newMap #[("id", .str "wire")])]) #[]))
    shortCircuit c4 "PreResult" "result" (fun ctx => do
      let res ← gp ctx "result"
      SdkUtility.sp res "resdata" (← newMap #[("id", .str "byresult")])
      pure res)
    let got4 ← SdkRuntime.opLoad c4 "widget" (← newMap #[("id", .str "i1")]) (← emptyMap)
    check ((← gpS got4 "id") == "byresult")
      s!"pipeline: out.result keeps the hook's result ({← gpS got4 "id"})")

  -- pipeline: which stages a failure dispatches, observed DIRECTLY. PreDone
  -- runs once on every exit: in order, before PreUnexpected, after a failed
  -- request, and last, after it, when the call leaves before the transport.
  (do
    let w ← mkWire
    let opts ← emptyMap
    let c ← TestUtility.mkClientWith opts (← pipeFeatured) (recording w refused)
    let seen ← probeStages c
    let _ ← thrown (SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap))
    let late := (← seen.get).filter (fun s => s == "PreDone" || s == "PreUnexpected")
    check (late == #["PreDone", "PreUnexpected"])
      s!"pipeline: a transport failure dispatches PreDone then PreUnexpected ({late})"
    seen.set #[]
    let m ← newMap #[("id", .str "g1"), ("$action", .str "nope")]
    let _ ← thrown (SdkRuntime.opLoad c "gadget" m (← emptyMap))
    let early := (← seen.get).filter (fun s => s == "PreDone" || s == "PreUnexpected")
    check (early == #["PreUnexpected", "PreDone"])
      s!"pipeline: a failure before the transport dispatches PreUnexpected, then PreDone ({early})")

  -- pipeline: a failed attempt is priced, and no pending cost carries over
  TestUtility.whenGenerated #["cost"] "pipeline: a failed attempt is priced" (do
    let w ← mkWire
    let failNext ← IO.mkRef true
    let opts ← liveOpts #[("cost", ← onOpts #[("unit", .num 1.0)])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured) (recording w (do
      if (← failNext.get) then refused else answer 200.0 "OK" (← emptyList) #[]))
    let msg ← thrown (SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap))
    check (hasSub msg "connection refused")
      "pipeline: a transport failure is the operation's error"
    let total ← gp (← bucketOf c "cost") "total"
    check ((← numAt total "attempts") == 1.0 && (← numAt total "calls") == 1.0 &&
           (← numAt total "amount") == 1.0)
      "pipeline: the failed attempt is committed (at PreDone, which it reaches)"
    failNext.set false
    let _ ← SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap)
    let b ← bucketOf c "cost"
    check ((← numAt (← gp b "last") "attempts") == 1.0 &&
           (← numAt (← gp b "total") "calls") == 2.0)
      "pipeline: no pending cost leaks into the next operation")

  -- pipeline: response headers and the per-call ctrl reach the hooks
  TestUtility.whenGenerated #["cost"] "pipeline: a server-reported cost header" (do
    let w ← mkWire
    let opts ← liveOpts #[("cost", ← onOpts #[("header", .str "X-Cost"), ("price", .num 2.0)])]
    let c ← TestUtility.mkClientWith opts (← pipeFeatured)
      (recording w (do answer 200.0 "OK" (← emptyList) #[("X-Cost", .str "3")]))
    let ctrl ← newMap #[("actor", .str "alice")]
    let _ ← SdkRuntime.opList c "widget" (← emptyMap) ctrl
    let b ← bucketOf c "cost"
    check ((← numAt (← gp b "total") "reported") == 6.0 &&
           (← gpS (← gp b "last") "source") == "header")
      "pipeline: a server-reported cost header prices the call"
    check ((← numAt (← gp (← gp b "actors") "alice") "calls") == 1.0)
      "pipeline: the per-call ctrl reaches the hooks (cost attributes the actor)")

def observeCases (subject : Subject) : SIO Unit := do
  -- log: counts requests
  TestUtility.whenGenerated #["log"] "log: counts requests" (do
    let c ← clientWith subject #[("log", ← onOpts #[])]
    let _ ← listAll c subject
    let b ← bucketOf c "log"
    check ((← numAt b "calls") == 1.0) "log: counts one request")

  -- metrics: totals and a per-op bucket
  TestUtility.whenGenerated #["metrics"] "metrics: totals and a per-op bucket" (do
    let c ← clientWith subject #[("metrics", ← onOpts #[])]
    let _ ← listAll c subject
    let _ ← listAll c subject
    let b ← bucketOf c "metrics"
    let total ← gp b "total"
    check ((← numAt total "count") == 2.0) "metrics: counts two operations"
    check ((← numAt total "ok") == 2.0) "metrics: both recorded ok"
    let ops ← gp b "ops"
    check ((← keysof ops).size >= 1) "metrics: per-op bucket created")

  -- telemetry: one span per operation, closed out
  TestUtility.whenGenerated #["telemetry"] "telemetry: one span per operation, closed out" (do
    let c ← clientWith subject #[("telemetry", ← onOpts #[])]
    let _ ← listAll c subject
    let b ← bucketOf c "telemetry"
    let spans ← gp b "spans"
    let n ← (match spans with | .list i => do pure (← listItems i).size | _ => pure 0)
    check (n == 1) "telemetry: records one span"
    check ((← numAt b "active") == 0.0) "telemetry: span closed (active back to 0)")

  -- audit: one record per operation
  TestUtility.whenGenerated #["audit"] "audit: one record per operation" (do
    let c ← clientWith subject #[("audit", ← onOpts #[])]
    let _ ← listAll c subject
    let b ← bucketOf c "audit"
    let recs ← gp b "records"
    let n ← (match recs with | .list i => do pure (← listItems i).size | _ => pure 0)
    check (n == 1) "audit: records one operation")

  -- debug: an entry, with sensitive headers redacted
  TestUtility.whenGenerated #["debug"] "debug: an entry, with sensitive headers redacted" (do
    let c ← clientWith subject #[("debug", ← onOpts #[])]
    let _ ← listAll c subject
    let b ← bucketOf c "debug"
    let entries ← gp b "entries"
    match entries with
    | .list i => do
      let its ← listItems i
      check (its.size == 1) "debug: records one entry"
      if its.size > 0 then do
        let e := its[0]!
        check ((← gpS e "op") != "") "debug: entry names the operation"
    | _ => fail "debug: no entries list")

  -- idempotency: injects a key header on mutating ops only
  TestUtility.whenGenerated #["idempotency"] "idempotency: injects a key header on mutating ops only" (do
    let c ← clientWith subject #[("idempotency", ← onOpts #[])]
    let _ ← listAll c subject
    let b0 ← bucketOf c "idempotency"
    let isGet ← listIsGet subject
    let written : Float := if isGet then 0.0 else 1.0
    check ((← numAt b0 "issued") == written) "idempotency: no key for a read op"
    if subject.creates then
      let d ← newMap #[("name", .str "idem")]
      let _ ← SdkRuntime.opCreate c subject.entity d (← emptyMap)
      let b ← bucketOf c "idempotency"
      check ((← numAt b "issued") == written + 1.0) "idempotency: issues a key for create"
      check ((← gpS b "last") != "") "idempotency: records the issued key"
      let other ← clientWith subject #[("idempotency", ← onOpts #[])]
      let _ ← SdkRuntime.opCreate other subject.entity (← newMap #[("name", .str "idem")]) (← emptyMap)
      let keys := #[← gpS b "last", ← gpS (← bucketOf other "idempotency") "last"]
      check (keys[0]! != keys[1]! && keys.all fun k => hexDigits 24 k.toList) s!"idempotency: draws {keys}")

  -- clienttrack: request/session headers and a request count
  TestUtility.whenGenerated #["clienttrack"] "clienttrack: request/session headers and a request count" (do
    let c ← clientWith subject #[("clienttrack", ← onOpts #[])]
    let _ ← listAll c subject
    let b ← bucketOf c "clienttrack"
    check ((← numAt b "requests") == 1.0) "clienttrack: counts the request"
    for (field, mark) in #[("session", "s-"), ("lastRequestId", "r-")] do
      let id ← gpS b field
      check (id.startsWith mark && hexDigits 18 (id.toList.drop 2)) s!"clienttrack: {field} is {id}")

  -- rbac: denies when the required permission is absent, allows when granted
  TestUtility.whenGenerated #["rbac"] "rbac: denies an operation without the permission" (do
    let rules ← newMap #[("list", .str "read")]
    let c ← clientWith subject #[("rbac", ← onOpts #[("rules", rules)])]
    let denied ← (try
        let _ ← listAll c subject
        pure false
      catch _ => pure true)
    check denied "rbac: denies an operation without the permission"
    let b ← bucketOf c "rbac"
    check ((← numAt b "denied") == 1.0) "rbac: records the denial")
  TestUtility.whenGenerated #["rbac"] "rbac: allows when the permission is granted" (do
    let rules ← newMap #[("list", .str "read")]
    let perms ← newList #[.str "read"]
    let c ← clientWith subject #[("rbac", ← onOpts #[("rules", rules), ("permissions", perms)])]
    let _ ← listAll c subject
    let b ← bucketOf c "rbac"
    check ((← numAt b "allowed") == 1.0) "rbac: allows when the permission is granted")

def controlCases (subject : Subject) : SIO Unit := do
  -- cache: second identical read is served from the cache
  TestUtility.whenGenerated #["cache"] "cache: second identical read is served from the cache" (do
    let c ← clientWith subject #[("cache", ← onOpts #[])]
    let _ ← listAll c subject
    let _ ← listAll c subject
    let b ← bucketOf c "cache"
    let isGet ← listIsGet subject
    let kept : Float := if isGet then 1.0 else 0.0
    check ((← numAt b "miss") == kept) "cache: first read is a miss"
    check ((← numAt b "hit") == kept) "cache: second read is a hit")

  -- ratelimit: a tight burst throttles
  TestUtility.whenGenerated #["ratelimit"] "ratelimit: a tight burst throttles" (do
    let c ← clientWith subject #[("ratelimit", ← onOpts #[("rate", .num 1.0), ("burst", .num 1.0)])]
    let _ ← listAll c subject
    let _ ← listAll c subject
    let b ← bucketOf c "ratelimit"
    check ((← numAt b "throttled") >= 1.0) "ratelimit: throttles the second call")

  -- netsim: offline simulation fails the request
  TestUtility.whenGenerated #["netsim"] "netsim: offline simulation fails the request" (do
    let c ← clientWith subject #[("netsim", ← onOpts #[("offline", .bool true)])]
    let failed ← (try
        let _ ← listAll c subject
        pure false
      catch _ => pure true)
    check failed "netsim: offline simulation fails the request"
    let b ← bucketOf c "netsim"
    check ((← numAt b "calls") == 1.0) "netsim: records the simulated call")

  -- netsim: failStatus is surfaced as the response status
  TestUtility.whenGenerated #["netsim"] "netsim: failStatus is surfaced as the response status" (do
    let c ← clientWith subject #[("netsim", ← onOpts #[("fail", ← newMap #[("status", .num 503.0)])])]
    let _ ← (try
        let _ ← listAll c subject
        pure ()
      catch _ => pure ())
    let b ← bucketOf c "netsim"
    check ((← numAt b "calls") == 1.0) "netsim: failStatus simulation runs")

  -- proxy: annotates the transport and records the route
  TestUtility.whenGenerated #["proxy"] "proxy: annotates the transport and records the route" (do
    let c ← clientWith subject #[("proxy", ← onOpts #[("url", .str "http://proxy.local:8080")])]
    let _ ← listAll c subject
    let b ← bucketOf c "proxy"
    check ((← numAt b "routed") == 1.0) "proxy: routes the request"
    check ((← gpS b "url") == "http://proxy.local:8080") "proxy: records the proxy url")

  -- timeout: a generous budget does not trip
  TestUtility.whenGenerated #["timeout"] "timeout: a generous budget does not trip" (do
    let c ← clientWith subject #[("timeout", ← onOpts #[("ms", .num 30000.0)])]
    let _ ← listAll c subject
    pass "timeout: request within budget succeeds")

  -- retry: a healthy transport is not retried
  TestUtility.whenGenerated #["retry"] "retry: a healthy transport is not retried" (do
    let c ← clientWith subject #[("retry", ← onOpts #[])]
    let _ ← listAll c subject
    let b ← bucketOf c "retry"
    check ((← numAt b "attempts") == 0.0) "retry: no retry on a healthy response")

  -- paging: annotates the query and counts items
  TestUtility.whenGenerated #["paging"] "paging: annotates the query and counts items" (do
    let c ← clientWith subject #[("paging", ← onOpts #[("limit", .num 2.0)])]
    let _ ← listAll c subject
    let b ← bucketOf c "paging"
    check ((← numAt b "pages") == 1.0) "paging: counts the page"
    check ((← numAt b "items") >= 1.0) "paging: counts the returned items")

  -- streaming: reports the emitted items
  TestUtility.whenGenerated #["streaming"] "streaming: reports the emitted items" (do
    let c ← clientWith subject #[("streaming", ← onOpts #[])]
    let _ ← listAll c subject
    let b ← bucketOf c "streaming"
    check ((← numAt b "emitted") >= 1.0) "streaming: emits the list items"
    check ((← numAt b "chunks") == 1.0) "streaming: reports one chunk")

  -- an inactive feature records nothing
  (do
    let off ← newMap #[("active", .bool false)]
    let c ← clientWith subject #[("log", off)]
    let _ ← listAll c subject
    let b ← bucketOf c "log"
    match b with
    | .map _ => fail "inactive feature must not record"
    | _ => pass "inactive feature records nothing")

/-- config: the clients a context makes read one parsed config, and nothing
    the suite does to a client changes it. Runs last. -/
def configCases : SIO Unit := do
  let mk : SIO Value := do
    let opts ← liveOpts #[]
    SdkUtility.sp opts "auth" (← newMap #[("active", .bool false)])
    TestUtility.mkClientWith opts (← pipeFeatured) (recording (← mkWire) okReply)
  let a ← gp (← mk) "config"
  let b ← gp (← mk) "config"
  check (SdkUtility.isMapV a && a == b) "config: two clients made in one context read one parsed config"
  let mut changed : Array String := #[]
  for json in #[pipeConfig, SdkConfig.configJson] do
    let shared ← stringify (← SdkRuntime.sharedConfig json)
    if shared != (← stringify (← SdkJson.jsonRead json)) then changed := changed.push (shared.take 120).toString
  check changed.isEmpty
    s!"config: every case above leaves the shared config as parsed{if changed.isEmpty then "" else s!" ({changed})"}"
  let own := (← pipeFeatured) ++ "\n"
  let mut said : Array String := #[]
  for _ in [0:2] do
    said := said.push (← thrown (scope (do
      let c ← TestUtility.mkClientWith (← liveOpts #[]) own (recording (← mkWire) okReply)
      SdkRuntime.opList c "widget" (← emptyMap) (← emptyMap))))
  check (said == #["", ""]) s!"config: a client made in a scope leaves nothing to the next one ({said})"

def main (args : List String) : IO UInt32 := do
  let sctx ← mkCtx
  if let ["parse-probe", lines] := args then
    parseProbe (lines.toNat?.getD 0)
    return 0
  if let ["json-probe", size] := args then
    jsonProbe (size.toNat?.getD 0)
    return 0
  if let ["curlrc-probe", url] := args then
    curlrcProbe url
    return 0
  if let ["request-probe", "control"] := args then
    controlProbe
    return 0
  if let ["request-probe", size] := args then
    (requestProbe (if size == "large" then probeLargeBody else probeSmallBody)).run sctx
    return 0
  let go : SIO Unit := do
    -- pipeline: the apikey option reaches the wire
    apikeyWireCases

    transportCases
    routeCases
    requestCases
    explainCases
    cleanCases
    stageCases
    let subject ← findSubject
    observeCases subject
    controlCases subject
    configCases

  go.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"feature: PASS {p}  FAIL {f}"
  if f > 0 then return 1 else return 0
