/- ProjectName SDK pipeline test: the request-shaping utilities driven
   directly. A header, cookie or query argument travels where the definition
   declares it (the ts pathquery.test.ts cases), the media headers follow the
   point, and a routed argument stays out of the body. -/

import VoxgigStruct
import SdkJson
import SdkOption
import SdkUtility
import SdkRuntime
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
def isNov := SdkUtility.isNov

def has (s sub : String) : Bool := (s.splitOn sub).length > 1

/-- The message an action throws, "" when it returns. -/
def thrownBy (act : SIO Unit) : SIO String := do
  try
    act
    pure ""
  catch e => pure (toString e)

/-- The error a response the transport marked as not JSON leaves on the result,
    as its code and message. -/
def unreadableErr (status : Float) (ctype : Option String) (body : String) :
    SIO (String × String) := do
  let hs ← newMap (match ctype with | some t => #[("content-type", Value.str t)] | none => #[])
  let response ← newMap #[("status", .num status),
    ("statusText", .str (if status < 400.0 then "OK" else "ERR")), ("headers", hs),
    ("body", .str body), ("unreadable", .bool true)]
  let spec ← newMap #[("headers", ← newMap #[("user-agent", .str "Probe/1.0")])]
  let ctx ← newMap #[("response", response), ("result", ← newMap #[("ok", .bool false)]),
                     ("spec", spec)]
  SdkUtility.resultBasic ctx
  SdkUtility.resultHeaders ctx
  SdkUtility.resultBody ctx
  let e ← gp (← gp ctx "result") "err"
  pure (← gpS e "code", ← gpS e "message")

/-- A ctx whose options send the given default headers, with the given point,
    match and data. -/
def argCtx (headers point reqmatch reqdata : Array (String × Value)) : SIO Value := do
  let opts ← TestUtility.atPath (← newMap #[("headers", ← newMap headers)])
  newMap #[("options", opts), ("point", ← newMap point),
           ("reqmatch", ← newMap reqmatch), ("reqdata", ← newMap reqdata)]

def argDef (p : String × String) : SIO Value :=
  newMap #[("name", .str p.1), ("orig", .str p.2)]

def defs (pairs : Array (String × String)) : SIO Value := do
  newList (← pairs.mapM argDef)

def cookieArgs : SIO Value := do
  newMap #[("header", ← defs #[("x_trace", "X-Trace")]),
           ("cookie", ← defs #[("session_id", "SESSIONID"), ("theme", "theme"), ("prefs", "prefs")])]

def queryArgs : SIO Value := do
  newMap #[("params", ← newList #[← newMap #[("name", .str "id")]]),
           ("query", ← defs #[("page_size", "pageSize"), ("lang", "lang"), ("trace", "trace")]),
           ("header", ← defs #[("x_trace", "X-Trace"), ("trace", "trace")]),
           ("cookie", ← defs #[("session_id", "SESSIONID"), ("lang", "lang")])]

/-- The allow gates on an empty, null or non-map option, and on none at all.
    A definition of its own, as the compiler limits `main`. -/
def allowEdgeCases : SIO Unit := do
  let point ← newMap #[("method", .str "GET"), ("parts", ← newList #[.str "a"])]
  let opCode (options : Value) : SIO String := do
    let op ← newMap #[("name", .str "load"), ("points", ← newList #[point])]
    gpS (← SdkUtility.makePoint (← newMap #[("op", op),
      ("options", ← TestUtility.atPath options)])) "code"
  let specCode (options : Value) : SIO String := do
    let ctx ← newMap #[("options", ← TestUtility.atPath options), ("point", point),
      ("opname", .str "load")]
    match (← SdkUtility.makeSpec ctx) with
    | (_, some e) => gpS e "code"
    | (_, none) => pure ""
  let allowing (key : String) (v : Value) : SIO Value := do
    newMap #[("allow", ← newMap #[(key, v)])]
  -- Not a map where this SDK's model holds the allow option.
  let scalar (id : String) : SIO Value := do
    let m ← emptyMap
    SdkOption.place m (TestUtility.keysOf (TestUtility.pathOf id)).pop (.str "load,GET")
    pure m
  let bare ← emptyMap
  let other ← allowing "other" (.str "x")
  check ((← opCode (← allowing "op" (← newList #[]))) == "point_op_allow"
      && (← opCode (← allowing "op" .null)) == "point_op_allow"
      && (← opCode (← scalar "allow.op")) == "point_op_allow")
    "makePoint: an empty, null or non-map allow.op refuses every operation"
  check ((← specCode (← allowing "method" (← newList #[]))) == "spec_method_allow"
      && (← specCode (← allowing "method" .null)) == "spec_method_allow"
      && (← specCode (← scalar "allow.method")) == "spec_method_allow")
    "makeSpec: an empty, null or non-map allow.method refuses every method"
  check ((← opCode bare) == "" && (← opCode other) == ""
      && (← specCode bare) == "" && (← specCode other) == "")
    "makePoint, makeSpec: a hand-built context with no allow option allows"

/-- allow.op names an operation by any of its keys, most specific first:
    `<entity>.<op>:<action>`, `<entity>.<op>`, `<op>`, `*`. -/
def allowKeyCases : SIO Unit := do
  let plain ← newMap #[("method", .str "GET"), ("orig", .str "plain"),
    ("parts", ← newList #[.str "widget"])]
  let acting ← newMap #[("method", .str "GET"), ("orig", .str "acting"),
    ("parts", ← newList #[.str "widget", .str "act"]),
    ("select", ← newMap #[("$action", .str "act")])]
  let attempt (allowop : String) (action : Option String) : SIO (String × String) := do
    let op ← newMap #[("entity", .str "widget"), ("name", .str "list"), ("input", .str "match"),
      ("points", ← newList #[plain, acting])]
    let reqmatch ← newMap (match action with | some a => #[("$action", Value.str a)] | none => #[])
    let names ← newList ((allowop.splitOn ",").toArray.map Value.str)
    let options ← TestUtility.atPath (← newMap #[("allow", ← newMap #[("op", names)])])
    let r ← SdkUtility.makePoint (← newMap #[("op", op), ("reqmatch", reqmatch), ("options", options)])
    let code ← gpS r "code"
    let orig ← gpS r "orig"
    pure (if code == "" then orig else code, ← gpS r "message")
  let act := some "act"
  check ((← attempt "widget.list:act" act).1 == "acting"
      && (← attempt "WIDGET.LIST:ACT" act).1 == "acting"
      && (← attempt "widget.list:other" act) == ("point_op_allow",
        "Operation \"list:act\" not allowed by SDK option " ++ TestUtility.pathOf "allow.op" ++
          " value: \"widget.list:other\""))
    "makePoint: allow.op names an entity's operation with its action"
  check ((← attempt "widget.list" act).1 == "acting" && (← attempt "widget.list" none).1 == "plain"
      && (← attempt "gadget.list" act).1 == "point_op_allow"
      && (← attempt "widget.list:act" none).1 == "point_op_allow")
    "makePoint: allow.op names an entity's operation, with or without an action"
  check ((← attempt "load, list" act).1 == "acting" && (← attempt "list" none).1 == "plain"
      && (← attempt "load,widget.load" act).1 == "point_op_allow")
    "makePoint: allow.op names an operation of any entity"
  check ((← attempt "*" act).1 == "acting" && (← attempt "*" none).1 == "plain"
      && (← attempt "widget.load:act,gadget.*,act" act).1 == "point_op_allow")
    "makePoint: allow.op names every operation with *"

/-- The client's params option fills a declared query parameter the call does
    not give, under the model's name or the API's, and nothing else. -/
def paramsQueryCases : SIO Unit := do
  let query (reqmatch params : Array (String × Value)) : SIO Value := do
    let ctx ← argCtx #[] #[("args", ← queryArgs)] reqmatch #[]
    SdkOption.place (← gp ctx "options") (TestUtility.keysOf (TestUtility.pathOf "params"))
      (← newMap params)
    SdkUtility.prepareQuery ctx
  let q1 ← query #[] #[("page_size", .str "5"), ("lang", .str "fr"), ("id", .str "i9"),
    ("x_trace", .str "t9"), ("other", .str "o")]
  check ((← keysof q1) == #["lang", "pageSize"] && (← gpS q1 "pageSize") == "5"
      && (← gpS q1 "lang") == "fr")
    "prepareQuery: the params option fills a declared query parameter, and sends no other"
  let q2 ← query #[] #[("pageSize", .str "7")]
  check ((← keysof q2) == #["pageSize"] && (← gpS q2 "pageSize") == "7")
    "prepareQuery: a params default under the API's name fills a query parameter"
  let q3 ← query #[("page_size", .str "3")] #[("page_size", .str "5"), ("pageSize", .str "7")]
  check ((← keysof q3) == #["pageSize"] && (← gpS q3 "pageSize") == "3")
    "prepareQuery: the call's own query parameter wins over a params default"
  let q4 ← query #[("page_size", .null), ("q", .null), ("lang", .str "en")] #[("page_size", .str "5")]
  check ((← keysof q4) == #["lang", "pageSize"] && (← gpS q4 "pageSize") == "5")
    s!"prepareQuery: a null in the match is skipped, and the params default fills it ({← jsonify q4})"
  let fielded ← argCtx #[] #[("args", ← queryArgs), ("fields", ← newList #[.str "title", .str "lang"])]
    #[("title", .str "T"), ("lang", .str "en"), ("q", .str "x")] #[]
  let q5 ← SdkUtility.prepareQuery fielded
  check ((← keysof q5) == #["lang", "q"])
    s!"prepareQuery: a body field stays out unless a query parameter shares its name ({← jsonify q5})"

/-- A header, cookie or query argument the point marks as a field the body
    keeps stays in the body, beside an unmarked one that leaves it. -/
def fieldArgCase : SIO Unit := do
  let tr ← newMap #[("req", .str "`reqdata`")]
  let mut kept := true
  for kind in #["header", "cookie", "query"] do
    let locale ← newMap #[("name", .str "locale"), ("orig", .str "Locale"), ("field", .bool true)]
    let args ← newMap #[(kind, ← newList #[locale, ← argDef ("session_id", "SESSIONID")])]
    let ctx ← argCtx #[] #[("args", args), ("transform", tr)] #[]
      #[("name", .str "n"), ("locale", .str "en"), ("session_id", .str "s1")]
    let b ← SdkUtility.transformRequest ctx
    kept := kept && (← keysof b) == #["locale", "name"] && (← gpS b "locale") == "en"
  check kept "transformRequest: an argument the point marks as a field the body keeps stays in the body"

/-- The code makePoint answers for a call naming `called` against points that
    each declare one of `declared` (none: a route without an action). -/
def pointCode (declared : Array (Option String)) (called : Option String) : SIO String := do
  let selectOf (a : Option String) : SIO Value :=
    match a with
    | some v => newMap #[("$action", .str v)]
    | none => emptyMap
  let mut pts : Array Value := #[]
  for a in declared do
    pts := pts.push (← newMap #[("method", .str "DELETE"),
      ("parts", ← newList #[.str "items", .str "all"]), ("select", ← selectOf a)])
  let op ← newMap #[("name", .str "load"), ("points", ← newList pts)]
  let r ← SdkUtility.makePoint (← newMap #[("op", op), ("reqmatch", ← selectOf called)])
  let code ← gpS r "code"
  pure (if code == "" then "ok" else code)

def actionPointCases : SIO Unit := do
  check ((← pointCode #[some "purge"] none) == "point_action_required"
      && (← pointCode #[some "purge"] (some "purge")) == "ok"
      && (← pointCode #[some "purge"] (some "other")) == "point_action_invalid")
    "makePoint: a lone action route is reached only with its action"
  check ((← pointCode #[none] (some "nope")) == "point_action_invalid"
      && (← pointCode #[none] none) == "ok")
    "makePoint: a lone plain route refuses an action it does not have"
  check ((← pointCode #[some "purge", some "archive"] none) == "point_action_required"
      && (← pointCode #[some "purge", some "archive"] (some "archive")) == "ok")
    "makePoint: a call without an action is refused when every route is one"

/-- A point labelled by `orig`, with its path parameters, `select.exist` keys
    and alias map. -/
def selPoint (label : String) (parts params exist : Array String)
    (alias : Array (String × String) := #[]) (orig : Array (String × String) := #[])
    (action : Option String := none) : SIO Value := do
  let pds ← params.mapM (fun n => do
    match orig.find? (·.1 == n) with
    | some (_, o) => newMap #[("name", Value.str n), ("orig", Value.str o)]
    | none => newMap #[("name", Value.str n)])
  let sel ← newMap #[("exist", ← newList (exist.map Value.str))]
  if let some a := action then SdkUtility.sp sel "$action" (.str a)
  newMap #[("method", .str "GET"), ("orig", .str label),
    ("parts", ← newList (parts.map Value.str)),
    ("args", ← newMap #[("params", ← newList pds)]),
    ("select", sel),
    ("alias", ← newMap (alias.map fun (k, v) => (k, Value.str v)))]

/-- What makePoint answers for the op, given the call's match and data, the
    state the context holds beside them, and the client's params option. -/
def runPoint (opname : String) (points : Array Value)
    (reqmatch reqdata mtch dat : Array (String × Value))
    (params : Array (String × Value) := #[]) : SIO Value := do
  let op ← newMap #[("name", .str opname), ("input", .str (SdkUtility.opInputOf opname)),
                    ("points", ← newList points)]
  SdkUtility.makePoint (← newMap #[("op", op),
    ("reqmatch", ← newMap reqmatch), ("reqdata", ← newMap reqdata),
    ("match", ← newMap mtch), ("data", ← newMap dat),
    ("options", ← TestUtility.atPath (← newMap #[("params", ← newMap params)]))])

/-- The label of the point makePoint picks, or the code it refuses with. -/
def pickPoint (opname : String) (points : Array Value)
    (reqmatch reqdata mtch dat : Array (String × Value))
    (params : Array (String × Value) := #[]) : SIO String := do
  let r ← runPoint opname points reqmatch reqdata mtch dat params
  let code ← gpS r "code"
  if code != "" then pure code else gpS r "orig"

/-- The code and message makePoint refuses a load with. -/
def pointErr (points : Array Value) (reqmatch : Array (String × Value)) : SIO (String × String) := do
  let r ← runPoint "load" points reqmatch #[] #[] #[]
  pure ((← gpS r "code"), (← gpS r "message"))

def selectionCases : SIO Unit := do
  -- A path parameter satisfies a point wherever param finds its value.
  let pet := #[← selPoint "byid" #["pet", "{id}"] #["id"] #["id"], ← selPoint "plain" #["pet"] #[] #[]]
  let id101 := #[("id", Value.num 101.0)]
  check ((← pickPoint "create" pet id101 #[] #[] #[]) == "byid"
      && (← pickPoint "create" pet #[] id101 #[] #[]) == "byid"
      && (← pickPoint "create" pet #[] #[] #[] #[]) == "plain")
    "makePoint: a create reaches the route its match fills"
  let petDefault := #[← selPoint "byid" #["pet", "{id}"] #["id"] #["id"] (orig := #[("id", "petId")]),
    ← selPoint "plain" #["pet"] #[] #[]]
  check ((← pickPoint "create" petDefault #[] #[] #[] #[] id101) == "byid"
      && (← pickPoint "create" petDefault #[] #[] #[] #[] #[("petId", .num 101.0)]) == "byid"
      && (← pickPoint "create" petDefault #[] #[] #[] #[] #[("other", .num 1.0)]) == "plain")
    "makePoint: a create reaches the route a params default fills"
  -- A route whose placeholder the call cannot fill went out with a literal
  -- `{id}` in it.
  let routes := #[← selPoint "byid" #["public", "database", "{database_id}", "permission", "{id}"]
      #[] #["api_key", "database_id", "id"],
    ← selPoint "permanent" #["public", "database", "{database_id}", "permission", "permanent", "{msisdn}"]
      #[] #["api_key", "database_id", "msisdn"]]
  check ((← pickPoint "load" routes #[("database_id", .num 1.0), ("msisdn", .str "m")] #[] #[] #[]) == "permanent"
      && (← pickPoint "load" routes #[("database_id", .num 1.0), ("id", .str "i")] #[] #[] #[]) == "byid")
    "makePoint: the fallback takes a route the call can fill"
  check ((← pointErr routes #[("database_id", .num 1.0)]) == ("point_no_match",
      "Operation \"load\" has no endpoint whose path parameters are all given (missing: id)."))
    "makePoint: a call that can fill no route is refused, naming what is missing"
  -- The action names a declared endpoint, so the refusal is the field it
  -- lacks; point_action_invalid is for an action no endpoint declares.
  let call := #[("id", Value.str "x"), ("$action", Value.str "terraform")]
  let want := ("point_no_match", "Operation \"load\" action \"terraform\" has no endpoint " ++
    "whose required fields are all given (missing: not_a_real_key).")
  let plain ← selPoint "plain" #["planet", "{id}"] #[] #["not_a_real_key"]
  let acting ← selPoint "action" #["planet", "{id}", "terraform"] #[] #["not_a_real_key"]
    (action := some "terraform")
  let short ← selPoint "short" #["terraform"] #[] #["not_a_real_key"] (action := some "terraform")
  let nested ← selPoint "nested" #["systems", "{system_id}", "planets", "{id}"] #[] #["not_a_real_key"]
  check ((← pointErr #[plain, acting] call) == want && (← pointErr #[nested, short] call) == want)
    "makePoint: an unbuildable action is refused, naming what is missing"
  -- Only a path parameter widens: a record's other fields never steer a list.
  let search := #[← selPoint "byq" #["planet", "search"] #[] #["q"], ← selPoint "plain" #["planet"] #[] #[]]
  check ((← pickPoint "load" search #[] #[] #[] #[("q", .str "held")]) == "plain"
      && (← pickPoint "load" search #[("q", .str "asked")] #[] #[] #[]) == "byq")
    "makePoint: a key that is not a path parameter is read as before"
  -- A header every call sends must not shadow the route the call names.
  let users := #[← selPoint "users" #["v2", "users"] #[] #["lw_client"],
    ← selPoint "seat" #["v2", "seats", "{seat_id}", "users"] #["seat_id"] #["seat_id"],
    ← selPoint "group" #["v2", "user_groups", "{user_group_id}", "users"] #["user_group_id"] #["user_group_id"]]
  check ((← pickPoint "load" users #[("seat_id", .str "p1"), ("lw_client", .str "h1"), ("page", .str "v1")] #[] #[] #[]) == "seat"
      && (← pickPoint "load" users #[("user_group_id", .str "g1"), ("lw_client", .str "h1")] #[] #[] #[]) == "group"
      && (← pickPoint "load" users #[("lw_client", .str "h1")] #[] #[] #[]) == "users")
    "makePoint: the route the call names most closely wins"
  let aliased := #[← selPoint "plain" #["planet"] #[] #[],
    ← selPoint "own" #["planet", "{id}"] #["id"] #["id"] #[("id", "planet_id")]]
  check ((← pickPoint "load" aliased #[("planet_id", .str "p1")] #[] #[] #[]) == "own")
    "makePoint: a path parameter named under its alias counts"
  let one ← selPoint "one" #["a", "{id}"] #["id"] #["id"]
  let two ← selPoint "two" #["b", "{id}"] #["id"] #["id"]
  check ((← pickPoint "load" #[one, two] #[("id", .str "x")] #[] #[] #[]) == "one"
      && (← pickPoint "load" #[two, one] #[("id", .str "x")] #[] #[] #[]) == "two")
    "makePoint: of points named equally, the first wins"
  let own ← selPoint "own" #["payments", "{id}"] #["id"] #["id"]
  SdkUtility.sp (← gp own "select") "unless" (← newList #[
    ← newList #[.str "kind", .str "page"], ← newList #[.str "type"]])
  let typed ← selPoint "typed" #["reconcile"] #[] #["id", "type"]
  let paged ← selPoint "paged" #["pages"] #[] #["id", "kind", "page"]
  let pay := ("id", Value.str "p")
  let kind := ("kind", Value.str "k")
  let invoice := ("type", Value.str "invoice")
  for points in #[#[own, typed, paged], #[paged, typed, own]] do
    check ((← pickPoint "remove" points #[pay] #[] #[] #[]) == "own"
        && (← pickPoint "remove" points #[pay, invoice] #[] #[] #[]) == "typed"
        && (← pickPoint "remove" points #[pay, kind] #[] #[] #[]) == "own"
        && (← pickPoint "remove" points #[pay, kind, ("page", .num 2.0)] #[] #[] #[]) == "paged"
        && (← pickPoint "remove" points #[pay] #[] #[pay, invoice] #[]) == "own")
      "makePoint: a point steps aside for one that asks for more of what the call gives"
  -- What the context holds beside the call satisfies a point but does not
  -- draw the call to it.
  let sys := #[← selPoint "all" #["planet"] #[] #["x"],
    ← selPoint "byid" #["system", "{id}", "planet"] #["id"] #["id", "x"]]
  check ((← pickPoint "load" sys #[("x", .num 1.0)] #[] #[("id", .str "s1")] #[]) == "all"
      && (← pickPoint "load" sys #[("x", .num 1.0)] #[] #[] #[] #[("id", .str "s2")]) == "all"
      && (← pickPoint "load" sys #[("x", .num 1.0), ("id", .str "s3")] #[] #[] #[]) == "byid")
    "makePoint: state beside the call does not outrank the call"

/-- A list, load or remove routed to a method with a body sends the match
    fields its point declares, and nothing routed elsewhere. -/
def matchBodyCases : SIO Unit := do
  let mk (fields : Option (Array String)) (opname : String) : SIO Value := do
    let args ← newMap #[("params", ← newList #[← newMap #[("name", .str "id")]]),
      ("header", ← newList #[← argDef ("x_trace", "X-Trace"),
        ← newMap #[("name", .str "tag"), ("orig", .str "Tag"), ("field", .bool true)]])]
    let point := #[("method", Value.str "POST"), ("params", ← newList #[.str "id"]), ("args", args)]
    let ctx ← argCtx #[] point #[("title", .str "T"), ("id", .str "i1"), ("x_trace", .str "t1"),
      ("tag", .str "g1"), ("$action", .str "a"), ("gone", .null), ("q", .str "x")] #[]
    if let some fs := fields then
      SdkUtility.sp (← gp ctx "point") "fields" (← newList (fs.map Value.str))
    SdkUtility.sp ctx "opname" (.str opname)
    pure ctx
  let ctx ← mk (some #["title", "id", "x_trace", "tag", "$action", "gone"]) "list"
  let b ← SdkUtility.prepareBody ctx
  let q ← SdkUtility.prepareQuery ctx
  check (SdkUtility.isMapV b && (← gpS b "title") == "T" && (← keysof q) == #["q"])
    s!"prepareBody: a declared field in the match is in the body, not the query ({← jsonify b}, {← jsonify q})"
  check (SdkUtility.isMapV b && isNov (← gp b "id"))
    "prepareBody: a path parameter the body declares stays out of it"
  check (SdkUtility.isMapV b && isNov (← gp b "x_trace") && (← gpS b "tag") == "g1")
    "prepareBody: a header argument is in the body only where it is also a field"
  check (SdkUtility.isMapV b && isNov (← gp b "$action") && isNov (← gp b "gone")
      && (← keysof b).size == 2)
    "prepareBody: $action and a null value are never in the body"
  let none1 ← SdkUtility.prepareBody (← mk none "list")
  let none2 ← SdkUtility.prepareBody (← mk none "load")
  let none3 ← SdkUtility.prepareBody (← mk (some #[]) "remove")
  check (isNov none1 && isNov none2 && isNov none3)
    "prepareBody: a list, load or remove whose point declares no fields sends no body"

-- ---------------------------------------------------------------------------
-- prepareAuth over this SDK's first scheme: a key or a token goes out as it
-- is, HTTP Basic the user and password joined and base64-encoded (RFC 7617).
-- ---------------------------------------------------------------------------

/-- A cookie credential as prepareAuth writes the key `K`: `<name>=K`. -/
def cookieKeyed (v : String) : Bool :=
  match v.splitOn "=" with
  | [name, "K"] => name != "" && !(name.contains ';')
  | _ => false

def bags : SIO (Array (String × Value)) := do
  pure #[("headers", ← emptyMap), ("query", ← emptyMap)]

/-- prepareAuth over a context of these options, where the generator sets
    them, and this config, the SDK's own where none. -/
def authed (opts : Array (String × Value)) (cfg : Option Value) (spec : Array (String × Value))
    (ctrl : Array (String × Value) := #[]) (args : Option Value := none)
    (reqmatch : Array (String × Value) := #[]) : SIO Value := do
  let config ← match cfg with
    | some c => pure c
    | none => SdkJson.jsonRead SdkConfig.configJson
  let ctx ← newMap #[("options", ← TestUtility.atPath (← TestUtility.nested opts)),
    ("spec", ← newMap spec), ("config", config), ("out", ← emptyMap),
    ("ctrl", ← newMap ctrl), ("reqmatch", ← newMap reqmatch)]
  if let some a := args then SdkUtility.sp ctx "point" (← newMap #[("args", a)])
  let _ ← SdkUtility.prepareAuth ctx
  pure ctx

def bagOf (ctx : Value) (place : String) : SIO Value := do gp (← gp ctx "spec") place

def withAuth (auth cred : Array (String × Value)) : Array (String × Value) :=
  cred ++ auth.map fun (k, v) => ("auth." ++ k, v)

def bearer (cred : Array (String × Value)) : Array (String × Value) :=
  withAuth #[("prefix", .str "Bearer")] cred

def credOf (key : String) : SIO (Array (String × Value)) :=
  TestUtility.credentialPairs none (.str key) .noval

def credOf2 (key pass : String) : SIO (Array (String × Value)) :=
  TestUtility.credentialPairs none (.str key) (.str pass)

/-- Where prepareAuth writes a credential: the bag, its name, the value and a
    cookie credential's `<name>=` lead-in; none where this SDK places none. -/
def probe (opts : Array (String × Value)) : SIO (Option (String × String × String × String)) := do
  let ctx ← authed opts none (← bags)
  for place in #["headers", "query"] do
    let bag ← bagOf ctx place
    if SdkUtility.isMapV bag then
      if let some name := (← keysof bag)[0]? then
        let v ← gpS bag name
        let pair := if name == "cookie" && place == "headers" && cookieKeyed v
          then String.ofList v.toList.dropLast else ""
        return some (place, name, v, pair)
  pure none

/-- A config whose primary scheme is this SDK's, placed as given; none where
    this SDK's primary places no credential. -/
def placedAs (auth : Array (String × Value)) : SIO (Option Value) := do
  let first ← TestUtility.firstScheme
  if isNov first then return none
  if (← gpS first "kind") == "hmac" || (← TestUtility.slotIds first).isEmpty then return none
  let scheme ← clone first
  SdkUtility.sp scheme "auth" (← newMap auth)
  pure (some (← newMap #[("options", ← emptyMap), ("schemes", ← newList #[scheme]),
    ("sets", ← newList #[← TestUtility.loneSet scheme])]))

def withPlaced (name : String) (auth : Array (String × Value)) (body : Value → SIO Bool) :
    SIO Unit := do
  match (← placedAs auth) with
  | none => IO.println s!"skip - {name}: this SDK declares no scheme that places a credential"
  | some cfg => check (← body cfg) name

/-- The primary scheme placed in a query, a cookie and a header of its own
    name, and a call's own credential header in its place. -/
def placedCases : SIO Unit := do
  let first ← TestUtility.firstScheme
  let firstKind ← if isNov first then pure "" else gpS first "kind"
  let sentAs (key pass : String) : String :=
    if firstKind == "basic" then SdkUtility.base64Encode (key ++ ":" ++ pass) else key
  -- A query parameter has no room for a prefix, and HTTP Basic is a header
  -- form: the credential goes in as given.
  withPlaced "prepareAuth: a query scheme sends the key under its name and no header"
    #[("prefix", .str ""), ("in", .str "query"), ("name", .str "api_key")] fun cfg => do
      let ctx ← authed (← credOf2 "K" "S") (some cfg) (← bags)
      pure (isNov (← gp (← bagOf ctx "headers") "authorization")
        && (← gpS (← bagOf ctx "query") "api_key") == "K")
  withPlaced "prepareAuth: a cookie scheme replaces its own piece of the cookie header"
    #[("prefix", .str ""), ("in", .str "cookie"), ("name", .str "session")] fun cfg => do
      let ctx ← authed (← credOf "K") (some cfg)
        #[("headers", ← newMap #[("cookie", .str "a=1; session=old")])]
      let h ← bagOf ctx "headers"
      pure (isNov (← gp h "authorization") && (← gpS h "cookie") == "a=1; session=K")
  withPlaced "prepareAuth: a header scheme's name travels lower-cased"
    #[("prefix", .str ""), ("name", .str "X-Api-Key")] fun cfg => do
      let ctx ← authed (← credOf "K") (some cfg) #[("headers", ← emptyMap)]
      let h ← bagOf ctx "headers"
      pure (isNov (← gp h "authorization") && (← gpS h "x-api-key") == sentAs "K" "")
  withPlaced "prepareAuth: a call's own credential header goes in place of the client's"
    #[("prefix", .str "Bearer")] fun cfg => do
      let own := #[("Authorization", Value.str "Basic mine")]
      let ctx ← authed (bearer (← credOf "K")) (some cfg) #[("headers", ← newMap own)]
        (ctrl := #[("headers", ← newMap own)])
      let h ← bagOf ctx "headers"
      let sent ← gp (← gp (← gp ctx "out") "credential") "sent"
      pure ((← gpS h "Authorization") == "Basic mine" && isNov (← gp h "authorization")
        && sent == .bool true)
  withPlaced "prepareAuth: a call's own credential header goes out with no client credential"
    #[("prefix", .str "Bearer")] fun cfg => do
      let own := #[("authorization", Value.str "mine")]
      let ctx ← authed (bearer (← credOf "")) (some cfg) #[("headers", ← newMap own)]
        (ctrl := #[("headers", ← newMap own)])
      pure ((← gpS (← bagOf ctx "headers") "authorization") == "mine")
  withPlaced "prepareAuth: a header argument of the credential's name goes in place of the client's"
    #[("prefix", .str "Bearer")] fun cfg => do
      let argCtx (val : Option Value) : SIO Value := do
        let own : Array (String × Value) := match val with
          | some v => #[("authorization", v)]
          | none => #[]
        let args ← newMap #[("header", ← defs #[("authorization", "Authorization")])]
        let ctx ← authed (bearer (← credOf "K")) (some cfg) #[("headers", ← newMap own)]
          (args := some args) (reqmatch := own)
        gp (← bagOf ctx "headers") "authorization"
      let given ← argCtx (some (.str "Basic arg"))
      let absent ← argCtx none
      pure (given == .str "Basic arg" && absent == .str ("Bearer " ++ sentAs "K" ""))
  withPlaced "prepareAuth: a call leaves no mark where the secrets or station feature supplies the credential"
    #[("prefix", .str "Bearer")] fun cfg => do
      let marked (names : Array String) : SIO Bool := do
        let on := names.map fun name => ("feature." ++ name ++ ".active", Value.bool true)
        let ctx ← authed (bearer (← credOf "") ++ on) (some cfg) (← bags)
        pure !(isNov (← gp (← gp ctx "out") "credential"))
      pure ((← marked #[]) && !(← marked #["secrets"]) && !(← marked #["station"]))
  -- A set whose two keys share one name, sent as a query parameter and as a
  -- header: a call's own header of that name is kept, and the parameter is
  -- the caller's until this step places its key there, step after step on one
  -- request.
  withPlaced "prepareAuth: a call header leaves a parameter of its name to this step" #[] fun _ => do
    let oid := ((← TestUtility.slotIds first)[0]?).getD ""
    let keyed (name at' : String) : SIO Value := do
      newMap #[("name", .str name), ("kind", .str "apikey"), ("slot", ← newMap #[("key", .str oid)]),
        ("auth", ← newMap #[("in", .str at'), ("name", .str "key"), ("prefix", .str "")])]
    let schemes ← newList #[← keyed "qkey" "query", ← keyed "hkey" "header"]
    let set ← newMap #[("name", .str "qkey+hkey"), ("scheme", schemes),
      ("option", ← newList #[.str oid]), ("credential", ← newList #[])]
    let cfg ← newMap #[("options", ← emptyMap), ("schemes", schemes), ("sets", ← newList #[set])]
    let spec ← newMap #[("headers", ← newMap #[("accept", .str "application/json"), ("key", .str "OWN")]),
      ("query", ← newMap #[("key", .str "OLD"), ("page", .str "2")])]
    let steps : Array (Option String × Bool × String × String) :=
      #[(none, true, "OWN", "OLD"), (some "Q", true, "OWN", "Q"), (some "Q", false, "Q", "Q")]
    let mut good := true
    for (value, own, header, param) in steps do
      let opts ← match value with
        | some v => TestUtility.credentialPairs (some first) (.str v) .noval
        | none => pure #[]
      let reqmatch : Array (String × Value) := if own then #[("key", .str "OWN")] else #[]
      let ctx ← newMap #[("options", ← TestUtility.atPath (← TestUtility.nested opts)),
        ("spec", spec), ("config", cfg), ("out", ← emptyMap), ("ctrl", ← emptyMap),
        ("reqmatch", ← newMap reqmatch)]
      SdkUtility.sp ctx "point" (← newMap #[("args", ← newMap #[("header", ← defs #[("key", "key")])])])
      let _ ← SdkUtility.prepareAuth ctx
      let h ← bagOf ctx "headers"
      let q ← bagOf ctx "query"
      good := good && (← keysof h).size == 2 && (← gpS h "accept") == "application/json" &&
        (← gpS h "key") == header && (← gpS q "page") == "2" && (← gpS q "key") == param &&
        (← keysof q).size == 2
    pure good

/-- What holds a credential's name, before the client's is placed. A header's
    name has no case, the header that holds the cookies included; a cookie's
    and a query parameter's name has one. A query argument gives way. -/
def replacedCase : SIO Unit := do
  let name := "prepareAuth: a credential replaces the caller's under its name, and what a call passes stays"
  let some (bag, found, _, pair) ← probe (bearer (← credOf "K"))
    | IO.println s!"skip - {name}: this SDK declares no scheme that places a credential"
  let basic := (← gpS (← TestUtility.firstScheme) "kind") == "basic"
  let sent := if basic then SdkUtility.base64Encode "K:" else "K"
  let under := if pair == "" then found else (pair.dropEnd 1).toString
  let other := if under.toUpper == under then under.toLower else under.toUpper
  let kind := if pair != "" then "cookie" else if bag == "query" then "query" else "header"
  let cookies := "other=1; " ++ other ++ "=2; " ++ under
  let sides : Array (String × String) × Array (String × String) := match kind with
    | "cookie" => (#[("Cookie", cookies ++ "=stale")], #[("cookie", cookies ++ "=K")])
    | "query" => (#[("other", "1"), (other, "2"), (under, "stale")],
        #[("other", "1"), (other, "2"), (under, "K")])
    | _ => (#[("x-other", "1"), (other, "stale")], #[("x-other", "1"), (under, sent)])
  let (seeded, wanted) := sides
  let cases : Array (Array (String × Value) × Array (String × String)) :=
    #[(#[], wanted), (#[("own", .str "stale")], if kind == "query" then wanted else seeded)]
  let mut wrong : Array String := #[]
  for (given, want) in cases do
    let spec ← bags
    if let some (_, held) := spec.find? (·.1 == bag) then
      for (k, v) in seeded do SdkUtility.sp held k (.str v)
    let ctx ← authed (withAuth #[("prefix", .str "")] (← credOf "K")) none spec
      (args := some (← newMap #[(kind, ← defs #[("own", under)])])) (reqmatch := given)
    let got := (← mapEntriesOf (← bagOf ctx bag)).map fun (k, v) => (k, SdkUtility.vs v)
    if got.size != want.size || !(want.all got.contains) then wrong := wrong.push s!"{got}"
  check wrong.isEmpty s!"{name} ({wrong})"

def prepareAuthCases : SIO Unit := do
  -- A first set of several schemes places each where the API declares it,
  -- and takes no auth.prefix.
  if 1 < (← TestUtility.setSchemesOf (((← TestUtility.configSets)[0]?).getD .noval)).size then
    IO.println "skip - prepareAuth: the first set of this SDK sends several schemes, each placed where the API declares it"
    return
  let first ← TestUtility.firstScheme
  let firstKind ← if isNov first then pure "" else gpS first "kind"
  let basic := firstKind == "basic"
  let sentAs (key pass : String) : String :=
    if basic then SdkUtility.base64Encode (key ++ ":" ++ pass) else key
  let cred ← probe (bearer (← credOf "K"))
  -- Every credential this SDK could place: each slot its scheme binds set,
  -- so something lands unless the API is public.
  let anyCred ← probe (bearer (← credOf2 "K" "S"))
  -- What prepareAuth leaves where the probe found the credential, over a
  -- spec seeded there.
  let placed (seed : Option String) (opts : Array (String × Value)) : SIO (Option String) := do
    let spec ← bags
    if let (some (w, n, _, p), some v) := (cred, seed) then
      if let some (_, bag) := spec.find? (·.1 == w) then SdkUtility.sp bag n (.str (p ++ v))
    let ctx ← authed opts none spec
    match cred with
    | none => pure none
    | some (w, n, _, _) =>
      match (← gp (← bagOf ctx w) n) with
      | .str got => pure (some got)
      | _ => pure none
  -- Where no credential is placed, what holds the scheme's name is the
  -- caller's and goes out.
  let left : Option String := cred.map fun (_, _, _, pair) => pair ++ "stale"
  let bare ← newMap #[("options", ← TestUtility.atPath (← TestUtility.nested
    (withAuth #[("prefix", .str "")] (← credOf "K"))))]
  match (← SdkUtility.prepareAuth bare) with
  | (_, some e) => check ((← gpS e "code") == "auth_no_spec") "prepareAuth: guards a missing spec"
  | (_, none) => fail "prepareAuth: guards a missing spec"

  -- Without this the cases below cannot fail for an SDK whose credential the
  -- probe misses: every one of them takes the public-API path instead.
  let needs ← if isNov first then pure .noval else gp first "needs"
  let needed ← match needs with
    | .list _ => pure !(← listItemsOf needs).isEmpty
    | _ => pure false
  check (cred.isSome == anyCred.isSome && (cred.isSome || firstKind == "hmac" || !needed))
    "prepareAuth: the probe finds the credential this SDK places"

  let put ← match cred with
    -- A public API places nothing, and that is the whole assertion.
    | none => do pure (← placed none (bearer (← credOf "K"))).isNone
    -- A cookie credential is a `<name>=<key>` pair, which leaves no room for
    -- the option's prefix; a header credential is prefix-joined, and a query
    -- credential is the raw key.
    | some (w, _, v, pair) =>
      pure (if pair != "" then cookieKeyed v
        else v == (if w == "headers" then "Bearer " ++ sentAs "K" "" else "K"))
  check put "prepareAuth: the credential is placed where this API puts it"
  let raw ← placed none (withAuth #[("prefix", .str "")] (← credOf "K"))
  check (raw == cred.map (fun (_, _, _, pair) => pair ++ sentAs "K" ""))
    "prepareAuth: a raw credential (empty prefix) goes in as is"
  check ((← placed (some "stale") (bearer (← credOf ""))) == left)
    "prepareAuth: an empty credential places none"
  check ((← placed (some "stale") (withAuth #[("active", .bool false)] (← credOf "K"))) == left)
    "prepareAuth: auth switched off places no credential"
  check ((← placed (some "stale") (bearer #[])) == left)
    "prepareAuth: a missing credential option places no credential"

  -- HTTP Basic joins the user with a password, which may be empty (RFC 7617):
  -- Lob documents its key as the user with a blank password.
  let blankName := "prepareAuth: HTTP Basic sends the user with a blank password"
  if !basic then IO.println s!"skip - {blankName}: this SDK's primary scheme is not HTTP Basic"
  else
    let outside := match cred with
      | some (w, _, _, pair) => w != "headers" || pair != ""
      | none => false
    if outside then
      IO.println s!"skip - {blankName}: this SDK's HTTP Basic credential travels outside a header of its own"
    else
      let auth := withAuth #[("prefix", .str "Basic")]
      let encoded (s : String) : Option String := some ("Basic " ++ SdkUtility.base64Encode s)
      let full ← placed none (auth (← credOf2 "K" "S"))
      let lone ← placed none (auth (← credOf "K"))
      let blank ← placed none (auth (← credOf2 "K" ""))
      let nouser ← placed (some "stale") (auth (← credOf2 "" "S"))
      check (cred.isSome && full == encoded "K:S" && lone == encoded "K:" && blank == encoded "K:"
          && nouser == some "stale") blankName

  let undeclared ← newMap #[("options", ← emptyMap)]
  let none1 ← authed (bearer (← credOf "K")) (some undeclared) #[("headers", ← emptyMap)]
  check (isNov (← gp (← bagOf none1 "headers") "authorization"))
    "prepareAuth: a config that declares no scheme places no credential"
  let none2 ← authed (bearer (← credOf "K")) (some undeclared)
    #[("headers", ← newMap #[("authorization", .str "mine")])]
  check ((← gpS (← bagOf none2 "headers") "authorization") == "mine")
    "prepareAuth: a config that declares no scheme leaves the request's own header"

  placedCases
  replacedCase

def patchInputCase : SIO Unit := do
  check (SdkUtility.opInputOf "patch" == "data" && SdkUtility.opInputOf "update" == "data"
      && SdkUtility.opInputOf "load" == "match")
    "opInputOf: a patch, like an update, takes the request data as its input"

def allowListCases : SIO Unit := do
  (do
    let point ← newMap #[("method", .str "GET"), ("parts", ← newList #[.str "a"])]
    let attempt (allowop : Value) : SIO Value := do
      let op ← newMap #[("name", .str "load"), ("points", ← newList #[point])]
      let options ← TestUtility.atPath (← newMap #[("allow", ← newMap #[("op", allowop)])])
      SdkUtility.makePoint (← newMap #[("op", op), ("options", options)])
    let refused ← attempt (← newList #[.str "reload", .str "unload"])
    let named ← attempt (← newList #[.str "list", .str "\n LOAD"])
    check ((← gpS refused "code") == "point_op_allow" && (← gpS named "method") == "GET")
      "makePoint: an allow list names whole operations, in any case"
    let numbered ← attempt (.num 5.0)
    let joined ← attempt (.str "load")
    check ((← gpS numbered "code") == "point_op_allow" && (← gpS joined "code") == "point_op_allow")
      "makePoint: an allow.op that is not a list allows nothing")

def headerQueryCases : SIO Unit := do
  (do
    let hdefs ← defs #[("idempotency_key", "Idempotency-Key"), ("page_size", "Page-Size")]
    let args ← newMap #[("header", hdefs)]
    let ctx ← argCtx #[("Idempotency-Key", .str "default"), ("user-agent", .str "sdk")]
      #[("args", args)] #[("idempotency_key", .str "k1")] #[("page_size", .str "3")]
    let h ← SdkUtility.prepareHeaders ctx
    check ((← gpS h "idempotency-key") == "k1" && isNov (← gp h "Idempotency-Key")
        && (← gpS h "page-size") == "3" && (← gpS h "user-agent") == "sdk")
      "prepareHeaders: a header argument replaces a default of the same name, in any case")

  (do
    let args ← newMap #[("header", ← defs #[("tags", "X-Tags"), ("none", "X-None")])]
    let listed ← newList #[.str "a", .num 1.0]
    let named ← newMap #[("a", .num 1.0), ("b", .null)]
    let sent (call : Array (String × Value)) : SIO Value := do
      let ctx ← argCtx #[("X-D", .num 7.0)] #[("args", args)] #[("tags", listed), ("none", .null)] #[]
      SdkUtility.sp ctx "ctrl" (← newMap #[("headers", ← newMap call)])
      SdkUtility.prepareHeaders ctx
    let mut wrong : Array String := #[]
    let given : Array (Value × String) := #[(.num 5.0, "5"), (.num 2.5, "2.5"), (.bool false, "false"),
      (listed, "a,1"), (named, "a,1")]
    for (val, text) in given do
      let h ← sent #[("X-A", val)]
      if (← gp h "X-A") != .str text || (← gp h "X-D") != .str "7" || (← gp h "x-tags") != .str "a,1"
          || !isNov (← gp h "x-none") then wrong := wrong.push text
    let h ← sent #[("Cookie", ← newList #[.str "a=1", .str "b=2"]), ("x-d", .null)]
    check (wrong.isEmpty && (← gpS h "Cookie") == "a=1; b=2" && isNov (← gp h "X-D"))
      s!"prepareHeaders: a header goes out as text, whatever the call gives ({wrong})")

  (do
    let theme ← newList #[.str "dark", .str "x y"]
    let prefs ← newMap #[("lang", .str "en gb"), ("size", .str "2")]
    let ctx ← argCtx #[] #[("args", ← cookieArgs)] #[("session_id", .str "a b;c,d")]
      #[("theme", theme), ("prefs", prefs)]
    let h ← SdkUtility.prepareHeaders ctx
    check ((← gpS h "cookie") == "SESSIONID=a%20b%3Bc%2Cd; theme=dark; theme=x%20y; lang=en%20gb; size=2")
      "prepareHeaders: a cookie argument is form serialized and percent-encoded, one cookie per pair")

  (do
    let ctx ← argCtx #[("Cookie", .str "SESSIONID=old; session=a=b&theme=old ;lang=en"), ("user-agent", .str "sdk")]
      #[("args", ← cookieArgs)] #[("session_id", .str "s1")] #[("theme", .str "dark")]
    let h ← SdkUtility.prepareHeaders ctx
    check ((← gpS h "cookie") == "session=a=b&theme=old; lang=en; SESSIONID=s1; theme=dark"
        && isNov (← gp h "Cookie") && (← gpS h "user-agent") == "sdk")
      "prepareHeaders: a same-named cookie is replaced, every other kept whole")

  (do
    let prefs ← newMap #[("x y", .str "new")]
    let ctx ← argCtx #[("Cookie", .str "x%20y=old; theme=dark")] #[("args", ← cookieArgs)]
      #[("session_id", .str "s1")] #[("prefs", prefs)]
    let h ← SdkUtility.prepareHeaders ctx
    check ((← gpS h "cookie") == "theme=dark; SESSIONID=s1; x%20y=new")
      "prepareHeaders: a map cookie argument replaces a default under its encoded key")

  (do
    let ctx ← argCtx #[("Cookie", .str "lang=en")] #[("args", ← cookieArgs)]
      #[("session_id", .null)] #[]
    let h ← SdkUtility.prepareHeaders ctx
    check ((← gpS h "Cookie") == "lang=en" && isNov (← gp h "cookie"))
      "prepareHeaders: an absent or null cookie argument leaves the headers alone")

  (do
    let media ← newMap #[("kind", .str "json"), ("media", .str "application/vnd.api+json")]
    let ctx ← argCtx #[("content-type", .str "application/json")]
      #[("response", media), ("body", media)] #[] #[]
    let h ← SdkUtility.prepareHeaders ctx
    check ((← gpS h "accept") == "application/vnd.api+json"
        && (← gpS h "content-type") == "application/vnd.api+json")
      "prepareHeaders: the declared media is asked for and replaces the JSON default"
    let ctx2 ← argCtx #[("Accept", .str "text/plain"), ("content-type", .str "text/plain")]
      #[("response", media), ("body", media)] #[] #[]
    let h2 ← SdkUtility.prepareHeaders ctx2
    check ((← gpS h2 "Accept") == "text/plain" && isNov (← gp h2 "accept")
        && (← gpS h2 "content-type") == "text/plain")
      "prepareHeaders: a caller's accept and content-type win")

  (do
    let ctx ← argCtx #[] #[("params", ← newList #[.str "id"]), ("args", ← queryArgs)]
      #[("id", .str "i1"), ("x_trace", .str "t1"), ("session_id", .str "s1"), ("q", .str "x"),
        ("$action", .str "a"), ("page_size", .str "3"), ("lang", .str "en"), ("trace", .str "t1")] #[]
    let q ← SdkUtility.prepareQuery ctx
    check ((← keysof q) == #["lang", "pageSize", "q", "trace"] && (← gpS q "pageSize") == "3"
        && (← gpS q "lang") == "en" && (← gpS q "trace") == "t1" && (← gpS q "q") == "x")
      "prepareQuery: path, header and cookie arguments stay out, a query argument goes under its orig")

  (do
    let ctx ← argCtx #[] #[("args", ← queryArgs)] #[] #[("page_size", .str "3"), ("lang", .str "en")]
    let q ← SdkUtility.prepareQuery ctx
    check ((← keysof q) == #["lang", "pageSize"] && (← gpS q "pageSize") == "3")
      "prepareQuery: a query argument is taken from the data")

  (do
    let tr ← newMap #[("req", .str "`reqdata`")]
    let ctx ← argCtx #[] #[("args", ← queryArgs), ("transform", tr)] #[]
      #[("x_trace", .str "t1"), ("session_id", .str "s1"), ("page_size", .str "2"),
        ("title", .str "T"), ("$action", .str "a")]
    let b ← SdkUtility.transformRequest ctx
    check ((← keysof b) == #["title"] && (← gpS b "title") == "T")
      "transformRequest: a routed argument is left out of the body")

def bodyCases : SIO Unit := do
  (do
    let body ← newMap #[("kind", .str "raw"), ("media", .str "text/plain")]
    let ctx ← argCtx #[] #[("body", body)] #[] #[("$body", .str "hello")]
    SdkUtility.sp ctx "opname" (.str "create")
    let b ← SdkUtility.prepareBody ctx
    check (b == .str "hello") "prepareBody: a raw request body is sent as given")

  (do
    let raw ← newMap #[("body", ← newMap #[("kind", .str "raw"), ("media", .str "text/plain")])]
    let json ← newMap #[("body", ← newMap #[("kind", .str "json"), ("media", .str "application/json")])]
    check ((← SdkUtility.bodyText raw (.str "hello")) == some "hello")
      "bodyText: a raw point's string body is sent as given"
    check ((← SdkUtility.bodyText json (.str "hello")) == some "\"hello\"")
      "bodyText: a JSON point's string body is sent as JSON"
    let node ← newMap #[("a", .str "x  y"), ("n", ← newMap #[("b", ← newList #[.num 1.0, .bool true])])]
    check ((← SdkUtility.bodyText json node) == some "{\"a\":\"x  y\",\"n\":{\"b\":[1,true]}}")
      "bodyText: a nested map is JSON with no white space outside its strings"
    let list ← newList #[.str "x  y", ← newMap #[("c", .null)]]
    check ((← SdkUtility.bodyText json list) == some "[\"x  y\",{\"c\":null}]")
      "bodyText: a list is JSON with no white space outside its strings"
    let gaps ← newMap #[("a", .noval), ("b", .null), ("c", ← newList #[.noval])]
    check ((← SdkUtility.bodyText json gaps) == some "{\"b\":null,\"c\":[null]}")
      "bodyText: a name without a value is left out, and such an item of a list is a null"
    check ((← SdkUtility.bodyText json (.str "x  y")) == some "\"x  y\""
        && (← SdkUtility.bodyText json .noval) == none)
      "bodyText: a string keeps its two spaces, and no body is none")

  (do
    check (SdkJson.jsonValid "[{\"id\":\"x01\",\"n\":-1.5e3,\"ok\":true,\"no\":null}]"
        && SdkJson.jsonValid " {} " && !(SdkJson.jsonValid "{\"id\": \"x01\", \"title\": ")
        && !(SdkJson.jsonValid "not json at all") && !(SdkJson.jsonValid "[1, 2] x")
        && !(SdkJson.jsonValid "{\"a\" 1}") && !(SdkJson.jsonValid "nul"))
      "jsonValid: one whole JSON value, nothing truncated, misspelt or trailing")

  (do
    let doc := "\uFEFF {\"id\": \"x01\"}"
    let typed ← newMap #[("content-type", .str "application/json")]
    let ids := #[← gpS (← SdkJson.jsonRead doc) "id", ← gpS (← SdkRuntime.readBody typed doc) "id",
      ← gpS (← SdkRuntime.readBody (← emptyMap) doc) "id"]
    check (ids == #["x01", "x01", "x01"] && SdkJson.jsonValid doc && !(SdkRuntime.bodyUnreadable doc))
      s!"readBody: one byte-order mark before a JSON value is no part of it ({ids})"
    check (!(SdkJson.jsonValid ("\uFEFF" ++ doc)) && SdkRuntime.bodyUnreadable ("\uFEFF" ++ doc))
      "jsonValid: a second byte-order mark is no JSON")

  (do
    let bare ← newMap #[("method", .str "GET")]
    let sent ← SdkRuntime.sentHeaders bare
    let own ← newMap #[("headers", ← newMap #[("User-Agent", .str "Probe/1.0")])]
    let mine ← SdkRuntime.sentHeaders own
    check (SdkRuntime.defaultUserAgent == "Mozilla/5.0 (compatible; ProjectNameSDK/1.0)"
        && sent == #[("user-agent", SdkRuntime.defaultUserAgent)]
        && (← gpS (← gp bare "headers") "user-agent") == SdkRuntime.defaultUserAgent
        && mine == #[("User-Agent", "Probe/1.0")]
        && isNov (← gp (← gp own "headers") "user-agent"))
      "sentHeaders: the default agent, recorded, unless the request names one"
    let typed ← newMap #[("X-A", .bool true), ("X-B", .num 2.5), ("X-C", ← newList #[.str "a", .num 1.0]),
      ("X-D", .null)]
    let pairs ← SdkRuntime.headerPairs typed
    check (pairs == #[("X-A", "true"), ("X-B", "2.5"), ("X-C", "a,1")])
      s!"headerPairs: a header that is no text goes out as one ({pairs})")

  (do
    check (SdkRuntime.bodyUnreadable "<p>challenge</p>" && SdkRuntime.bodyUnreadable "{\"a\": "
        && !(SdkRuntime.bodyUnreadable " \n ") && !(SdkRuntime.bodyUnreadable "")
        && !(SdkRuntime.bodyUnreadable "[{\"id\": 1}]"))
      "bodyUnreadable: a body that is neither blank nor one JSON value")

  (do
    let (c1, m1) ← unreadableErr 200.0 (some "application/json") "{\"a\": "
    check (c1 == "response_json_invalid" && has m1 ("body is not valid JSON (HTTP 200, " ++
        "content-type application/json, user-agent Probe/1.0, body: {\"a\":)"))
      "resultBody: a body labelled as JSON that does not parse"
    let (c2, m2) ← unreadableErr 200.0 none "not json"
    check (c2 == "response_json_invalid" && has m2 "content-type none")
      "resultBody: an unlabelled body that is not JSON"
    let (c3, m3) ← unreadableErr 200.0 (some "text/html") ("<p>\n  challenge </p>" ++ "".pushn 'x' 300)
    check (c3 == "response_content_type" && has m3 "expected JSON, got text/html"
        && has m3 "body: <p> challenge </p>xxx" && m3.endsWith "...)")
      "resultBody: a body labelled as something else, its preview bounded"
    let (c4, m4) ← unreadableErr 503.0 (some "text/html") "<p>down</p>"
    check (c4 == "request_status" && has m4 ("request: 503: ERR (HTTP 503, content-type " ++
        "text/html, user-agent Probe/1.0, body: <p>down</p>)"))
      "resultBody: an HTTP failure keeps its error, the body described")

/-- The fetch definition's headers for a request that carries the call's own,
    or else the client's. -/
def fetchedHeaders (ctx : Value) (method : String) (body : Value)
    (call : Option (Array (String × Value))) : SIO (Array (String × String)) := do
  let given := call.getD #[("content-type", .str "application/json")]
  if call.isSome then SdkUtility.sp ctx "ctrl" (← newMap #[("headers", ← newMap given)])
  let spec ← newMap #[("method", .str method), ("headers", ← newMap given)]
  if !(isNov body) then SdkUtility.sp spec "body" body
  SdkUtility.sp ctx "spec" spec
  let headers ← gp (← SdkUtility.makeFetchDef ctx) "headers"
  (← keysof headers).mapM fun k => do pure (k, ← gpS headers k)

/-- What the generated config holds for an update whose definition declares no
    body: its path parameter, the body it sends, and the headers. -/
def undeclared (given : Array (String × Value)) (call : Option (Array (String × Value))) :
    SIO (String × Option String × Array (String × String)) := do
  let args ← newMap #[("params", ← defs #[("id", "id")]), ("header", ← defs #[("trace", "X-Trace")]),
    ("query", ← defs #[("full", "full")]), ("path", ← newList #[← newMap #[("name", .str "id")]])]
  let ctx ← argCtx #[] #[("method", .str "PUT"),
    ("parts", ← newList #[.str "thing", .str "{id}", .str "seen"]), ("params", ← newList #[.str "id"]),
    ("args", args), ("transform", ← newMap #[("req", .str "`reqdata`"), ("res", .str "`body`")]),
    ("body", ← newMap #[("kind", .str "none")])] #[] given
  SdkUtility.sp ctx "opname" (.str "update")
  let body ← SdkUtility.prepareBody ctx
  let filled ← gpS (← SdkUtility.prepareParams ctx) "id"
  let text ← if isNov body then pure none else SdkUtility.bodyText (← gp ctx "point") body
  pure (filled, text, ← fetchedHeaders ctx "PUT" body call)

def contentTypeCases : SIO Unit := do
  let ownType : Array (String × Value) := #[("Content-Type", .str "text/plain")]
  let clientType := #[("content-type", "application/json")]
  let bare ← undeclared #[("id", .str "t1"), ("trace", .str "a1"), ("full", .bool true)] none
  check (bare == ("t1", none, #[]))
    s!"prepareBody: an operation that declares no body sends its arguments without one ({bare})"
  let typed ← undeclared #[("id", .str "t1")] (some ownType)
  check (typed == ("t1", none, #[("Content-Type", "text/plain")]))
    s!"prepareBody: without a body, a content type the call passes itself goes out ({typed})"
  let noted ← undeclared #[("id", .str "t1"), ("trace", .str "a1"), ("note", .str "n")] none
  check (noted == ("t1", some "{\"note\":\"n\"}", clientType))
    s!"prepareBody: a name beyond the arguments goes out as a body the operation does not declare ({noted})"

  let sent (method : String) (body : Value) (call : Option (Array (String × Value))) :
      SIO (Array (String × String)) := do
    fetchedHeaders (← argCtx #[] #[] #[] #[]) method body call
  for method in ["POST", "PUT", "PATCH", "DELETE"] do
    let gone ← sent method .noval none
    check gone.isEmpty s!"makeFetchDef: a {method} without a body states no content type ({gone})"
    let kept ← sent method .noval (some ownType)
    check (kept == #[("Content-Type", "text/plain")])
      s!"makeFetchDef: a {method} without a body keeps the content type its call passes ({kept})"
    let given ← sent method (← newMap #[("x", .num 1.0)]) none
    check (given == clientType) s!"makeFetchDef: a {method} with a body keeps the client's content type ({given})"
  for method in ["GET", "HEAD"] do
    let read ← sent method .noval none
    check (read == clientType)
      s!"makeFetchDef: a {method} without a body keeps the client's content type ({read})"

/-- What makeUrl answers for a path beside these parameters: the URL or the
    refusal's code, unless what the entity matched holds the credential. -/
def urlAsked (base pfx path : String) (query : Array (String × Value)) : SIO String := do
  let spec ← newMap #[("base", .str base), ("prefix", .str pfx), ("path", .str path),
    ("params", ← newMap #[("id", .str "u1"), ("author_id", .str "a1")]), ("query", ← newMap query),
    ("authquery", ← newList #[.str "api_key"])]
  let ctx ← newMap #[("spec", spec), ("result", ← emptyMap)]
  let (url, refused) ← SdkUtility.makeUrl ctx
  if let some e := refused then return ← gpS e "code"
  let matched ← gp (← gp (← gp ctx "result") "resmatch") "api_key"
  pure (if isNov matched then SdkUtility.vs url else "matched the credential")

def pathQueryCases : SIO Unit := do
  let size : Array (String × Value) := #[("size", .str "5")]
  let cases : Array (String × Array (String × Value) × String) :=
    #[("/x?page=2", #[], "/x?page=2"), ("/x?page=2", size, "/x?page=2&size=5"),
      ("/x?page=2&", size, "/x?page=2&size=5"),
      ("/x?page=2", #[("api_key", .str "KEY01")], "/x?page=2&api_key=KEY01"),
      ("/x?page=2#top", size, "/x?page=2&size=5#top"), ("/x#top", size, "/x?size=5#top"),
      ("/x?", size, "/x?size=5"), ("/x/?next=https://a/b", #[], "/x/?next=https://a/b"),
      ("/x/{id}?user={id}", #[], "/x/u1?user=u1"), ("?page=2", #[], "/?page=2"),
      ("", size, "/?size=5")]
  let mut wrong : Array String := #[]
  for (path, query, want) in cases do
    let got ← urlAsked "http://h" "" path query
    if got != "http://h" ++ want then wrong := wrong.push (path ++ ": " ++ got)
  let prefixed ← urlAsked "http://h" "/v1/" "/x/?page=2" #[]
  let based ← urlAsked "https://api.test/v1" "" "?page=2" #[]
  check (wrong.isEmpty && prefixed == "http://h/v1/x/?page=2" && based == "https://api.test/v1?page=2")
    s!"makeUrl: parameters follow the query a path holds, and its fragment ends the URL ({wrong}, {prefixed}, {based})"
  let twice ← urlAsked "http://h" "" "/authors/{author_id}/books/{author_id}" #[]
  check (twice == "http://h/authors/a1/books/a1")
    s!"makeUrl: a parameter is filled at every place the route names it ({twice})"
  let refused := #[← urlAsked "http://h" "" "/x?user={name}" #[], ← urlAsked "http://h" "" "/x#{name}" #[]]
  check (refused == #["url_param_missing", "url_param_missing"])
    s!"makeUrl: a query or a fragment with no value for its parameter is refused ({refused})"

def makeUrlCases : SIO Unit := do
  (do
    let urlFor (base path : String) : SIO (Value × Option Value) := do
      let spec ← newMap #[("base", .str base), ("path", .str path), ("params", ← emptyMap)]
      SdkUtility.makeUrl (← newMap #[("spec", spec)])
    let (_, e1) ← urlFor "http://h" "planet/{planet_id}/moon/{id}"
    let (code, msg) ← match e1 with
      | some e => pure (← gpS e "code", ← gpS e "message")
      | none => pure ("", "")
    check (code == "url_param_missing" && msg == "URL path has no value for {planet_id}, {id}.")
      "makeUrl: an unfilled route is refused"
    let mut kept := true
    for base in ["https://api.example.test/bot{token}", "http://{{base_url}}", "http://{test-base_url}/"] do
      if (← urlFor base "planet").2.isSome then kept := false
    let (_, e2) ← urlFor "http://{{base_url}}" "planet/{id}"
    let m2 ← match e2 with | some e => gpS e "message" | none => pure ""
    check (kept && m2 == "URL path has no value for {id}.")
      "makeUrl: a placeholder in the base is a server variable")

def listedPathCases : SIO Unit := do
  let filled (path : String) (val : Value) : SIO String := do
    let spec ← newMap #[("base", .str "http://h"), ("path", .str path), ("params", ← newMap #[("id", val)])]
    let (url, refused) ← SdkUtility.makeUrl (← newMap #[("spec", spec), ("result", ← emptyMap)])
    match refused with
    | some e => gpS e "code"
    | none => pure (SdkUtility.vs url)
  let given : Array (Value × String) := #[
    (← newList #[.str "a", .str "b c"], "http://h/x/a,b%20c"),
    (← newList #[.num 1.0, .null, .bool true], "http://h/x/1,true"),
    (← newMap #[("r", .num 1.0), ("g", .bool true), ("n", .null)], "http://h/x/g,true,r,1"),
    (.str "a,b", "http://h/x/a%2Cb"), (← newList #[], "url_param_missing"),
    (← emptyMap, "url_param_missing"), (← newList #[.null], "url_param_missing"),
    (← newList #[.str ".."], "url_param_invalid")]
  let mut wrong : Array String := #[]
  for (val, want) in given do
    let got ← filled "/x/{id}" val
    if got != want then wrong := wrong.push (want ++ ": " ++ got)
  check wrong.isEmpty
    s!"makeUrl: a list or a map goes out in the simple style, and an empty one fills nothing ({wrong})"
  for id in [".", ".."] do
    let got ← #["/graphql", "/x?q={id}", "/x/{id}"].mapM fun path => filled path (.str id)
    check (got == #["http://h/graphql", "http://h/x?q=" ++ id, "url_param_invalid"])
      s!"makeUrl: a whole . or .. is refused only where the route holds the parameter ({got})"

  let query ← newMap #[("m", ← newMap #[("a", .num 1.0), ("b", .null)]),
    ("q", ← newList #[.str "a", .null, .str "b"]), ("z", .null)]
  let spec ← newMap #[("base", .str "http://h"), ("path", .str "/x"), ("query", query)]
  let (url, _) ← SdkUtility.makeUrl (← newMap #[("spec", spec), ("result", ← emptyMap)])
  check (SdkUtility.vs url == "http://h/x?a=1&b=&q=a&q=&q=b")
    s!"makeUrl: a null in a query's list or map goes out empty, and a null alone is not sent ({SdkUtility.vs url})"

/-- The URL of a request that sends a value in its path and as the query's `q`,
    or the refusal's code. -/
def askedWith (val point : Value) : SIO String := do
  let spec ← newMap #[("base", .str "http://h"), ("path", .str "/x/{id}"),
    ("params", ← newMap #[("id", val)]), ("query", ← newMap #[("q", val)])]
  let (url, refused) ← SdkUtility.makeUrl
    (← newMap #[("spec", spec), ("point", point), ("result", ← emptyMap)])
  match refused with
  | some e => gpS e "code"
  | none => pure (SdkUtility.vs url)

/-- The query alone, where the point declares `q` so. -/
def askedQuery (val : Value) (style : String) (explode : Value) : SIO String := do
  let own ← newMap #[("name", .str "q"), ("orig", .str "q"), ("style", .str style), ("explode", explode)]
  let point ← newMap #[("args", ← newMap #[("query", ← newList #[own])])]
  pure ("?".intercalate (((← askedWith val point).splitOn "?").drop 1))

/-- A list or a map under deepObject, and the pairs that a query sends for it. -/
def bracketCases : SIO Unit := do
  let escaped (pair : String) : SIO String := do
    let sides := pair.splitOn "="
    pure ((← SdkUtility.escurlS (sides.headD "")) ++ "=" ++ (← SdkUtility.escurlS (sides.getD 1 "")))
  let rows : Array (String × List String) := #[
    ("'x y'", ["q=x y"]), ("{'b':1,'c d':'x y'}", ["q[b]=1", "q[c d]=x y"]),
    ("{'b':{'d':{'e':true},'c':2}}", ["q[b][d][e]=true", "q[b][c]=2"]),
    ("['x y',2,false]", ["q[]=x y", "q[]=2", "q[]=false"]),
    ("[{'b':'p','c':2},{'b':'r'}]", ["q[0][b]=p", "q[0][c]=2", "q[1][b]=r"]),
    ("[1,{'b':2},'c']", ["q[0]=1", "q[1][b]=2", "q[2]=c"]),
    ("[[1,2],[3]]", ["q[0][]=1", "q[0][]=2", "q[1][]=3"]),
    ("{'b':[1,'x y']}", ["q[b]=1,x y"]), ("{'b':{'c':[1,2]}}", ["q[b][c][]=1", "q[b][c][]=2"]),
    ("{'b':[{'c':1,'d':[2,3]},4]}", ["q[b][0][c]=1", "q[b][0][d][]=2", "q[b][0][d][]=3", "q[b][1]=4"]),
    ("{'b':[[1],2]}", ["q[b][0][]=1", "q[b][1]=2"]),
    ("[null,1]", ["q[]=1"]), ("[null,{'b':1,'c':null}]", ["q[1][b]=1"]),
    ("{'b':null,'c':{'d':null},'e':[null]}", ["q[b]="]),
    ("{}", []), ("[]", []), ("{'b':{},'c':[],'d':[{}]}", []),
    ("{'b':'','c':['']}", ["q[b]=", "q[c]="]),
    ("{'b':2.50,'c':[{'d':9007199254740993}]}", ["q[b]=2.5", "q[c][0][d]=9007199254740992"])]
  for (text, pairs) in rows do
    let val ← SdkJson.jsonRead (text.replace "'" "\"")
    let want := "&".intercalate (← pairs.mapM escaped)
    for explode in #[Value.noval, .bool false] do
      let got ← askedQuery val "deepObject" explode
      check (got == want) s!"makeUrl: under deepObject a list or a map goes out in brackets ({text}: {got})"

def nestedCases : SIO Unit := do
  let one := "{\"t\":\"a\\\"b, c\",\"n\":null,\"d\":[1,2.5]}"
  let given : Array (String × Array String × Array String) := #[
    ("{\"a\":{\"b\":1}}", #["a", "{\"b\":1}"], #["a"]), ("[{\"a\":1},2]", #["{\"a\":1}", "2"], #["q", "q"]),
    ("[[1,2],[3]]", #["[1,2]", "[3]"], #["q", "q"]), ("{\"a\":[1,2]}", #["a", "[1,2]"], #["a"]),
    ("[[],{}]", #["[]", "{}"], #["q", "q"]), ("[" ++ one ++ "]", #[one], #["q"])]
  for (text, items, names) in given do
    let val ← SdkJson.jsonRead text
    let path := (← items.mapM SdkUtility.escurlS).toList
    -- The names of a map stand beside its values.
    let pairs := (names.toList.zip (path.drop (items.size - names.size))).map fun (name, part) => name ++ "=" ++ part
    let url ← askedWith val .noval
    check (url == "http://h/x/" ++ ",".intercalate path ++ "?" ++ "&".intercalate pairs)
      s!"makeUrl: a list or a map inside another goes out as its JSON text ({url})"
    let ctx ← argCtx #[] #[("args", ← newMap #[("cookie", ← defs #[("q", "q")])])] #[("q", val)] #[]
    SdkUtility.sp ctx "ctrl" (← newMap #[("headers", ← newMap #[("x-a", val)])])
    let h ← SdkUtility.prepareHeaders ctx
    check ((← gpS h "x-a") == ",".intercalate items.toList && (← gpS h "cookie") == "; ".intercalate pairs)
      s!"prepareHeaders: and so in a header and a cookie ({← gpS h "x-a"}, {← gpS h "cookie"})"

  let (one, two) := ("%7B%22b%22%3A1%7D", "%5B1%2C2%5D")
  let names ← SdkJson.jsonRead "{\"a\":{\"b\":1},\"c\":[1,2]}"
  let items ← SdkJson.jsonRead "[{\"b\":1},[1,2],3]"
  let styled : Array (Value × String × Value × String) := #[
    (names, "form", .null, "a=" ++ one ++ "&c=" ++ two),
    (names, "form", .bool false, "q=a," ++ one ++ ",c," ++ two),
    (items, "form", .bool false, "q=" ++ one ++ "," ++ two ++ ",3"),
    (items, "spaceDelimited", .bool false, "q=" ++ one ++ "%20" ++ two ++ "%203"),
    (items, "pipeDelimited", .bool false, "q=" ++ one ++ "%7C" ++ two ++ "%7C3"),
    (items, "tabDelimited", .bool false, "q=" ++ one ++ "%09" ++ two ++ "%093")]
  for (val, style, explode, want) in styled do
    let got ← askedQuery val style explode
    check (got == want) s!"makeUrl: and so under each style of a query ({style}: {got})"

  let deep (text : String) : SIO String := do
    askedQuery (← SdkJson.jsonRead ("{\"a\":" ++ text ++ ",\"z\":1}")) "deepObject" .noval
  let held : Array (String × String) := #[("[500,1000]", "500,1000"), ("[\"Brand\",\"a, b\"]", "Brand,a, b"),
    ("[1,null,true]", "1,true"), ("null", "")]
  for (text, want) in held do
    let got ← deep text
    check (got == "q%5Ba%5D=" ++ (← SdkUtility.escurlS want) ++ "&q%5Bz%5D=1")
      s!"makeUrl: under deepObject a list of plain values in a map is its items ({text}: {got})"
  let bare := #[← deep "[]", ← deep "[null]"]
  check (bare == #["q%5Bz%5D=1", "q%5Bz%5D=1"])
    s!"makeUrl: under deepObject a list with no item sends nothing ({bare})"
  bracketCases

  -- It would never end in the JSON writer.
  let ring ← newList #[.num 1.0]
  let _ ← setprop ring (.num 1.0) ring
  let url ← askedWith ring .noval
  let deep ← askedQuery (← newMap #[("a", ring)]) "deepObject" .noval
  check (url.startsWith "http://h/x/1," && deep.startsWith "q%5Ba%5D=")
    s!"makeUrl: a list that holds itself still goes out ({url}, {deep})"

/-- What a transform of a response reads of an answer, and the answer's body. -/
def readAs (form : Value) : SIO (Value × Value) := do
  let body ← SdkJson.jsonRead "{\"items\": {\"id\": \"item0\", \"list\": [{\"n\": 1.5}], \"none\": null}}"
  let ctx ← newMap #[("point", ← newMap #[("transform", ← newMap #[("res", form)])]),
                     ("result", ← newMap #[("ok", .bool true), ("body", body)])]
  pure (← SdkUtility.transformResponse ctx, body)

def onePathCases : SIO Unit := do
  let (record, body) ← readAs (.str "`body.items`")
  check (record == (← gp body "items"))
    "transformResponse: one path reads the answer's own value"
  let shape ← newMap #[("name", .str "`body.items.id`")]
  let forms : Array (Value × String) := #[
    (.str "`body.items.list.0.n`", "1.5"), (.str "`body.items.id`", "\"item0\""),
    (.str "`body.nope`", ""), (.str "`body.items.none`", ""), (shape, "{\"name\":\"item0\"}")]
  for (form, want) in forms do
    let (got, _) ← readAs form
    let text ← if isNullish got then pure "" else jsonEncode got
    check (text == want) s!"transformResponse: {← jsonEncode form} reads {want} ({text})"

  let given ← SdkJson.jsonRead "{\"name\": \"n\", \"list\": [{\"n\": 1.5}], \"none\": null}"
  let before ← jsonEncode given
  let ctx ← newMap #[("reqdata", given),
    ("point", ← newMap #[("transform", ← newMap #[("req", .str "`reqdata`")])])]
  let sent ← SdkUtility.transformRequest ctx
  check ((← jsonEncode sent) == before) s!"transformRequest: one path sends the data ({← jsonEncode sent})"
  SdkUtility.sp sent "name" (.str "hook")
  for item in (← listItemsOf (← gp sent "list")) do SdkUtility.sp item "n" (.str "hook")
  check ((← jsonEncode given) == before)
    s!"transformRequest: a body written into leaves the data of the call ({← jsonEncode given})"

def resolveOptionsCases : SIO Unit := do
  (do
    let config ← newMap #[("main", ← newMap #[("name", .str "Demo")]),
      ("options", ← TestUtility.filled (← TestUtility.atPath (← TestUtility.nested #[
        ("base", .str "https://{tenant}.example.com/{version}"),
        ("server.variable", ← newMap #[("tenant", .str ""), ("version", .str "v1")])])))]
    let baseOf (r : SdkUtility.Resolved) : SIO String := do
      pure (SdkUtility.vs (← SdkOption.readIn r.opts "base"))
    let test ← SdkUtility.resolveOptions config (← emptyMap) "test"
    check ((← baseOf test) == "https://test-tenant.example.com/v1")
      "resolveOptions: test mode fills a server variable with no value"
    let given ← SdkUtility.resolveOptions config
      (← TestUtility.atPath (← TestUtility.nested #[("server.variable.tenant", .str "acme")]))
    check ((← baseOf given) == "https://acme.example.com/v1")
      "resolveOptions: the caller's value and the default fill the URL"
    let refused ← thrownBy (do let _ ← SdkUtility.resolveOptions config (← emptyMap))
    check (has refused "the server variable 'tenant' is required")
      "resolveOptions: a live client refuses a server variable with no value")

def main : IO UInt32 := do
  let sctx ← mkCtx
  let go : SIO Unit := do
    allowListCases
    allowEdgeCases
    allowKeyCases
    actionPointCases
    selectionCases
    paramsQueryCases
    matchBodyCases
    headerQueryCases
    fieldArgCase
    bodyCases
    contentTypeCases
    makeUrlCases
    listedPathCases
    nestedCases
    onePathCases
    pathQueryCases
    prepareAuthCases
    resolveOptionsCases
    patchInputCase

  go.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"pipeline: PASS {p}  FAIL {f}"
  if f > 0 then return 1 else return 0
