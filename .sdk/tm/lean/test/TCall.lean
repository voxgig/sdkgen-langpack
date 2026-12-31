/- ProjectName SDK call test: whole calls, on a config and over a transport of
   this suite's own, so every SDK runs every case. -/

import VoxgigStruct
import SdkUtility
import SdkFeature
import SdkFeatures
import SdkRuntime
import TestUtility

open VoxgigStruct

initialize npass : IO.Ref Nat ← IO.mkRef 0
initialize nfail : IO.Ref Nat ← IO.mkRef 0

def check (cond : Bool) (msg : String) : SIO Unit := do
  (if cond then npass else nfail).modify (· + 1)
  IO.println s!"{if cond then "ok   -" else "FAIL -"} {msg}"

/-- A request as its transport was handed it: method and URL, and the body. -/
abbrev Sent := String × String

/-- A client whose config holds one entity with one operation, its point given
    as JSON, and this SDK's features, over the transport given. -/
def clientOver (base : SdkFeature.Fetcher) (action point : String)
    (options : Array (String × Value)) : SIO Value := do
  let config ← SdkJson.jsonRead <|
    "{\"main\": {\"name\": \"Call\"}, \"options\": {\"base\": \"http://api.test\"}, " ++
    "\"entity\": {\"zzmoon\": {\"name\": \"zzmoon\", \"op\": {\"" ++ action ++ "\": {\"name\": \"" ++
    action ++ "\", \"points\": [" ++ point ++ "]}}}}}"
  SdkUtility.sp config "feature" (← SdkUtility.gp (← SdkJson.jsonRead SdkConfig.configJson) "feature")
  TestUtility.mkClientWith (← TestUtility.nested options) (← jsonEncode config) base

def emptyList200 : SIO (Value × Option Value) := do
  pure (← newMap #[("status", .num 200.0), ("statusText", .str "OK"),
    ("body", ← emptyList), ("headers", ← emptyMap)], none)

/-- That client, and each request its transport was handed. Every one is
    answered with an empty list. -/
def calls (action point : String) (options : Array (String × Value) := #[]) :
    SIO (Value × IO.Ref (Array Sent)) := do
  let sent ← IO.mkRef #[]
  let client ← clientOver (action := action) (point := point) (options := options)
    fun _ url fetchdef => do
      let body ← match (← SdkUtility.gp fetchdef "body") with
        | .noval => pure ""
        | b => jsonify b (← newMap #[("indent", .num 0.0)])
      sent.modify (·.push ((← SdkUtility.gpS fetchdef "method") ++ " " ++ url, body))
      emptyList200
  pure (client, sent)

def moonPoint : String :=
  "{\"method\": \"GET\", \"orig\": \"/moon\", \"parts\": [\"moon\"], \"args\": {}}"

/-- An update whose route names the planet and the moon, with the names its
    config keeps out of the body, and the request transform given. -/
def updatePoint (path req : String) : String :=
  "{\"method\": \"PUT\", \"orig\": \"/planet/{planetId}/moon/{moonId}\", " ++
  "\"parts\": [\"planet\", \"{planet_id}\", \"moon\", \"{id}\"], \"params\": [\"planet_id\", \"id\"], " ++
  "\"args\": {\"params\": [{\"name\": \"planet_id\", \"orig\": \"planetId\"}, " ++
  "{\"name\": \"id\", \"orig\": \"moonId\"}]" ++ path ++ "}, " ++
  "\"transform\": {\"req\": " ++ req ++ ", \"res\": \"`body`\"}}"

def pathArgumentCases : SIO Unit := do
  let routed := ", \"path\": [{\"name\": \"planet_id\"}, {\"name\": \"id\"}, {\"name\": \"moon_id\"}]"
  let whole := "{\"planet_id\":\"p1\",\"id\":\"m1\",\"moon_id\":\"m1\",\"title\":\"T\"}"
  let line := "PUT http://api.test/planet/p1/moon/m1"
  let update (path req : String) : SIO (Array Sent × String) := do
    let (client, sent) ← calls "update" (updatePoint path req)
    let given ← newMap #[("planet_id", .str "p1"), ("id", .str "m1"), ("moon_id", .str "m1"),
                         ("title", .str "T")]
    let _ ← SdkRuntime.opUpdate client "zzmoon" (← emptyMap) given (← emptyMap)
    pure (← sent.get, ← jsonify given (← newMap #[("indent", .num 0.0)]))
  let (named, left) ← update routed "\"`reqdata`\""
  check (named == #[(line, "{\"title\":\"T\"}")] && left == whole)
    s!"what the config names as a path argument goes in the URL alone ({named})"
  let (wrapped, _) ← update routed "{\"moon\": \"`reqdata`\"}"
  check (wrapped == #[(line, "{\"moon\":{\"title\":\"T\"}}")])
    s!"a transform that wraps the record wraps it without them ({wrapped})"
  let (unnamed, _) ← update "" "\"`reqdata`\""
  check (unnamed == #[(line, whole)]) s!"a config that names none leaves the record whole ({unnamed})"

/-- Whether a request went to an endpoint. -/
def reached (line : String) (point : Value) : SIO Bool := do
  let route := "http://api.test" ++ (← SdkUtility.gpS point "orig")
  let want := ((← SdkUtility.gpS point "method") ++ " " ++ route).splitOn "/"
  let got := ((line.splitOn "?").headD "").splitOn "/"
  pure (want.length == got.length &&
    (want.zip got).all fun (w, g) => (w.splitOn "{").length > 1 || w == g)

/-- An endpoint of this SDK's own config names in `select.unless` what a call
    gives for another one. -/
def outdoneCases : SIO Unit := do
  let asked ← TestUtility.endpoints #["list", "load", "create", "update", "patch", "remove"]
  let mut pairs : Array (TestUtility.Call × Value × Array String) := #[]
  for (call, point) in asked do
    for names in (← listItemsOf (← SdkUtility.gp (← SdkUtility.gp point "select") "unless")) do
      pairs := pairs.push (call, point, (← listItemsOf names).map SdkUtility.vs)
  if pairs.isEmpty then
    IO.println "skip - call: no endpoint of this SDK gives way to another"
    return
  let sent ← IO.mkRef ""
  let opts ← TestUtility.nested #[("base", .str "http://api.test"), ("auth", ← newMap #[("active", .bool false)])]
  let client ← TestUtility.mkClientWith opts SdkConfig.configJson fun ctx url fetchdef => do
    sent.set ((← SdkUtility.gpS fetchdef "method") ++ " " ++ url)
    let listed := (← SdkUtility.gpS (← SdkUtility.gp ctx "op") "name") == "list"
    pure (← newMap #[("status", .num 200.0), ("statusText", .str "OK"),
      ("body", ← (if listed then emptyList else emptyMap)), ("headers", ← emptyMap)], none)
  let request (call : TestUtility.Call) (more : Array String) : SIO String := do
    let given := call.given ++ more.map (fun name => (name, Value.str "x01"))
    let _ ← TestUtility.runCall client { call with given := given } (← emptyMap)
    sent.get
  let mut missed : Array String := #[]
  for (call, point, names) in pairs do
    let own ← request call #[]
    if !(← reached own point) then missed := missed.push own
    let line ← request call names
    let mut other := false
    for (beside, p) in asked do
      if beside.entity == call.entity && beside.op == call.op then
        let held := (← listItemsOf (← SdkUtility.gp (← SdkUtility.gp p "select") "exist")).map SdkUtility.vs
        if names.all held.contains && (← reached line p) then other := true
    if !other || (← reached line point) then missed := missed.push line
  check missed.isEmpty s!"a call goes to the endpoint that asks for more of what it gives ({missed})"
  if missed.isEmpty then
    IO.println (s!"call: {pairs.size} call(s) went to the endpoint that asks for more, " ++
      s!"and {pairs.size} to their own without it")

def graphqlCases : SIO Unit := do
  let (client, sent) ← calls "update" ("{\"kind\": \"graphql\", \"method\": \"POST\", " ++
    "\"orig\": \"moonUpdate\", \"parts\": [], \"args\": {}, \"graphql\": {\"doc\": \"q\", \"vars\": [" ++
    "{\"name\": \"id\", \"from\": \"id\"}, {\"name\": \"input\", \"from\": \"\"}]}}")
  for id in #["m1", "."] do
    let given ← newMap #[("id", .str id), ("title", .str "T")]
    let _ ← SdkRuntime.opUpdate client "zzmoon" (← emptyMap) given (← emptyMap)
  let bodies := (← sent.get).map (·.2)
  check (bodies == #["m1", "."].map fun id =>
      "{\"query\":\"q\",\"variables\":{\"id\":\"" ++ id ++ "\",\"input\":{\"title\":\"T\"}}}")
    s!"a GraphQL input object leaves out what another variable takes ({bodies})"
  for (named, status, code, missing) in
      [("\"type\": \"NOT_FOUND\", ", 200.0, "request_notfound", true),
       ("\"type\": \"INSUFFICIENT_SCOPES\", ", 200.0, "request_auth", false),
       ("\"extensions\": {\"code\": \"THROTTLED\"}, ", 200.0, "request_ratelimit", false),
       ("\"extensions\": {\"type\": \"invalid input\", \"code\": \"INPUT_ERROR\"}, ", 400.0,
         "request_invalid", false),
       ("", 200.0, "request_graphql", false)] do
    let refusing ← clientOver
      (fun _ _ _ => do
        let body ← SdkJson.jsonRead ("{\"errors\": [{" ++ named ++ "\"message\": \"Refused\"}]}")
        pure (← newMap #[("status", .num status), ("statusText", .str "OK"), ("body", body),
          ("headers", ← emptyMap)], none))
      "load" ("{\"kind\": \"graphql\", \"method\": \"POST\", \"orig\": \"moon\", \"parts\": [], " ++
        "\"args\": {}, \"graphql\": {\"doc\": \"q\", \"vars\": []}}") #[]
    let ctrl ← newMap #[("throw", .bool false)]
    let _ ← SdkRuntime.opLoad refusing "zzmoon" (← emptyMap) ctrl
    let err ← SdkUtility.gp ctrl "err"
    let got := (← SdkUtility.gpS err "code", ← SdkUtility.errNotFound err,
      (← SdkUtility.gpS err "message").endsWith "graphql: Refused")
    check (got == (code, missing, true)) s!"a GraphQL failure gives its kind: {code} ({got.1})"

def dotSegmentCases : SIO Unit := do
  let (client, sent) ← calls "load" ("{\"method\": \"GET\", \"orig\": \"/moon/{id}\", " ++
    "\"parts\": [\"moon\", \"{id}\"], \"params\": [\"id\"], " ++
    "\"args\": {\"params\": [{\"name\": \"id\", \"orig\": \"id\"}]}}")
  let load (id : String) (ctrl : Value) : SIO Unit := do
    discard <| SdkRuntime.opLoad client "zzmoon" (← newMap #[("id", .str id)]) ctrl
  for id in [".", ".."] do
    let ctrl ← emptyMap
    let raised ← try (do load id ctrl; pure "") catch e => pure (toString e)
    let code ← SdkUtility.gpS (← SdkUtility.gp ctrl "err") "code"
    check (code == "url_param_invalid" &&
        raised.endsWith ("URL path parameter id cannot be \"" ++ id ++ "\"."))
      s!"a path parameter that is '{id}' is refused ({code}, {raised})"
  let early ← sent.get
  check early.isEmpty s!"and no request goes out ({early})"
  for id in ["...", "..a", "a.b"] do
    load id (← emptyMap)
  let lines := (← sent.get).map (·.1)
  check (lines == #["...", "..a", "a.b"].map ("GET http://api.test/moon/" ++ ·))
    s!"a value with more in it than a dot segment goes out as it is ({lines})"

def contentTypeCases : SIO Unit := do
  let sent : IO.Ref (Array (String × Bool × Array String)) ← IO.mkRef #[]
  let json ← newMap #[("content-type", .str "application/json")]
  let client ← clientOver (action := "remove") (options := #[("headers", json)])
    (point := "{\"method\": \"DELETE\", \"orig\": \"/moon/{id}\", \"parts\": [\"moon\", \"{id}\"], " ++
      "\"params\": [\"id\"], \"args\": {\"params\": [{\"name\": \"id\", \"orig\": \"id\"}]}}")
    fun _ url fetchdef => do
      let bare := SdkUtility.isNov (← SdkUtility.gp fetchdef "body")
      let types ← TestUtility.valuesOf (← SdkUtility.gp fetchdef "headers") "content-type"
      sent.modify (·.push ((← SdkUtility.gpS fetchdef "method") ++ " " ++ url, bare, types))
      emptyList200
  let own ← newMap #[("headers", ← newMap #[("Content-Type", .str "text/plain")])]
  for ctrl in #[← emptyMap, own] do
    discard <| SdkRuntime.opRemove client "zzmoon" (← newMap #[("id", .str "m1")]) ctrl
  let line := "DELETE http://api.test/moon/m1"
  let reqs ← sent.get
  check (reqs == #[(line, true, #[]), (line, true, #["text/plain"])])
    s!"a DELETE without a body states no content type but the one its call passes ({reqs})"

def urlValueCases : SIO Unit := do
  let (client, sent) ← calls "load" ("{\"method\": \"GET\", \"orig\": \"/moon/{id}\", " ++
    "\"parts\": [\"moon\", \"{id}\"], \"params\": [\"id\"], " ++
    "\"args\": {\"params\": [{\"name\": \"id\", \"orig\": \"id\"}]}}")
  for on in [true, false] do
    let given ← newMap #[("id", .bool on), ("archived", .bool on),
      ("flags", ← newList #[.bool true, .bool false]), ("ratio", .num 0.05)]
    discard <| SdkRuntime.opLoad client "zzmoon" given (← emptyMap)
  let line (on : String) :=
    s!"GET http://api.test/moon/{on}?archived={on}&flags=true&flags=false&ratio=0.05"
  let lines := (← sent.get).map (·.1)
  check (lines == #[line "true", line "false"])
    s!"a boolean goes out as true or false, and a fraction in digits ({lines})"
  let text ← newMap #[("id", .str "é€😀"), ("near", .str "日本")]
  discard <| SdkRuntime.opLoad client "zzmoon" text (← emptyMap)
  let last := (← sent.get).map (·.1) |>.back?
  check (last == some "GET http://api.test/moon/%C3%A9%E2%82%AC%F0%9F%98%80?near=%E6%97%A5%E6%9C%AC")
    s!"a text outside ASCII goes out by the bytes of its UTF-8 ({last})"

/-- A number is a double, which tells whole ones apart up to 2^53. -/
def largeNumberCases : SIO Unit := do
  let sent : IO.Ref (Array String) ← IO.mkRef #[]
  let arg (name orig : String) := "[{\"name\": \"" ++ name ++ "\", \"orig\": \"" ++ orig ++ "\"}]"
  let client ← clientOver (action := "update") (options := #[]) (point :=
      "{\"method\": \"PUT\", \"orig\": \"/moon/{id}\", \"parts\": [\"moon\", \"{id}\"], " ++
      "\"params\": [\"id\"], \"args\": {\"params\": " ++ arg "id" "id" ++ ", \"path\": " ++ arg "id" "id" ++
      ", \"query\": " ++ arg "after" "after" ++ ", \"header\": " ++ arg "since" "X-Since" ++
      ", \"cookie\": " ++ arg "mark" "mark" ++ "}, " ++
      "\"transform\": {\"req\": \"`reqdata`\", \"res\": \"`body`\"}}") fun ctx url fetchdef => do
    let headers ← SdkUtility.gp fetchdef "headers"
    let body ← SdkUtility.bodyText (← SdkUtility.gp ctx "point") (← SdkUtility.gp fetchdef "body")
    sent.set #[url, ← SdkUtility.gpS headers "x-since", ← SdkUtility.gpS headers "cookie", body.getD ""]
    emptyList200
  let rows : List (String × Float × String) :=
    [("1234567890123456", 1234567890123456.0, "1234567890123456"),
     ("-9007199254740992", -9007199254740992.0, "-9007199254740992"),
     ("9007199254740993", 9007199254740993.0, "9007199254740992"),
     ("9223372036854775807", 9223372036854775807.0, "9223372036854776000")]
  let mut places : Nat := 0
  for (text, given, digits) in rows do
    let held ← SdkUtility.gp (← SdkJson.jsonRead ("{\"id\":" ++ text ++ "}")) "id"
    for (how, n) in [("read", held), ("given", Value.num given)] do
      let record ← newMap #[("id", n), ("after", ← newList #[n, .num 1.0]), ("since", n), ("mark", n), ("at", n)]
      discard <| SdkRuntime.opUpdate client "zzmoon" (← emptyMap) record (← emptyMap)
      let got ← sent.get
      check (got == #["http://api.test/moon/" ++ digits ++ "?after=" ++ digits ++ "&after=1", digits,
          "mark=" ++ digits, "{\"at\":" ++ digits ++ "}"])
        s!"a large whole number goes out as the double that holds it: {text}, {how} ({got})"
      places := places + got.size
  IO.println s!"numbers: {rows.length} sent back in {places} place(s)"

/-- What a server streams where the model gives JSON. -/
def streamed : String := "event: ping\ndata: {\"id\": \"e1\"}\n\ndata: [DONE]\n\n"

/-- An answer as a transport hands it on: its body's text, and the mark of a
    text that is no JSON. -/
structure Answer where
  kind : String := "text/event-stream"
  status : Float := 200.0
  body : Value := .str streamed
  marked : Bool := true
  length : String := ""

/-- A client whose one operation gives JSON, and whose record is the `item` of
    it, over a transport with this answer. -/
def streamClient (action : String) (a : Answer) (options : Array (String × Value)) : SIO Value :=
  clientOver (action := action) (options := options) (point :=
      "{\"method\": \"POST\", \"orig\": \"/moon\", \"parts\": [\"moon\"], \"args\": {}, " ++
      "\"response\": {\"kind\": \"json\", \"media\": \"application/json\"}, " ++
      "\"transform\": {\"req\": \"`reqdata`\", \"res\": \"`body.item`\"}}") fun _ _ _ => do
    let headers ← newMap #[("content-type", .str a.kind)]
    if a.length != "" then SdkUtility.sp headers "content-length" (.str a.length)
    let text := if a.status < 400.0 then "OK" else "ERR"
    pure (← newMap #[("status", .num a.status), ("statusText", .str text), ("headers", headers),
      ("body", a.body), ("unreadable", .bool a.marked)], none)

/-- What the operation makes of that answer: its record as JSON, and its
    error's code and message. -/
def madeOf (action : String) (a : Answer) (options : Array (String × Value) := #[]) :
    SIO (String × String × String) := do
  let ctrl ← newMap #[("throw", .bool false)]
  let out ← SdkRuntime.runOp (← streamClient action a options) "zzmoon" action (← emptyMap) (← emptyMap) ctrl
  let err ← SdkUtility.gp ctrl "err"
  let record ← if isNullish out then pure "" else jsonEncode out
  pure (record, ← SdkUtility.gpS err "code", ← SdkUtility.gpS err "message")

def heldText (text : String) : SIO (String × String × String) := do
  pure (← jsonEncode (← newMap #[("$body", .str text)]), "", "")

def eventStreamCases : SIO Unit := do
  for action in ["load", "create", "update", "patch", "remove"] do
    for marked in [false, true] do
      let got ← madeOf action { marked := marked }
      check (got == (← heldText streamed))
        s!"an event stream that answers a {action} is its record, which no transform reads ({got})"
  for kind in ["text/event-stream; charset=utf-8", "TEXT/Event-Stream", "text/event-stream;x=y"] do
    let got ← madeOf "create" { kind := kind }
    check (got == (← heldText streamed)) s!"and so is one of the type {kind} ({got})"
  let blank ← madeOf "load" { body := .str "", marked := false }
  let bare ← madeOf "load" { body := .noval, status := 204.0, marked := false }
  check (blank == (← heldText "") && bare == ("", "", ""))
    s!"an empty one is an empty text, and a 204 has none ({blank}, {bare})"
  let item := "{\"item\": {\"id\": \"e1\"}}"
  for body in #[Value.str item, ← SdkJson.jsonRead item] do
    let got ← madeOf "load" { body, marked := false }
    check (got == ("{\"id\":\"e1\"}", "", "")) s!"a body that is one JSON value is its record, not a text ({got})"
  for (action, kind) in [("list", "text/event-stream"), ("load", "text/html"), ("load", "text/plain")] do
    let (_, code, _) ← madeOf action { kind := kind }
    check (code == "response_content_type") s!"a {action} answered with {kind} keeps its error ({code})"
  let (_, code, message) ← madeOf "load" { status := 401.0 }
  check (code == "request_status" && (message.splitOn "body: event: ping").length == 2)
    s!"and so does a failed status ({code} {message})"

def eventBoundCases : SIO Unit := do
  let bound : Array (String × Value) := #[("limit.buffer", .num 64.0)]
  let full := "".pushn 'x' 64
  let most ← madeOf "load" { body := .str full } bound
  check (most == (← heldText full)) s!"an event stream of limit.buffer bytes is taken ({most})"
  let past : List (String × String × String) := [(full ++ "x", "", "is longer than"),
    ("".pushn '€' 22, "", "is longer than"), ("data: one\n\n", "1000", "of 1000 bytes exceeds")]
  for (body, length, how) in past do
    let (_, code, message) ← madeOf "load" { body := .str body, length } bound
    let want := s!"response: body {how} {SdkOption.path "limit.buffer"} (64 bytes)"
    check (code == "response_too_large" && message.endsWith want)
      s!"and one past it is refused: {want} ({code} {message})"
  let key := "k0123456789abcdef"
  let client ← streamClient "load" { body := .str s!"data: {key}\n\n" } #[("clean.values", ← newList #[.str key])]
  let ctrl ← newMap #[("explain", ← emptyMap)]
  let record ← SdkRuntime.opLoad client "zzmoon" (← emptyMap) ctrl
  let mut told := ctrl
  for name in ["explain", "result", "body"] do told ← SdkUtility.gp told name
  let (raw, masked) := (← SdkUtility.gpS record "$body", ← SdkUtility.gpS told "$body")
  check (raw == s!"data: {key}\n\n" && masked.startsWith "data: " && (masked.splitOn key).length == 1)
    s!"a cleaned copy masks a secret in one ({masked})"

def onePathCases : SIO Unit := do
  let record := "{\"id\":\"item0\",\"list\":[{\"n\":1.5}],\"none\":null}"
  let change (v : Value) : SIO Unit := do
    SdkUtility.sp v "id" (.str "changed")
    for item in (← listItemsOf (← SdkUtility.gp v "list")) do SdkUtility.sp item "n" (.str "changed")
  for action in ["load", "create", "update", "patch", "remove"] do
    for on in [true, false] do
      let answers ← IO.mkRef (0 : Nat)
      let client ← clientOver (action := action) (options := #[("clean.active", .bool on)])
        (point := "{\"method\": \"POST\", \"orig\": \"/moon\", \"parts\": [\"moon\"], \"args\": {}, " ++
          "\"transform\": {\"req\": \"`reqdata`\", \"res\": \"`body.items`\"}}") fun _ _ _ => do
            answers.modify (· + 1)
            pure (← newMap #[("status", .num 200.0), ("statusText", .str "OK"), ("headers", ← emptyMap),
              ("body", ← SdkJson.jsonRead ("{\"items\":" ++ record ++ "}"))], none)
      let ctrl ← newMap #[("explain", ← emptyMap)]
      let got ← SdkRuntime.runOp client "zzmoon" action (← emptyMap) (← emptyMap) ctrl
      let shown ← SdkUtility.gp (← SdkUtility.gp ctrl "explain") "result"
      let told := #[← SdkUtility.gp (← SdkUtility.gp shown "body") "items", ← SdkUtility.gp shown "resdata"]
      let texts ← told.mapM fun v => jsonEncode v
      for v in told do change v
      let left ← jsonEncode got
      check (texts == #[record, record] && left == record && (← answers.get) == 1)
        s!"the explain record of a {action} holds data of its own, clean {on} ({texts}, {left})"

def trailingSlashCases : SIO Unit := do
  let line (orig : String) (options : Array (String × Value)) (ctrl : Value) : SIO (Array String) := do
    let (client, sent) ← calls "list" ("{\"method\": \"GET\", \"orig\": \"" ++ orig ++
      "\", \"parts\": [\"planet\", \"{planet_id}\", \"moon\"], \"params\": [\"planet_id\"], " ++
      "\"args\": {\"params\": [{\"name\": \"planet_id\", \"orig\": \"planetId\"}]}}") options
    let given ← newMap #[("planet_id", .str "p1"), ("q", .str "x y")]
    let _ ← SdkRuntime.opList client "zzmoon" given ctrl
    pure ((← sent.get).map (·.1))
  let slashed := "/planet/{planetId}/moon/"
  let kept ← line slashed #[] (← emptyMap)
  check (kept == #["GET http://api.test/planet/p1/moon/?q=x%20y"])
    s!"a route that ends in a slash keeps it ({kept})"
  let bare ← line "/planet/{planetId}/moon" #[] (← emptyMap)
  check (bare == #["GET http://api.test/planet/p1/moon?q=x%20y"])
    s!"a route that ends in none gets none ({bare})"
  let suffixed ← line slashed #[("path.suffix", .str "v1")] (← emptyMap)
  check (suffixed == #["GET http://api.test/planet/p1/moon/v1?q=x%20y"])
    s!"a suffix ends the path in the slash's place ({suffixed})"
  TestUtility.whenGenerated #["paging"] "a followed link keeps its ending" do
    for link in ["/c1/page?cursor=n2", "/c2/page/?cursor=n3"] do
      let next ← newMap #[("paging", ← newMap #[("next", .str link)])]
      let followed ← line slashed #[("feature.paging.active", .bool true)] next
      check (followed == #["GET http://api.test" ++ link])
        s!"a followed link keeps the ending the server gave it ({followed})"

def followedLinkCases : SIO Unit := do
  -- The requests of a walk after its first, where the server answers with
  -- these links in turn. The list declares `range` in brackets.
  let point := moonPoint.replace "\"args\": {}"
    "\"args\": {\"query\": [{\"name\": \"range\", \"orig\": \"range\", \"style\": \"deepObject\"}]}"
  let walk (base : String) (links : Array String) : SIO (Array String) := do
    let sent ← IO.mkRef #[]
    let client ← clientOver (action := "list") (point := point)
      (options := #[("base", .str base), ("feature.paging.active", .bool true)]) fun _ url _ => do
        let headers := match links[(← sent.get).size]? with
          | some link => #[("link", Value.str s!"<{link}>; rel=\"next\"")]
          | none => #[]
        sent.modify (·.push url)
        let (res, err) ← emptyList200
        SdkUtility.sp res "headers" (← newMap headers)
        pure (res, err)
    let ctrl ← emptyMap
    for _ in #[""] ++ links do
      let _ ← SdkRuntime.opList client "zzmoon" (← emptyMap) ctrl
    pure ((← sent.get).toList.drop 1).toArray
  for (base, links, want, msg) in [
      ("http://api.test", #["/v1//items?page=2", "more/?page=3"],
        #["http://api.test/v1//items?page=2", "http://api.test/v1//more/?page=3"],
        "is sent as the server wrote it"),
      ("http://api.test", #["/.//other.test/items?page=2"],
        #["http://api.test//other.test/items?page=2"], "that starts with two slashes stays on the host"),
      ("/api", #["/.//other.test/items?page=2"], #["/other.test/items?page=2"],
        "names no host where the base has none"),
      ("http://api.test", #["/page?cursor=n5&tag=a&tag=b%20c&tag=d"],
        #["http://api.test/page?cursor=n5&tag=a&tag=b%20c&tag=d"],
        "keeps each value of a name it repeats"),
      ("http://api.test", #["/page?cursor=n6&range=a&range=b"],
        #["http://api.test/page?cursor=n6&range=a&range=b"],
        "repeats an argument as it stands there")] do
    let sent ← walk base links
    check (sent == want) s!"a followed link {msg} ({sent})"

def logLevelCases : SIO Unit := do
  let stages := ["PrePoint", "PreSpec", "PreRequest", "PreResponse", "PreResult"]
  let logging (opts : Array (String × Value)) : SIO Value := do
    let log ← newMap (#[("active", .bool true)] ++ opts)
    let (client, _) ← calls "list" moonPoint #[("feature", ← newMap #[("log", log)])]
    pure client
  -- The hooks of the lines a call writes to stderr.
  let written (client : Value) : SIO (List String) := do
    let (out, _) ← IO.FS.withIsolatedStreams do
      SdkRuntime.opList client "zzmoon" (← emptyMap) (← emptyMap)
    pure ((out.splitOn "\n").filter (· != "") |>.map fun line =>
      match line.splitOn "name=log hook=" with
      | ["", rest] => (rest.splitOn " ").headD ""
      | _ => line)
  for level in ["", "trace", "debug", "info", "verbose"] do
    let hooks ← written (← logging (if level == "" then #[] else #[("level", .str level)]))
    check (hooks == stages) s!"log level '{level}' writes a line per hook ({hooks})"
  for level in ["warn", "error", "fatal", "silent"] do
    let client ← logging #[("level", .str level)]
    let hooks ← written client
    let bucket ← SdkUtility.gp (← SdkUtility.gp client "track") "log"
    let hook ← SdkUtility.gpS (← SdkUtility.gp bucket "last") "hook"
    check (hooks == [] && hook == "PreRequest")
      s!"log level '{level}' writes none and keeps the record ({hooks}, {hook})"
  let first ← logging #[("level", .str "info")]
  let _ ← logging #[("level", .str "silent")]
  let hooks ← written first
  check (hooks == stages) s!"a client keeps its log level when another is made ({hooks})"
  TestUtility.whenGenerated #["paging"] "a log line masks a credential" do
    let key := "k0123456789abcdef"
    let (client, _) ← calls "list" moonPoint #[("feature.log.active", .bool true),
      ("feature.paging.active", .bool true), ("clean.values", ← newList #[.str key])]
    let next ← newMap #[("paging", ← newMap #[("next", .str s!"/{key}/page")])]
    let (out, _) ← IO.FS.withIsolatedStreams do
      SdkRuntime.opList client "zzmoon" (← emptyMap) next
    check ((out.splitOn "/page").length > 1 && (out.splitOn key).length == 1)
      s!"a log line masks a credential ({out})"

def thrownErrorCases : SIO Unit := do
  -- A list over a transport that throws on the first `n` requests it is
  -- handed, under two retries: its error, the error's code, and how many the
  -- transport was handed.
  let throwing (n : Nat) : SIO (String × String × Nat) := do
    let handed ← IO.mkRef 0
    let client ← clientOver (action := "list") (point := moonPoint)
      (options := #[("feature.retry.active", .bool true), ("feature.retry.count", .num 2.0),
        ("feature.retry.delay.min", .num 1.0)]) fun _ _ _ => do
        handed.modify (· + 1)
        if (← handed.get) ≤ n then throw (IO.userError "no route to host")
        emptyList200
    let ctrl ← emptyMap
    let failed ← try (do let _ ← SdkRuntime.opList client "zzmoon" (← emptyMap) ctrl; pure "")
      catch e => pure (toString e)
    pure (failed, ← SdkUtility.gpS (← SdkUtility.gp ctrl "err") "code", ← handed.get)
  let spent ← throwing 3
  check (spent == ("CallSDK: list: no route to host", "request_fetch", 3))
    s!"a transport that throws fails the operation by name ({spent})"
  let answered ← throwing 2
  check (answered == ("", "", 3)) s!"retry tries again what a transport throws ({answered})"

def quietErrorCases : SIO Unit := do
  -- A list whose client has a feature that runs `hook`: what it returned or
  -- raised, and the code and message on its control map.
  let list (hook : String → Value → SIO Unit) (options : Array (String × Value)) :
      SIO (String × String × String) := do
    let client ← TestUtility.extendClient
      (← clientOver (action := "list") (point := moonPoint) (options := #[]) fun _ _ _ => emptyList200)
      #[{ name := "probe", hook := hook }]
    let ctrl ← newMap options
    let out ← try (do stringify (← SdkRuntime.opList client "zzmoon" (← emptyMap) ctrl))
      catch e => pure (toString e)
    let err ← SdkUtility.gp ctrl "err"
    pure (out, ← SdkUtility.gpS err "code", ← SdkUtility.gpS err "message")
  let boomAt (stages : List String) (stage : String) (_ : Value) : SIO Unit := do
    if stages.contains stage then throw (IO.userError s!"boom at {stage}")
  let refuse (stage : String) (ctx : Value) : SIO Unit := do
    if stage == "PrePoint" then
      SdkUtility.sp (← SdkUtility.gp ctx "out") "point"
        (← SdkUtility.mkErr "probe_refused" "refused by the probe")
    boomAt ["PreDone"] stage ctx
  let quiet := #[("throw", Value.bool false)]
  for (hook, stage) in [(boomAt ["PreSpec"], "PreSpec"), (boomAt ["PreDone"], "PreDone"),
      (boomAt ["PreSpec", "PreUnexpected"], "PreUnexpected"), (refuse, "PreDone")] do
    let left := ("unexpected", s!"boom at {stage}")
    let kept ← list hook quiet
    check (kept == (← stringify .noval, left))
      s!"under throw false a throw at {stage} is left on ctrl.err ({kept})"
    let thrown ← list hook #[]
    check (thrown == (s!"boom at {stage}", left)) s!"a throw at {stage} is raised ({thrown})"

/-- Sends one live request to port 1 of this machine under these proxy options,
    given as JSON, in the environment this process was started with. Nothing
    listens there, so curl's error names the host it went to. -/
def proxyProbe (options : String) : SIO Unit := do
  let feature ← newMap #[("proxy", ← SdkJson.jsonRead options)]
  let client ← clientOver SdkRuntime.liveFetcher "list" moonPoint
    #[("base", .str "http://127.0.0.1:1"), ("feature", feature)]
  let out ← try (do stringify (← SdkRuntime.opList client "zzmoon" (← emptyMap) (← emptyMap)))
    catch e => pure (toString e)
  IO.println out

def proxyCases : SIO Unit := do
  let names := #["HTTPS_PROXY", "https_proxy", "HTTP_PROXY", "http_proxy", "ALL_PROXY", "all_proxy",
    "NO_PROXY", "no_proxy"]
  -- curl's error can name the server beside the proxy, so a proxy is looked
  -- for first.
  let reached (env : List (String × String)) (options : String) : SIO String := do
    let out ← IO.Process.output {
      cmd := (← IO.appPath).toString
      args := #["proxy-probe", "{\"active\": true, " ++ options ++ "}"]
      env := names.map fun name => (name, env.lookup name) }
    let named := ["env.localhost", "own.localhost", "127.0.0.1"].find? fun host =>
      (out.stdout.splitOn host).length > 1
    pure (named.getD (out.stdout ++ out.stderr))
  let ownProxy := "\"url\": \"http://own.localhost:1\""
  let upper := ("HTTP_PROXY", "http://env.localhost:1")
  let lower := ("http_proxy", "http://env.localhost:1")
  let unset := "\"url\": \"\", \"bypass\": []"
  for (env, options, want, msg) in [
      ([upper, ("no_proxy", "other.test")], unset ++ ", \"env\": true", "env.localhost",
        "env reads the proxy from the environment"),
      ([upper, ("NO_PROXY", "other.test, 127.0.0.1")], unset ++ ", \"env\": true", "127.0.0.1",
        "and the hosts that bypass it"),
      ([upper], ownProxy ++ ", \"env\": true", "own.localhost",
        "a url that is set wins over the environment"),
      ([lower, ("NO_PROXY", "127.0.0.1")], "\"bypass\": [\"other.test\"], \"env\": true",
        "env.localhost", "and so does a bypass that is set"),
      ([lower], "\"bypass\": [\"127.0.0.1\"], \"env\": true", "127.0.0.1",
        "a host that bypass names is reached directly, whatever curl reads"),
      ([("NO_PROXY", "127.0.0.1")], ownProxy, "own.localhost",
        "and any other through the proxy, whatever curl reads"),
      ([upper], unset, "127.0.0.1", "an empty url is no proxy")] do
    let got ← reached env options
    check (got == want) s!"{msg} ({got})"
  for (host, named) in [("api.test", true), ("test", true), (".test", true), ("*", true),
      ("pi.test", false), ("other.test", false)] do
    check (SdkFeatures.namesHost #["none.test", host] "http://api.test:80/moon" == named)
      s!"bypass {host} {if named then "names" else "does not name"} api.test"

/-- One point, as JSON: its path, the parameters it requires of that and of its
    query, and the action that selects it. -/
def pointOf (parts query : List String) (action : String := "") : String :=
  let quoted (xs : List String) := ",".intercalate (xs.map fun x => "\"" ++ x ++ "\"")
  let required (ns : List String) :=
    ",".intercalate (ns.map fun n => "{\"name\": \"" ++ n ++ "\", \"reqd\": true}")
  let path := (parts.filter (·.startsWith "{")).map fun p => ((p.drop 1).dropEnd 1).toString
  "{\"parts\": [" ++ quoted parts ++ "], \"args\": {\"params\": [" ++ required path ++
    "], \"query\": [" ++ required query ++ "]}, \"select\": {\"exist\": [" ++ quoted path ++ "]" ++
    (if action == "" then "" else ", \"$action\": \"" ++ action ++ "\"") ++
    "}, \"transform\": {\"req\": \"`reqdata`\", \"res\": \"`body`\"}}"

/-- A test client seeded with these records, as JSON, of one entity whose
    operations have these points. -/
def mockOf (ops : List (String × List String)) (records : String) : SIO Value := do
  let listed := ops.map fun (name, points) =>
    "\"" ++ name ++ "\": {\"name\": \"" ++ name ++ "\", \"points\": [" ++ ",".intercalate points ++ "]}"
  TestUtility.mkTestClientV (← emptyMap)
    ("{\"main\": {\"name\": \"Call\"}, \"options\": {\"base\": \"http://api.test\"}, " ++
      "\"entity\": {\"zzmoon\": {\"name\": \"zzmoon\", \"op\": {" ++ ",".intercalate listed ++ "}}}}")
    (← SdkJson.jsonRead ("{\"existing\": {\"zzmoon\": " ++ records ++ "}}"))

/-- The same, whose one route takes these parameters and whose list takes a
    size. -/
def seeded (names : List String) (records : String) : SIO Value :=
  let own := pointOf ("moon" :: names.map fun n => "{" ++ n ++ "}") []
  mockOf [("load", [own]), ("create", [own]), ("update", [own]), ("remove", [own]),
    ("list", [pointOf ["moon"] ["size"]])] records

/-- The same, with a route for each operation that takes no planet and one that
    does. The last moon names none. -/
def orbiting : SIO Value :=
  let around := pointOf ["planet", "{planet_id}", "moon"] []
  let own := [pointOf ["moon", "{id}"] [], around]
  mockOf [("load", own), ("update", own), ("remove", own),
    ("list", [pointOf ["moon"] [], around, pointOf ["planet", "{planet_id}", "recent"] [] "recent"])]
    "{\"m1\": {\"planet_id\": \"a\"}, \"m2\": {\"planet_id\": \"b\"}, \"m3\": {}}"

/-- The title a load answers with, or `missed`. -/
def titleOf (client : Value) (name : String) (given : Value) : SIO String := do
  let asked ← newMap #[(name, given)]
  let ctrl ← emptyMap
  let found ← try SdkRuntime.opLoad client "zzmoon" asked ctrl
    catch e => do
      if 1 < ((toString e).splitOn "404").length then return "missed"
      throw e
  SdkUtility.gpS found "title"

/-- The ids a list answers with. -/
def idsOf (client : Value) (asked : Array (String × Value)) : SIO (Array String) := do
  let records ← SdkRuntime.opList client "zzmoon" (← newMap asked) (← emptyMap)
  (← listItemsOf records).mapM fun record => SdkUtility.gpS record "id"

def seededRecordCases : SIO Unit := do
  let moons ← seeded ["id"] "{\"7\": {\"title\": \"seven\"}, \"8\": {\"title\": \"eight\"}}"
  let title (id : Value) : SIO String := titleOf moons "id" id
  let found := #[← title (.num 8.0), ← title (.str "8"), ← title (.num 9.0)]
  check (found == #["eight", "eight", "missed"])
    s!"test mode: a number finds the record its text names ({found})"
  let _ ← SdkRuntime.opUpdate moons "zzmoon" (← emptyMap)
    (← newMap #[("id", .num 7.0), ("title", .str "sept")]) (← emptyMap)
  let updated ← title (.num 7.0)
  let made ← SdkRuntime.opCreate moons "zzmoon"
    (← newMap #[("id", .num 5.0), ("title", .str "five")]) (← emptyMap)
  let kept := (← SdkUtility.gp made "id") == .num 5.0
  let created := #[← title (.num 5.0), ← title (.str "5")]
  let remove (id : Value) : SIO Unit := do
    discard (SdkRuntime.opRemove moons "zzmoon" (← newMap #[("id", id)]) (← emptyMap))
  remove (.num 7.0)
  let seven ← title (.str "7")
  remove (.str "5")
  let changed := #[updated, seven, ← title (.num 5.0)]
  check (changed == #["sept", "missed", "missed"] && created == #["five", "five"] && kept)
    s!"and so do an update, a create and a remove ({changed} {created} {kept})"

  let sized ← seeded ["id"] "{\"a\": {\"size\": 2}, \"b\": {\"size\": \"2\"}, \"c\": {\"size\": 3}}"
  let listed := #[← idsOf sized #[("size", .num 2.0)], ← idsOf sized #[("size", .str "2")],
    ← idsOf sized #[("size", .num 4.0)]]
  check (listed == #[#["a", "b"], #["a", "b"], #[]])
    s!"a number and its text match each other ({listed})"

  let beside ← seeded ["planet_id", "id", "filename"]
    "{\"m1\": {\"planet_id\": \"p1\", \"filename\": \"one.txt\"}, \"m2\": {\"planet_id\": \"p2\"}}"
  let filename (id planet file : String) : SIO String := do
    let given ← newMap #[("id", .str id), ("planet_id", .str planet), ("filename", .str file)]
    SdkUtility.gpS (← SdkRuntime.opLoad beside "zzmoon" given (← emptyMap)) "filename"
  let files := #[← filename "m1" "p1" "one.txt", ← filename "m2" "p2" "m2"]
  check (files == #["one.txt", "m2"])
    s!"a parameter beside the id keeps the value its seed gives ({files})"

/-- What a seed says of its route's parameter stands, and a call is compared
    with the endpoint it takes. -/
def routedRecordCases : SIO Unit := do
  let own ← seeded ["moon_id"]
    "{\"m1\": {\"title\": \"one\"}, \"m2\": {\"moon_id\": \"own\", \"title\": \"two\"}}"
  let found := #[← titleOf own "moon_id" (.str "m1"), ← titleOf own "moon_id" (.str "own"),
    ← titleOf own "moon_id" (.str "m2")]
  check (found == #["one", "two", "missed"])
    s!"test mode: a seed keeps what it says of its route's parameter ({found})"

  let sdk ← orbiting
  let ctrl ← emptyMap
  let planet (id : String) : SIO Value := newMap #[("planet_id", .str id)]
  let listed ← idsOf sdk #[("planet_id", .str "b")]
  let recent ← idsOf sdk #[("$action", .str "recent"), ("planet_id", .str "b")]
  let named ← idsOf sdk #[("planet_id", .str "b"), ("limit", .num 10.0)]
  let loaded ← SdkUtility.gpS (← SdkRuntime.opLoad sdk "zzmoon" (← planet "c") ctrl) "id"
  let updated ← SdkUtility.gpS (← SdkRuntime.opUpdate sdk "zzmoon" (← emptyMap)
    (← newMap #[("planet_id", .str "b"), ("title", .str "new")]) ctrl) "id"
  let _ ← SdkRuntime.opRemove sdk "zzmoon" (← planet "b") ctrl
  let left ← idsOf sdk #[]
  check (listed == #["m2", "m3"] && named == listed)
    s!"a list leaves out only a record of another parent ({listed} {named})"
  check (recent == #["m1", "m2", "m3"]) s!"and none for the route of an action ({recent})"
  check (loaded == "m3" && updated == "m2" && left == #["m1", "m3"])
    s!"and so do a load, an update and a remove ({loaded} {updated} {left})"

/-- `$body` is for the wire alone, and an answer is a copy. -/
def keptRecordCases : SIO Unit := do
  let sdk ← seeded ["id"] "{\"m1\": {\"title\": \"one\"}}"
  let ctrl ← emptyMap
  let record (id : String) : SIO Value :=
    newMap #[("id", .str id), ("title", .str "two"), ("$body", .str "a text")]
  let made ← SdkRuntime.opCreate sdk "zzmoon" (← record "m2") ctrl
  let changed ← SdkRuntime.opUpdate sdk "zzmoon" (← emptyMap) (← record "m1") ctrl
  let fields := #[← keysof made, ← keysof changed]
  check (fields == #[#["id", "title"], #["id", "title"]])
    s!"test mode: a written record keeps no raw body ({fields})"
  SdkUtility.sp made "title" (.str "changed")
  let held ← titleOf sdk "id" (.str "m2")
  check (held == "two") s!"and a change to an answer does not reach it ({held})"
  let cleared ← SdkRuntime.opUpdate sdk "zzmoon" (← emptyMap)
    (← newMap #[("id", .str "m2"), ("title", .null)]) ctrl
  let loaded ← SdkRuntime.opLoad sdk "zzmoon" (← newMap #[("id", .str "m2")]) ctrl
  let titles ← #[cleared, loaded].mapM (lookupRaw · (.str "title"))
  check (titles == (#[.null, .null] : Array Value)) "and a null that an update gives clears its field"

/-- A list that a call gives takes the stored one's place, and a map is merged
    name by name. -/
def replacedListCases : SIO Unit := do
  let own := pointOf ["moon", "{id}"] []
  let ctrl ← emptyMap
  for action in #["", "lend"] do
    let sdk ← mockOf [("load", [own]), ("update", [own]),
      ("create", [own, pointOf ["moon", "{id}", "lend"] [] "lend"])]
      ("{\"m1\": {\"tags\": [\"x\", \"y\", \"z\"], \"box\": {\"codes\": [\"p\"], \"name\": \"n\", " ++
        "\"deep\": {\"rows\": [[1, 2], {\"a\": 1, \"b\": 2}], \"kept\": true}}}}")
    let given ← SdkJson.jsonRead ("{\"id\": \"m1\", \"tags\": [\"u\"], " ++
      "\"box\": {\"codes\": [], \"deep\": {\"rows\": [[3], {\"a\": 4}]}}}")
    let written ← if action == "" then SdkRuntime.opUpdate sdk "zzmoon" (← emptyMap) given ctrl
      else do
        SdkUtility.sp given "$action" (.str action)
        SdkRuntime.opCreate sdk "zzmoon" given ctrl
    let _ ← setprop (← SdkUtility.gp given "tags") (.num 0.0) (.str "late")
    let loaded ← SdkRuntime.opLoad sdk "zzmoon" (← newMap #[("id", .str "m1")]) ctrl
    for record in #[written, loaded] do
      let tags ← SdkJson.jsonEncode (← SdkUtility.gp record "tags")
      let box ← SdkJson.jsonEncode (← SdkUtility.gp record "box")
      check (tags == "[\"u\"]" && box ==
          "{\"codes\":[],\"name\":\"n\",\"deep\":{\"rows\":[[3],{\"a\":4}],\"kept\":true}}")
        s!"test mode: a list that a call gives replaces the stored one ({action} {tags} {box})"

/-- A call that names an action acts on the record its id names. The action
    stands first, as in a GraphQL API whose fields it is read from. -/
def actedRecordCases : SIO Unit := do
  let own := [pointOf ["moon", "{id}", "lend"] ["reader"] "lend", pointOf ["moon", "{id}"] []]
  let sdk ← mockOf [("load", own), ("create", own), ("update", own), ("remove", own),
    ("list", own ++ [pointOf ["moon"] []])] "{\"m1\": {\"title\": \"one\"}, \"m2\": {}}"
  let ctrl ← emptyMap
  let lent (more : Array (String × Value)) : Array (String × Value) :=
    #[("id", .str "m1"), ("reader", .str "ann"), ("$action", .str "lend")] ++ more
  let loaded ← SdkUtility.gpS (← SdkRuntime.opLoad sdk "zzmoon" (← newMap (lent #[])) ctrl) "title"
  let listed ← idsOf sdk (lent #[])
  let updated ← SdkRuntime.opUpdate sdk "zzmoon" (← emptyMap) (← newMap (lent #[])) ctrl
  let made ← SdkRuntime.opCreate sdk "zzmoon" (← newMap (lent #[("page", .num 7.0)])) ctrl
  let _ ← SdkRuntime.opRemove sdk "zzmoon" (← newMap (lent #[])) ctrl
  let left ← titleOf sdk "id" (.str "m1")
  let fields := #[← keysof updated, ← keysof made]
  check (loaded == "one" && listed == #["m1"])
    s!"test mode: a load and a list by an action answer the record ({loaded} {listed})"
  check (fields == #[#["id", "reader", "title"], #["id", "page", "reader", "title"]] && left == "one")
    s!"an update and a create write into it, and a remove leaves it ({fields} {left})"

def main (args : List String) : IO UInt32 := do
  let sctx ← mkCtx
  if let ["proxy-probe", options] := args then
    (proxyProbe options).run sctx
    return 0
  pathArgumentCases.run sctx
  outdoneCases.run sctx
  graphqlCases.run sctx
  dotSegmentCases.run sctx
  contentTypeCases.run sctx
  urlValueCases.run sctx
  largeNumberCases.run sctx
  eventStreamCases.run sctx
  eventBoundCases.run sctx
  onePathCases.run sctx
  trailingSlashCases.run sctx
  (TestUtility.whenGenerated #["paging"] "a followed link" followedLinkCases).run sctx
  (TestUtility.whenGenerated #["log"] "the log level" logLevelCases).run sctx
  (TestUtility.whenGenerated #["retry"] "what a transport throws" thrownErrorCases).run sctx
  quietErrorCases.run sctx
  (TestUtility.whenGenerated #["proxy"] "the proxy" proxyCases).run sctx
  seededRecordCases.run sctx
  routedRecordCases.run sctx
  keptRecordCases.run sctx
  replacedListCases.run sctx
  actedRecordCases.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println s!"\ncall: PASS {p}  FAIL {f}"
  return if f > 0 then 1 else 0
