/- ProjectName SDK runtime: the generic, config-driven operation pipeline.

   Following the Haskell target's model, entities are NOT generated per-entity;
   the whole SDK is driven by the API model (a struct `Value` parsed from the
   embedded config). A client holds `options` + `config`; an operation runs
   the same stages as the ts reference, each through `SdkUtility`. The corpus
   pins those utilities one at a time and says nothing about this composition,
   which test/TFeature.lean pins over a recording transport:

     makeContext, PrePoint, makePoint, PreSpec, makeSpec, PreRequest,
     makeUrl + makeFetchDef + the transport, PreResponse, makeResponse,
     PreResult, transformResponse, PreDone, done (or the error exit, which
     dispatches PreUnexpected).

   The struct `Value` is the single data model throughout (like map[string]any
   in the Go/Python SDKs); everything runs in struct's `SIO` monad. -/

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import SdkFeatures

open VoxgigStruct

namespace SdkRuntime

/-- Pure string view of a scalar Value. -/
def asStr : Value → String
  | .str s => s
  | _ => ""

def isNv : Value → Bool
  | .noval => true
  | .null  => true
  | _      => false

/-- Get a map field by string key (noval if absent). -/
def gp (v : Value) (k : String) : SIO Value := getprop v (.str k) .noval

def gpS (v : Value) (k : String) : SIO String := do pure (asStr (← gp v k))

-- ---------------------------------------------------------------------------
-- Transport: shell out to curl.
-- ---------------------------------------------------------------------------

structure CurlResponse where
  status : Nat
  statusText : String
  headers : Array (String × String)
  body : String
  deriving Inhabited

/-- One `Name: value` line, name lower-cased; a line without a colon is
    dropped. Splits at the FIRST colon: values carry colons (dates, urls). -/
def parseHeaderLine (line : String) : Option (String × String) :=
  match line.toList.span (· != ':') with
  | (name, ':' :: rest) =>
    some ((String.ofList name).trimAscii.toString.toLower, (String.ofList rest).trimAscii.toString)
  | _ => none

def addHeader (acc : Array (String × String)) (kv : String × String) : Array (String × String) :=
  match acc.findIdx? (·.1 == kv.1) with
  | some i => acc.modify i (fun (k, v) => (k, v ++ ", " ++ kv.2))
  | none => acc.push kv

/-- The reason phrase for a status code. HTTP/2 dropped it from the status
    line (`HTTP/2 404 `), so curl's `-i` output carries none and every error
    message derived from it ended in a bare colon. The common codes are named;
    anything else answers with the code, which still reads. -/
def reasonPhrase : Nat → String
  | 200 => "OK"
  | 201 => "Created"
  | 202 => "Accepted"
  | 204 => "No Content"
  | 301 => "Moved Permanently"
  | 302 => "Found"
  | 304 => "Not Modified"
  | 400 => "Bad Request"
  | 401 => "Unauthorized"
  | 403 => "Forbidden"
  | 404 => "Not Found"
  | 405 => "Method Not Allowed"
  | 409 => "Conflict"
  | 410 => "Gone"
  | 415 => "Unsupported Media Type"
  | 422 => "Unprocessable Content"
  | 429 => "Too Many Requests"
  | 500 => "Internal Server Error"
  | 501 => "Not Implemented"
  | 502 => "Bad Gateway"
  | 503 => "Service Unavailable"
  | 504 => "Gateway Timeout"
  | code => toString code

/-- A proxy's CONNECT reply. Tunnelling an https request through an HTTP
    proxy makes curl print the tunnel's own `200 Connection Established`
    block ahead of the origin server's response, so taking the first block
    yields no headers and a body of raw HTTP text. Only a block a real status
    line FOLLOWS is skipped, so an origin response that happens to carry this
    reason phrase is still read. -/
def connectReply (code : Nat) (reason : String) (rest : String.Slice) : Bool :=
  200 <= code && code < 300 && rest.startsWith "HTTP/" &&
  reason.trimAscii.toString.toLower.startsWith "connection established"

/-- Curl's `-i` output: the final header block gives statusText and headers,
    the rest is the body. Interim 1xx blocks (Expect: 100-continue) and a
    proxy's CONNECT reply precede the real one and are skipped. Each block is
    found by position, and the body is copied once, out of `raw`. -/
partial def parseCurlResponse (raw : String.Slice) : CurlResponse :=
  if raw.startsWith "HTTP/" then
    let (block, rest) := match raw.find? "\r\n\r\n" with
      | some p => ((raw.sliceTo p).toString, (raw.sliceFrom p).drop 4)
      | none => (raw.toString, raw.sliceFrom raw.endPos)
    let lines := block.splitOn "\r\n"
    let words := (lines.headD "").splitOn " "
    let code := (words[1]?.getD "").toNat?.getD 0
    let reason := (" ".intercalate (words.drop 2)).trimAscii.toString
    if (100 <= code && code < 200) || connectReply code reason rest then
      parseCurlResponse rest
    else
      { status := code
      , statusText := if reason == "" then reasonPhrase code else reason
      , headers := ((lines.drop 1).filterMap parseHeaderLine).foldl addHeader #[]
      , body := rest.toString }
  else { status := 0, statusText := "", headers := #[], body := raw.toString }

def parseCurlOutput (raw : String) : CurlResponse := parseCurlResponse raw.toSlice

/-- A value in curl's config syntax: quoted, with the characters curl reads
    as escapes inside quotes written as escapes. -/
def curlQuote (s : String) : String :=
  let inner := s.foldl (fun acc c => match c with
    | '\\' => acc ++ "\\\\"
    | '"' => acc ++ "\\\""
    | '\n' => acc ++ "\\n"
    | '\r' => acc ++ "\\r"
    | '\t' => acc ++ "\\t"
    | '\x0b' => acc ++ "\\v"
    | c => acc.push c) ""
  "\"" ++ inner ++ "\""

/-- One `header` line of curl's config per header. `name: ` with blanks alone
    after it is curl's syntax for REMOVING a header it would otherwise send, so
    a value without a text takes the `name;` form, which sends the header. -/
def curlHeaderLines (headers : Array (String × String)) : Array String :=
  headers.map fun kv =>
    "header = " ++ curlQuote (if kv.2.all Char.isWhitespace then kv.1 ++ ";" else kv.1 ++ ": " ++ kv.2)

/-- Where a request's body travels: in curl's config, or in a file the config
    names. -/
inductive CurlBody where
  | none
  | inline (body : String)
  | file (path : String)

/-- Whether a body travels in the config: its quoted value is at most 64 KiB,
    under the shortest config line a supported curl reads (100 KiB), and it
    holds no control character but a line break or tab, since a quoted value
    is a C string, which NUL ends, and a text-mode read on Windows ends at
    0x1A. -/
def bodyFitsConfig (body : String) : Bool :=
  let plain (c : Char) := c == '\n' || c == '\r' || c == '\t' || (c.toNat >= 0x20 && c.toNat != 0x7F)
  body.utf8ByteSize <= 64 * 1024 && body.all plain && (curlQuote body).utf8ByteSize <= 64 * 1024

/-- The request, as the config curl reads on standard input: a command-line
    argument has a size limit (128 KiB on Linux), so nothing of a request is
    one. A curl that meets a line longer than it reads may apply the lines
    before it and drop the rest, so the body comes last, after the proxy and
    the headers the pipeline prepared. `globoff` sends a bracket or a brace
    in the URL as written, where curl would expand it into several requests.
    Asked for a HEAD by the name of the method alone, curl waits for a body. -/
def curlConfig (method url : String) (secs : Float) (headers : Array (String × String))
    (body : CurlBody) (proxy : String) (noproxy : String := "") : String :=
  let bodyLines : Array String := match body with
    | .none => #[]
    | .inline b => #["data-raw = " ++ curlQuote b]
    | .file f => #["data-binary = " ++ curlQuote ("@" ++ f)]
  let has (name : String) : Bool := headers.any (fun kv => kv.1.toLower == name)
  -- curl states no length for a write it is given no body for, and a server
  -- may refuse one without it.
  let writes := #["POST", "PUT", "PATCH"].contains method.toUpper
  let headers :=
    if !bodyLines.isEmpty && !(has "content-type") then headers.push ("Content-Type", "application/json")
    else if bodyLines.isEmpty && writes && !(has "content-length") then headers.push ("Content-Length", "0")
    else headers
  let verb := if method.toUpper == "HEAD" && bodyLines.isEmpty then "head"
    else "request = " ++ curlQuote method
  let lines := #["globoff", "url = " ++ curlQuote url, verb, "max-time = " ++ curlQuote (numToString secs)]
    ++ (if proxy == "" then #[] else #["proxy = " ++ curlQuote proxy])
    ++ (if noproxy == "" then #[] else #["noproxy = " ++ curlQuote noproxy])
    ++ curlHeaderLines headers
    ++ bodyLines
  String.join (lines.toList.map (· ++ "\n"))

/-- curl's command line, the same for every request: how it prints the
    response, and where it reads the config. `-q` works only as the first
    argument, and keeps a `.curlrc` from adding a header, a credential or a
    redirect to every request. `-N` passes each part of a body on as it
    comes. `--suppress-connect-headers` keeps a proxy's CONNECT reply out of
    the `-i` stream in the first place; parseCurlOutput skips one anyway, for
    the curl builds that do not honour it. -/
def curlArgs : Array String :=
  #["-q", "-s", "-S", "-i", "-N", "--suppress-connect-headers", "--config", "-"]

/-- What curl prints up to the end of the response's head, any interim block
    before it included. -/
partial def curlHead (out : IO.FS.Handle) (seen : String := "") : IO String := do
  let line ← out.getLine
  let seen := seen ++ line
  if line == "" || (line == "\r\n" && (parseCurlOutput seen).status != 0) then pure seen
  else curlHead out seen

/-- At most `n` bytes of what curl prints next. -/
partial def curlTake (out : IO.FS.Handle) (n : Nat) (got : ByteArray := .empty) : IO ByteArray := do
  if got.size >= n then return got
  let part ← out.read (min 65536 (n - got.size)).toUSize
  if part.isEmpty then pure got else curlTake out n (got ++ part)

/-- The text of bytes that may end inside a character, which reads as U+FFFD. -/
def cutText (got : ByteArray) : Option String :=
  match String.fromUTF8? got with
  | some text => some text
  | none => [1, 2, 3].findSome? fun n =>
      (String.fromUTF8? (got.extract 0 (got.size - n))).map (·.push '\uFFFD')

/-- Curl's response, and whether it was read to its end. An event stream is
    read to one byte past `most`, and not at all where its stated length is
    past it. -/
def curlRead (out : IO.FS.Handle) (most : Option Nat) : IO (CurlResponse × Bool) := do
  let head ← curlHead out
  let told := parseCurlOutput head
  let header (name : String) : String := ((told.headers.find? (·.1 == name)).map (·.2)).getD ""
  if SdkUtility.isEventStream told.status.toFloat (header "content-type") then
    if let some n := most then
      let takes := if (header "content-length").toNat?.getD 0 > n then 0 else n + 1
      let got ← curlTake out takes
      let some text := cutText got | throw (IO.userError "an event stream that is not UTF-8 text")
      return ({ told with body := text }, got.size < takes)
  pure (parseCurlOutput (head ++ (← out.readToEnd)), true)

/-- Run curl over one request's config, given on its standard input. A
    response that is not read to its end stops it. -/
def curlRun (config : String) (most : Option Nat := none) : IO CurlResponse := do
  let curl ← do
    let (stdin, curl) ← (← IO.Process.spawn
      { cmd := "curl", args := curlArgs, stdin := .piped, stdout := .piped, stderr := .piped }).takeStdin
    stdin.putStr config
    stdin.flush
    pure curl
  let said ← IO.asTask curl.stderr.readToEnd Task.Priority.dedicated
  let read ← EIO.toBaseIO (curlRead curl.stdout most)
  let whole := match read with
    | .ok (_, whole) => whole
    | .error _ => false
  unless whole do
    try curl.kill catch _ => pure ()
  let code ← curl.wait
  let (response, _) ← IO.ofExcept read
  if whole && code != 0 then
    throw (IO.userError s!"curl failed ({code}): {(← IO.ofExcept said.get).trimAscii}")
  pure response

/-- A body the config cannot carry travels in a temporary file, removed
    however the request ends. -/
def curlFetch (method url : String) (headers : Array (String × String))
    (body : Option String) (timeoutSec : Float) (proxy : String) (noproxy : String := "")
    (most : Option Nat := none) : IO CurlResponse := do
  let secs := if timeoutSec > 0.0 then timeoutSec else 20.0
  let send (b : CurlBody) := curlRun (curlConfig method url secs headers b proxy noproxy) most
  match body with
  | none => send .none
  | some b =>
    if bodyFitsConfig b then send (.inline b)
    else
      -- A curl that cannot read this file sends no body and reports nothing.
      IO.FS.withTempFile fun h path => do
        h.putStr b
        h.flush
        send (.file path.toString)

/-- The fetchdef's header map as wire pairs. A null sends nothing. -/
def headerPairs (headersV : Value) : SIO (Array (String × String)) := do
  let mut headers : Array (String × String) := #[]
  if SdkUtility.isMapV headersV then
    for k in (← keysof headersV) do
      let v ← gp headersV k
      if !(isNullish v) then headers := headers.push (k, ← SdkUtility.headerValue k v)
  pure headers

/-- Several CDNs refuse a library's own agent, so a request without one
    carries the browser-shaped agent the other targets send. -/
def defaultUserAgent : String := "Mozilla/5.0 (compatible; ProjectNameSDK/1.0)"

/-- The pairs to send, with the default agent when the fetchdef names none,
    recorded with its headers so an error can name it. -/
def sentHeaders (fetchdef : Value) : SIO (Array (String × String)) := do
  let headers ← headerPairs (← gp fetchdef "headers")
  if headers.any (fun kv => kv.1.toLower == "user-agent") then return headers
  let hv ← gp fetchdef "headers"
  let hv ← if SdkUtility.isMapV hv then pure hv else do
    let m ← emptyMap
    SdkUtility.sp fetchdef "headers" m
    pure m
  SdkUtility.sp hv "user-agent" (.str defaultUserAgent)
  pure (headers.push ("user-agent", defaultUserAgent))

/-- A body that is neither blank nor one JSON value. -/
def bodyUnreadable (body : String) : Bool :=
  !(body.all Char.isWhitespace) && !(SdkJson.jsonValid body)

/-- Decode a readable body: as JSON when the server says so or it looks like
    JSON; a scalar sent as anything else stays text. -/
def readBody (headers : Value) (body : String) : SIO Value := do
  let ct := (asStr (← gp headers "content-type")).toLower
  let first := SdkJson.firstChar body
  if first.isNone then pure .noval
  else if (ct.splitOn "json").length > 1 || first == some '{' || first == some '[' then
    SdkJson.jsonRead body
  else pure (.str body)

/-- The base transport: curl for a live client. `timeout`, in milliseconds,
    `proxy` and `noproxy` are the fetchdef fields the timeout and proxy
    features set. A failed curl is a transport error, not a thrown exception,
    so retry sees it. -/
def liveFetcher : SdkFeature.Fetcher := fun ctx url fetchdef => do
  let method := asStr (← gp fetchdef "method")
  if let some refusal := (← SdkUtility.getOnlyRefusal url method) then
    return (.noval, some refusal)
  let bodyStr ← SdkUtility.bodyText (← gp ctx "point") (← gp fetchdef "body")
  let headers ← sentHeaders fetchdef
  let secs := match (← gp fetchdef "timeout") with | .num n => n / 1000.0 | _ => 0.0
  let proxy ← gpS fetchdef "proxy"
  let noproxy ← gpS fetchdef "noproxy"
  let events ← SdkUtility.takesEvents ctx
  let most ← if events then some <$> SdkUtility.maxBuffer ctx else pure none
  try
    let r ← curlFetch (if method == "" then "GET" else method) url headers bodyStr secs proxy
      noproxy most
    let hmap ← emptyMap
    for (k, v) in r.headers do
      SdkUtility.sp hmap k (.str v)
    -- A body that is not JSON is marked, and kept as its text for the error.
    let unreadable := bodyUnreadable r.body
    let streamed := events && SdkUtility.isEventStream r.status.toFloat (← gpS hmap "content-type")
    let bodyV ← if unreadable || streamed then pure (Value.str r.body) else readBody hmap r.body
    let resp ← newMap #[("status", .num r.status.toFloat), ("statusText", .str r.statusText),
                        ("body", bodyV), ("headers", hmap), ("unreadable", .bool unreadable)]
    pure (resp, none)
  catch e =>
    let resp ← newMap #[("status", .num (-1.0)), ("statusText", .str ""),
                        ("headers", ← emptyMap)]
    pure (resp, some (← SdkUtility.mkErr "request_transport" (toString e)))

-- ---------------------------------------------------------------------------
-- Test mode: an in-memory mock transport.
--
-- The `test` feature of the other targets seeds an entity store and answers
-- operations from it, so entity behaviour is verifiable with no server. The
-- store is `client.store.<entity>` : a map of id -> entity.
-- ---------------------------------------------------------------------------

/-- A record's id is its map key, so a number reads as its text. -/
def idText : Value → String
  | .num n => numToString n
  | .bool b => toString b
  | v => asStr v

/-- Whether a record's value is the one a call gives, which either may hold as
    a number or as its text. -/
def sameId (held want : Value) : Bool :=
  let text := idText want
  held == want || (text != "" && idText held == text)

/-- Deterministic id for created entities (no clock/RNG in Lean). -/
def nextTestId (store : Value) : SIO String := do
  let n ← gp store "__seq__"
  let i := (match n with | .num f => f | _ => 0.0) + 1.0
  let _ ← setprop store (.str "__seq__") (.num i)
  pure ("t" ++ numToString i)

/-- The names of the arguments of one kind that a point requires. -/
def requiredNames (point : Value) (kind : String) : SIO (Array String) := do
  let mut out : Array String := #[]
  for a in (← SdkUtility.argDefs point kind) do
    if (← gp a "reqd") == .bool true then out := out.push (← gpS a "name")
  pure out

def actionOf (point : Value) : SIO Value := do gp (← gp point "select") "$action"

/-- An operation's own endpoints: those no action names, or all where each has
    one. -/
def ownPoints (points : Array Value) : SIO (Array Value) := do
  let plain ← points.filterM fun pt => do pure (isNv (← actionOf pt))
  pure (if plain.isEmpty then points else plain)

/-- The parameter a record is found by in its entity's routes: the last part
    of the canonical (non-action) path, else that point's one required query
    parameter, else the last parameter of any path, else `id`. -/
def routeIdField (config : Value) (entName : String) : SIO String := do
  let ops ← gp (← gp (← gp config "entity") entName) "op"
  let inner (s : String) : String := ((s.drop 1).dropEnd 1).toString
  let mut fallback := ""
  for opname in #["load", "remove", "update", "patch"] do
    let points ← listItemsOf (← gp (← gp ops opname) "points")
    if points.isEmpty then continue
    let best ← SdkUtility.ownPoint (← ownPoints points)
    let parts := (← listItemsOf (← gp best "parts")).map asStr
    if let some last := parts.back? then
      if last.startsWith "{" then return inner last
    let reqd ← requiredNames best "query"
    if reqd.size == 1 then return reqd[0]!
    if fallback == "" then
      fallback := ((parts.reverse.find? (·.startsWith "{")).map inner).getD ""
  pure (if fallback == "" then "id" else fallback)

/-- An entity's declared identity field, where it is another than `id`. -/
def declaredIdField (config : Value) (entName : String) : SIO String := do
  let field ← gpS (← gp (← gp (← gp config "entity") entName) "id") "field"
  pure (if field == "id" then "" else field)

/-- The keys besides `id` a record is found by: its entity's declared
    identity field, then its routes' own parameter. -/
def ownIdFields (config : Value) (entName : String) : SIO (Array String) := do
  let declared ← declaredIdField config entName
  let route ← routeIdField config entName
  let own := if declared == "" then route else declared
  pure ((if own == route then #[own] else #[own, route]).filter (· != "id"))

/-- The stored records a call means, each with its key: those that hold what it
    gives as the id and for each parameter its entity's own route requires. The
    route it took may require more, and a list may name any field: most records
    of a seed hold no parent, so these rule out only one that holds another
    value. -/
def matching (ctx entmap : Value) (given : Array String) : SIO (Array (String × Value)) := do
  let op ← gp ctx "op"
  let opName ← gpS op "name"
  let config ← gp (← gp ctx "client") "config"
  let entity ← gp (← gp config "entity") (← gpS op "entity")
  let located ← gp (← gp entity "id") "from"
  let points ← listItemsOf (← gp (← gp (← gp entity "op") opName) "points")
  let own ← if points.isEmpty then pure Value.noval else SdkUtility.ownPoint (← ownPoints points)
  let point ← gp ctx "point"
  let action ← actionOf point
  let asked := (← requiredNames own "params") ++ (← requiredNames own "query")
  let routed := (← requiredNames point "params") ++ (← requiredNames point "query")
  let named := if !(isNv action) then #[] else if opName == "list" then routed ++ given else routed
  let valued (names : Array String) : SIO (Array (String × Value)) := do
    let mut out : Array (String × Value) := #[]
    for name in names do
      let v ← SdkUtility.paramValue ctx point name
      if !(isNv v) then out := out.push (name, v)
    pure out
  let must ← valued (given.filter fun k => k == "id" || asked.contains k)
  let may ← valued (named.filter (· != "id"))
  let heldAt (ent : Value) (name : String) : SIO (Array Value) := do
    let path ← gpS located name
    let nested ← if path == "" then pure Value.noval else getpath ent (.str path)
    pure (#[← gp ent name, nested].filter fun v => !(isNv v) && !(isnode v))
  let mut out : Array (String × Value) := #[]
  for key in (← keysof entmap) do
    let ent ← gp entmap key
    let mut means := SdkUtility.isMapV ent
    for (name, want) in must do
      let held ← heldAt ent name
      if !(held.any (sameId · want)) then means := false
    for (name, want) in may do
      let held ← heldAt ent name
      if !(held.isEmpty || isnode want || held.any (sameId · want)) then means := false
    if means then out := out.push (key, ent)
  pure out

/-- Writes what a call gives into a stored record: a map name by name, a list
    whole. -/
partial def takeOver (held given : Value) : SIO Unit := do
  for (key, val) in (← mapEntriesOf given) do
    let old ← gp held key
    if SdkUtility.isMapV val && SdkUtility.isMapV old then takeOver old val
    else SdkUtility.sp held key val

/-- What the store answers a call with, or none where it holds no record the
    call means. A record keeps no `$body`, which is for the wire alone, and no
    `$action`. An action has an endpoint of its own: it writes into the record
    its id names, and a remove by one leaves that record. -/
def mockOp (ctx : Value) : SIO (Option Value) := do
  let client ← gp ctx "client"
  let store ← gp client "store"
  let entityName ← gpS (← gp ctx "op") "entity"
  let entmap ← SdkUtility.gpMap store entityName
  let sent ← clone (← SdkUtility.asMap (← gp ctx "reqdata"))
  SdkUtility.dp sent "$body"
  SdkUtility.dp sent "$action"
  let action ← actionOf (← gp ctx "point")
  let asked ← keysof (← gp ctx "reqmatch")
  let given := asked ++ (← keysof sent).filter (!asked.contains ·)
  match (← gpS (← gp ctx "op") "name") with
  | "list" => do
    let found ← matching ctx entmap given
    return some (← clone (← newList (found.map (·.2))))
  | "load" => do
    let found ← matching ctx entmap given
    match found[0]? with
    | some (_, ent) => return some (← clone ent)
    | none => return none
  | "remove" => do
    let found ← matching ctx entmap given
    if isNv action then
      if let some (key, _) := found[0]? then SdkUtility.dp entmap key
    return some (← emptyMap)
  | "create" => do
    let wanted ← SdkUtility.paramValue ctx (← gp ctx "point") "id"
    let eid ← if idText wanted != "" then pure wanted else Value.str <$> nextTestId store
    SdkUtility.sp sent "id" eid
    let held ← if isNv action then pure Value.noval else gp entmap (idText eid)
    if SdkUtility.isMapV held then
      takeOver held sent
      return some (← clone held)
    for f in (← ownIdFields (← gp client "config") entityName) do
      if isNv (← gp sent f) then SdkUtility.sp sent f eid
    SdkUtility.sp entmap (idText eid) sent
    return some (← clone sent)
  | "update" | "patch" => do
    let found ← matching ctx entmap given
    match found[0]? with
    | some (_, ent) => do
      takeOver ent sent
      return some (← clone ent)
    | none => return none
  | _ => return none

/-- The key a list's response transform
    ["`$EACH`", "body", {"`$MERGE`": "`.<key>`"}] reads each item's record
    under; empty for any other transform. -/
def itemEnvelopeKey (restf : Value) : SIO String := do
  let spec ← listItemsOf restf
  if spec.size != 3 || asStr spec[0]! != "`$EACH`" || asStr spec[1]! != "body" then pure ""
  else
    let merge := asStr (← gp spec[2]! "`$MERGE`")
    if merge.startsWith "`." && merge.endsWith "`" && merge.length > 3 then
      let key := ((merge.drop 2).dropEnd 1).toString
      if key.any (fun c => c == '.' || c == '`' || c == '$') then pure "" else pure key
    else pure ""

/-- THE MOCK HAS TO AGREE WITH THE MODEL. A point carrying
    `transform.res: `body.item`` describes an API that answers {"item": {...}}
    and the response transform unwraps that key on the way back. Returning the
    bare payload means the transform unwraps a property that is not there and
    the caller gets nothing. Mirrors the go/ts/lua/php mocks. -/
def mockEnvelope (ctx : Value) (data : Value) : SIO Value := do
  if isNv data then pure data else do
    let tm ← gp (← gp ctx "point") "transform"
    let restf ← gp tm "res"
    let key ← itemEnvelopeKey restf
    if !key.isEmpty && (match data with | .list _ => true | _ => false) then do
      let items ← listItemsOf data
      newList (← items.mapM fun item => newMap #[(key, item)])
    else do
      let spec := asStr restf
      if spec.startsWith "`body." && spec.endsWith "`" && spec.length > 7 then
        let inner := ((spec.drop 6).dropEnd 1).toString
        if inner.isEmpty then pure data
        else (inner.splitOn ".").foldrM (fun seg acc => newMap #[(seg, acc)]) data
      else pure data

/-- The base transport in test mode: answer from the seeded store, and 404
    where a load, an update or a patch finds no record. -/
def testFetcher : SdkFeature.Fetcher := fun ctx _url _fetchdef => do
  let headers ← emptyMap
  match (← mockOp ctx) with
  | some out => do
    let payload ← mockEnvelope ctx out
    let resp ← newMap #[("status", .num 200.0), ("statusText", .str "OK"),
                        ("body", payload), ("headers", headers)]
    pure (resp, none)
  | none => do
    let resp ← newMap #[("status", .num 404.0), ("statusText", .str "Not found"),
                        ("headers", headers)]
    pure (resp, none)

-- ---------------------------------------------------------------------------
-- Feature wiring
--
-- The client carries: `featureopts` (name -> options, in each feature's own
-- model's shape), `features` (registry
-- indices, in add order) and `fetcher` (the head of the transport chain). Each
-- active feature's `init` wraps the current fetcher, so the LAST feature added
-- is outermost; the base of the chain is the mock (test mode) or curl (live).
-- ---------------------------------------------------------------------------

/-- What a fetcher throws, carried as an error it returns: that is the shape
    the features around a transport and the stages after it read. -/
def carried (fetch : SdkFeature.Fetcher) : SdkFeature.Fetcher := fun ctx url fetchdef => do
  try fetch ctx url fetchdef
  catch e => pure (.noval, some (← SdkUtility.mkErr "request_fetch" (toString e)))

/-- Construct and initialise every configured feature for this client, over
    the given BASE transport (the innermost fetcher every feature wraps). -/
def initFeaturesWith (client : Value) (baseF : SdkFeature.Fetcher) : SIO Unit := do
  SdkFeature.setFetcher client (carried baseF)
  SdkFeature.setBaseFetcher client (carried baseF)
  let ctx ← newMap #[("client", client)]
  let fo ← emptyMap
  let mut ids : Array Value := #[]
  for name in SdkFeatures.featureNames do
    let opts ← SdkOption.featureOptions client name
    if !(← keysof opts).isEmpty then SdkUtility.sp fo name opts
    if (← SdkFeature.optActive opts) then do
      let f ← SdkFeatures.makeFeature name
      let id ← SdkFeature.registerFeature f
      ids := ids.push (.num id.toFloat)
      f.init ctx opts
  -- A name the catalog does not carry keeps its options, for a feature added
  -- to the client after construction.
  for name in (← keysof (← SdkOption.option client "feature")) do
    if !SdkFeatures.featureNames.contains name then
      SdkUtility.sp fo name (← SdkOption.featureOptions client name)
  SdkUtility.sp client "featureopts" fo
  SdkUtility.sp client "features" (← newList ids)

/-- Construct and initialise every configured feature for this client: the
    base transport is the seeded store in test mode, curl otherwise. -/
def initFeatures (client : Value) : SIO Unit := do
  let baseF := if (← gpS client "mode") == "test" then testFetcher else liveFetcher
  initFeaturesWith client baseF

-- ---------------------------------------------------------------------------
-- The generic operation, with feature hooks at every pipeline stage.
-- ---------------------------------------------------------------------------

/-- The error exit shared by every stage: the shaped error is exposed on
    `ctrl.err` (the thrown IO error carries only its message), features see
    the failure through PreUnexpected, and the caller's `ctrl.throw: false`
    turns the throw into a plain return. -/
def failOp (client ctx : Value) (errv : Value) : SIO Value := do
  let result ← gp ctx "result"
  SdkUtility.sp result "ok" (.bool false)
  let e ← SdkUtility.makeError ctx errv
  let orig ← if (← SdkUtility.isErrV errv) then pure errv else gp result "err"
  let code ← gpS orig "code"
  if code != "" then SdkUtility.sp e "code" (← SdkUtility.clean ctx (.str code))
  SdkUtility.sp e "status" (← gp result "status")
  SdkUtility.sp e "result" (← SdkUtility.clean ctx result)
  SdkUtility.sp e "spec" (← SdkUtility.clean ctx (← gp ctx "spec"))
  let ctrl ← gp ctx "ctrl"
  SdkUtility.sp ctrl "err" e
  -- A stage error leaves before done, and the record holds the live spec.
  SdkUtility.doneExplain ctx
  let explain ← gp ctrl "explain"
  if SdkUtility.isMapV explain then SdkUtility.sp explain "err" e
  -- Once per operation: runOp fires it for an error that escaped the stages.
  SdkUtility.sp ctx "unexpected" (.bool true)
  SdkFeature.dispatch client "PreUnexpected" ctx
  match (← getpropRaw ctrl "throw") with
  | .bool false => gp result "resdata"
  | _ => throw (IO.userError (← gpS e "message"))

/-- Run the transport chain. A returned or thrown error lands on
    `response.err`, so the result stages and every remaining hook still run
    and the failure is priced, logged and measured like any other. -/
def fetchResponse (fetch : SdkFeature.Fetcher) (ctx : Value) (url : String)
    (fetchdef : Value) : SIO Value := do
  let (resp, ferr) ← carried fetch ctx url fetchdef
  let response ← match resp with
    | .map i => pure (Value.map i)
    | _ => newMap #[("status", .num (-1.0)), ("statusText", .str ""), ("headers", ← emptyMap)]
  if let some e := ferr then SdkUtility.sp response "err" e
  pure response

/-- A hook may have provided the stage's output on `ctx.out` already. -/
def hookOut (out : Value) (key : String) (make : SIO Value) : SIO Value := do
  let v ← gp out key
  if isNv v then make else pure v

/-- The operation's context, over the caller's own control map: `ctrl.err`
    is where a non-throwing failure is read. -/
def opContext (client : Value) (entityName opName : String)
    (matchV dataV callopts : Value) : SIO Value := do
  let options ← gp client "options"
  let config  ← gp client "config"
  let opcfg ← gp (← gp (← gp (← gp config "entity") entityName) "op") opName
  let op ← SdkUtility.operator (← newMap #[("entity", .str entityName), ("name", .str opName),
                                            ("input", .str (SdkUtility.opInputOf opName)),
                                            ("points", ← gp opcfg "points")])
  let ctrl ← SdkUtility.asMap callopts
  let reqmatch ← SdkUtility.asMap matchV
  let reqdata ← SdkUtility.asMap dataV
  SdkUtility.makeContext (← newMap #[
    ("client", client), ("options", options), ("optable", ← gp client "optable"),
    ("config", config),
    ("opname", .str opName), ("op", op), ("ctrl", ctrl), ("out", ← emptyMap),
    ("reqmatch", reqmatch), ("reqdata", reqdata), ("match", reqmatch), ("data", reqdata)])

def runOpStages (client ctx : Value) (predone : IO.Ref Bool) : SIO Value := do
  let opName ← SdkUtility.opnameOf ctx
  let ctrl ← gp ctx "ctrl"
  let _ ← SdkUtility.makeResult ctx
  let out ← gp ctx "out"
  let explain ← gp ctrl "explain"

  SdkFeature.dispatch client "PrePoint" ctx
  let point ← hookOut out "point" (SdkUtility.makePoint ctx)
  if (← SdkUtility.isErrV point) then return (← failOp client ctx point)
  if isNv point then
    return (← failOp client ctx (← SdkUtility.mkErr "point_no_points"
      s!"Operation \"{opName}\" has no endpoint definitions."))
  SdkUtility.sp ctx "point" point

  -- Each stage below is skipped when the hook before it already did the
  -- stage's work, as the four ts stage utilities each are. `out.request`
  -- carries the RESPONSE, which is what ts's makeRequest returns: providing
  -- it stands in for the whole transport step, url and fetchdef included.
  SdkFeature.dispatch client "PreSpec" ctx
  let hookspec ← gp out "spec"
  if isNv hookspec then do
    let (_, serr) ← SdkUtility.makeSpec ctx
    if let some e := serr then return (← failOp client ctx e)
  else SdkUtility.sp ctx "spec" hookspec
  let spec ← gp ctx "spec"

  SdkFeature.dispatch client "PreRequest" ctx
  let mut response ← gp out "request"
  if isNv response then do
    let _ ← SdkUtility.makeRequest ctx
    let (urlV, uerr) ← SdkUtility.makeUrl ctx
    if let some e := uerr then return (← failOp client ctx e)
    let url := asStr urlV
    SdkUtility.sp spec "url" (.str url)
    let fetchdef ← SdkUtility.makeFetchDef ctx
    SdkUtility.sp fetchdef "url" (.str url)
    if SdkUtility.isMapV explain then SdkUtility.sp explain "fetchdef" fetchdef
    SdkUtility.sp spec "step" (.str "prerequest")
    response ← fetchResponse (← SdkFeature.getFetcher client) ctx url fetchdef
    SdkUtility.sp spec "step" (.str "postrequest")
  SdkUtility.sp ctx "response" response

  SdkFeature.dispatch client "PreResponse" ctx
  if isNv (← gp out "response") then
    discard <| SdkUtility.makeResponse ctx

  SdkFeature.dispatch client "PreResult" ctx
  if isNv (← gp out "result") then do
    SdkUtility.sp spec "step" (.str "result")
    discard <| SdkUtility.transformResponse ctx
  let result ← gp ctx "result"
  if SdkUtility.isMapV explain then SdkUtility.sp explain "result" result

  predone.set true
  SdkFeature.dispatch client "PreDone" ctx
  SdkUtility.doneExplain ctx
  if SdkUtility.truthy (← gp result "ok") then gp result "resdata"
  else failOp client ctx .noval

/-- What an operation raises of an error that escaped its stages. One a hook
    threw never passed through makeError: it is cleaned, with the explain
    record, and left on `ctrl.err`, where failOp left its own. Under
    `throw: false` nothing is raised. -/
def raised (ctx : Value) (e : IO.Error) : SIO (Option IO.Error) := do
  let ctrl ← gp ctx "ctrl"
  SdkUtility.doneExplain ctx
  let message := SdkUtility.vs (← SdkUtility.clean ctx (.str (toString e)))
  if (← gpS (← gp ctrl "err") "message") != message then
    SdkUtility.sp ctrl "err" (← SdkUtility.mkErr "unexpected" message)
  match (← getpropRaw ctrl "throw") with
  | .bool false => pure none
  | _ => pure (some (IO.userError message))

/-- PreUnexpected fires once for an error that escaped the stages, unless
    failOp has fired it, and what its hook throws replaces the error. PreDone
    runs on every exit, as a `finally` does: a refusal, a failed step or a
    throw leaves before it, so it runs late, and what it throws replaces the
    error too. -/
def runOpBody (client : Value) (entityName opName : String)
    (matchV dataV callopts : Value) : SIO Value := do
  let ctx ← opContext client entityName opName matchV dataV callopts
  let predone ← IO.mkRef false
  let (out, failed) ← try (do pure (← runOpStages client ctx predone, none))
    catch e => do
      let mut err ← raised ctx e
      if !(SdkUtility.truthy (← gp ctx "unexpected")) then
        SdkUtility.sp ctx "unexpected" (.bool true)
        try SdkFeature.dispatch client "PreUnexpected" ctx
        catch e => err ← raised ctx e
      pure (.noval, err)
  if !(← predone.get) then
    try SdkFeature.dispatch client "PreDone" ctx
    catch e => if let some err ← raised ctx e then throw err
  if let some err := failed then throw err
  pure out

/-- One operation, in a `scope`: the nodes it made are released when it
    returns, except those its result holds and those it wrote into older
    nodes (the caller's options, the client's feature records). A scope
    releases nothing when its body throws, so the error is carried out as
    Lean data and raised again after the scope has closed. -/
def runOp (client : Value) (entityName opName : String)
    (matchV dataV callopts : Value) : SIO Value := do
  let failed ← IO.mkRef (none : Option IO.Error)
  let out ← scope (try runOpBody client entityName opName matchV dataV callopts
    catch e => do failed.set (some e); pure .noval)
  match ← failed.get with
  | some e => throw e
  | none => pure out

-- Entity operation wrappers. An absent match or data is made empty inside
-- the operation's scope, not here, where nothing would release it.
def opList   (c : Value) (e : String) (m co : Value) : SIO Value := runOp c e "list"   m .noval co
def opLoad   (c : Value) (e : String) (m co : Value) : SIO Value := runOp c e "load"   m .noval co
def opCreate (c : Value) (e : String) (d co : Value) : SIO Value := runOp c e "create" .noval d co
def opUpdate (c : Value) (e : String) (m d co : Value) : SIO Value := runOp c e "update" m d co
def opPatch  (c : Value) (e : String) (m d co : Value) : SIO Value := runOp c e "patch"  m d co
def opRemove (c : Value) (e : String) (m co : Value) : SIO Value := runOp c e "remove" m .noval co

/-- The config each client made in a context reads: parsed once for each
    context and config text, then shared, since no client writes to it. A
    context is known here by its `injectHandlerFid` cell, which holds only a
    number: a module-level ref marks what it keeps as shared across threads,
    and a cell that reached the context's heap would copy the heap on every
    write. The eight most recent pairs are kept. -/
initialize sharedConfigs : IO.Ref (Array (IO.Ref Nat × String × Value)) ← IO.mkRef #[]

/-- Whether a node can still be read: the scope that made it may have ended. -/
def nodeLives (v : Value) : SIO Bool := do
  try
    let _ ← mapEntriesOf v
    pure true
  catch _ => pure false

def sharedConfig (configJson : String) : SIO Value := do
  let key := (← read).injectHandlerFid
  for (cell, json, config) in (← sharedConfigs.get) do
    if (← cell.ptrEq key) && json == configJson && (← nodeLives config) then return config
  let config ← SdkJson.jsonRead configJson
  sharedConfigs.modify fun kept =>
    (kept.extract (kept.size + 1 - 8) kept.size).push (key, configJson, config)
  pure config

/-- The client value: options resolved through makeOptions, then read once
    into the table every later read takes them from. A test client is one
    `testSdk` builds, in test mode whatever its options say. -/
def mkClientBase (options config : Value) (mode : String) : SIO Value := do
  let r ← SdkUtility.resolveOptions config options mode
  -- The registry and the table sit beside the options, which are a copy:
  -- a caller holds the client, and a write to its options changes nothing.
  -- `held` is the copy `Sdk.options` serves.
  newMap #[("options", ← clone r.opts), ("held", ← clone r.opts), ("optable", r.table),
           ("cleancfg", r.cleancfg), ("config", config), ("mode", .str mode)]

/-- The store a test client answers from, seeded with these records by
    entity and key: each is found by its key, under `id` and its entity's own
    id fields. A seed that says what its route's parameter holds keeps it. -/
def seedStore (c existing : Value) : SIO Unit := do
  let config ← gp c "config"
  let store ← (match existing with
    | .map _ => clone existing
    | _ => emptyMap)
  for entName in (← keysof store) do
    let declared ← declaredIdField config entName
    let own ← ownIdFields config entName
    let recs ← gp store entName
    for key in (← keysof recs) do
      let r ← gp recs key
      if SdkUtility.isMapV r then
        SdkUtility.sp r "id" (.str key)
        for f in own do
          if f == declared || isNv (← gp r f) then SdkUtility.sp r f (.str key)
  SdkUtility.sp c "store" store

/-- A client of these options over `base`, else the SDK's own transport.
    Where they switch the test feature on, as `test.active` does unless the
    caller switched the feature off, it is the test client `testSdk` builds:
    its store, seeded with the feature's own entity records, answers in place
    of any transport. Otherwise it is live. -/
def mkClientOf (options config : Value) (base : Option SdkFeature.Fetcher := none) :
    SIO Value := do
  let c ← mkClientBase options config "live"
  let opts ← gp c "options"
  if (← SdkOption.readIn opts "feature.test.active") == .bool true then
    SdkUtility.sp c "mode" (.str "test")
    seedStore c (← SdkOption.readIn opts "feature.test.entity")
    initFeatures c
  else
    match base with
    | some b => initFeaturesWith c b
    | none => initFeatures c
  pure c

/-- Build a client Value from options + config JSON strings. -/
def mkClient (optionsJson configJson : String) : SIO Value := do
  mkClientOf (← SdkJson.jsonRead optionsJson) (← sharedConfig configJson)

/-- Build a client from an options `Value` (the generated `newSdk` entry). -/
def mkClientV (options : Value) (configJson : String) : SIO Value := do
  mkClientOf options (← sharedConfig configJson)

/-- A client over a caller-supplied base transport.

    The lean spelling of the `options.utility.fetcher` seam every dynamically
    typed target honours: a struct `Value` cannot carry a closure, so the
    transport is a constructor argument instead of an option. Every feature
    wraps `base` exactly as it wraps curl, which is what lets a shipped test
    drive a live client and count what reaches the wire. Options switching the
    test feature on make it the test client, whose store answers in place of
    `base`, as the feature's mock replaces a caller's fetcher in ts. -/
def mkClientWith (options : Value) (configJson : String) (base : SdkFeature.Fetcher)
    : SIO Value := do
  mkClientOf options (← sharedConfig configJson) (some base)

/-- A test-mode client: operations are answered from an in-memory store seeded
    with the entity test data, so entity behaviour is verifiable offline. Each
    seeded record is found by its key, under `id` and its entity's own id
    fields. -/
def mkTestClientV (options : Value) (configJson : String) (seed : Value) : SIO Value := do
  let c ← mkClientBase options (← sharedConfig configJson) "test"
  seedStore c (← gp seed "existing")
  initFeatures c
  pure c

end SdkRuntime
