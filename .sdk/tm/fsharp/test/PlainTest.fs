// ProjectName SDK test: what the values that a call passes go out as, in a path, a
// query, a header, a cookie and a body, and what is refused.

module ProjectNameSdk.Test.PlainTest

open System
open System.Collections
open System.Collections.Generic
open System.Collections.Specialized
open System.Diagnostics
open System.IO
open System.Net
open System.Net.Http
open System.Numerics
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.Json.Serialization
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

let private day = DateTime(2026, 1, 2, 3, 4, 5, DateTimeKind.Utc)

type private Level =
    | Low = 0
    | High = 1

[<JsonConverter(typeof<JsonStringEnumConverter>)>]
type private Named =
    | Low = 0
    | High = 1

type private Home =
    { Street: string
      Since: DateOnly
      Pair: int * string
      Key: byte[]
      Floor: int option }

type private Status =
    | Open
    | Shut of since: DateTime

type private Id = Id of string

[<Struct>]
type private Count = Count of int

type private Colour =
    | Red
    | Green

    override this.ToString() =
        match this with
        | Red -> "red"
        | Green -> "green"

type private Order =
    { Id: Id
      Status: Status
      Lines: Count list }

/// An id of a program's own type.
type private OwnKey(low: int) =
    member _.Low = low
    override _.ToString() = $"own {low}"

type private BelowKey(low: int, n: int) =
    inherit OwnKey(low)
    member _.N = n

[<Struct>]
type private OwnPair =
    { From: int
      To: int }

    override this.ToString() = $"{this.From}.{this.To}"

type private OwnNote =
    { Low: int }

    override this.ToString() = $"note {this.Low}"

type private OwnShut() =
    let low = 7
    override _.ToString() = $"shut {low}"

type private OwnTags(tags: string list) =
    inherit List<string>(tags)
    override _.ToString() = "tags"

type private HexForm() =
    inherit JsonConverter<OwnHex>()
    override _.Read(_, _, _) = raise (NotSupportedException())
    override _.Write(writer, value, _) = writer.WriteStringValue $"%x{value.N}"

and [<JsonConverter(typeof<HexForm>)>] private OwnHex(n: int) =
    member _.N = n
    override _.ToString() = $"hex {n}"

type private Spread = { Of: int; Up: int }

type private Holder =
    { Id: OwnKey
      N: int
      All: OwnKey list
      With: obj }

/// The text of one that holds itself has no end.
type private Ring = { mutable Next: Ring option }

/// The body that a request of a point goes out with, or the error's code and message.
let private sentBody (point: (string * obj) list) (body: obj) : obj =
    let ctx = context "create" []
    ctx.Point <- mapOf point
    ctx.Spec <- posting body

    try
        held "body" (makeFetchDef ctx)
    with :? ProjectNameError as err ->
        $"{err.Code} {err.Message}"

/// Maps that each hold all of them.
let private linked () : Props =
    let all = List.init 40 (fun _ -> Props())

    for one in all do
        one["near"] <- listOf (List.map box all)

    all.Head

/// Each way that an SDK's own types and a program's F# types are written as JSON.
let private forms: (obj * string) list =
    let id = Guid.NewGuid()
    let named = NameValueCollection()
    named.Add("a", "1")
    named.Add("a", "2")
    named.Add("b", "3")
    let table = Hashtable()
    table["a"] <- [| true |]

    [ day, "\"2026-01-02T03:04:05Z\""
      DateTimeOffset(day).ToOffset(TimeSpan.FromHours 9.0), "\"2026-01-02T12:04:05+09:00\""
      DateOnly(2026, 1, 2), "\"2026-01-02\""
      TimeOnly(3, 0), "\"03:00:00\""
      TimeSpan.FromSeconds 90.0, "\"00:01:30\""
      id, $"\"{id}\""
      Uri "http://h/a", "\"http://h/a\""
      'c', "\"c\""
      StringBuilder "text", "\"text\""
      HttpMethod.Post, "\"POST\""
      Level.High, "1"
      Named.High, "\"High\""
      1.10m, "1.10"
      BigInteger.Parse "123456789012345678901234567890", "123456789012345678901234567890"
      [| 1; 2 |], "[1,2]"
      HashSet [ "a" ], "[\"a\"]"
      seq { 1..2 }, "[1,2]"
      List [ "a" ], "[\"a\"]"
      (1, "a"), "[1,\"a\"]"
      struct (1, day), "[1,\"2026-01-02T03:04:05Z\"]"
      dict [ 5, "a" ], "{\"5\":\"a\"}"
      dict [ Level.High, day ], "{\"High\":\"2026-01-02T03:04:05Z\"}"
      table, "{\"a\":[true]}"
      named, "{\"a\":[\"1\",\"2\"],\"b\":\"3\"}"
      {| a = 1; at = day |}, "{\"a\":1,\"at\":\"2026-01-02T03:04:05Z\"}"
      { Street = "s"
        Since = DateOnly(2026, 1, 2)
        Pair = (1, "a")
        Key = [| 1uy |]
        Floor = None },
      "{\"Street\":\"s\",\"Since\":\"2026-01-02\",\"Pair\":[1,\"a\"],\"Key\":\"AQ==\",\"Floor\":null}"
      JsonNode.Parse "{\"n\":[1,2.5]}", "{\"n\":[1,2.5]}"
      IPAddress.Parse "10.0.0.1", "\"10.0.0.1\""
      TimeZoneInfo.Utc, "\"UTC\""
      IPEndPoint(IPAddress.Loopback, 80), "\"127.0.0.1:80\""
      IPNetwork.Parse "10.0.0.0/8", "\"10.0.0.0/8\""
      {| n = BigInteger.Parse "77"
         to' = IPAddress.IPv6Loopback
         zone = TimeZoneInfo.Utc |},
      "{\"n\":77,\"to'\":\"::1\",\"zone\":\"UTC\"}"
      // F#'s own.
      [ 1; 2 ], "[1,2]"
      [ "a", 1; "b", 2 ], "{\"a\":1,\"b\":2}"
      Map [ "a", 1 ], "{\"a\":1}"
      Set [ "b"; "a" ], "[\"a\",\"b\"]"
      Some 5, "5"
      ValueSome "a", "\"a\""
      [ Some 1; None ], "[1,null]"
      Open, "\"Open\""
      Green, "\"green\""
      Id "p1", "\"p1\""
      Count 3, "3"
      [ Id "p1"; Id "p2" ], "[\"p1\",\"p2\"]"
      Map [ Id "p1", Red ], "{\"p1\":\"red\"}"
      { Id = Id "p1"; Status = Open; Lines = [ Count 1; Count 2 ] }, "{\"Id\":\"p1\",\"Status\":\"Open\",\"Lines\":[1,2]}" ]

let values =
    suite
        "plain: a value of a call"
        [ test "it is read as the one JSON has for it" (fun () ->
              for value, want in forms do
                  equal want (jsonBody value true)
                  equal $"{{\"deep\":[{want},null]}}" (jsonBody (mapOf [ "deep", listOf [ value; null ] ]) true)

              printfn $"plain: read {forms.Length} value(s)")
          test "a map, bytes and a stream that need no change stay the same object" (fun () ->
              let bytes = [| 1uy |]
              use stream = new MemoryStream(bytes)

              let given =
                  mapOf
                      [ "a", 1
                        "b", listOf [ mapOf [ "c", 2.5 ] ]
                        "bytes", bytes
                        "stream", stream
                        "none", null ]

              check "the map is another" (same given (plain given))
              let changed = plain (mapOf [ "bytes", bytes; "at", day ])
              check "the bytes are others" (same bytes (prop "bytes" changed))
              equal "2026-01-02T03:04:05Z" (prop "at" changed))
          test "an operation reads its match and its data so" (fun () ->
              let ctx =
                  Context(
                      mapOf
                          [ "opname", "update"
                            "reqdata", mapOf [ "due", day; "tags", [| "a" |] ]
                            "reqmatch", mapOf [ "id", Named.High ] ],
                      null
                  )

              equal (mapOf [ "due", "2026-01-02T03:04:05Z"; "tags", items [ "a" ] ]) ctx.Reqdata
              equal "High" ctx.Reqmatch["id"])
          test "a raw body that holds bytes is no list of values" (fun () ->
              let bytes = [| 1uy; 2uy |]

              for body in [ box (List [ bytes ]); ArraySegment bytes; ReadOnlyMemory bytes ] do
                  let ctx = Context(mapOf [ "opname", "create"; "reqdata", mapOf [ "at", day; RawBody, body ] ], null)
                  equal "2026-01-02T03:04:05Z" ctx.Reqdata["at"]
                  check "the body is another" (same body ctx.Reqdata[RawBody])) ]

let bodies =
    suite
        "plain: a body"
        [ test "it is written as JSON, and a text goes as it is" (fun () ->
              for body, want in
                  [ box {| at = day; nums = [ 1.0; 0.5 ] |}, "{\"at\":\"2026-01-02T03:04:05Z\",\"nums\":[1,0.5]}"
                    Set [ 5 ], "[5]"
                    5, "5"
                    false, "false"
                    "a=1", "a=1"
                    StringBuilder "a=1", "a=1"
                    mapOf [ "key", [| 1uy |] ], "{\"key\":\"AQ==\"}" ] do
                  equal want (sentBody [] body))
          test "a value that JSON has no form for is refused, and the error names its place" (fun () ->
              let loop = mapOf [ "n", 1 ]
              loop["self"] <- loop
              let shut = Shut day

              for body, want in
                  [ mapOf [ "items", listOf [ mapOf [ "v", box ignore<int> ] ] ], "\"items.0.v\" has no JSON form ("
                    mapOf [ "n", nan ], "\"n\" has no JSON form (System.Double)"
                    mapOf [ "file", Stream.Null ], "\"file\" has no JSON form ("
                    mapOf [ "form", new StringContent "" ], "\"form\" has no JSON form (System.Net.Http.StringContent)"
                    mapOf [ "status", shut ], $"\"status\" has no JSON form ({shut.GetType()})"
                    loop, "\"self\" has no JSON form (a circular reference)" ] do
                  let said = string (sentBody [] body)
                  check $"another code: {said}" (said.StartsWith "request_body_encode ")
                  contains $"request body: the value of {want}" said)
          test "each of many maps that hold each other is read once" (fun () ->
              let want (place: string) = $"the value of \"{place}\" has no JSON form (a circular reference)"
              let watch = Stopwatch.StartNew()
              contains (want "near.0") (string (sentBody [] (linked ())))
              let sdk = Driven([ "transform", mapOf [ "req", "`reqdata`" ] ], [], (fun () -> answer 200 [] null))

              // The second body of each operation is one that a hook sets.
              for op in writesOf sdk do
                  for hooked in [ false; true ] do
                      sdk.Hooks["PreRequest"] <-
                          fun ctx ->
                              if hooked then
                                  ctx.Spec.Body <- linked ()

                      // The call's pairs make another map than the one that is linked.
                      let given, place = if hooked then [], "near.0" else pairs (linked ()), "near.0.near"
                      contains (want place) (refused "request_body_encode" (fun () -> sdk.Run(op, given))).Message

              equal 0 sdk.Sent.Count
              check $"it took {watch.Elapsed}" (watch.Elapsed < TimeSpan.FromSeconds 5.0))
          test "one that JSON has no form for as a whole is the transport's to send" (fun () ->
              let client = client [ "base", "http://127.0.0.1:1"; "auth", off ]

              for body in
                  [ box typeof<string>
                    new StringContent "a=1"
                    new MultipartFormDataContent()
                    ArraySegment [| 1uy |]
                    ReadOnlyMemory [| 1uy |] ] do
                  check $"another body: {body}" (same body (sentBody [] body))
                  let res = client.Direct [ "path", "a"; "method", "POST"; "body", body ]
                  equal "request_body_encode" (codeOf (held "err" res))

              let declared = [ "body", box (kindOf "json") ]
              let said = string (sentBody declared (new StringContent "a=1"))
              check $"another code: {said}" (said.StartsWith "request_body_encode ")) ]

// ---- a path, a query, a header and a cookie

/// What a direct call sends: its method, its path and one header, or the error's code.
let private ask (options: (string * obj) list) (args: (string * obj) list) : obj list =
    let sent = List<obj>()

    let client =
        once (
            transport (fun url fetchdef ->
                sent.AddRange
                    [ fetchdef["method"]
                      url.Substring(url.LastIndexOf("/x", StringComparison.Ordinal))
                      propAt [ "headers"; "x-a" ] fetchdef ]

                answer 200 [] null)
            :: options
        )

    match held "err" (client.Direct args) with
    | null -> List.ofSeq sent
    | err -> [ codeOf err ]

let private argsOf (headers: obj) (query: obj) (ids: obj) : (string * obj) list =
    [ "path", "x/{id}"; "method", "POST"; "headers", headers; "query", query; "params", ids ]

let private argOf (kind: string) (name: string) (orig: string) : Props =
    mapOf [ "name", name; "orig", orig; "kind", kind ]

/// The cookie header of a call that gives one cookie argument.
let private cookieOf (value: obj) : string =
    let ctx = context "load" []
    ctx.Reqmatch <- mapOf [ "q", plain value ]
    ctx.Point <- mapOf [ "args", mapOf [ "cookie", listOf [ argOf "cookie" "q" "q" ] ] ]
    textOf (held "cookie" (prepareHeaders ctx))

/// What a value goes out as in a path, a query, a header and a cookie.
let private sentIn (value: obj) : string list =
    match ask [] (argsOf [ "x-a", value ] [ "q", value ] [ "id", value ]) with
    | [ _; (:? string as url); header ] ->
        let at = (url + "?").IndexOf '?'
        [ url.Substring(3, at - 3); url.Substring(min url.Length (at + 1)); textOf header; cookieOf value ]
    | other -> List.map show other

let private esc (text: string) : string = StructUtils.escurl text

/// The refusal of an argument: its code, and its text from the value on.
let private refusal (err: exn) : string =
    let at = err.Message.IndexOf("the value of ", StringComparison.Ordinal)
    $"{codeOf err} {err.Message.Substring(max 0 at)}"

let private noText (place: string) (kind: string) : string =
    $"request_param_encode the value of \"{place}\" has no text ({kind})"

/// The query of a request whose one argument is declared so, or the refusal.
let private queryOf (style: string) (explode: bool option) (value: obj) : string =
    let ctx = context "load" []
    let arg = argOf "query" "q" "q"
    arg["style"] <- style
    arg["explode"] <- Option.toObj (Option.map box explode)
    ctx.Point <- mapOf [ "args", mapOf [ "query", listOf [ arg ] ] ]
    ctx.Spec <- Spec(mapOf [ "base", "http://h"; "path", "a"; "query", mapOf [ "q", value ] ])

    try
        let url = makeFetchDef ctx |> held "url" |> textOf
        url.Substring(min url.Length ((url + "?").IndexOf '?' + 1))
    with :? ProjectNameError as err ->
        refusal err

let arguments =
    suite
        "plain: an argument"
        [ test "a direct call takes its names in any form that holds them" (fun () ->
              let want = [ box "POST"; "/x/7?q=1&q=2"; "one" ]
              use request = new HttpRequestMessage()
              request.Headers.Add("x-a", "one")
              let named = NameValueCollection()
              named.Add("x-a", "one")
              let table = Hashtable()
              table["id"] <- "7"

              for headers, query, ids in
                  [ box [ "x-a", "one" ], box [ "q", [ 1; 2 ] ], box [ "id", 7 ]
                    mapOf [ "x-a", "one" ], mapOf [ "q", items [ 1; 2 ] ], mapOf [ "id", 7 ]
                    request.Headers, [ "q", 1; "q", 2 ], {| id = 7 |}
                    dict [ "x-a", "one" ], "q=1&q=2", [| KeyValuePair("id", 7L) |]
                    named, "?q=1&q=2", Map [ "id", 7 ]
                    [ [ "x-a"; "one" ] ], {| q = Set [ 1; 2 ] |}, table ] do
                  equal want (ask [] (argsOf headers query ids))
                  let inControl = argsOf null query ids @ [ "ctrl", mapOf [ "headers", headers ]; "method", HttpMethod.Post ]
                  equal want (ask [] inControl)

              equal [ box "GET"; "/x?z=0&q=1#end"; null ] (ask [] [ "path", "x?z=0#end"; "query", "q=1" ])

              for name in [ "method"; "headers"; "query"; "params"; "body" ] do
                  equal (ask [] [ "path", "x" ]) (ask [] [ "path", "x"; name, null ]))
          test "one that holds no names is refused" (fun () ->
              for name, value in [ "headers", box "X-A: 1"; "query", 5; "params", [ "id" ] ] do
                  equal [ "request_args_invalid" ] (ask [] [ "path", "x"; name, value ]))
          test "a null in a list or a map of the query goes out empty, and a null alone is not sent" (fun () ->
              let query =
                  {| m = {| a = 1; b = (null: obj) |}
                     q = [ "a"; null; "b" ]
                     z = (null: obj) |}

              equal [ box "GET"; "/x?a=1&b=&q=a&q=&q=b"; null ] (ask [] [ "path", "x"; "query", query ]))
          test "a list or a map in a path goes out in the simple style, and an empty one fills nothing" (fun () ->
              for id, want in
                  [ box [ "a"; "b c" ], "a,b%20c"
                    Set [ 1; 2 ], "1,2"
                    {| r = 1
                       g = true
                       n = (null: obj) |},
                    "g,true,r,1"
                    "a,b", "a%2Cb" ] do
                  equal [ box "POST"; $"/x/{want}"; null ] (ask [] (argsOf null null [ "id", id ]))

              equal [ "url_param_missing" ] (ask [] (argsOf null null [ "id", List.empty<int> ])))
          test "a header goes out as text, whatever the call gives" (fun () ->
              for value, want in
                  [ box 5, "5"
                    2.5, "2.5"
                    false, "false"
                    [ box "a"; 1 ], "a,1"
                    {| a = 1 |}, "a,1"
                    day, "2026-01-02T03:04:05Z" ] do
                  equal [ box "POST"; "/x/7"; want ] (ask [] (argsOf [ "x-a", value ] null [ "id", 7 ]))

              let ctx = context "load" []
              ctx.Ctrl.Headers <- mapOf [ "Cookie", items [ "a=1"; "b=2" ] ]
              ctx.Reqmatch <- mapOf [ "tags", items [ "a"; "b" ] ]
              ctx.Point <- mapOf [ "args", mapOf [ "header", listOf [ argOf "header" "tags" "X-Tags" ] ] ]
              let headers = prepareHeaders ctx
              equal (mapOf [ "Cookie", "a=1; b=2"; "x-tags", "a,b" ]) headers)
          test "an object with a text of its own is that text, and its members in a body" (fun () ->
              for value, text, query, body in
                  [ box (OwnKey 7), "own 7", "Low=7", "{\"Low\":7}"
                    BelowKey(7, 2), "own 7", "Low=7&N=2", "{\"N\":2,\"Low\":7}"
                    { From = 1; To = 2 }, "1.2", "From=1&To=2", "{\"From\":1,\"To\":2}"
                    { Low = 7 }, "note 7", "Low=7", "{\"Low\":7}"
                    OwnShut(), "shut 7", "q=shut%207", "{}" ] do
                  let sent = esc text
                  equal [ sent; query; text; "q=" + sent ] (sentIn value)
                  equal [ sent + ",2"; $"q={sent}&q=2"; text + ",2"; $"q={sent}; q=2" ] (sentIn [ value; 2 ])
                  equal [ "a," + sent; "a=" + sent; "a," + text; "a=" + sent ] (sentIn {| a = value |})
                  equal $"{{\"v\":{body}}}" (sentBody [] (mapOf [ "v", value ]))
                  equal $"{{\"v\":[{body}]}}" (sentBody [] {| v = [ value ] |})

              let holder =
                  { Id = OwnKey 7
                    N = 2
                    All = [ OwnKey 1 ]
                    With = { From = 1; To = 2 } }

              let all = "[{\"Low\":1}]"

              equal
                  [ $"All,{esc all},Id,own%%207,N,2,With,1.2"
                    $"All={esc all}&Id=own%%207&N=2&With=1.2"
                    $"All,{all},Id,own 7,N,2,With,1.2"
                    $"All={esc all}; Id=own%%207; N=2; With=1.2" ]
                  (sentIn holder)

              equal
                  "{\"v\":{\"Id\":{\"Low\":7},\"N\":2,\"All\":[{\"Low\":1}],\"With\":{\"From\":1,\"To\":2}}}"
                  (sentBody [] (mapOf [ "v", holder ]))

              equal (mapOf [ "own 7", 1 ]) (plain (dict [ OwnKey 7, 1 ])))
          test "a text that is not an object's own is not sent" (fun () ->
              for value, sent, query in
                  [ box { Of = 1; Up = 2 }, "Of,1,Up,2", "Of=1&Up=2"
                    {| a = 1 |}, "a,1", "a=1"
                    OwnTags [ "a"; "b" ], "a,b", "q=a&q=b"
                    OwnHex 10, "a", "q=a"
                    Level.High, "1", "q=1"
                    BigInteger.Parse "77", "77", "q=77"
                    IPAddress.Loopback, "127.0.0.1", "q=127.0.0.1"
                    TimeZoneInfo.Utc, "UTC", "q=UTC"
                    Some 5, "5", "q=5"
                    Open, "Open", "q=Open"
                    Green, "green", "q=green"
                    Id "p 1", "p 1", "q=p%201"
                    [ Id "p1"; Id "p2" ], "p1,p2", "q=p1&q=p2" ] do
                  equal [ esc sent |> _.Replace("%2C", ","); query; sent; query.Replace("&", "; ") ] (sentIn value))
          test "a list or a map inside another goes out as its JSON text" (fun () ->
              let held = "{\"d\":\"2026-01-02T03:04:05Z\",\"n\":null,\"t\":\"a\\\"b, c\"}"
              let mixed = "[{\"Of\":1,\"Up\":2},{\"Low\":5}]"

              for value, sent, named in
                  [ box {| a = {| b = 1 |} |}, [ "a"; "{\"b\":1}" ], [ "a", "{\"b\":1}" ]
                    [ box {| a = 1 |}; 2 ], [ "{\"a\":1}"; "2" ], [ "q", "{\"a\":1}"; "q", "2" ]
                    [ [ 1; 2 ]; [ 3 ] ], [ "[1,2]"; "[3]" ], [ "q", "[1,2]"; "q", "[3]" ]
                    {| a = [ 1.0; 2.5 ] |}, [ "a"; "[1,2.5]" ], [ "a", "[1,2.5]" ]
                    [ box (Items()); Props() ], [ "[]"; "{}" ], [ "q", "[]"; "q", "{}" ]
                    [ {| t = "a\"b, c"
                         n = (null: obj)
                         d = day |} ],
                    [ held ],
                    [ "q", held ]
                    {| a = [ box { Of = 1; Up = 2 }; OwnKey 5 ] |}, [ "a"; mixed ], [ "a", mixed ] ] do
                  let pairs = [ for name, text in named -> $"{name}={esc text}" ]

                  equal
                      [ sent |> List.map esc |> String.concat ","
                        String.concat "&" pairs
                        String.concat "," sent
                        String.concat "; " pairs ]
                      (sentIn value))
          test "a list or a map inside another follows each style of a query" (fun () ->
              let one, two = esc "{\"b\":1}", esc "[1,2]"
              let names = {| a = {| b = 1 |}; c = [ 1; 2 ] |}
              let list = [ box {| b = 1 |}; [ 1; 2 ]; 3 ]

              for value, style, explode, want in
                  [ box names, null, None, $"a={one}&c={two}"
                    names, "form", Some false, $"q=a,{one},c,{two}"
                    list, "form", Some false, $"q={one},{two},3"
                    list, "spaceDelimited", Some false, $"q={one}%%20{two}%%203"
                    list, "pipeDelimited", Some false, $"q={one}%%7C{two}%%7C3"
                    list, "tabDelimited", Some false, $"q={one}%%09{two}%%093" ] do
                  equal want (queryOf style explode value))
          test "under a deepObject, a list of plain values in a map is its items" (fun () ->
              let holding (value: obj) = mapOf [ "a", value; "z", 1 ]

              for value, text in
                  [ box [ 500; 1000 ], "500,1000"
                    [ "Brand"; "a, b" ], "Brand,a, b"
                    [ box 1; null; true ], "1,true"
                    null, ""
                    [ box (OwnKey 2); day ], "own 2,2026-01-02T03:04:05Z" ] do
                  equal $"q%%5Ba%%5D={esc text}&q%%5Bz%%5D=1" (queryOf "deepObject" None (holding value))

              for none in [ List.empty<obj>; [ null ] ] do
                  equal "q%5Bz%5D=1" (queryOf "deepObject" None (holding none))

              let call = box ignore<int>
              equal (noText "q.a.1" (string (call.GetType()))) (queryOf "deepObject" None (holding [ box 1; call ]))) ]
