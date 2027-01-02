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
open System.Text.RegularExpressions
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
      { Id = Id "p1"
        Status = Open
        Lines = [ Count 1; Count 2 ] },
      "{\"Id\":\"p1\",\"Status\":\"Open\",\"Lines\":[1,2]}" ]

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

              for body in [ box (List [ bytes ]); [ bytes ]; ArraySegment bytes; ReadOnlyMemory bytes ] do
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
                    mapOf [ "key", [| 1uy |] ], "{\"key\":\"AQ==\"}"
                    mapOf [ "keys", [ [| 1uy |]; [| 2uy |] ] ], "{\"keys\":[\"AQ==\",\"Ag==\"]}"
                    mapOf [ "key", ArraySegment [| 1uy; 2uy |] ], "{\"key\":[1,2]}" ] do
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
                  [ box typeof<string>; new StringContent "a=1"; new MultipartFormDataContent() ] do
                  check $"another body: {body}" (same body (sentBody [] body))
                  let res = client.Direct [ "path", "a"; "method", "POST"; "body", body ]
                  equal "request_body_encode" (codeOf (held "err" res))

              let declared = [ "body", box (kindOf "json") ]
              let said = string (sentBody declared (new StringContent "a=1"))
              check $"another code: {said}" (said.StartsWith "request_body_encode "))
          test "an array's segment is a file where a form carries it, and elsewhere its numbers" (fun () ->
              let given = mapOf [ "file", ArraySegment [| 1uy; 2uy |] ]

              for kind, isFile in [ "form", true; "multipart", true; "json", false; "raw", false; "none", false ] do
                  let file = prop "file" (callForm (mapOf [ "body", mapOf [ "kind", kind ] ]) given)
                  equal (kind, isFile) (kind, (file :? ArraySegment<byte>))

                  if not isFile then
                      equal (kind, "[1,2]") (kind, jsonText file))

          test "a raw request sends bytes as they are, whatever holds them" (fun () ->
              let bytes = [| 0uy; 1uy; 2uy; 3uy |]

              for body in [ box bytes[1..2]; ArraySegment(bytes, 1, 2); Memory(bytes, 1, 2); ReadOnlyMemory(bytes, 1, 2) ] do
                  let sent = ref null

                  let client =
                      once [ transport (fun _ fetchdef ->
                                 sent.Value <- held "body" fetchdef
                                 answer 200 [] null) ]

                  client.Direct [ "path", "a"; "method", "POST"; "body", body ] |> ignore
                  equal [| 1uy; 2uy |] (sent.Value :?> byte[])) ]

let circles =
    suite
        "plain: a value that holds itself"
        [ test "is refused as a record, as an option and as a seed, by the place where it does" (fun () ->
              let ring = mapOf [ "name", "a" ]
              ring["self"] <- ring
              let said (at: string) = $"the value of \"{at}\" has no JSON form (a circular reference)"
              let given = pairs ring

              for entity in entitiesOf (tester []) do
                  entity.Data [ "id", "e1" ] |> ignore
                  let err = refused "request_body_encode" (fun () -> entity.Data given)
                  contains (said "self.self") err.Message
                  equal "e1" (entity.Data()["id"])

              for make, at in
                  [ (fun () -> ProjectNameSDK [ "headers", ring ]), "headers.self"
                    (fun () -> ProjectNameSDK.TestSDK [ "entity", mapOf [ "a", listOf [ ring ] ] ]), "entity.a.0.self" ] do
                  let err = refused "options_invalid" make
                  contains (said at) err.Message) ]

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
let private refusal (err: obj) : string =
    match err with
    | :? exn as raised ->
        let at = raised.Message.IndexOf("the value of ", StringComparison.Ordinal)
        $"{codeOf err} {raised.Message.Substring(max 0 at)}"
    | _ -> "no refusal"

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
                  let inControl =
                      argsOf null query ids
                      @ [ "ctrl", mapOf [ "headers", headers ]; "method", HttpMethod.Post ]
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

// ---- what has no text

/// Values without a text, each with where in it that is and what the error calls it.
let private textlessValues () : (obj * string * string) list =
    let nameOf (value: obj) = string (value.GetType())
    let circle = "a circular reference"
    let call = box ignore<int>
    let stream = new MemoryStream([| 1uy |])
    let source = BinarySource.Bytes [| 1uy |]
    let ring = { Next = None }
    ring.Next <- Some ring
    let loop = mapOf [ "n", 1 ]
    loop["self"] <- loop
    let list = Items [ box 1 ]
    list.Add list
    let within = {| a = call |}
    let shut = Shut day

    [ call, "", nameOf call
      typeof<int>, "", nameOf typeof<int>
      nan, "", "System.Double"
      -infinityf, "", "System.Single"
      stream, "", nameOf stream
      source, "", nameOf source
      ring, "", nameOf ring
      within, "", nameOf within
      shut, "", nameOf shut
      loop, ".self", circle
      list, ".1", circle
      [ loop ], ".0.self", circle
      [ 1.0; nan ], ".1", "System.Double"
      mapOf [ "a", items [ mapOf [ "b", call ] ] ], ".a.0.b", nameOf call
      [ mapOf [ "k", source ] ], ".0.k", nameOf source ]

/// A hook that gives the point an argument of each kind, three of them under another
/// name.
let private byId (ctx: Context) : unit =
    let point = ctx.Out["point"] :?> Props
    let id = argOf "param" "id" "id"
    id["reqd"] <- true
    point["parts"] <- items [ "a"; "{id}" ]

    point["args"] <-
        mapOf
            [ "params", listOf [ id ]
              "query", listOf [ argOf "query" "filter" "X-filter" ]
              "header", listOf [ argOf "header" "trace" "X-trace" ]
              "cookie", listOf [ argOf "cookie" "sid" "X-sid" ] ]

let private told (call: unit -> 'a) : string = refusal (raised call)

let refusals =
    suite
        "plain: a value without a text"
        [ test "a raw request refuses it" (fun () ->
              let sdk = Driven([], [], (fun () -> answer 200 [] null))

              for value, at, kind in textlessValues () do
                  for args in
                      [ [ "path", box "x/{v}"; "params", [ "v", value ] ]
                        [ "path", "x"; "query", [ "q", box 1; "v", value ] ]
                        [ "path", "x"; "headers", [ "v", value ] ]
                        [ "path", "x"; "ctrl", mapOf [ "headers", [ "v", value ] ] ] ] do
                      let res = sdk.Client.Direct args
                      equal [ box false; noText ("v" + at) kind ] [ held "ok" res; refusal (held "err" res) ]
                      equal (noText ("v" + at) kind) (told (fun () -> sdk.Client.Prepare args))

              equal 0 sdk.Sent.Count)
          test "an operation refuses it by the name that its call gives" (fun () ->
              let sdk = Driven([], [], (fun () -> answer 200 [] (mapOf [ "id", "i1" ])))

              for op in sdk.Ops do
                  for value, at, kind in textlessValues () do
                      // A source in a field that is not binary is refused earlier.
                      let refusedAs (name: string) (said: string) =
                          let early = said.StartsWith "binary_source_refused "
                          check $"{op}: {said}" (early || noText (name + at) kind = said)

                      sdk.Hooks.Clear()
                      sdk.Hooks["PrePoint"] <- byId

                      for name in [ "id"; "filter"; "trace"; "sid" ] do
                          let given = [ if "id" <> name then "id", box "i1" ] @ [ name, value ]
                          refusedAs name (told (fun () -> sdk.Run(op, given)))

                      let headers = [ "headers", box (mapOf [ "x-a", value ]) ]
                      equal (noText ("x-a" + at) kind) (told (fun () -> sdk.Run(op, [ "id", "i1" ], headers)))

                      for place in
                          [ (fun (spec: Spec) -> spec.Params); (fun spec -> spec.Query); (fun spec -> spec.Headers) ] do
                          sdk.Hooks["PreRequest"] <- fun ctx -> (place ctx.Spec)["v"] <- value
                          equal (noText ("v" + at) kind) (told (fun () -> sdk.Run(op, [ "id", "i1" ])))

                      sdk.Hooks.Remove "PreRequest" |> ignore
                      let entity = (entityWith sdk.Client op).Value
                      entity.Match [ "id", value ] |> ignore
                      entity.Match() |> ignore
                      refusedAs "id" (told (fun () -> operate entity op []))

              equal 0 sdk.Sent.Count)
          test "test mode refuses it too" (fun () ->
              let sdk =
                  Driven([], [ "feature", mapOf [ "test", mapOf [ "active", true ] ] ], (fun () -> answer 200 [] null))

              for op in sdk.Ops |> List.filter (isWrite >> not) do
                  let said = told (fun () -> sdk.Run(op, [ "q", typeof<int> ]))
                  equal (noText "q" (string (typeof<int>.GetType()))) said) ]

// ---- a whole call

let calls =
    suite
        "plain: a call"
        [ test "what a hook sets is read as what a call passes" (fun () ->
              let sdk = Driven([ "transform", mapOf [ "req", "`reqdata`" ] ], [], (fun () -> answer 200 [] null))
              let at = esc "2026-01-02T03:04:05Z"

              let places: (string * string * (Context -> Props -> unit) * string) list =
                  [ "create",
                    "PreSpec",
                    (fun ctx given -> ctx.Reqdata <- given),
                    "{\"v\":\"2026-01-02T03:04:05Z\",\"w\":[1,2]}"
                    "load", "PreSpec", (fun ctx given -> ctx.Reqmatch <- given), $"?v={at}&w=1&w=2"
                    "load", "PreRequest", (fun ctx given -> ctx.Spec.Query <- given), $"?v={at}&w=1&w=2"
                    "load",
                    "PreRequest",
                    (fun ctx given ->
                        ctx.Spec.Params <- given
                        ctx.Spec.Path <- ctx.Spec.Path + "/{v}/{w}"),
                    $"/{at}/1,2"
                    "load", "PreSpec", (fun ctx given -> ctx.Ctrl.Headers <- given), " 2026-01-02T03:04:05Z 1,2"
                    "load", "PreRequest", (fun ctx given -> ctx.Spec.Headers <- given), " 2026-01-02T03:04:05Z 1,2"
                    "load",
                    "PreSpec",
                    (fun ctx given ->
                        ctx.Point["args"] <-
                            mapOf
                                [ "header", items [ mapOf [ "name", "v" ] ]
                                  "cookie", items [ mapOf [ "name", "w" ] ] ]

                        ctx.Reqmatch <- given),
                    " 2026-01-02T03:04:05Z  w=1; w=2" ]

              for op, stage, set, want in places |> List.filter (fun (op, _, _, _) -> List.contains op sdk.Ops) do
                  sdk.Hooks.Clear()
                  sdk.Hooks[stage] <- fun ctx -> set ctx (mapOf [ "v", day; "w", Set [ 1; 2 ] ])
                  sdk.Run op |> ignore
                  let def = List.last (List.ofSeq sdk.Sent)
                  let header (name: string) = textOf (propAt [ "headers"; name ] def)

                  let sent =
                      $"""{held "url" def} {held "body" def} {header "v"} {header "w"} {header "cookie"}"""

                  contains want sent
                  sdk.Hooks[stage] <- fun ctx -> set ctx (mapOf [ "v", linked (); "w", 1 ])
                  let count = sdk.Sent.Count
                  let watch = Stopwatch.StartNew()
                  let said = (raised (fun () -> sdk.Run(op, [], [ "explain", mapOf [ "on", true ] ]))).Message
                  let lacks = if isWrite op then "JSON form" else "text"
                  contains $"\"v.near.0\" has no {lacks} (a circular reference)" said
                  equal count sdk.Sent.Count
                  check $"it took {watch.Elapsed}" (watch.Elapsed < TimeSpan.FromSeconds 5.0))
          test "maps that hold each other are refused, however many they are" (fun () ->
              let sdk = Driven([ "transform", mapOf [ "req", "`reqdata`" ] ], [], (fun () -> answer 200 [] null))

              let linkedOf (size: int) : Props =
                  let all = List.init size (fun _ -> Props())

                  for one in all do
                      one["near"] <- listOf (List.map box all)

                  all.Head

              let refused (call: unit -> Props) : bool =
                  try
                      held "err" (call ()) |> isNull |> not
                  with :? ProjectNameError ->
                      true

              let calls =
                  [ for size in [ 6; 9; 12; 40 ] do
                        let loop = linkedOf size
                        let run op given ctrl () = sdk.Run(op, given, ctrl) |> ignore; null

                        for op in writesOf sdk do
                            run op [ "v", box loop ] []

                        if List.contains "load" sdk.Ops then
                            run "load" [ "v", loop ] []
                            run "load" [] [ "headers", mapOf [ "x-a", loop ] ]

                        fun () -> sdk.Client.Direct [ "path", "a"; "method", "POST"; "body", loop ]
                        fun () -> sdk.Client.Direct [ "path", "a"; "query", [ "v", loop ] ] ]

              let answered = calls |> List.filter (refused >> not) |> List.length
              printfn $"linked: {calls.Length - answered} call(s) refused"
              equal [ 0; 0 ] [ answered; sdk.Sent.Count ])
          test "an operation puts an object's text in its path, and its members in its body" (fun () ->
              let sdk = Driven([ "transform", mapOf [ "req", "`reqdata`" ] ], [], (fun () -> answer 200 [] null))
              sdk.Hooks["PrePoint"] <- byId

              for op in sdk.Ops do
                  let entity, _ = sdk.Run(op, [ "id", OwnKey 2; "n", { From = 1; To = 2 } ])
                  let def = Seq.last sdk.Sent

                  equal
                      [ "http://h/a/own%202" + (if isWrite op then "" else "?From=1&To=2")
                        if isWrite op then "{\"id\":{\"Low\":2},\"n\":{\"From\":1,\"To\":2}}" else null ]
                      [ held "url" def; held "body" def ]

                  entity.Match [ "id", { Low = 2 } ] |> ignore
                  operate entity op [] |> ignore
                  equal "http://h/a/note%202" (held "url" (Seq.last sdk.Sent)))
          test "the client's own options take such an object" (fun () ->
              let active (id: string) = SdkSchema.option[id].Active

              if not (List.forall active [ "headers"; "params"; "server.variable" ]) then
                  skip "this SDK settles one of the options itself"

              for headers, ids, sent in
                  [ box (mapOf [ "x-a", { From = 1; To = 2 } ]), box (mapOf [ "id", OwnKey 7 ]), [ "/x/own%207"; "1.2" ]
                    [ "x-a", "one" ], [ "id", 7 ], [ "/x/7"; "one" ]
                    dict [ "x-a", "one" ], {| id = 7 |}, [ "/x/7"; "one" ] ] do
                  equal ("GET" :: sent) (ask [ "headers", headers; "params", ids ] [ "path", "x/{id}" ])

              let zone = mapOf [ "variable", mapOf [ "zone", { From = 1; To = 2 } ] ]
              let client = once [ "base", "http://{zone}.h"; "server", zone ]
              equal "http://1.2.h/x" (held "url" (client.Prepare [ "path", "x" ])))
          test "test mode finds the record that such an id names" (fun () ->
              let loadedById (entity: ProjectNameEntityBase) =
                  match propAt [ "entity"; entity.GetName(); "op"; "load"; "points" ] config |> itemsIn with
                  | [ point ] ->
                      isNull (propAt [ "args"; "query" ] point)
                      && isNull (propAt [ "select"; "$action" ] point)
                      && not (isText "raw" (propAt [ "response"; "kind" ] point))
                      && (match propAt [ "args"; "params" ] point |> itemsIn with
                          | [ id ] -> isText "id" (prop "name" id)
                          | _ -> false)
                  | _ -> false

              match entitiesOf (tester []) |> List.tryFind loadedById with
              | None -> skip "this SDK has no record loaded by its id alone"
              | Some found ->
                  let given = [ "own 1", box (OwnKey 1); "note 2", { Low = 2 }; "1.2", { From = 1; To = 2 } ]
                  let seeds = mapOf [ for text, _ in given -> text, mapOf [ "id", text ] ]
                  let sdk = ProjectNameSDK.TestSDK [ "entity", mapOf [ found.GetName(), seeds ] ]

                  for text, id in given do
                      let entity = (entityOf sdk (found.GetName())).Value
                      operate entity "load" [ "id", id ] |> ignore
                      equal text (entity.Data()["id"]))
          test "a record that test mode keeps holds its id as that text, and a field as its members" (fun () ->
              let sdk = tester []
              let entity = List.head (entitiesOf sdk)

              let ran (op: string) (given: (string * obj) list) : obj list =
                  let ctx = sdk.GetUtility().MakeContext (mapOf [ "opname", op; "entity", entity ]) (sdk.GetRootCtx())
                  ctx.Op <- Operation(mapOf [ "name", op; "entity", entity.GetName(); "input", "data" ])

                  ctx.Point <-
                      mapOf
                          [ "parts", items [ "{id}" ]
                            "args", mapOf [ "params", items [ argOf "param" "id" "id" ] ] ]

                  let writes = isWrite op
                  ctx.Reqdata <- if writes then mapOf given else Props()
                  ctx.Reqmatch <- if writes then Props() else mapOf given
                  let res = sdk.GetRootCtx().Utility.Fetcher ctx "" (Props()) |> asProps
                  let record = (held "json" res :?> (unit -> obj)) ()
                  held "status" res :: [ for name in [ "id"; "n"; "of" ] -> prop name record ]

              let own = [ "id", box (OwnKey 9) ]
              let low = mapOf [ "Low", 1 ]
              equal [ box 200; "own 9"; null; low ] (ran "create" (own @ [ "of", OwnKey 1 ]))
              equal [ box 200; "own 9"; 1; low ] (ran "update" (own @ [ "n", 1 ]))
              equal [ box 200; null; null; null ] (ran "remove" own)
              equal 404 (List.head (ran "load" [ "id", "own 9" ])))
          test "a GraphQL argument is that text, and an input object holds the members" (fun () ->
              let ctx = context "update" []

              ctx.Point <-
                  mapOf
                      [ "args", mapOf [ "params", items [ argOf "param" "id" "id"; argOf "param" "line" "line" ] ]
                        "graphql",
                        mapOf
                            [ "doc", "doc"
                              "vars",
                              items
                                  [ mapOf [ "name", "noteId"; "from", "id" ]
                                    mapOf [ "name", "line"; "from", "line"; "json", true ]
                                    mapOf [ "name", "input"; "from", "" ] ] ] ]

              ctx.Reqdata <- mapOf [ "id", { Low = 2 }; "line", OwnKey 1; "n", OwnKey 3 ]

              equal
                  (mapOf
                      [ "query", "doc"
                        "variables",
                        mapOf
                            [ "noteId", "note 2"
                              "line", mapOf [ "Low", 1 ]
                              "input", mapOf [ "n", mapOf [ "Low", 3 ] ] ] ])
                  (readJson (string (sentBody [ "body", kindOf "json" ] (graphqlBody ctx)))))
          test "a record, a match and the options of a client that hold themselves raise, and end no program" (fun () ->
              let loop = mapOf [ "n", 1 ]
              loop["self"] <- loop
              let entity = List.head (entitiesOf (tester []))
              equal 1 (propAt [ "self"; "self"; "n" ] (props [ "a", [ "b", loop ] ] |> propAt [ "a"; "b" ]))

              for call in
                  [ (fun () -> entity.Data [ "a", loop ] |> ignore)
                    (fun () -> ProjectNameSDK [ "headers", loop ] |> ignore) ] do
                  raised call |> ignore

              equal [ "a" ] [ for kv in entity.Match [ "a", loop ] -> kv.Key ]) ]

// ---- numbers

/// A double holds 2^53 and the number after it as one.
let private numbers: (obj * string) list =
    [ 12345678.9, "12345678.9"
      0.0005, "0.0005"
      0.00005, "0.00005"
      0.000001, "0.000001"
      0.0000005, "5e-7"
      -0.0000000015, "-1.5e-9"
      1767225600.123456, "1767225600.123456"
      box (0.1 + 0.2), "0.30000000000000004"
      2.0, "2"
      -0.0, "0"
      1e20, "100000000000000000000"
      123456789012345683968.0, "123456789012345680000"
      1e21, "1e+21"
      1.5e300, "1.5e+300"
      0.1f, "0.1"
      1e10f, "10000000000"
      9007199254740993L, "9007199254740993"
      UInt64.MaxValue, "18446744073709551615"
      BigInteger.Pow(10I, 30), "1000000000000000000000000000000"
      0.00005m, "0.00005"
      1000m, "1000"
      2.50m, "2.50"
      12345678901234567890.5m, "12345678901234567890.5"
      JsonDocument.Parse("5e-5").RootElement, "0.00005" ]

let digits =
    suite
        "plain: a number"
        [ test "it goes out as JavaScript writes it, with every digit that it holds" (fun () ->
              for value, want in numbers do
                  equal [ esc want; "q=" + esc want; want; "q=" + esc want ] (sentIn value)
                  equal ("n=" + esc want) (List.item 1 (sentIn {| n = value |}))
                  equal want (itemText (plain value))
                  equal $"[{want}]" (sentBody [] [ value ] |> string |> _.Replace("5e-5", "0.00005"))

              equal "q=10000000000&q=5e-7" (List.item 1 (sentIn [ 1e10f; 0.0000005f ])))
          test "a credential that is one is a secret in each of its texts" (fun () ->
              let ctx = context "load" []
              ctx.CleanCfg <- makeCleanConfig (mapOf [ "keys", items [ "apikey" ] ])
              cleanAddSensitive ctx (mapOf [ "apikey", 0.00005 ]) false

              for text in [ "5E-05"; StructUtils.stringify 0.00005; "0.00005" ] do
                  equal "q=[redacted]" (clean ctx ("q=" + text)))
          test "whole numbers past 2^53 that an answer holds go back with every digit" (fun () ->
              let given = [ "1234567890123456"; "9007199254740993"; "-9007199254740993"; "9223372036854775807" ]
              let sdk = Driven([ "transform", mapOf [ "req", "`reqdata`" ] ], [], (fun () -> answer 200 [] null))

              let sent =
                  [ for text in given do
                        let id = prop "id" (readJson $"{{\"id\":{text}}}")
                        yield! sentIn id |> List.map (fun place -> place.Replace("q=", "") = text)
                        sdk.Run(List.head (writesOf sdk), [ "id", id ]) |> ignore
                        isText $"{{\"id\":{text}}}" (held "body" (Seq.last sdk.Sent)) ]

              check $"%A{sent}" (List.forall id sent)
              printfn $"numbers: {given.Length} sent back in {sent.Length} place(s)") ]

// ---- a value in brackets, and the fields of a form and of a multipart body

let private codecs: string list =
    [ "form"; "multipart" ] |> List.filter (makeUtility().Codec.ContainsKey)

/// The body that a create sends for one field of it: `file` is binary, and any
/// other is not.
let private fieldBody (kind: string) (name: string) (style: string) (value: obj) : string =
    let ctx = context "create" []
    ctx.Utility.MultipartBoundary <- fun _ -> "B"

    let fields =
        [ mapOf [ "name", "file"; "binary", true; "style", style ]
          mapOf [ "name", "v"; "style", style ] ]

    ctx.Point <- mapOf [ "body", mapOf [ "kind", kind; "fields", Items(Seq.cast<obj> fields) ] ]
    ctx.Reqdata <- asProps (plainRecord (mapOf [ name, value ]))
    ctx.Spec <- posting null

    try
        match ctx.Utility.PrepareBody ctx with
        | :? (byte[]) as data -> Encoding.UTF8.GetString data
        | body -> textOf body
    with :? ProjectNameError as err ->
        $"{err.Code} {err.Message}"

let private noForm (place: string) (kind: string) (said: string) : unit =
    check $"another code: {said}" (said.StartsWith "request_body_encode ")
    let want = $"request body: the value of \"{place}\" has no JSON form ({kind})"
    check $"expected {want} at the end of {said}" (said.EndsWith want)

/// A value, the pairs that a form and a multipart body send for it, and those of a
/// query where they are others.
let private brackets: (obj * string * string option) list =
    [ "x y", "v=x y", None
      mapOf [ "b", 1; "c d", "x y" ], "v[b]=1&v[c d]=x y", None
      mapOf [ "b", mapOf [ "d", mapOf [ "e", true ]; "c", 2 ] ], "v[b][d][e]=true&v[b][c]=2", None
      [ box "x y"; 2; false ], "v[]=x y&v[]=2&v[]=false", None
      [| 1; 2 |], "v[]=1&v[]=2", None
      [ box (mapOf [ "b", "p"; "c", 2 ]); {| b = "r" |} ], "v[0][b]=p&v[0][c]=2&v[1][b]=r", None
      [ box 1; mapOf [ "b", 2 ]; "c" ], "v[0]=1&v[1][b]=2&v[2]=c", None
      [ [ 1; 2 ]; [ 3 ] ], "v[0][]=1&v[0][]=2&v[1][]=3", None
      mapOf [ "b", listOf [ 1; "x y" ] ], "v[b][]=1&v[b][]=x y", Some "v[b]=1,x y"
      mapOf [ "b", mapOf [ "c", [| 1; 2 |] ] ], "v[b][c][]=1&v[b][c][]=2", None
      mapOf [ "b", listOf [ mapOf [ "c", 1; "d", [ 2; 3 ] ]; 4 ] ],
      "v[b][0][c]=1&v[b][0][d][]=2&v[b][0][d][]=3&v[b][1]=4",
      None
      mapOf [ "b", listOf [ [ 1 ]; 2 ] ], "v[b][0][]=1&v[b][1]=2", None
      [ null; box 1 ], "v[]=1", None
      [ null; box (mapOf [ "b", 1; "c", null ]) ], "v[1][b]=1", None
      mapOf [ "b", null; "c", mapOf [ "d", null ]; "e", listOf [ null ] ], "", Some "v[b]="
      Props(), "", None
      List.empty<obj>, "", None
      mapOf [ "b", Props(); "c", [||]; "d", listOf [ Props() ] ], "", None
      mapOf [ "b", ""; "c", [ "" ] ], "v[b]=&v[c][]=", Some "v[b]=&v[c]="
      mapOf [ "b", day; "c", listOf [ mapOf [ "d", 9007199254740993L ] ] ],
      "v[b]=2026-01-02T03:04:05Z&v[c][0][d]=9007199254740993",
      None
      mapOf [ "b", OwnKey 5; "c", listOf [ OwnKey 6; mapOf [ "d", OwnKey 7 ] ] ],
      "v[b][Low]=5&v[c][0][Low]=6&v[c][1][d][Low]=7",
      Some "v[b]=own 5&v[c][0]=own 6&v[c][1][d]=own 7" ]

let fields =
    suite
        "plain: a field"
        [ test "a list or a map under a deepObject goes out in brackets" (fun () ->
              let escaped (pairs: string) = Regex.Replace(pairs, "[^=&]+", (fun part -> esc part.Value))

              for value, sent, asked in brackets do
                  for explode in [ None; Some false ] do
                      let want = escaped (asked |> Option.defaultValue sent)
                      equal (want.Replace('v', 'q')) (queryOf "deepObject" explode value)

                  for kind in codecs do
                      let want =
                          if "form" = kind then
                              (escaped sent).Replace("%20", "+")
                          else
                              [ for pair in sent.Split('&', StringSplitOptions.RemoveEmptyEntries) do
                                    let parts = pair.Split('=', 2)
                                    "--B\r\nContent-Disposition: form-data; name=\"" + parts[0] + "\"\r\n\r\n"
                                    parts[1] + "\r\n"
                                "--B--\r\n" ]
                              |> String.concat ""

                      equal want (fieldBody kind "v" "deepObject" value)

              let call = box ignore<int>
              let source = BinarySource.Bytes [| 1uy |]
              let deep = listOf [ mapOf [ "b", call ] ]
              equal (noText "q.a.0.b" (string (call.GetType()))) (queryOf "deepObject" None (mapOf [ "a", deep ]))

              for kind in codecs do
                  fieldBody kind "v" "deepObject" deep |> noForm "v.0.b" (string (call.GetType()))

                  fieldBody kind "file" "deepObject" (mapOf [ "b", source ])
                  |> noForm "file.b" (string (source.GetType())))
          test "a form's field without a JSON form is refused" (fun () ->
              if not (List.contains "form" codecs) then
                  skip "this SDK sends no form"

              equal
                  "v=%7B%22a%22%3A%7B%22Low%22%3A2%7D%7D&v=%5B%22a%22%2C2%5D&v=b&v=5"
                  (fieldBody "form" "v" null [ box {| a = OwnKey 2 |}; [ box "a"; 2 ]; "b"; 5 ])

              let call = box ignore<int>
              let loop = mapOf [ "n", 1 ]
              loop["self"] <- loop

              for value, at, kind in
                  [ call, "", string (call.GetType())
                    loop, ".self", "a circular reference"
                    [ 1.0; nan ], ".1", "System.Double"
                    mapOf [ "at", listOf [ call ] ], ".at.0", string (call.GetType())
                    new MemoryStream(), "", "System.IO.MemoryStream" ] do
                  fieldBody "form" "v" null value |> noForm ("v" + at) kind)
          test "a file of a multipart body is taken, or refused, as a whole body is" (fun () ->
              if not (List.contains "multipart" codecs) then
                  skip "this SDK sends no multipart"

              let text = Encoding.UTF8.GetBytes "hi"

              for value, want in
                  [ box "hi", [ "hi" ]
                    StringBuilder "hi", [ "hi" ]
                    text, [ "hi" ]
                    ReadOnlyMemory text, [ "hi" ]
                    ArraySegment(Encoding.UTF8.GetBytes "-hi-", 1, 2), [ "hi" ]
                    BinarySource.Bytes text, [ "hi" ]
                    [ text; text ], [ "hi"; "hi" ]
                    [ BinarySource.Bytes text; BinarySource.Bytes text ], [ "hi"; "hi" ]
                    [ ArraySegment text; ArraySegment text ], [ "hi"; "hi" ]
                    7, [ "7" ]
                    2.5, [ "2.5" ]
                    true, [ "true" ]
                    {| a = [ 1 ] |}, [ "{\"a\":[1]}" ]
                    OwnKey 2, [ "{\"Low\":2}" ]
                    day, [ "2026-01-02T03:04:05Z" ]
                    Uri "http://h/a", [ "http://h/a" ]
                    [ box "a"; null; 2 ], [ "a"; "2" ] ] do
                  let sent =
                      [ for part in (fieldBody "multipart" "file" null value).Split "\r\n--B" do
                            match part.Split("\r\n\r\n", 2) with
                            | [| _; held |] -> held
                            | _ -> () ]

                  equal want sent

              for value in
                  [ box (new MemoryStream(text))
                    Seq.initInfinite (fun _ -> text)
                    [ box "a"; new MemoryStream(text) ] ] do
                  let said = fieldBody "multipart" "file" null value
                  check $"another code: {said}" (said.StartsWith "binary_feature_inactive ")

                  contains "\"file\" holds a stream, which needs the binary feature: pass bytes or a source." said

              let call = box ignore<int>

              for value, at, kind in
                  [ box (FileInfo "a.txt"), "", "System.IO.FileInfo"
                    call, "", string (call.GetType())
                    new StringContent "x", "", "System.Net.Http.StringContent"
                    [ box "a"; nan ], ".1", "System.Double"
                    mapOf [ "of", new MemoryStream(text) ], ".of", "System.IO.MemoryStream" ] do
                  fieldBody "multipart" "file" null value |> noForm ("file" + at) kind) ]
