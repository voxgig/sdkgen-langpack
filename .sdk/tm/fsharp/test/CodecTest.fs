// ProjectName SDK test: every point of this SDK whose body or answer is no JSON,
// through its entity's own operation and a real server. The cases come from the
// client's config, so none names an entity.

module ProjectNameSdk.Test.CodecTest

open System
open System.Collections.Generic
open System.IO
open System.Net
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots

// ---- what is sent, and how it arrives

let private needs (kind: string) : unit =
    if not (makeUtility().Codec.ContainsKey kind) then
        skip $"this SDK sends no {kind}"

/// The content type and the body that data is sent as, by an endpoint that declares so.
let private encoded (declared: (string * obj) list) (fields: Props list) (given: (string * obj) list) : string * obj =
    let ctx = context "create" []
    ctx.Utility.MultipartBoundary <- fun _ -> "B"
    ctx.Point <- mapOf [ "body", mapOf (declared @ [ "fields", Items(Seq.cast<obj> fields) ]) ]
    ctx.Reqdata <- asProps (plainRecord (mapOf given))
    ctx.Spec <- posting null
    let body = ctx.Utility.PrepareBody ctx
    textOf (held "content-type" ctx.Spec.Headers), body

let private linesOf (_: string, body: obj) : string list = (latin.GetString(body :?> byte[])).Split "\r\n" |> List.ofArray
let private multipart: (string * obj) list = [ "kind", "multipart" ]
let private form: (string * obj) list = [ "kind", "form" ]
let private fileField (more: (string * obj) list) : Props = mapOf ([ "name", "f"; "binary", true ] @ more)

/// A file that is read as it goes out.
type private Remote() =
    inherit BinarySourceBase("remote", "r.bin", null)
    override _.Size = Some 2L
    override _.Replayable = true
    override _.Open _ = Seq.singleton "ab"B

let bodies =
    suite
        "codec: a body of fields"
        [ test "a name of a field or a file ends neither its quote nor its line" (fun () ->
              needs "multipart"
              let name = "a\"b\\c\r\nX-One: 1"
              let file = BinarySource.Bytes("hi"B, name = "x\"\r\nX-Two: 2.bin", mediatype = "a/b")

              equal
                  [ "--B"
                    "Content-Disposition: form-data; name=\"a%22b%5Cc%0D%0AX-One: 1\"; "
                    + "filename=\"x%22%0D%0AX-Two: 2.bin\""
                    "Content-Type: a/b"
                    ""
                    "hi"
                    "--B--"
                    "" ]
                  (linesOf (encoded multipart [ fileField [ "name", name ] ] [ name, file ])))

          test "a file goes without its folders, and has no name where it gives none" (fun () ->
              needs "multipart"

              for given, sent in
                  [ "/a/b.bin", "; filename=\"b.bin\""
                    "C:\\a\\b.bin", "; filename=\"b.bin\""
                    "/a/", ""
                    null, "" ] do
                  let lines = linesOf (encoded multipart [ fileField [] ] [ "f", BinarySource.Bytes("hi"B, name = given) ])
                  equal ("Content-Disposition: form-data; name=\"f\"" + sent) lines[1])

          test "a file has its own type, else the one declared, and none that breaks its line" (fun () ->
              needs "multipart"
              let typed (own: string) (declared: (string * obj) list) =
                  encoded multipart [ fileField declared ] [ "f", BinarySource.Bytes("hi"B, mediatype = own) ]

              for own, declared, sent in
                  [ "a/b", [ "media", box "c/d" ], "a/b"
                    null, [ "media", box "c/d" ], "c/d"
                    null, [], "application/octet-stream" ] do
                  let lines = linesOf (typed own declared)
                  equal ("Content-Type: " + sent) lines[2]

              for own in [ "a/b\rX-One: 1"; "a/b\nX-One: 1" ] do
                  contains "line break" (refused "binary_source_refused" (fun () -> typed own [])).Message)

          test "a multipart body has the type that is declared for it, whatever carries it" (fun () ->
              needs "multipart"

              for declared, sent in
                  [ [], "multipart/form-data; boundary=B"
                    [ "media", box "multipart/related; x=1" ], "multipart/related; boundary=B" ] do
                  let body = multipart @ declared
                  equal sent (fst (encoded body [ fileField [] ] [ "f", "hi"B ]))
                  let mediatype, plan = encoded body [ fileField [] ] [ "f", Remote() ]
                  equal sent mediatype
                  let said = (plan :?> BodyPlan).Describe()
                  equal [ box "stream"; sent ] [ for name in [ "binary$"; "type" ] -> held name said ])

          test "a stream is no field of a multipart body without the binary feature" (fun () ->
              needs "multipart"
              let send () = encoded multipart [ fileField [] ] [ "f", streamOf "hi" ]
              contains "\"f\" holds a stream" (refused "binary_feature_inactive" send).Message)

          test "a form takes the bytes of a file, and no file that is read as it goes out" (fun () ->
              needs "form"
              let sent (given: obj) = encoded form [ fileField [ "name", "a&b=c" ] ] [ "a&b=c", given ]

              for given in [ box (BinarySource.Bytes "h i"B); "h i"B; ArraySegment("-h i"B, 1, 3) ] do
                  equal "a%26b%3Dc=h+i" (textOf (snd (sent given)))

              for given in [ box (Remote()); streamOf "hi" ] do
                  contains "pass its bytes" (refused "binary_source_refused" (fun () -> sent given)).Message)

          test "a form has the type that is declared for it" (fun () ->
              needs "form"
              let plain = "application/x-www-form-urlencoded"

              for declared, sent in [ [], plain; [ "media", box (plain + "; charset=UTF-8") ], plain + "; charset=UTF-8" ] do
                  equal sent (fst (encoded (form @ declared) [] [ "a", 1 ]))) ]

let private contentOf (name: string) : byte[] = latin.GetBytes($"file:{name}\000\255\r\n--")
let private fileOf (data: byte[]) (media: string) : obj = BinarySource.Bytes(data, mediatype = media)

/// A field as it must arrive: its name, and a value, or a file with its name and type.
type private Part =
    { Name: string
      Value: string
      File: (string * string) option }

let private valued (name: string) (value: string) : Part =
    { Name = name; Value = value; File = None }

/// What a body of fields is sent, and the parts that it must arrive as.
let private planned (body: Props) : Props * Part list =
    let isForm = isText "form" (held "kind" body)

    let plan (field: Props) : string * obj * Part list =
        let name = textOf (held "name" field)
        let isList = isTrue (held "list" field)
        let isDeep = isText "deepObject" (held "style" field)

        if isTrue (held "binary" field) then
            let data = contentOf name
            let media = if isForm then null else textOr "application/octet-stream" (held "media" field)
            let source = BinarySource.Bytes(data, name = $"/local/dir/{name}.bin", mediatype = media)
            let file = if isForm then None else Some(Array.last (name.Split('/', '\\')) + ".bin", media)

            name,
            source,
            [ { Name = name
                Value = latin.GetString data
                File = file } ]
        elif isDeep && isList then
            name, items [ "a"; "b c" ], [ valued (name + "[]") "a"; valued (name + "[]") "b c" ]
        elif isDeep then
            let value = props [ "a", "b c"; "d", [ props [ "e", [ "f" ] ] ] ]
            name, value, [ valued (name + "[a]") "b c"; valued (name + "[d][0][e][]") "f" ]
        elif isList then
            name, items [ "a"; "b c" ], [ valued name "a"; valued name "b c" ]
        else
            match held "join" field with
            | :? string as join -> name, items [ "a"; "b" ], [ valued name ("a" + join + "b") ]
            | _ ->
                let value = "v\"" + name + "\r\n"
                name, value, [ valued name value ]

    let fields = mapsIn (held "fields" body) |> List.map plan
    mapOf [ for name, value, _ in fields -> name, value ], [ for _, _, parts in fields do yield! parts ]

/// A form's pairs, each value its bytes as Latin-1.
let private formPairs (asked: Asked) : Part list =
    let bytes (text: string) = WebUtility.UrlDecodeToBytes(latin.GetBytes text, 0, text.Length)

    [ for pair in asked.Text.Split '&' do
          if "" <> pair then
              let at = (pair + "=").IndexOf '='
              let value = if at < pair.Length then pair.Substring(at + 1) else ""
              valued (Encoding.UTF8.GetString(bytes (pair.Substring(0, at)))) (latin.GetString(bytes value)) ]

let private disposition =
    Regex "(?m)^Content-Disposition: form-data; name=\"([^\"]*)\"(?:; filename=\"([^\"]*)\")?\r?$"

let private multiparts (asked: Asked) : Part list =
    let boundary = (Regex.Match(asked.Header "content-type", "boundary=([^;]+)")).Groups[1].Value
    check "the type names no boundary" ("" <> boundary)
    let text = latin.GetString asked.Body
    check "the body does not close" (text.EndsWith("--" + boundary + "--\r\n"))
    let chunks = text.Split("--" + boundary)

    [ for chunk in chunks[1 .. chunks.Length - 2] do
          let at = chunk.IndexOf("\r\n\r\n", StringComparison.Ordinal)
          let head = chunk.Substring(2, at - 2)
          let value = chunk.Substring(at + 4, chunk.Length - at - 6)
          let line = disposition.Match head
          check $"a part without a disposition: {show head}" line.Success
          let media = (Regex.Match(head, @"(?m)^Content-Type: ([^\r]*)\r?$")).Groups[1].Value

          { Name = line.Groups[1].Value
            Value = value
            File = (if line.Groups[2].Success then Some(line.Groups[2].Value, media) else None) } ]

// ---- cases

let mutable private ran = 0
let mutable private failed = 0

/// A case whose client has a server of its own, which answers JSON until it is told
/// what else.
type private Net() =
    let mutable answer = json 200 "{\"id\":\"p1\"}"
    let origin = new Origin(fun _ -> answer)
    member _.Base = origin.Base
    member _.Answer(next: Answer) : unit = answer <- next
    member _.Asked = List.last origin.Asked
    member _.Count = origin.Asked.Length

    member _.Client(given: (string * obj) list) : ProjectNameSDK =
        client ([ "base", box origin.Base; "auth", off ] @ given)

    interface IDisposable with
        member _.Dispose() = (origin :> IDisposable).Dispose()

let private case (name: string) (body: Net -> unit) : Test =
    test name (fun () ->
        use net = new Net()
        ran <- ran + 1
        failed <- failed + 1
        body net
        failed <- failed - 1)

/// A caller's stream of zeros in pieces, which counts those that were read.
type private Pieces(size: int, count: int) =
    inherit ReadStream()
    member val Taken = 0 with get, set

    override this.Read(buffer: byte[], offset: int, wanted: int) : int =
        if count <= this.Taken then
            0
        else
            this.Taken <- this.Taken + 1
            let taken = min wanted size
            Array.Clear(buffer, offset, taken)
            taken

/// A stream that gives one piece, and then whatever the test does.
type private Broken(first: byte[], next: unit -> int) =
    inherit ReadStream()
    let mutable isGiven = false

    override _.Read(buffer: byte[], offset: int, _: int) : int =
        if isGiven then
            next ()
        else
            isGiven <- true
            Array.Copy(first, 0, buffer, offset, first.Length)
            first.Length

let private valueOf (entity: ProjectNameEntityBase) (name: string) : obj = held name (entity.Data())

let private sending (name: string) (op: string) (point: Props) : Test list =
    let label = labelOf name op point
    let body = asProps (held "body" point)
    let media = mediaOf "body" point
    let kind = kindIn "body" point

    [ if "form" = kind || "multipart" = kind then
          case $"{label} sends a {kind} body" (fun net ->
              let data, want = planned body
              let entity = (entityOf (net.Client []) name).Value
              operate entity op (pairs (over (dataOf point) data)) |> ignore

              if "form" = kind then
                  equal media (net.Asked.Header "content-type")

              let arrived = if "form" = kind then formPairs net.Asked else multiparts net.Asked
              let isWanted (part: Part) = want |> List.exists (fun one -> part.Name = one.Name)
              equal want (List.filter isWanted arrived))

      // An upload session's driver sends its append. Bytes that no slot takes are the
      // operation's own, under `$body`.
      if "raw" = kind && not (isSession name) then
          let isBytes = isFile "body" point
          let isSlot = isSlotWrite name point

          let how =
              if not isBytes then "text body"
              elif isSlot then "binary body"
              else "binary body through its operation"

          case $"{label} sends a raw {how}" (fun net ->
              let client = net.Client []
              let entity = placed client name point
              let data = contentOf label
              let text = $"text \"{label}\"\n"

              if isSlot then
                  let got = (handleOf entity (actionOf point)).Put(fileOf data media)
                  check "Put gives another entity" (same got entity)
              else
                  let value: obj = if isBytes then fileOf data media else text
                  operate entity op (pairs (dataOf point) @ [ RawBody, value ]) |> ignore

              equal (if isBytes then data else Encoding.UTF8.GetBytes text) net.Asked.Body
              equal media (net.Asked.Header "content-type"))

      if "raw" = kind then
          case $"{label} refuses a bare stream past limit.buffer, read no further" (fun net ->
              let client = net.Client [ "limit", mapOf [ "buffer", 1024 ] ]
              let entity = placed client name point
              let sent (stream: Stream) = operate entity op (pairs (dataOf point) @ [ RawBody, stream ]) |> ignore
              let past = new Pieces(512, 64)
              let err = refused "binary_too_large" (fun () -> sent past)
              contains "BinarySource.Stream(" err.Message
              check $"the stream was read on to piece {past.Taken}" (past.Taken <= 4)
              equal 0 net.Count
              sent (new Pieces(1024, 1))
              equal 1024 net.Asked.Body.Length)

          case $"{label} gives up on a bare stream that stalls once the call is cancelled" (fun net ->
              use stop = new CancellationTokenSource()
              use ended = new ManualResetEventSlim()

              let stalls () =
                  stop.Cancel()
                  ended.Wait()
                  0

              let given = pairs (dataOf point) @ [ RawBody, new Broken([| 1uy |], stalls) ]
              let entity = placed (net.Client []) name point
              let send () = operateWith [ "signal", stop.Token ] entity op given
              refused "request_aborted" send |> ignore
              ended.Set()
              equal 0 net.Count) ]

let private reading (name: string) (point: Props) : Test list =
    let label = labelOf name "load" point
    let media = mediaOf "response" point

    [ if isFile "response" point then
          case $"{label} reads a raw binary body" (fun net ->
              net.Answer(bytes 200 [ "Content-Type", media ] (contentOf label))
              let entity = placed (net.Client []) name point
              equal (contentOf label) ((handleOf entity (actionOf point)).Bytes())
              let load () = operate entity "load" (pairs (dataOf point))
              refused "binary_sink_required" load |> ignore)
      elif isRaw "response" point then
          case $"{label} reads a raw text body" (fun net ->
              let text = "café " + label
              net.Answer(bytes 200 [ "Content-Type", media ] (Encoding.UTF8.GetBytes text))
              let entity = placed (net.Client []) name point
              let explain = Props()
              operateWith [ "explain", explain ] entity "load" (pairs (dataOf point)) |> ignore
              equal text (valueOf entity RawBody)
              equal text (propAt [ "result"; "text" ] explain)) ]

// ---- the store of test mode, which keeps bytes apart from the records

let private mocked (options: (string * obj) list) : ProjectNameSDK = ProjectNameSDK.TestSDK options

let private seeded (name: string) (record: Props) : string * obj =
    "entity", mapOf [ name, mapOf [ "p1", record ] ]

let private offline (name: string) (point: Props) : ProjectNameSDK * ProjectNameEntityBase =
    let client = mocked [ seeded name (matchOf point) ]
    client, placed client name point

let private textIn (entity: ProjectNameEntityBase) : string = StructUtils.jsonify (entity.Data())

let private stored (name: string) : Test list =
    let isPlain (op: string) (point: Props) =
        "" = actionOf point && not (isRaw "response" point) && isReached name op point

    let reads = slotsOf name |> List.choose (fun slot -> slot.Read |> Option.map (fun read -> slot.Name, read))

    [ match
          pointsOf name "create" |> List.tryFind (fun point -> isPlain "create" point && isNull (held "body" point)),
          pointsOf name "load" |> List.tryFind (isPlain "load")
      with
      | Some create, Some load ->
          case $"{name}: a record made where nothing was seeded is kept" (fun _ ->
              let client = mocked []
              let made = (entityOf client name).Value
              let parents = SdkOption.without [ "id" ] (matchOf load)
              let given = [ parents; matchOf create; mapOf [ "title", "kept" ] ] |> List.fold over (Props())
              operate made "create" (pairs given) |> ignore
              let again = (entityOf client name).Value
              let id = valueOf made "id"
              operate again "load" (pairs (over (matchOf load) (mapOf [ "id", id ]))) |> ignore
              check "the record has no id" (not (isNull id))
              equal id (valueOf again "id"))
      | _ -> ()

      if not reads.IsEmpty then
          case $"{name}: Data refuses a binary source, and keeps the record it had" (fun net ->
              let entity = (entityOf (net.Client []) name).Value
              entity.Data [ "title", "kept" ] |> ignore
              let source = BinarySource.Bytes [| 1uy |]
              let given = [ "title", box "lost"; "meta", props [ "file", source ] ]
              let err = refused "binary_source_refused" (fun () -> entity.Data given)
              contains "meta.file" err.Message
              equal (mapOf [ "title", "kept" ]) (entity.Data()))

      for slot, point in reads do
          case $"{name}: slot \"{slot}\" never written answers 404, and a seeded one its bytes" (fun _ ->
              let _, entity = offline name point
              let err = raised (fun () -> (handleOf entity slot).Bytes() |> ignore)
              equal 404 (err :?> ProjectNameError).Status
              let text = "seed\000" + slot
              let seed = mapOf [ "data", text; "type", mediaOf "response" point ]
              let key = if "" = slot then RawBody else slot
              let binary: string * obj = "binary", mapOf [ name, mapOf [ "p1", mapOf [ key, seed ] ] ]
              let entity = placed (mocked [ seeded name (matchOf point); binary ]) name point
              equal (Encoding.UTF8.GetBytes text) ((handleOf entity slot).Bytes()))

      for op in writes do
          for point in pointsOf name op |> List.filter (isReached name op) do
              let slot = actionOf point
              let media = mediaOf "body" point

              match List.tryFind (fst >> (=) slot) reads with
              | Some(_, read) when isSlotWrite name point ->
                  case $"{name}.{op}: slot \"{slot}\" round-trips offline, outside the record" (fun _ ->
                      let client, entity = offline name point
                      entity.Match(pairs (over (matchOf read) (matchOf point))) |> ignore
                      let data = contentOf ("offline " + slot)
                      let handle = handleOf entity slot
                      check "Put gives another entity" (same entity (handle.Put(fileOf data media)))
                      equal data (handle.Bytes())
                      lacks "offline" (textIn entity)
                      let kept = storeOf client name |> held "p1" |> asProps |> held slot |> asProps
                      equal [ "etag"; "size"; "type" ] (List.sort [ for key in kept.Keys -> key ])
                      equal data.Length (held "size" kept))
              | _ -> ()

              // Bytes that no slot takes are answered as the operation's are: none is kept.
              if isFile "body" point && (slotOf name point).IsNone && not (isSession name) then
                  case $"{name}.{op}: a plain raw binary body answers a record offline" (fun _ ->
                      let client, entity = offline name point
                      let data = contentOf ("plain " + op)
                      operate entity op (pairs (dataOf point) @ [ RawBody, fileOf data media ]) |> ignore

                      if not (isRaw "response" point) then
                          check $"the record has no id: {textIn entity}" (not (isNull (valueOf entity "id")))

                      lacks "plain " (textIn entity)
                      equal (Props()) (storeOf client name))

              if "create" = op && "multipart" = kindIn "body" point then
                  for field in mapsIn (propAt [ "body"; "fields" ] point) do
                      let part = textOf (held "name" field)

                      match List.tryFind (fst >> (=) part) reads with
                      | Some(_, read) when isTrue (held "binary" field) ->
                          case $"{name}.create: multipart field \"{part}\" fills its slot offline" (fun _ ->
                              let data = contentOf ("part " + part)
                              let source = fileOf data (textOr null (held "media" field))

                              // The last has a type that the read does not declare.
                              for file in [ source; data; ArraySegment data; fileOf data "application/x-other" ] do
                                  let entity = (entityOf (mocked [ "entity", mapOf [ name, Props() ] ]) name).Value
                                  // A field that the endpoint does not declare can hold a file as well.
                                  let extra = ArraySegment "extra"B
                                  operate entity "create" (pairs (dataOf point) @ [ part, file; "zz_extra", extra ]) |> ignore
                                  check "the segment was taken apart" (valueOf entity "zz_extra" :? ArraySegment<byte>)
                                  lacks "part " (textIn entity)

                                  entity.Match
                                      [ for key in (matchOf read).Keys ->
                                            key, valueOf entity key |> orElse (fun () -> valueOf entity "id") ]
                                  |> ignore

                                  equal data ((handleOf entity part).Bytes()))
                      | _ -> () ]

/// Each endpoint whose body or answer is no JSON, and whether the suite drives it: it
/// sends what a write sends, and reads what a load reads.
let private coded: (string * bool) list =
    [ for name in names do
          for op in List.sort [ for op in (propAt [ name; "op" ] entities |> asProps |> orElse Props).Keys -> op ] do
              for point in pointsOf name op do
                  let sends = List.contains (kindIn "body" point) [ "form"; "multipart"; "raw" ]
                  let answers = isRaw "response" point

                  if sends || answers then
                      match leftFor name op point with
                      | None -> labelOf name op point, (sends && isWrite op) || (answers && "load" = op)
                      | Some left -> printfn $"codec: {labelOf name op point} left out, its endpoint requires {left}" ]

let private cases: Test list =
    [ for name in names do
          for op in writes do
              for point in pointsOf name op |> List.filter (isReached name op) do
                  yield! sending name op point

          for point in pointsOf name "load" |> List.filter (isReached name "load") do
              yield! reading name point

          yield! stored name ]

let codecs =
    suite
        "codec"
        [ test "every endpoint that it can drive has a case" (fun () ->
              if coded.IsEmpty then
                  skip "every body and answer of this SDK is JSON"

              let undriven =
                  coded
                  |> List.filter (fun (label, isDriven) ->
                      isDriven && not (cases |> List.exists (fun case -> case.Name.StartsWith(label + " "))))

              equal [] undriven

              if not (List.exists snd coded) then
                  skip "the suite sends what a write sends, and reads what a load reads")
          yield! cases
          test "what ran" (fun () -> printfn $"codec: ran {ran} case(s), {failed} failed") ]

// ---- a transfer and other origins, its limits, and what core holds a file to

let private firstRead () : Move =
    match reads with
    | [] -> skip "this SDK has no binary read"
    | read :: _ -> read

let private secret = "ORIGIN-SECRET-w2e3r4t5"
let private capability = "CAPSIG-q1w2e3r4t5"
let mutable private refusals = 0
let mutable private followed = 0
let mutable private leaked = 0

/// Whether a request carries the credential: as it was given, or in a Basic pair.
let private carries' (asked: Asked) : bool =
    let basic =
        match asked.Header "authorization" with
        | null -> ""
        | text when text.StartsWith("Basic ", StringComparison.OrdinalIgnoreCase) ->
            latin.GetString(Convert.FromBase64String(text.Substring(6).Trim()))
        | _ -> ""

    asked.Target + basic + String.Join("\n", asked.Headers.Values) |> fun text -> text.Contains secret

/// An API that sends every request on to another origin.
type private Elsewhere() =
    let far =
        new Origin(fun asked ->
            let isRead = "GET" = asked.Method
            let media = asked.Header "x-want" |> orElse (fun () -> "application/octet-stream")
            bytes 200 [ "Content-Type", media ] (latin.GetBytes(if isRead then "FAR-BYTES" else "{}")))

    let link =
        far.Base.Replace("127.0.0.1", "localhost") + "/far?sig=" + capability + "&x=1"

    let api =
        new Origin(fun asked -> moved (if "GET" = asked.Method then 302 else 307) link)

    member _.Link = link
    member _.Far = far.Asked

    /// A client whose credential and headers the other origin must not see.
    member _.Client(want: string) : ProjectNameSDK =
        let own =
            [ "base", box api.Base
              "clean", mapOf [ "values", items [ secret ] ]
              "headers", mapOf [ "authorization", $"Bearer {secret}"; "x-want", want ]
              // Retry repeats no refusal.
              if carries "retry" then
                  "feature", mapOf [ "retry", mapOf [ "active", true; "delay", mapOf [ "min", 1 ] ] ] ]

        keyedClient (over (credential [ secret; secret ]) (mapOf own))

    /// That the API was sent the credential, and the other origin was not.
    member _.Bare() : unit =
        check "the API itself was not sent the credential" (List.exists carries' api.Asked)
        leaked <- leaked + (far.Asked |> List.filter carries' |> List.length)
        equal 0 leaked

    interface IDisposable with
        member _.Dispose() =
            (api :> IDisposable).Dispose()
            (far :> IDisposable).Dispose()

let origins =
    suite
        "binary: origins"
        [ for move in moves do
              let label = $"{move.Entity} slot \"{move.Slot}\""

              if move.IsRead then
                  test $"{label}: a download follows to another origin, bare" (fun () ->
                      use wire = new Elsewhere()
                      let client = wire.Client move.Media
                      let sent = client.GetRootCtx().Utility.Fetcher
                      let call = ref null

                      client.GetRootCtx().Utility.Fetcher <-
                          fun ctx url fetchdef ->
                              call.Value <- ctx
                              sent ctx url fetchdef

                      equal (latin.GetBytes "FAR-BYTES") ((move.Handle client).Bytes())
                      equal 1 wire.Far.Length
                      wire.Bare()
                      let quoted = client.GetUtility().Clean call.Value $"redirected to {wire.Link}"
                      lacks capability (textOf quoted)
                      followed <- followed + 1)
              else
                  test $"{label}: {move.Op} never follows to another origin" (fun () ->
                      use wire = new Elsewhere()
                      let handle = move.Handle(wire.Client "application/json")
                      let explain = Props()
                      let source = fileOf (latin.GetBytes "UP") move.Media
                      let put () = handle.Put(source, ctrl = [ "explain", explain ])
                      let err = refused "binary_redirect_refused" put
                      contains "an upload never follows" err.Message
                      equal 0 wire.Far.Length
                      check "the explain record is empty" (explain.ContainsKey "fetchdef" && explain.ContainsKey "err")
                      lacks capability (err.ToString() + StructUtils.jsonify explain)
                      lacks capability (StructUtils.jsonify (err.ToRecord()))
                      refusals <- refusals + 1)

          test "what moved" (fun () ->
              if moves.IsEmpty then
                  printfn "binary: origins skipped, this SDK declares no binary slot"
              else
                  for lack, isLacking in
                      [ "no read slot to follow", reads.IsEmpty
                        "no write slot to refuse", reads.Length = moves.Length ] do
                      if isLacking then
                          printfn $"binary: origins has {lack}"

              printf $"binary: origins refused {refusals} redirect(s), followed {followed}, "
              printfn $"leaked {leaked} credential(s)") ]

/// An answer that breaks off where its name says, held until the client goes.
let private stalling (media: string) (at: string) : Answer =
    fun stream ->
        let head = $"HTTP/1.1 200 OK\r\nContent-Type: {media}\r\nContent-Length: 8\r\n\r\n"
        stream.ReadTimeout <- 10000

        match at with
        | "trickle" ->
            send stream head

            for _ in 1..8 do
                Thread.Sleep 80
                send stream "x"
        | _ ->
            if "headers" = at then
                send stream head
            elif "body" = at then
                send stream (head + "abc")

            stream.ReadByte() |> ignore

let limits =
    suite
        "binary: limits"
        [ test "a transfer is held to its connect and idle limits" (fun () ->
              let read = firstRead ()

              if isNull (SdkOption.entry "feature.binary.connect") then
                  skip "this SDK has no option for the limits"

              let bytes (at: string) (limits: (string * obj) list) : byte[] =
                  use origin = new Origin(fun _ -> stalling read.Media at)
                  let feature = mapOf [ "binary", mapOf limits ]
                  (read.Handle(client [ "base", origin.Base; "auth", off; "feature", feature ])).Bytes()

              // Well over the gaps of the trickle, so a loaded machine cannot stall it.
              equal (latin.GetBytes "xxxxxxxx") (bytes "trickle" [ "idle", 1500 ])

              for at, kind, ms in [ "silent", "connect", 60; "headers", "idle", 1000; "body", "idle", 1000 ] do
                  let err = refused "timeout" (fun () -> bytes at [ kind, ms ])
                  equal (mapOf [ "kind", kind; "ms", ms ]) err.Timeout

              printfn "limits: connect and idle held") ]

let coreReads =
    suite
        "codec: core read"
        [ test "a file is asked for as stored, and held to its type and its length" (fun () ->
              let read = firstRead ()
              let file = latin.GetBytes("CORE-" + String('c', 95))
              let sent = List<Props>()

              let core (headers: (string * obj) list) (body: Stream) : byte[] =
                  let fetch (_: string) (fetchdef: Props) : obj =
                      sent.Add(shallow (held "headers" fetchdef))
                      mapOf [ "status", 200; "statusText", "OK"; "headers", mapOf headers; "stream", body ]

                  (read.Handle(client [ "base", "http://api.test"; "auth", off; transport fetch ])).Bytes()

              let typed (more: (string * obj) list) : (string * obj) list =
                  pairs (over (mapOf [ "content-type", read.Media; "content-length", string file.Length ]) (mapOf more))

              let whole () = new MemoryStream(file)
              equal file (core (typed [ "content-encoding", "identity, IDENTITY" ]) (whole ()))
              let asked = [ for name, value in pairs sent[0] do if "accept-encoding" = lower name then value ]
              equal [ box "identity" ] asked

              let coded =
                  refused "binary_type_unexpected" (fun () -> core (typed [ "content-encoding", "gzip" ]) (whole ()))

              contains "content-encoding gzip" coded.Message
              let html () = core [ "content-type", "text/html" ] (streamOf "<b>x")
              refused "binary_type_unexpected" html |> ignore
              let short = refused "binary_truncated" (fun () -> core (typed [ "content-length", "200" ]) (whole ()))
              contains "100 of the 200 bytes" short.Message
              let hangs () : int = raise (IOException "socket hang up")
              let cut = refused "binary_truncated" (fun () -> core (typed []) (new Broken(file[..39], hangs)))
              lacks "socket hang up" cut.Message)

          test "a file comes with a 200 of its type alone, and any other answer is let go" (fun () ->
              let read = firstRead ()

              for status, media, code in
                  [ 201, read.Media, "request_status"
                    206, read.Media, "request_status"
                    200, "text/html", "binary_type_unexpected" ] do
                  let body = new Source "x"

                  let fetch (_: string) (_: Props) : obj =
                      let headers = mapOf [ "content-type", media ]
                      mapOf [ "status", status; "statusText", "S"; "headers", headers; "stream", body ]

                  let handle = read.Handle(client [ "base", "http://api.test"; "auth", off; transport fetch ])
                  refused code handle.Bytes |> ignore
                  equal 1 body.Released)

          test "a handle says what it lacks without the feature, and which slot is none" (fun () ->
              let read = firstRead ()
              let client = tester []
              let handle = read.Handle client
              let range = mapOf [ "start", 0; "length", 1 ]

              for what, call in
                  [ "read a range", (fun () -> handle.Bytes [ "range", range ] |> ignore)
                    "stream", (fun () -> handle.Stream() |> ignore)
                    "save", (fun () -> handle.Save "x" |> ignore) ] do
                  contains $"cannot {what} without" (refused "binary_feature_inactive" call).Message

              match List.tryFind (fun move -> "" <> move.Slot) moves with
              | None -> ()
              | Some move ->
                  let entity = (entityOf client move.Entity).Value

                  for ask in [ (fun (handle: IBinaryHandle) -> handle.Info()); _.Token() ] do
                      refused "binary_slot_unknown" (fun () -> ask (handleOf entity "ToString")) |> ignore)

          test "a file whose call is cancelled as it stalls is no broken one" (fun () ->
              let read = firstRead ()
              use stop = new CancellationTokenSource()
              let body = new Source("x", stalls = true, ends = (fun _ -> stop.Cancel()))

              let fetch (_: string) (_: Props) : obj =
                  let headers = mapOf [ "content-type", read.Media; "content-length", "10" ]
                  mapOf [ "status", 200; "statusText", "OK"; "headers", headers; "stream", body ]

              let handle = read.Handle(client [ "base", "http://api.test"; "auth", off; transport fetch ])
              refused "request_aborted" (fun () -> handle.Bytes(ctrl = [ "signal", stop.Token ])) |> ignore
              soon (fun () -> 0 < body.Released)) ]
