// ProjectName SDK test: every upload session of this SDK, sent to a server that speaks
// its dialect and misbehaves where a case asks it to.

module ProjectNameSdk.Test.BinarySessionTest

open System
open System.Collections.Generic
open System.IO
open System.Text
open System.Text.Json
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots
open ProjectNameSdk.Test.BinarySupport

let private size = 5000
let private content (seed: int) : byte[] = Array.init size (fun at -> byte (at * 13 + seed))

let private digest (data: byte[]) : string =
    Convert.ToBase64String(Security.Cryptography.SHA256.HashData data)

/// An entity whose instance is an upload session, and the dialect of its requests.
type private Ref =
    { Entity: string
      Dialect: string }

    member this.IsTus = "tus" = this.Dialect
    member this.Plugin = if this.IsTus then "session-tus" else "session-rufh"

    member this.On(client: ProjectNameSDK) : ProjectNameEntityBase * IBinarySession =
        let entity = (entityOf client this.Entity).Value
        entity, (box entity :?> IBinarySession)

let private refs =
    lazy
        [ for name in names do
              if isSession name then
                  let entity = (entityOf (moving "http://api.test" [] []) name).Value
                  let token = (box entity :?> IBinarySession).Token()
                  { Entity = name; Dialect = textOf (held "dialect" token) } ]

/// An answer, or the connection closed without one.
type private Said =
    | Says of status: int * headers: (string * string) list * record: Props
    | Leaves

/// A server that keeps one upload. Its own rules answer a read or an append where a
/// case gives it none, or one that says nothing.
type private Host(it: Ref) =
    let appends = List<Asked>()
    member val Size = 0 with get, set
    member val Held: byte[] = [||] with get, set
    member val IsComplete = false with get, set
    member val Reads = 0 with get, set
    member val Created: string = null with get, set
    member val At: string -> string = (fun path -> path + "/s1") with get, set
    member val OnRead: unit -> Said option = (fun () -> None) with get, set
    member val OnAppend: byte[] -> bool -> Said option = (fun _ _ -> None) with get, set

    /// Each append as it arrived, also one that was not taken.
    member _.Appends: Asked list = List.ofSeq appends

    member _.Count = appends.Count
    member _.Stated(header: string) : string list = [ for asked in appends -> asked.Header header ]
    member this.Record: Props = mapOf [ "id", "s1"; "size", this.Size; "offset", this.Held.Length ]
    member this.Offset: (string * string) list = [ "Upload-Offset", string this.Held.Length ]

    member _.Completes(isComplete: bool) : (string * string) list =
        if it.IsTus then [] else [ "Upload-Complete", (if isComplete then "?1" else "?0") ]

    /// Takes the bytes that an append goes on with, as the dialect completes an upload.
    member this.Take (body: byte[]) (isLast: bool) : unit =
        this.Held <- Array.append this.Held body
        this.IsComplete <- this.Held.Length = this.Size && (it.IsTus || isLast)

    /// The offset that a request states is the one held.
    member this.IsNext: bool = string this.Held.Length = (Seq.last appends).Header "upload-offset"

    /// The first append breaks off once this many of its bytes arrived.
    member this.Breaks(at: int) : unit =
        this.OnAppend <-
            fun body _ ->
                if 1 = appends.Count then
                    this.Take (Array.truncate at body) false
                    Some Leaves
                else
                    None

    member private _.Speaks(asked: Asked) : bool =
        if it.IsTus then
            "1.0.0" = asked.Header "tus-resumable"
        else
            "11" = asked.Header "upload-draft-interop-version"

    member private this.Append(asked: Asked) : Said =
        let isLast = "?1" = asked.Header "upload-complete"
        appends.Add asked

        let isSpoken =
            if it.IsTus then
                "application/offset+octet-stream" = asked.Header "content-type"
            else
                "application/partial-upload" = asked.Header "content-type"
                && isLast = (string (this.Size - asked.Body.Length) = asked.Header "upload-offset")

        match this.OnAppend asked.Body isLast with
        | Some said -> said
        | None when not (isSpoken && this.Speaks asked) -> Says(400, [], null)
        | None when not this.IsNext -> Says(409, this.Offset @ this.Completes false, null)
        | None ->
            this.Take asked.Body isLast
            Says(204, this.Offset @ this.Completes this.IsComplete, null)

    member private this.Answer(asked: Asked) : Said =
        match asked.Method with
        | "POST" ->
            this.Size <- toInt (held "size" (asProps (readJson asked.Text)))
            this.IsComplete <- it.IsTus && 0 = this.Size
            this.Created <- asked.Path
            Says(201, [ "Location", this.At asked.Path ], this.Record)
        | "GET" when not (this.Speaks asked) -> Says(400, [], null)
        | "GET" ->
            this.Reads <- this.Reads + 1

            // Under tus its record alone gives the offset.
            this.OnRead()
            |> Option.defaultWith (fun () ->
                Says(200, (if it.IsTus then [] else this.Offset @ this.Completes this.IsComplete), this.Record))
        | _ -> this.Append asked

    member private _.Typed(headers: (string * string) list) : (string * string) list =
        [ "Content-Type", "application/json"
          if it.IsTus then
              "Tus-Resumable", "1.0.0"
          yield! headers ]

    /// This server on a port of its own.
    member this.Listen() : Origin =
        new Origin(fun asked ->
            match lock this (fun () -> this.Answer asked) with
            | Leaves -> ignore
            | Says(204, headers, _) -> fun stream -> send stream (head 204 (this.Typed headers))
            | Says(status, headers, record) ->
                bytes status (this.Typed headers) (Encoding.UTF8.GetBytes(jsonText (record |> orElse Props))))

    /// This server in place of a client's transport.
    member this.Transport: string * obj =
        transport (fun url fetchdef ->
            let asked =
                { Method = textOf (held "method" fetchdef)
                  Target = (Uri url).PathAndQuery
                  Headers = Map [ for kv in asProps (held "headers" fetchdef) -> lower kv.Key, textOf kv.Value ]
                  Body = contentIn (held "body" fetchdef) }

            match this.Answer asked with
            | Leaves -> raise (IOException "the connection was closed")
            | Says(status, headers, record) ->
                answer status [ for name, value in this.Typed headers -> name, box value ] record)

/// A stream in pieces that no append ends with.
let private streamed (client: ProjectNameSDK) (data: byte[]) : BinarySourceBase =
    BinarySource.Stream(client, Seq.chunkBySize 700 data, size = data.LongLength)

/// Bytes in pieces of 300 that can be read again, of the size that a case gives them, and
/// the offset that each reading began at.
type private Reread(data: byte[], stated: int) =
    inherit BinarySourceBase("bytes", null, "")
    let opened = List<int64>()
    member _.Opened = List.ofSeq opened
    override _.Size = Some(int64 stated)
    override _.Replayable = true
    override this.Open ctx = this.OpenAt(ctx, 0L)

    override _.OpenAt(_, offset) =
        opened.Add offset
        Seq.chunkBySize 300 data[int offset ..]

/// What a case sends: bytes, and the sources that this SDK has the plugins for.
let private sources: (string * (ProjectNameSDK -> Folder -> byte[] -> obj)) list =
    [ "bytes", (fun _ _ data -> data)
      "a file", (fun client folder data -> BinarySource.Path(client, folder.With("up.bin", data)))
      "a stream", (fun client _ data -> streamed client data) ]

let private sent =
    sources
    |> List.filter (fun (name, _) ->
        match name with
        | "a file" -> has "fs"
        | "a stream" -> has "stream"
        | _ -> true)

let private isStream (name: string) = "a stream" = name
let private chunks (size: int) : (string * obj) list = [ "session", mapOf [ "chunk", size ] ]

let private bounded (size: int) (attempts: int) : (string * obj) list =
    [ "session", mapOf [ "chunk", size; "attempts", attempts ] ]

/// An entity with a session that is open on the server of this client.
let private openOn (it: Ref) (client: ProjectNameSDK) (size: int) : ProjectNameEntityBase * IBinarySession =
    let entity, session = it.On client
    operate entity "create" [ "size", size ] |> ignore
    entity, session

let private conflicts (send: unit -> IEntity) : string =
    let err = refused "binary_session_conflict" send
    equal 409 err.Status
    err.Message

/// A caller's stream that is never done, and says whether it was let go.
let private endless (released: bool ref) : seq<byte[]> =
    seq {
        try
            while true do
                Array.create 500 7uy
        finally
            released.Value <- true
    }

let private served (block: Block) (it: Ref) : Test list =
    let case (title: string) (body: Host -> ProjectNameSDK -> Origin -> unit) (own: (string * obj) list) : Test =
        block.Case $"{it.Entity} ({it.Dialect}): {title}" (fun () ->
            let host = Host it
            use origin = host.Listen()
            body host (moving origin.Base own []) origin)

    [ case
          "Send moves the whole source in chunks, under the dialect's own headers"
          (fun host client _ ->
              let entity, session = openOn it client size
              let seen = List<Props>()
              check "Send gives another entity" (same entity (session.Send(content 1, ctrl = [ told seen ])))
              equal (content 1) host.Held

              if it.IsTus then
                  equal (List.replicate 5 "1.0.0") (host.Stated "tus-resumable")
              else
                  equal [ "?0"; "?0"; "?0"; "?0"; "?1" ] (host.Stated "upload-complete")

              equal [ 1000; size ] [ for at in [ 0; seen.Count - 1 ] -> held "count" seen[at] ]
              equal [ size ] (List.distinct [ for report in seen -> held "total" report ]))
          (chunks 1000)

      case
          "an append that is redirected is read again, and its bytes are in the digest once"
          (fun host client _ ->
              let _, session = openOn it client size

              host.OnAppend <-
                  fun _ _ ->
                      if 1 = host.Count then
                          Some(Says(307, [ "Location", (List.last host.Appends).Target ], null))
                      else
                          None

              session.Send(Reread(content 26, size)) |> ignore
              equal (content 26) host.Held
              equal 6 host.Count
              equal (digest (content 26)) (held "sha256" (session.Token())))
          (bounded 1000 1)

      for name, source in sent do
          if isStream name then
              case
                  "a stream is spent by an append that failed once its bytes left, and never kept in memory"
                  (fun host client _ ->
                      use folder = new Folder()
                      let _, session = openOn it client size
                      host.Breaks 600
                      let send () = session.Send(source client folder (content 3))
                      refused "binary_source_spent" send |> ignore
                      equal (1, 1) (host.Count, host.Reads))
                  (chunks 2000)
          else
              case
                  $"an append that breaks off goes on from the offset that the server holds: {name}"
                  (fun host client _ ->
                      use folder = new Folder()
                      let _, session = openOn it client size
                      host.Breaks 600
                      session.Send(source client folder (content 2)) |> ignore
                      equal (content 2) host.Held
                      equal [ "0"; "600"; "2600"; "4600" ] (host.Stated "upload-offset"))
                  (chunks 2000)

      case
          "a 409 moves the append to the offset that is read after it"
          (fun host client _ ->
              let _, session = openOn it client size

              host.OnAppend <-
                  fun body _ ->
                      if 1 = host.Count then
                          host.Take (Array.truncate 100 body) false

                      None

              session.Send(content 4) |> ignore
              equal (content 4) host.Held
              equal 2 host.Reads)
          (chunks 1000)

      case
          "a session that is gone is final, with its status"
          (fun _ client _ ->
              for status in [ 404; 410 ] do
                  for isRead in [ true; false ] do
                      let host = Host it
                      use origin = host.Listen()
                      let _, session = openOn it (moving origin.Base [] []) size
                      let gone = Some(Says(status, [], null))

                      if isRead then
                          host.OnRead <- fun () -> gone
                      else
                          host.OnAppend <- fun _ _ -> gone

                      let err = refused "binary_session_expired" (fun () -> session.Send(content 5))
                      equal status err.Status
                      equal (if isRead then 0 else 1) host.Count)
          []

      for form, kept in keptForms do
          case
              $"a token resumes the session in another client, {form}"
              (fun host client origin ->
                  let _, session = openOn it client size
                  host.Breaks 600
                  broken (fun () -> session.Send(content 6)) |> ignore
                  let token = session.Token()
                  let names = [ "binary$"; "entity"; "dialect" ]
                  equal [ "session"; it.Entity; it.Dialect ] [ for name in names -> held name token ]
                  let _, again = it.On(moving origin.Base (chunks 2000) [])
                  let resumed = box (again.Resume(kept token)) :?> IBinarySession
                  resumed.Send(content 6) |> ignore
                  equal (content 6) host.Held)
              (bounded 2000 1)

      case
          "a session on another origin is refused, and its URL is a secret"
          (fun host client origin ->
              let signed = "q8Zt4LmW2xYb"
              let other = origin.Base.Replace("127.0.0.1", "localhost")
              host.At <- fun path -> $"{other}{path}/s1?signature={signed}"
              let _, session = openOn it client size
              let url = host.At host.Created

              let masked (client: ProjectNameSDK) : unit =
                  let root = client.GetRootCtx()
                  let forms = items [ url; url.Substring "http://".Length; "signature=" + signed; signed ]
                  equal (List.replicate 4 "[redacted]") (root.Utility.Clean root forms)

              masked client
              refused "binary_redirect_refused" (fun () -> session.Send(content 7)) |> ignore
              equal (0, 0) (host.Count, host.Reads)
              equal url (held "url" (session.Token()))
              let later = moving origin.Base [ "hosts", items [ "localhost" ] ] []
              (snd (it.On later)).Resume(session.Token()) |> ignore
              masked later)
          []

      case
          "write: false refuses before any request"
          (fun host client _ ->
              let _, session = openOn it client size
              refused "binary_denied" (fun () -> session.Send(content 8)) |> ignore
              equal (0, 0) (host.Count, host.Reads))
          [ "write", false ]

      if has "stream" then
          for declared, limits in [ 0, []; size, []; size, [ "connect", box 0; "idle", 0 ] ] do
              case
                  $"a Send given up on as its stream stalls ends at once: {declared} bytes, {limits.Length} limits off"
                  (fun host client _ ->
                      let _, session = openOn it client declared
                      use stop = new CancellationTokenSource()
                      use never = new ManualResetEventSlim()

                      let stalls =
                          seq {
                              stop.CancelAfter 50
                              never.Wait 20000 |> ignore
                              Array.zeroCreate<byte> declared
                          }

                      let source = BinarySource.Stream(client, stalls, size = int64 declared)
                      let started = Environment.TickCount64
                      let send () = session.Send(source, ctrl = [ "signal", stop.Token ])
                      refused "request_aborted" send |> ignore
                      let took = Environment.TickCount64 - started
                      never.Set()
                      check $"it took {took} ms" (took < 5000L)
                      equal 0 host.Held.Length)
                  limits

      if not it.IsTus then
          case
              "a server's max-append-size bounds each append"
              (fun host client _ ->
                  let _, session = openOn it client size

                  host.OnRead <-
                      fun () -> Some(Says(200, host.Offset @ [ "Upload-Limit", "max-append-size=1024" ], host.Record))

                  session.Send(content 9) |> ignore
                  equal [ 1024; 1024; 1024; 1024; 904 ] [ for asked in host.Appends -> asked.Body.Length ]
                  equal (content 9) host.Held)
              (chunks 4000) ]

let private declares (block: Block) (it: Ref) : Test =
    block.Case $"{it.Entity} ({it.Dialect}): a token resumes on the server that its operations declare" (fun () ->
        let host = Host it
        use origin = host.Listen()
        let server = mapOf [ "url", origin.Base ]
        let ops = asProps (propAt [ it.Entity; "op" ] entities)
        let points = [ for op in ops.Keys do yield! pointsOf it.Entity op ]
        let held' = [ for point in points -> point, held "servers" point ]

        try
            for point in points do
                point["servers"] <- listOf [ server ]

            let session () = it.On(moving "" (bounded 2000 1) [])
            let entity, first = session ()
            operate entity "create" [ "size", size ] |> ignore
            host.Breaks 600
            broken (fun () -> first.Send(content 10)) |> ignore
            let token = first.Token()
            check (textOf (held "url" token)) ((textOf (held "url" token)).StartsWith origin.Base)
            let resume (token: Props) () = (snd (session ())).Resume token
            (box (resume token ()) :?> IBinarySession).Send(content 10) |> ignore
            equal (content 10) host.Held
            refused "binary_resume_invalid" (resume (over token (mapOf [ "url", "http://localhost:1/x" ]))) |> ignore
        finally
            for point, servers in held' do
                if isNull servers then
                    point.Remove "servers" |> ignore
                else
                    point["servers"] <- servers)

let private scripted (block: Block) (it: Ref) : Test list =
    let case (title: string) (body: Host -> unit) : Test =
        block.Case $"{it.Entity} ({it.Dialect}): {title}" (fun () -> body (Host it))

    let clientOf (host: Host) (own: (string * obj) list) : ProjectNameSDK =
        moving "http://api.test" own [ host.Transport ]

    let opened (host: Host) (own: (string * obj) list) : IBinarySession = snd (openOn it (clientOf host own) size)
    let says (status: int) (headers: (string * string) list) : Said option = Some(Says(status, headers, null))

    [ case "an append answered with an offset past what it sent is refused for good" (fun host ->
          let session = opened host (chunks 1000)

          host.OnAppend <-
              fun body isLast ->
                  host.Take body isLast
                  says 204 [ "Upload-Offset", string size ]

          conflicts (fun () -> session.Send(content 11)) |> ignore
          equal (1, 1000) (host.Count, host.Held.Length))

      case "an offset read past the size is refused before any append" (fun host ->
          let session = opened host (chunks 1000)
          let far = mapOf [ "id", "s1"; "size", size; "offset", 999999 ]
          host.OnRead <- fun () -> Some(Says(200, [ "Upload-Offset", "999999" ], far))
          conflicts (fun () -> session.Send(content 12)) |> ignore
          equal 0 host.Count)

      case "an offset that fits no safe integer is refused, read or answered" (fun host ->
          let huge = [ "Upload-Offset", "99999999999999999999" ]
          let session = opened host []
          host.OnRead <- fun () -> Some(Says(200, huge, mapOf [ "id", "s1"; "size", size ]))
          contains "safe integer" (conflicts (fun () -> session.Send(content 13)))
          equal 0 host.Count
          let host = Host it
          let session = opened host (chunks 1000)
          host.OnAppend <- fun _ _ -> says 204 huge
          contains "safe integer" (conflicts (fun () -> session.Send(content 13)))
          equal 1 host.Count)

      case "a 409 is judged by the offset read after it, never by its own header" (fun host ->
          let session = opened host (bounded 1000 3)
          host.OnAppend <- fun _ _ -> says 409 [ "Upload-Offset", string size ]
          equal 409 (broken (fun () -> session.Send(content 14))).Status
          equal (0, 3, 3) (host.Held.Length, host.Count, host.Reads))

      case "an append answered without the offset that it reached is refused" (fun host ->
          let session = opened host (chunks 1000)

          host.OnAppend <-
              fun body isLast ->
                  host.Take body isLast
                  says 204 []

          contains "without the offset" (conflicts (fun () -> session.Send(content 15)))
          equal 1 host.Count)

      case "an offset short of what was sent is continued from" (fun host ->
          let session = opened host (chunks 1000)

          host.OnAppend <-
              fun body isLast ->
                  if host.IsNext then
                      host.Take (if body.Length <= 100 then body else body[.. body.Length - 101]) isLast
                      says 204 (host.Offset @ host.Completes host.IsComplete)
                  else
                      None

          session.Send(content 16) |> ignore
          equal (content 16) host.Held)

      case "an append that the server takes no bytes of is a failure" (fun host ->
          let session = opened host (bounded 1000 3)

          host.OnAppend <-
              fun _ _ ->
                  if 20 < host.Count then
                      says 410 []
                  else
                      says 204 (host.Offset @ host.Completes false)

          conflicts (fun () -> session.Send(content 17)) |> ignore
          equal 3 host.Count)

      case "an operation that failed is seen, whatever the control says of a throw" (fun host ->
          let session = opened host (bounded 1000 2)
          host.OnAppend <- fun _ _ -> says 500 []
          let err = refused "request_status" (fun () -> session.Send(content 17, ctrl = [ "throw", false ]))
          equal (500, 2) (err.Status, host.Count))

      for name, source in sent do
          case $"an empty source completes the session in the dialect's way: {name}" (fun host ->
              use folder = new Folder()
              let client = clientOf host []
              let entity, session = openOn it client 0
              check "Send gives another entity" (same entity (session.Send(source client folder [||])))
              equal (if it.IsTus then [] else [ "?1" ]) (host.Stated "upload-complete")
              check "the server does not hold the upload complete" host.IsComplete)

      for name, source in sent do
          case $"the token of an upload that failed has the digest of what the server holds: {name}" (fun host ->
              use folder = new Folder()
              let client = clientOf host (bounded 2000 2)
              let _, session = openOn it client size
              let held' = if isStream name then 2000 else 600

              host.OnAppend <-
                  fun body _ ->
                      match host.Count with
                      | 1 when isStream name -> None
                      | 1 ->
                          host.Take (Array.truncate held' body) false
                          Some Leaves
                      | 2 -> says 500 []
                      | _ -> None

              let code = if isStream name then "binary_source_spent" else "request_status"
              refused code (fun () -> session.Send(source client folder (content 27))) |> ignore
              let token = session.Token()
              equal held' (held "offset" token)
              equal (digest (Array.truncate held' (content 27))) (held "sha256" token)
              let resumed = box (session.Resume token) :?> IBinarySession
              resumed.Send(source client folder (content 27)) |> ignore
              equal (content 27) host.Held)

      case "a source that can be read again is read once, its digest with it" (fun host ->
          let source = Reread(content 28, size)
          (opened host (chunks 1000)).Send source |> ignore
          equal (content 28) host.Held
          equal [ 0L; 1000L; 2000L; 3000L; 4000L ] source.Opened)

      case "a source that ends before the size it gives is refused" (fun host ->
          let client = clientOf host (bounded 5000 2)
          let _, session = openOn it client (size + 9)
          let err = refused "binary_source_refused" (fun () -> session.Send(Reread(content 29, size + 9)))
          contains "ended 9 bytes before the size" err.Message
          equal (content 29) host.Held)

      if has "stream" then
          case "a stream is never gone on with from behind where it stands" (fun host ->
              let client = clientOf host (chunks 1000)
              let _, session = openOn it client size

              host.OnAppend <-
                  fun body _ ->
                      host.Take (Array.truncate 600 body) false
                      says 204 (host.Offset @ host.Completes false)

              refused "binary_source_spent" (fun () -> session.Send(streamed client (content 30))) |> ignore
              equal (1, 600) (host.Count, host.Held.Length))

          case "a stream that was let go gives no more" (fun host ->
              let client = clientOf host []
              let tape = new Tape(blank 9 10)
              let cursor = SourceCursor(BinarySource.Stream(client, tape, size = 90L))
              cursor.Release()
              refused "binary_source_spent" (fun () -> List.ofSeq (cursor.Read(client.GetRootCtx(), 0L, 90L))) |> ignore
              equal (0, 1) (tape.Taken, tape.Released))

          case "a stream that declares no bytes and gives some is refused, unsent" (fun host ->
              let client = clientOf host []
              let _, session = openOn it client 0
              let source = BinarySource.Stream(client, seq [ [| 1uy; 2uy |] ], size = 0L)
              refused "binary_source_refused" (fun () -> session.Send source) |> ignore
              equal 0 host.Count)

      if not it.IsTus then
          case "the upload ends only when the server says that it is complete" (fun host ->
              let session = opened host (chunks 1000)

              host.OnAppend <-
                  fun body isLast ->
                      if host.IsNext then
                          host.Take body false
                          says 204 (host.Offset @ (if isLast then host.Completes false else []))
                      else
                          None

              conflicts (fun () -> session.Send(content 18)) |> ignore
              equal 2 host.Reads

              for said in [ []; [ "Upload-Complete", "1" ]; [ "Upload-Complete", "true" ] ] do
                  let host = Host it
                  let session = opened host (chunks 1000)

                  host.OnAppend <-
                      fun body isLast ->
                          if isLast then
                              host.Take body false
                              says 204 said
                          else
                              None

                  conflicts (fun () -> session.Send(content 18)) |> ignore
                  equal 2 host.Reads

              let host = Host it
              let entity, session = openOn it (clientOf host (chunks 1000)) size

              host.OnAppend <-
                  fun body isLast ->
                      host.Take body isLast

                      if isLast then
                          Some(Says(200, host.Completes true, mapOf [ "id", "s1" ]))
                      else
                          says 204 host.Offset

              check "Send gives another entity" (same entity (session.Send(content 18)))
              equal (content 18) host.Held)

          case "an append answered with Upload-Complete alone took all that it was sent" (fun host ->
              let session = opened host (chunks 1000)

              host.OnAppend <-
                  fun body isLast ->
                      host.Take body isLast
                      says 204 (host.Completes isLast)

              session.Send(content 18) |> ignore
              equal (content 18) host.Held
              equal (5, 1) (host.Count, host.Reads))

          for status, last in [ 403, 1; 422, 5 ] do
              case $"an upload whose target refuses it with {status} is over" (fun host ->
                  let session = opened host (chunks 1000)

                  host.OnAppend <-
                      fun body _ ->
                          if last = host.Count then
                              host.Take body true
                              says status (host.Completes true)
                          else
                              None

                  equal status (broken (fun () -> session.Send(content 18))).Status
                  contains $"ended with HTTP {status}" (conflicts (fun () -> session.Send(content 18)))
                  equal (last, 1) (host.Count, host.Reads)
                  let token = session.Token()
                  equal status (held "refused" token)
                  let _, other = it.On(clientOf host [])
                  refused "binary_resume_invalid" (fun () -> other.Resume token) |> ignore)

          case "an upload that is complete before its last byte is refused" (fun _ ->
              let early (script: Host -> unit) (appends: int) : unit =
                  let host = Host it
                  let session = opened host (chunks 1000)
                  script host
                  contains "before its last byte" (conflicts (fun () -> session.Send(content 18)))
                  equal (appends, 1) (host.Count, host.Reads)

              let complete = [ "Upload-Complete", "?1" ]
              early (fun host -> host.OnAppend <- fun _ _ -> says 204 complete) 1
              early (fun host -> host.OnAppend <- fun _ _ -> says 204 (("Upload-Offset", "1000") :: complete)) 1

              early
                  (fun host ->
                      let record = mapOf [ "id", "s1"; "size", size; "offset", 1000 ]
                      host.OnRead <- fun () -> Some(Says(200, ("Upload-Offset", "1000") :: complete, record)))
                  0)

          case "a parameter on a header of the dialect changes nothing" (fun host ->
              let session = opened host []

              let headers () =
                  [ "Upload-Offset", $"{host.Held.Length};a=1"
                    "Upload-Length", $"{size};a"
                    "Upload-Complete", (if host.IsComplete then "?1" else "?0") + ";a=\"b;c\""
                    "Upload-Limit", "max-size=9000;a, max-append-size=2000;a=\"b\"" ]

              host.OnRead <- fun () -> Some(Says(200, headers (), mapOf [ "id", "s1" ]))

              host.OnAppend <-
                  fun body isLast ->
                      host.Take body isLast
                      says 204 (headers ())

              session.Send(content 18) |> ignore
              equal (content 18) host.Held
              equal (3, 1) (host.Count, host.Reads))

          for limit, appends in [ 500, 0; 0, 5 ] do
              case $"an append limit of {limit} byte(s)" (fun host ->
                  let session = opened host (chunks 1000)
                  let limits = [ "Upload-Limit", $"max-append-size={limit}" ]
                  host.OnRead <- fun () -> Some(Says(200, host.Offset @ limits, host.Record))

                  // One below the least that the SDK sends is refused, and zero is no limit.
                  if 0 < limit then
                      contains "500" (conflicts (fun () -> session.Send(content 24)))
                  else
                      session.Send(content 24) |> ignore

                  equal appends host.Count)

          case "an append limit below the least is none for a rest that is smaller yet" (fun host ->
              let session = opened host (chunks 1000)
              host.Held <- Array.truncate (size - 400) (content 24)
              host.OnRead <- fun () -> Some(Says(200, ("Upload-Limit", "max-append-size=500") :: host.Offset, host.Record))
              session.Send(content 24) |> ignore
              equal (content 24) host.Held
              equal 1 host.Count)

      case "a server that rewinds after every success fails within the attempts" (fun host ->
          let session = opened host (bounded 1000 3)

          host.OnAppend <-
              fun body _ ->
                  if 50 < host.Count then
                      None
                  elif "0" <> List.last (host.Stated "upload-offset") then
                      host.Held <- [||]
                      says 409 host.Offset
                  else
                      host.Take body false
                      says 204 (host.Offset @ host.Completes false)

          conflicts (fun () -> session.Send(content 19)) |> ignore
          check $"{host.Count} appends" (host.Count <= 6))

      case "a rewind is not forgiven by the appends that follow it" (fun host ->
          let session = opened host (bounded 1000 2)

          host.OnAppend <-
              fun _ _ ->
                  if 3 = host.Count then
                      host.Held <- [||]
                      says 409 host.Offset
                  else
                      None

          conflicts (fun () -> session.Send(content 31)) |> ignore
          equal 4 host.Count)

      for name, source in sent do
          case $"a progress function that raises changes nothing: {name}" (fun host ->
              use folder = new Folder()
              let client = clientOf host (chunks 1000)
              let _, session = openOn it client size
              let mutable calls = 0

              let fails (_: Props) : unit =
                  calls <- calls + 1
                  failwith "caller bug"

              session.Send(source client folder (content 20), ctrl = [ "progress", box fails ]) |> ignore
              equal (content 20) host.Held
              equal 1 host.Reads
              check "progress was not told" (0 < calls))

      if has "stream" then
          for status, isRead in [ 410, false; 413, false; 410, true ] do
              let what = if isRead then "offset read" else "append"

              case $"Send lets the caller's stream go as its {what} is refused with {status}" (fun host ->
                  let client = clientOf host (chunks 1000)
                  let _, session = openOn it client size

                  if isRead then
                      host.OnRead <- fun () -> says status []
                  else
                      host.OnAppend <- fun _ _ -> says status []

                  let send (session: IBinarySession) (stream: obj) : unit =
                      let source = BinarySource.Stream(client, stream, size = int64 size)
                      broken (fun () -> session.Send source) |> ignore

                  let stream = new Source(String('x', size))
                  send session stream
                  check "the stream is open" (0 < stream.Released)
                  let released = ref false
                  send (snd (openOn it client size)) (endless released)
                  // A sequence that was not begun has nothing to let go.
                  equal (not isRead) released.Value)

          case "Send takes the size that its option gives of a longer stream, and lets the rest go" (fun host ->
              let client = clientOf host (chunks 1000)
              let _, session = openOn it client 3000
              let released = ref false
              session.Send(BinarySource.Stream(client, endless released), [ "size", 3000 ]) |> ignore
              equal 3000 host.Held.Length
              check "the stream is open" released.Value)

          case "a size that neither the source nor the session says is asked for" (fun host ->
              let client = clientOf host []
              let _, session = openOn it client size
              host.OnRead <- fun () -> Some(Says(200, [ "Upload-Offset", "0" ], mapOf [ "id", "s1" ]))
              let source = BinarySource.Stream(client, endless (ref false))
              contains "Send() needs the size" (refused "binary_source_refused" (fun () -> session.Send source)).Message
              equal 0 host.Count)

      case "a token says what record it is of, and how much of it there is" (fun _ ->
          let entity, session = it.On(moving "http://api.test" [] [])
          entity.Data [ "id", "s1"; "size", size ] |> ignore
          // Resume takes no list and no map in a match.
          let nodes: (string * obj) list = [ "list", items [ "a" ]; "map", mapOf [ "a", 1 ] ]
          entity.Match([ "group", box "g1"; "page", 2 ] @ nodes) |> ignore

          let token =
              mapOf
                  [ "binary$", "session"
                    "entity", it.Entity
                    "dialect", it.Dialect
                    "match", mapOf [ "id", "s1"; "group", "g1"; "page", 2 ]
                    "offset", 0
                    "size", size ]

          equal token (session.Token())
          let resumed = session.Resume(over token (mapOf [ "offset", 7 ]))
          check "Resume gives the same entity" (not (same entity resumed))
          equal (held "match" token) (resumed.Data())
          equal (over token (mapOf [ "offset", 7 ])) ((box resumed :?> IBinarySession).Token())
          equal token (session.Token()))

      case "the token of a whole upload has the size that its source gave" (fun host ->
          let token = (opened host []).Token()
          host.OnRead <- fun () -> Some(Says(200, host.Offset, mapOf [ "id", "s1" ]))
          let _, other = it.On(clientOf host [])
          let resumed = box (other.Resume(over token (mapOf [ "size", null ]))) :?> IBinarySession
          equal null (held "size" (resumed.Token()))
          resumed.Send(content 33) |> ignore
          equal size (held "size" (resumed.Token())))

      case "a create that failed opens no session" (fun _ ->
          let fails = transport (fun _ _ -> answer 500 [ "Location", "/upload/s1" ] (Props()))
          let entity, session = it.On(moving "http://api.test" [] [ fails ])
          raised (fun () -> operate entity "create" [ "size", size ]) |> ignore
          equal null (held "url" (session.Token())))

      case "a session on another origin is sent to where the hosts option names it" (fun host ->
          host.At <- fun path -> $"https://cdn.test{path}/s1"
          refused "binary_redirect_refused" (fun () -> (opened host []).Send(content 34)) |> ignore
          equal (0, 0) (host.Count, host.Reads)
          (opened host [ "hosts", items [ "cdn.test" ] ]).Send(content 34) |> ignore
          equal (content 34) host.Held)

      case "a resumed upload is held to the size in its token" (fun host ->
          let session = opened host []
          let token = over (session.Token()) (mapOf [ "size", box (size - 1) ])
          host.OnRead <- fun () -> Some(Says(200, host.Offset, mapOf [ "id", "s1" ]))
          let resumed = box (session.Resume token) :?> IBinarySession
          let err = refused "binary_resume_invalid" (fun () -> resumed.Send(content 32))
          contains "sizes differ" err.Message
          equal 0 host.Count)

      case "a source, a size option and a session that do not agree are refused" (fun host ->
          let session = opened host []
          let sized (size: int) () = session.Send(content 21, [ "size", size ])
          refused "binary_source_refused" (sized 6000) |> ignore

          host.OnRead <-
              fun () -> Some(Says(200, [ "Upload-Offset", "0"; "Upload-Length", "6000" ], mapOf [ "id", "s1" ]))

          refused "binary_source_refused" (fun () -> session.Send(content 21)) |> ignore
          equal 0 host.Count)

      case "a resumed session takes its own source alone" (fun host ->
          let session = opened host (bounded 1000 1)
          host.OnAppend <- fun _ _ -> if 2 = host.Count then says 500 [] else None
          broken (fun () -> session.Send(content 22)) |> ignore
          let token = session.Token()
          equal 1000 (held "offset" token)
          equal (digest (Array.truncate 1000 (content 22))) (held "sha256" token)
          let _, other = it.On(clientOf host (chunks 1000))
          let resumed () = box (other.Resume token) :?> IBinarySession
          let longer = Array.append (content 22) (content 22)

          for source, opts in [ content 23, []; longer, []; content 22, [ "size", box 6000 ] ] do
              refused "binary_resume_invalid" (fun () -> (resumed ()).Send(source, opts)) |> ignore

          equal 2 host.Count
          let resumed = resumed ()
          resumed.Send(content 22) |> ignore
          equal (content 22) host.Held
          equal (digest (content 22)) (held "sha256" (resumed.Token())))

      case "a token that is no session's of this entity, or reaches too far, is refused" (fun _ ->
          let _, session = it.On(moving "http://api.test" [ "hosts", items [ "cdn.test" ] ] [])

          let token =
              mapOf
                  [ "binary$", "session"
                    "entity", it.Entity
                    "dialect", it.Dialect
                    "match", mapOf [ "id", "s1" ]
                    "offset", 0
                    "size", 10 ]

          for name, value in
              [ "binary$", box "resume"
                "entity", "other"
                "dialect", "other"
                "match", null
                "match", mapOf [ "id", Props() ]
                "offset", -1
                "offset", 11
                "size", 1.5
                "sha256", "not a digest"
                "refused", 403
                "slot", ""
                "slot", "content"
                "url", "http://user:pw@api.test/upload/s1"
                "url", "ftp://api.test/upload/s1"
                "url", "ftp://cdn.test/upload/s1"
                "url", "javascript:alert(1)"
                "url", "http://elsewhere.test/upload/s1" ] do
              let wrong = over token (mapOf [ name, value ])
              let err = raised (fun () -> session.Resume wrong)
              check $"{name}: {show value}: {err}" ("binary_resume_invalid" = codeOf err)

              if "size" = name || box -1 = value then
                  contains "no whole offset and size" err.Message

          for none in [ null; box "token"; 1; Props() ] do
              refused "binary_resume_invalid" (fun () -> session.Resume none) |> ignore

          for url in [ "http://api.test/upload/s1"; "https://cdn.test/upload/s1" ] do
              let resumed = session.Resume(pairs (over token (mapOf [ "url", url ])))
              equal url (held "url" ((box resumed :?> IBinarySession).Token())))

      case "a session whose Location is a query alone keeps the path of its create" (fun host ->
          host.At <- fun _ -> "?upload_id=s1"
          let token = (opened host []).Token()
          equal $"http://api.test{host.Created}?upload_id=s1" (held "url" token))

      case "Resume makes the token's URL and record secrets of the client" (fun _ ->
          let client = moving "http://api.test" [] []
          let url, id = "http://api.test/upload/s1?sig=CAPSIG-r5t6y7u8i9", "CAPID-o9i8u7y6t5"

          let token =
              [ "binary$", box "session"
                "entity", it.Entity
                "dialect", it.Dialect
                "match", mapOf [ "id", id ]
                "offset", 0
                "url", url ]

          (snd (it.On client)).Resume token |> ignore
          let root = client.GetRootCtx()
          equal (items [ "[redacted]"; "[redacted]" ]) (root.Utility.Clean root (items [ url; id ])))

      case "the chunk option of a call is before the client's" (fun host ->
          (opened host (chunks 1000)).Send(content 25, [ "chunk", 2000 ]) |> ignore
          equal [ 2000; 2000; 1000 ] [ for asked in host.Appends -> asked.Body.Length ])

      case "a chunk option of 0 takes the default chunk" (fun host ->
          (opened host (chunks 0)).Send(content 25) |> ignore
          equal 1 host.Count
          equal (content 25) host.Held)

      case "a source in a field that the operation does not declare binary is refused, unsent" (fun host ->
          let entity, _ = it.On(clientOf host [])
          let create () = operate entity "create" [ "size", 5; "note", BinarySource.Bytes "x" ]
          refused "binary_source_refused" create |> ignore
          equal null host.Created)

      // What both endpoints that Send calls take outside their path.
      let args =
          let appends = [ for op in [ "update"; "patch"; "create" ] do yield! pointsOf it.Entity op ]

          match pointsOf it.Entity "load", List.tryFind (isFile "body") appends with
          | read :: _, Some append ->
              let isShared (arg: Arg) (other: Arg) =
                  (arg.Kind, arg.Name, arg.Wire) = (other.Kind, other.Name, other.Wire)

              let others = argsOf append
              argsOf read |> List.filter (fun arg -> List.exists (isShared arg) others)
          | _ -> []

      if not args.IsEmpty then
          case "Send takes the arguments that its entity's match holds" (fun host ->
              let sent = List<string list>()
              let _, served = host.Transport
              let fetch = held "fetch" (asProps served) :?> (string -> Props -> obj)

              let keeps (url: string) (fetchdef: Props) : obj =
                  if "POST" <> textOf (held "method" fetchdef) then
                      sent.Add(carried args url (asProps (held "headers" fetchdef)))

                  fetch url fetchdef

              let entity, session = openOn it (moving "http://api.test" (chunks 2000) [ transport keeps ]) size
              let matching = asProps (entity.Match())
              entity.Match(pairs (over matching (mapOf [ for arg in args -> arg.Name, arg.Value ]))) |> ignore
              session.Send(content 16) |> ignore
              equal (content 16) host.Held
              equal (List.replicate 4 (expected args)) sent) ]

let private lacking (block: Block) (it: Ref) : Test =
    block.Case $"{it.Entity} ({it.Dialect}): Send names the plugin that this SDK lacks" (fun () ->
        let host = Host it
        let _, session = openOn it (moving "http://api.test" [] [ host.Transport ]) size
        let err = refused "binary_feature_inactive" (fun () -> session.Send(content 10))
        contains $"{it.Plugin} plugin" err.Message
        equal (0, 0) (host.Count, host.Reads))

let private block =
    Block(
        "session",
        (if List.exists isSession names then
             None
         else
             Some "this SDK declares no upload session")
    )

let sessions =
    block.Suite(fun () ->
        [ for it in refs.Value do
              if has it.Plugin then
                  yield! served block it
                  declares block it
                  yield! scripted block it
              else
                  lacking block it ])
