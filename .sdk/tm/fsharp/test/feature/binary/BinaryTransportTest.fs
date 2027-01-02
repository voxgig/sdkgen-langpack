// ProjectName SDK test: what the wire may do to a transfer. None of it may end the
// process, or pass for a whole file.

module ProjectNameSdk.Test.BinaryTransportTest

open System
open System.IO
open System.Net
open System.Net.Sockets
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots
open ProjectNameSdk.Test.BinarySupport

let private block = Block("transport", noMove)
let private whole = Array.init 1048576 (fun at -> byte (at * 13 + 5))
let private cutAt = 200000
let private file = Array.init 1000 (fun at -> byte (at * 3 + 1))

/// A server that states the whole file's length and breaks off inside it, and gives the
/// rest to a request that asks for it.
let private closing (move: Move) : Origin =
    new Origin(fun asked ->
        let headers =
            [ "Content-Type", move.Media; "ETag", "\"t1\""; "Repr-Digest", sha "sha-256" whole ]

        match rangeOf whole.Length (asked.Header "range") with
        | Some(first, last) ->
            bytes 206 (headers @ [ "Content-Range", $"bytes {first}-{last}/{whole.Length}" ]) whole[first..last]
        | None ->
            fun stream ->
                send stream (head 200 (headers @ [ "Content-Length", string whole.Length ]))
                stream.Write(whole, 0, cutAt))

let private reading (move: Move) : Test list =
    let case (title: string) (body: unit -> unit) = block.Case $"{move.Label}: {title}" body
    let typed (headers: (string * obj) list) = ("content-type", box move.Media) :: headers

    [ if has "stream" then
          case "a body closed early under a slow reader fails the call, not the process" (fun () ->
              use origin = closing move
              let mutable taken = 0

              let slowly (chunk: byte[]) : unit =
                  taken <- taken + chunk.Length
                  Thread.Sleep 15

              let pipe () = (move.Handle(moving origin.Base [] [])).Pipe slowly
              refused "binary_truncated" pipe |> ignore
              check $"{taken} bytes were taken" (taken <= cutAt))

      if has "fs" then
          case "a body closed early fails a Save, and leaves nothing" (fun () ->
              use origin = closing move
              use folder = new Folder()
              let handle = move.Handle(moving origin.Base [ "attempts", 1 ] [])
              refused "binary_truncated" (fun () -> handle.Save(folder.File "early.bin")) |> ignore
              equal [] folder.Names)

      if has "fs" && has "resume" then
          case "a body closed early is asked for again from where it stopped, and completes" (fun () ->
              use origin = closing move
              use folder = new Folder()
              (move.Handle(moving origin.Base [] [])).Save(folder.File "resumed.bin") |> ignore
              check "the file differs" (whole = File.ReadAllBytes(folder.File "resumed.bin"))

              match [ for asked in origin.Asked -> rangeOf whole.Length (asked.Header "range") ] with
              | [ None; Some(first, _) ] -> check $"asked from {first}" (0 < first && first <= cutAt)
              | asked -> failwith $"asked for {show asked}")

      case "a range of the last bytes is answered whole, or refused" (fun () ->
          let last (header: string) (body: byte[]) : byte[] =
              let headers: (string * obj) list = [ "content-range", header; "content-length", string body.Length ]
              (Served(move, 206, headers, body).On []).Bytes [ "range", props [ "last", 100 ] ]

          refused "binary_truncated" (fun () -> last "bytes 998-999/1000" file[998..]) |> ignore
          equal file[..69] (last "bytes 0-69/70" file[..69]))

      if has "stream" then
          case "the idle limit times the network, not a reader that waits" (fun () ->
              let size = cutAt
              use origin = new Origin(fun _ -> bytes 200 [ "Content-Type", move.Media ] whole[.. size - 1])
              let handle () = move.Handle(moving origin.Base [ "idle", 1000 ] [])
              let waits () = Thread.Sleep 1500

              // Reads to the end, and waits before this many bytes were taken.
              let read (from: int) : unit =
                  use stream = (handle ()).Stream()
                  let buffer = Array.zeroCreate<byte> 65536
                  let mutable taken = 0

                  if 0 = from then
                      waits ()

                  let mutable count = stream.Read(buffer, 0, buffer.Length)

                  while 0 < count do
                      if taken < from && from <= taken + count then
                          waits ()

                      taken <- taken + count
                      count <- stream.Read(buffer, 0, buffer.Length)

                  equal size taken

              let pipe () : unit =
                  let mutable taken = 0

                  let slowly (chunk: byte[]) : unit =
                      if 0 = taken then
                          waits ()

                      taken <- taken + chunk.Length

                  (handle ()).Pipe slowly |> ignore
                  equal size taken

              // Side by side, as each waits half as long again as the limit.
              let bodies: (unit -> unit) list = [ (fun () -> read 0); (fun () -> read 1); pipe ]
              equal [] (crowd bodies.Length (fun n -> bodies[n - 1] ())))

      case "a redirect's body is let go, followed or refused" (fun () ->
          for location, code in [ "/next", null; "http://elsewhere.test/f", "binary_redirect_refused" ] do
              let hop = new Tape(blank 10 100)

              let reply (count: int) (_: string) (_: Props) : obj =
                  if 1 = count then
                      carrying 302 (typed [ "location", location ]) hop
                  else
                      carrying 200 (typed []) file

              let handle = Served(move, reply).On []

              if isNull code then
                  equal file (handle.Bytes())
              else
                  refused code handle.Bytes |> ignore

              soon (fun () -> 1 = hop.Released))

      case "a transfer given up at its limit keeps the link that it is then sent on to" (fun () ->
          use given = new ManualResetEventSlim()
          use followed = new ManualResetEventSlim()
          let link = "https://files.example.test/e1?sig=c2lnbmF0dXJl"

          let fetch (url: string) (_: Props) : obj =
              if link = url then
                  followed.Set()
                  carrying 200 [] file
              else
                  given.Wait 20000 |> ignore
                  carrying 302 [ "location", link ] null

          let at = "https://api.example.test"
          let client = moving at [ "connect", 5 ] (transport fetch :: single)
          let utility = client.GetUtility()
          let ctx = utility.MakeContext (mapOf [ "opname", "load" ]) (client.GetRootCtx())
          let transfer = mapOf [ "slot", "file"; "direction", "read" ]
          let fetchdef = mapOf [ "method", box "GET"; "headers", Props(); "transfer", transfer ]
          refused "timeout" (fun () -> utility.Fetcher ctx (at + "/e1") fetchdef) |> ignore
          given.Set()
          check "it was not sent on" (followed.Wait 10000)
          check "the call was told the link" (not (utility.CleanSecret ctx "x-note" link)))

      if carries "netsim" then
          case "a simulated fault of a body touches a transfer, and nothing else" (fun () ->
              let record = mapOf [ "id", "p1"; "pad", String('z', 40) ]

              let reply (_: int) (url: string) (_: Props) : obj =
                  if url.EndsWith("/plain", StringComparison.Ordinal) then
                      let plain = carrying 200 [ "content-type", "application/json" ] (toBytes (jsonText record))
                      plain["json"] <- (fun () -> box record)
                      plain
                  else
                      carrying 200 (typed []) file

              let faults = mapOf [ "cut", mapOf [ "after", 10 ]; "corrupt", mapOf [ "at", 2 ] ]
              let netsim = mapOf [ "active", box true; "body", faults ]
              let served = Served(move, reply)
              let client = served.Client [] [ "feature", mapOf [ "retry", off; "netsim", netsim ] ]
              let plain = client.Direct [ "path", "/plain" ]
              equal (true, record) (isTrue (held "ok" plain), asProps (held "data" plain))
              let handle = move.Handle client
              refused "binary_truncated" handle.Bytes |> ignore
              equal file (handle.Bytes())) ]

/// An operation that sends a file in this field of its data. One that is redirected
/// sends it again at the API's own origin, and nowhere else.
let private sending (label: string) (name: string) (op: string) (point: Props) (field: string) : Test list =
    let forms: (string * (ProjectNameSDK -> Folder -> obj)) list =
        [ "bytes", (fun _ _ -> file)
          "a text", (fun _ _ -> String('y', file.Length))
          "a source", (fun _ _ -> BinarySource.Bytes file)
          if has "fs" then
              "a file", (fun client (folder: Folder) -> BinarySource.Path(client, folder.With("up.bin", file))) ]

    let send (status: int) (location: string) (form: ProjectNameSDK -> Folder -> obj) (sizes: int list ref) : Script =
        use folder = new Folder()

        let script =
            Script(fun _ url fetchdef ->
                sizes.Value <- sizes.Value @ [ (contentIn (held "body" fetchdef)).Length ]

                if url.EndsWith("/moved", StringComparison.Ordinal) then
                    answer 200 [ "content-type", "application/json" ] (mapOf [ "id", "p1" ])
                else
                    answer status [ if not (isNull location) then "location", location ] null)

        let client = script.Client [] single
        let entity = (entityOf client name).Value
        operate entity op (pairs (dataOf point) @ [ field, form client folder ]) |> ignore
        script

    [ for title, form in forms do
          block.Case $"{label}: {title} follows a 307 or 308 to the same origin alone" (fun () ->
              for status in [ 307; 308 ] do
                  let sizes = ref []
                  let script = send status "/moved" form sizes
                  equal [ "http://api.test/moved" ] (List.map fst script.Calls.Tail)
                  let first = sizes.Value.Head
                  check $"{first} bytes were sent" (file.Length <= first)
                  equal [ first; first ] sizes.Value

                  for location, why in
                      [ "https://elsewhere.test/moved", "an upload never follows a redirect to another origin"
                        null, "it names no location" ] do
                      let sizes = ref []
                      let err = refused "binary_redirect_refused" (fun () -> send status location form sizes)
                      contains why err.Message
                      equal 1 sizes.Value.Length) ]

/// A connection that is read at 64 KB in 25 ms.
[<Sealed>]
type private Slow(inner: Stream) =
    inherit ReadStream()

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        if 1 < count then
            Thread.Sleep 25

        inner.Read(buffer, offset, min count 65536)

/// An upload held in memory goes in pieces, each of which is a byte that moves.
let private lasting (move: Move) : Test list =
    let case (title: string) (body: unit -> unit) = block.Case $"{move.Label}: {title}" body
    let large = whole[.. cutAt - 1]
    let put (client: ProjectNameSDK) (source: obj) : unit = (move.Handle client).Put source |> ignore
    let side (works: (unit -> unit) list) : unit = equal [] (crowd works.Length (fun n -> works[n - 1] ()))

    /// The options of a client with these features on, and no retry but one named.
    let featured (names: string list) : (string * obj) list =
        [ "feature",
          mapOf
              [ "retry", off
                for name in names |> List.filter carries do
                    name, mapOf [ "active", true ] ] ]

    /// The limit that a transfer ran into, as its error names it.
    let limited (kind: string) (ms: int) (work: unit -> unit) : unit =
        let limit = (refused "timeout" work).Timeout
        equal (kind, ms) (textOf (held "kind" limit), toInt (held "ms" limit))

    [ case "an upload from memory goes on past the connect limit while it moves" (fun () ->
          use origin =
              new Origin(fun asked ->
                  if asked.Path.StartsWith("/late/", StringComparison.Ordinal) then
                      Thread.Sleep 2000
                      json 200 "{}"
                  else
                      hang)

          side
              [ (fun () -> put (moving (origin.Base + "/late") [ "connect", 1000; "idle", 20000 ] single) large)
                (fun () ->
                    let client = moving origin.Base [ "connect", 20000; "idle", 300 ] single
                    limited "idle" 300 (fun () -> put client large)) ]

          for asked in origin.Asked do
              equal (string large.Length) (asked.Header "content-length")
              check "the body differs" (large = asked.Body)

          equal 2 origin.Asked.Length)

      case "an upload from memory goes on past the idle limit while it moves" (fun () ->
          // The system holds some 3 MB of it, which take half of the limit.
          let size = 8 * 1048576
          use listener = new TcpListener(IPAddress.Loopback, 0)
          listener.Server.ReceiveBufferSize <- 65536
          listener.Start()

          let serve () : unit =
              use connection = listener.AcceptTcpClient()
              use stream = connection.GetStream()
              let asked = nextAsked (new Slow(stream))
              equal size asked.Value.Body.Length
              json 200 "{}" stream

          let at = $"http://127.0.0.1:{(listener.LocalEndpoint :?> IPEndPoint).Port}"
          let client = moving at [ "connect", 2000; "idle", 2000 ] single
          side [ serve; (fun () -> put client (Array.zeroCreate<byte> size)) ])

      case "a connection that is never made ends at the connect limit" (fun () ->
          // It takes each connection, and answers no handshake.
          use listener = new TcpListener(IPAddress.Loopback, 0)
          listener.Start()
          let at = $"https://127.0.0.1:{(listener.LocalEndpoint :?> IPEndPoint).Port}"

          for names in [ []; [ "timeout" ]; [ "timeout"; "retry" ] ] do
              let client = moving at [ "connect", 300; "idle", 20000 ] (featured names)
              limited "connect" 300 (fun () -> put client file)

              // A retry sends no stream again.
              if has "stream" && names.Length < 2 then
                  let source = BinarySource.Stream(client, new MemoryStream(file), size = file.Length)
                  limited "connect" 300 (fun () -> put client source))

      case "a fetch of the caller's own has the time that the bytes may take" (fun () ->
          let sending names (limits: (string * obj) list) (fetch: string -> Props -> obj) (source: byte[]) : unit =
              put (moving "http://api.test" limits (transport fetch :: featured names)) source

          let late (wait: int) (_: string) (_: Props) : obj =
              Thread.Sleep wait
              answer 200 [ "content-type", "application/json" ] (mapOf [ "id", "p1" ])

          let never (_: string) (fetchdef: Props) : obj =
              (held "signal" fetchdef :?> CancellationToken).WaitHandle.WaitOne 20000 |> ignore
              null

          side
              [ for names in [ []; [ "timeout" ] ] do
                    fun () -> sending names [ "connect", 100; "idle", 20000 ] (late 400) file
                    fun () -> sending names [ "connect", 100; "idle", 0 ] (late 400) file
                    fun () -> sending names [ "connect", 20000; "idle", 100 ] (late 400) file
                    // One idle limit for each 64 KB, of which this has four.
                    fun () -> sending names [ "connect", 0; "idle", 1000 ] (late 1500) large
                    fun () -> sending names [ "connect", 0; "idle", Int32.MaxValue ] (late 0) large

                    fun () ->
                        let send () = sending names [ "connect", 100; "idle", 200 ] never file
                        limited "idle" 200 send ]) ]

let transport' =
    block.Suite(fun () ->
        [ for read in List.truncate 1 reads do
              yield! reading read

          for write in moves |> List.filter (_.IsRead >> not) |> List.truncate 1 do
              yield! sending write.Label write.Entity write.Op write.Point RawBody
              yield! lasting write

          for name, op, point, field in List.truncate 1 multiparts do
              yield! sending (labelOf name op point) name op point field ])
