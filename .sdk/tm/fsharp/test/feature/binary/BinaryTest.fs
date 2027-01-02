// ProjectName SDK test: every binary slot of this SDK, moved through the binary
// feature against a server on a real port, and against the mock's store.

module ProjectNameSdk.Test.BinaryTest

open System
open System.Collections.Generic
open System.IO
open System.Runtime.InteropServices
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots
open ProjectNameSdk.Test.BinarySupport

let private etag = "\"v1\""
let private part (start: int) (length: int) = "range", box (props [ "start", start; "length", length ])

/// What a download answers, of a body that is a byte short of its declared length.
let private cut (move: Move) : string * obj = transport (short 999 [ "content-type", move.Media ])

let private reading (block: Block) (move: Move) : Test list =
    let case (title: string) (body: Depot -> unit) =
        block.Case $"{move.Label}: {title}" (fun () ->
            use depot = new Depot(move)
            body depot)

    [ case "Bytes reads the whole file, verified" (fun depot ->
          let handle = depot.Handle []
          equal depot.File (handle.Bytes())
          let info = handle.Info()
          equal depot.File.Length (held "size" info)
          equal etag (held "etag" info)
          equal "take.bin" (held "name" info)
          equal (has "digest") (propAt [ "digest"; "verified" ] info)
          equal "identity" (depot.Asked.Head.Header "accept-encoding")
          info.Clear()
          equal depot.File.Length (held "size" (handle.Info()))
          (depot.Handle [ "identity", false ]).Bytes() |> ignore
          check "the answer was asked for as it is" ("identity" <> (List.last depot.Asked).Header "accept-encoding"))

      case "Bytes reads a range { start, length }" (fun depot ->
          let handle = depot.Handle []
          equal depot.File[10..14] (handle.Bytes [ part 10 5 ])
          equal "bytes=10-14" (depot.Asked.Head.Header "range")
          let info = handle.Info()
          equal (mapOf [ "start", 10; "end", 14; "total", depot.File.Length ]) (held "range" info)
          equal depot.File.Length (held "size" info))

      case "a transfer's own headers stand in place of the client's, whatever their case" (fun depot ->
          let handle = snd (depot.On [] [ "headers", props [ "Range", "bytes=0-1" ] ])
          equal depot.File[10..14] (handle.Bytes [ part 10 5 ])
          equal "bytes=10-14" (depot.Asked.Head.Header "range"))

      case "Bytes reads a range { last }" (fun depot ->
          equal depot.File[depot.File.Length - 4 ..] ((depot.Handle []).Bytes [ "range", props [ "last", 4 ] ])
          equal "bytes=-4" (depot.Asked.Head.Header "range"))

      case "a range that the server ignores is refused, unless taken whole" (fun depot ->
          depot.Fails NoRange
          let handle = depot.Handle []
          refused "binary_range_ignored" (fun () -> handle.Bytes [ part 0 4 ]) |> ignore
          equal depot.File (handle.Bytes [ part 0 4; "acceptWhole", true ]))

      case "a 206 for another range is refused" (fun depot ->
          depot.Fails OtherRange
          refused "binary_truncated" (fun () -> (depot.Handle []).Bytes [ part 0 4 ]) |> ignore)

      case "an invalid range is refused before any request" (fun depot ->
          let ranges: (string * obj) list list =
              [ [ "start", -1; "length", 4 ]
                [ "start", -2; "length", 4 ]
                [ "start", 0; "length", 0 ]
                [ "start", 0; "length", 4; "last", 2 ]
                [ "last", 0 ]
                [ "last", 4; "start", 0 ]
                [ "last", 4; "length", 2 ]
                [ "last", 4; "start", "x" ]
                [ "start", 0; "length", 4; "last", "x" ] ]

          for range in ranges do
              refused "binary_range_invalid" (fun () -> (depot.Handle []).Bytes [ "range", props range ]) |> ignore

          equal 0 depot.Asked.Length)

      for fault in [ OtherType; Gzip ] do
          case $"an answer of another type is refused: {fault}" (fun depot ->
              depot.Fails fault
              refused "binary_type_unexpected" (depot.Handle []).Bytes |> ignore)

      case "fewer bytes than declared is a failed transfer" (fun _ ->
          let handle = move.Handle(moving "http://api.test" [] [ cut move ])
          refused "binary_truncated" handle.Bytes |> ignore)

      for fault in [ Sound; Unsized ] do
          case $"past limit.buffer is refused in memory: {fault}" (fun depot ->
              depot.Fails fault
              let handle = snd (depot.On [] [ "limit", mapOf [ "buffer", 100 ] ])
              let bound = SdkOption.path "limit.buffer"

              let says =
                  if Sound = fault then
                      $"body of {depot.File.Length} bytes exceeds {bound}"
                  else
                      $"body is longer than {bound}"

              contains says (refused "binary_too_large" handle.Bytes).Message)

      case "a file of limit.buffer bytes, whose length is undeclared, is read" (fun depot ->
          depot.Fails Unsized
          let handle = snd (depot.On [] [ "limit", mapOf [ "buffer", depot.File.Length ] ])
          equal depot.File (handle.Bytes()))

      case "a digest that does not match fails closed" (fun depot ->
          depot.Fails Corrupt
          let handle = depot.Handle []

          if has "digest" then
              refused "binary_digest_mismatch" handle.Bytes |> ignore
          else
              handle.Bytes() |> ignore
              equal false (propAt [ "digest"; "verified" ] (handle.Info())))

      case "a SHA-512 Content-Digest is verified" (fun depot ->
          depot.Fails Sha512
          let handle = depot.Handle []
          handle.Bytes() |> ignore
          equal (mapOf [ "algorithm", "sha-512"; "verified", has "digest" ]) (held "digest" (handle.Info())))

      case "digest.required refuses a file with no digest" (fun depot ->
          depot.Fails NoDigest
          let handle = depot.Handle [ "digest", mapOf [ "required", true ] ]
          refused "binary_digest_required" handle.Bytes |> ignore)

      if not (has "digest") then
          case "digest.required names the digest plugin where the file states one" (fun depot ->
              let handle = depot.Handle [ "digest", mapOf [ "required", true ] ]
              contains "digest plugin" (refused "binary_feature_inactive" handle.Bytes).Message)

      case "read: false refuses before any request, by handle and by operation" (fun depot ->
          let entity, handle = depot.On [ "read", false ] []
          refused "binary_denied" handle.Bytes |> ignore
          refused "binary_denied" (fun () -> handle.Bytes [ part 0 0 ]) |> ignore
          let reads: (string * obj) list = [ "transfer", props [ "direction", "read" ] ]
          refused "binary_denied" (fun () -> operateWith reads entity move.Op (pairs (dataOf move.Point))) |> ignore

          if has "fs" then
              use folder = new Folder()
              let file = folder.With("kept.bin", latin.GetBytes "mine")
              refused "binary_denied" (fun () -> handle.Save file) |> ignore
              refused "binary_denied" (fun () -> handle.SaveInto(folder.File "no-such")) |> ignore
              equal "mine" (File.ReadAllText file)

          equal 0 depot.Asked.Length)

      case "progress reports the count as it grows, and once at the end" (fun depot ->
          let seen = List<Props>()
          (depot.Handle []).Bytes(ctrl = [ told seen ]) |> ignore
          check "nothing was told before the end" (toInt (held "count" seen[0]) < depot.File.Length)

          equal
              (mapOf
                  [ "slot", move.Slot
                    "direction", "read"
                    "count", depot.File.Length
                    "total", depot.File.Length
                    "attempt", 1
                    "restarted", false ])
              (Seq.last seen))

      if has "stream" then
          case "Stream gives the file a chunk at a time, and reports the last" (fun depot ->
              let handle = depot.Handle []
              let seen = List<Props>()
              use stream = handle.Stream(ctrl = [ told seen ])
              equal depot.File.Length (held "size" (handle.Info()))
              equal depot.File (contentIn stream)
              equal depot.File.Length (held "size" stream.Info)
              equal depot.File.Length (held "count" (Seq.last seen))
              equal 0 (stream.Read(Array.zeroCreate<byte> 9, 0, 9)))

          case "Stream fails on its last read when bytes are missing, and on each one after it" (fun _ ->
              use stream = (move.Handle(moving "http://api.test" [] [ cut move ])).Stream()

              for _ in 1..2 do
                  refused "binary_truncated" (fun () -> contentIn stream) |> ignore)

          case "Pipe writes into a function and a stream" (fun depot ->
              let entity, handle = depot.On [] []
              use got = new MemoryStream()
              let each (chunk: byte[]) : unit = got.Write(chunk, 0, chunk.Length)
              check "Pipe gives another entity" (same entity (handle.Pipe each))
              handle.Pipe(Action<byte[]> each) |> ignore
              equal (Array.append depot.File depot.File) (got.ToArray())
              use into = new MemoryStream()
              handle.Pipe into |> ignore
              equal depot.File (into.ToArray()))

          case "Pipe leaves a stream open however it ends" (fun depot ->
              let ends (code: string) (own: (string * obj) list) (opts: (string * obj) list) =
                  use into = new MemoryStream()
                  let pipe () = (depot.Handle own).Pipe(into, opts) |> ignore

                  if "" = code then
                      pipe ()
                  else
                      refused code pipe |> ignore

                  check $"the stream was closed: {code}" into.CanWrite

              ends "binary_denied" [ "read", false ] []
              ends "binary_range_invalid" [] [ part -1 4 ]
              depot.Fails OtherType
              ends "binary_type_unexpected" [] []

              if has "digest" then
                  depot.Fails Corrupt
                  ends "binary_digest_mismatch" [] []

              depot.Fails Sound
              ends "" [] [])

          case "Pipe takes nothing else" (fun depot ->
              let pipe (sink: obj) () = (depot.Handle []).Pipe sink

              for sink in [ box "out.bin"; null; new MemoryStream([| 1uy |], false) ] do
                  refused "binary_sink_required" (pipe sink) |> ignore

              equal 0 depot.Asked.Length)
      else
          case "Stream and Pipe name the stream plugin" (fun depot ->
              let handle = depot.Handle []
              let pipe () = handle.Pipe(new MemoryStream())
              contains "stream plugin" (refused "binary_feature_inactive" handle.Stream).Message
              contains "stream plugin" (refused "binary_feature_inactive" pipe).Message)

      if has "fs" then
          case "Save writes the file whole, owner-only, and never over one" (fun depot ->
              use folder = new Folder()
              let file = folder.File "out.bin"
              let entity, handle = depot.On [] []
              check "Save gives another entity" (same entity (handle.Save file))
              equal depot.File (File.ReadAllBytes file)

              if not (RuntimeInformation.IsOSPlatform OSPlatform.Windows) then
                  equal (UnixFileMode.UserRead ||| UnixFileMode.UserWrite) (File.GetUnixFileMode file)

              File.WriteAllText(file, "mine")
              refused "binary_exists" (fun () -> handle.Save file) |> ignore
              equal "mine" (File.ReadAllText file)
              equal 1 depot.Asked.Length
              handle.Save(file, [ "overwrite", true ]) |> ignore
              equal depot.File (File.ReadAllBytes file)
              equal [ "out.bin" ] folder.Names)

          case "Save never writes through a link" (fun depot ->
              use folder = new Folder()
              let aim = folder.With("aim.txt", latin.GetBytes "kept")
              let link = folder.File "link.bin"
              File.CreateSymbolicLink(link, aim) |> ignore
              let save () = (depot.Handle []).Save(link, [ "overwrite", true ])
              refused "binary_path_refused" save |> ignore
              equal "kept" (File.ReadAllText aim)
              equal 0 depot.Asked.Length)

          case "a failed Save leaves no partial file" (fun _ ->
              use folder = new Folder()
              let handle = move.Handle(moving "http://api.test" [] [ cut move ])
              refused "binary_truncated" (fun () -> handle.Save(folder.File "x.bin")) |> ignore
              equal [] folder.Names)

          case "an undeclared length past size.max fails, and leaves no partial file" (fun depot ->
              depot.Fails Unsized
              use folder = new Folder()
              let handle = depot.Handle [ "size", mapOf [ "max", 100 ] ]
              refused "binary_too_large" (fun () -> handle.Save(folder.File "x.bin")) |> ignore
              equal [] folder.Names)

          case "a cancelled Save leaves no partial file" (fun depot ->
              depot.Fails Stall
              use folder = new Folder()
              use stop = new CancellationTokenSource()
              let cancels = box (fun (_: Props) -> stop.Cancel())
              let ctrl: (string * obj) list = [ "signal", stop.Token; "progress", cancels ]
              let save () = (depot.Handle []).Save(folder.File "x.bin", ctrl = ctrl)
              refused "request_aborted" save |> ignore
              equal [] folder.Names)

          for given, want in
              [ "../../etc/passwd", "passwd"
                "/abs/x.wav", "x.wav"
                "C:\\dir\\y.wav", "y.wav"
                "CON.wav", "_CON.wav"
                "a\u0001b\r\n.wav", "ab.wav"
                "..", null ] do
              case $"SaveInto makes the name {StructUtils.jsonify given} safe" (fun depot ->
                  depot.Names given
                  use folder = new Folder()
                  let handle = depot.Handle []

                  if isNull want then
                      refused "binary_path_refused" (fun () -> handle.SaveInto folder.Path) |> ignore
                      handle.SaveInto(folder.Path, [ "name", "mine.bin" ]) |> ignore
                      equal [ "mine.bin" ] folder.Names
                  else
                      handle.SaveInto folder.Path |> ignore
                      equal [ want ] folder.Names
                      equal depot.File (File.ReadAllBytes(folder.File want)))

          case "SaveInto never replaces a file by the server's name for it" (fun depot ->
              use folder = new Folder()
              folder.With("take.bin", latin.GetBytes "mine") |> ignore
              let save () = (depot.Handle []).SaveInto(folder.Path, [ "overwrite", true ])
              contains "take.bin" (refused "binary_exists" save).Message
              equal "mine" (File.ReadAllText(folder.File "take.bin"))
              depot.Names ".."
              (depot.Handle []).SaveInto(folder.Path, [ "overwrite", true; "name", "take.bin" ]) |> ignore
              equal depot.File (File.ReadAllBytes(folder.File "take.bin")))

          case "SaveInto makes the caller's own name safe as well, and takes no token" (fun depot ->
              depot.Names ".."
              use folder = new Folder()
              let save (name: string) (value: obj) () = (depot.Handle []).SaveInto(folder.Path, [ (name, value) ])
              save "name" "../mine.bin" () |> ignore
              equal [ "mine.bin" ] folder.Names
              let asked = depot.Asked.Length
              refused "binary_resume_invalid" (save "resume" (props [ "binary$", "resume" ])) |> ignore
              equal asked depot.Asked.Length)
      else
          case "Save and SaveInto name the fs plugin" (fun depot ->
              let handle = depot.Handle []
              contains "fs plugin" (refused "binary_feature_inactive" (fun () -> handle.Save "x")).Message
              contains "fs plugin" (refused "binary_feature_inactive" (fun () -> handle.SaveInto ".")).Message) ]

/// The fetch definitions of a client whose transport answers a record, and keeps what
/// each request would send.
let private recording () : List<Props> * (string * obj) =
    let sent = List<Props>()

    sent,
    transport (fun _ fetchdef ->
        sent.Add fetchdef
        answer 200 [ "content-type", "application/json" ] (mapOf [ "id", "p1" ]))

let private writing (block: Block) (move: Move) : Test list =
    let case (title: string) (body: Depot -> unit) =
        block.Case $"{move.Label}: {title}" (fun () ->
            use depot = new Depot(move)
            body depot)

    let content = latin.GetBytes("RIFF\000\255" + move.Label + "\r\n--")
    let given: obj = BinarySource.Bytes content

    /// The body of the last request.
    let sent (depot: Depot) : byte[] = (List.last depot.Asked).Body

    [ case "Put sends bytes and gives the entity" (fun depot ->
          let entity, handle = depot.On [] []
          check "Put gives another entity" (same entity (handle.Put given))
          equal content (sent depot)
          equal "\"v2\"" (held "etag" (handle.Info()))
          equal content.Length (held "size" (handle.Info())))

      case "a text is content, never a path" (fun depot ->
          (depot.Handle []).Put "/etc/passwd" |> ignore
          equal "/etc/passwd" (Encoding.UTF8.GetString(sent depot)))

      case "Put is conditional" (fun depot ->
          let handle = depot.Handle []
          let status (opts: (string * obj) list) = (refused "request_status" (fun () -> handle.Put(given, opts))).Status
          equal 412 (status [ "ifMatch", "\"other\"" ])
          handle.Put(given, [ "ifMatch", etag ]) |> ignore
          equal etag ((List.last depot.Asked).Header "if-match")
          equal 412 (status [ "ifNoneMatch", "*" ]))

      case "Put takes no token, as no upload session writes the slot" (fun depot ->
          let put () = (depot.Handle []).Put(given, [ "resume", props [ "binary$", "session" ] ])
          refused "binary_resume_invalid" put |> ignore
          equal 0 depot.Asked.Length)

      case "write: false refuses before any request, by handle and by operation" (fun depot ->
          let entity, handle = depot.On [ "write", false ] []
          refused "binary_denied" (fun () -> handle.Put(given, [ "digest", "md5" ])) |> ignore

          for body in [ []; [ RawBody, given ]; [ RawBody, box content ] ] do
              let args = pairs (dataOf move.Point) @ body
              refused "binary_denied" (fun () -> operate entity move.Op args) |> ignore

          equal 0 depot.Asked.Length)

      if has "digest" then
          case "Put sends a digest of the content" (fun depot ->
              for algorithm in [ "sha-256"; "sha-512" ] do
                  (depot.Handle []).Put(given, [ "digest", algorithm ]) |> ignore
                  equal (sha algorithm content) ((List.last depot.Asked).Header "repr-digest"))

          case "a digest of another algorithm, or of a source that is read once, is refused" (fun depot ->
              let client = depot.Client [] []
              let put (source: obj) (algorithm: string) () = (move.Handle client).Put(source, [ "digest", algorithm ])
              refused "binary_source_refused" (put given "md5") |> ignore

              if has "stream" then
                  let once = BinarySource.Stream(client, seq [ content ])
                  refused "binary_source_refused" (put once "sha-256") |> ignore

              equal 0 depot.Asked.Length)
      else
          case "Put with a digest names the digest plugin" (fun depot ->
              let put () = (depot.Handle []).Put(given, [ "digest", "sha-256" ])
              contains "digest plugin" (refused "binary_feature_inactive" put).Message)

      if has "fs" then
          case "Put streams a file named in code" (fun depot ->
              use folder = new Folder()
              let file = folder.With("up.bin", content)
              let client = depot.Client [] []
              let seen = List<Props>()
              (move.Handle client).Put(BinarySource.Path(client, file), ctrl = [ told seen ]) |> ignore
              equal content (sent depot)
              equal (string content.Length) ((List.last depot.Asked).Header "content-length")
              equal content.Length (held "count" (Seq.last seen)))

          case "a file that holds no bytes arrives with a length of zero" (fun depot ->
              use folder = new Folder()
              let client = depot.Client [] []
              (move.Handle client).Put(BinarySource.Path(client, folder.With("empty.bin", [||]))) |> ignore
              equal [||] (sent depot)
              equal "0" ((List.last depot.Asked).Header "content-length"))

          case "a file's upload is marked a transfer, and can be opened again" (fun _ ->
              use folder = new Folder()
              let sent, fetch = recording ()
              let client = moving "http://api.test" [] [ fetch ]
              (move.Handle client).Put(BinarySource.Path(client, folder.With("again.bin", content))) |> ignore
              equal "write" (propAt [ "transfer"; "direction" ] sent[0])
              use again = (held "reopen" sent[0] :?> (unit -> Stream)) ()
              equal content (contentIn again))

          case "a failed upload of a file shows neither its bytes nor its path" (fun depot ->
              use folder = new Folder()
              let client = depot.Client [] []
              let source = BinarySource.Path(client, folder.With("secret-name.bin", content))
              let put () = (move.Handle client).Put(source, [ "ifMatch", "\"other\"" ])
              let text = quoted (refused "request_status" put)
              lacks move.Label text
              lacks "secret-name" text)
      else
          case "BinarySource.Path names the fs plugin" (fun depot ->
              let path () = BinarySource.Path(depot.Client [] [], "x")
              contains "fs plugin" (refused "binary_feature_inactive" path).Message)

      if has "stream" then
          case "Put streams a source once, and refuses it spent" (fun depot ->
              let client = depot.Client [] []
              let handle = move.Handle client
              let source = BinarySource.Stream(client, seq [ content[..2]; content[3..] ])
              handle.Put source |> ignore
              equal content (sent depot)
              let asked = depot.Asked.Length
              refused "binary_source_spent" (fun () -> handle.Put source) |> ignore
              equal asked depot.Asked.Length)

          case "a stream source is read once, by whatever reads it" (fun depot ->
              let client = depot.Client [] []
              let source = BinarySource.Stream(client, seq [ content ])
              let read () = source.Open(client.GetRootCtx()) |> Array.concat
              equal content (read ())
              refused "binary_source_spent" read |> ignore)

          case "a stream that holds no bytes arrives with a length of zero" (fun depot ->
              let client = depot.Client [] []
              (move.Handle client).Put(BinarySource.Stream(client, Seq.empty<byte[]>, 0L)) |> ignore
              equal [||] (sent depot)
              equal "0" ((List.last depot.Asked).Header "content-length"))

          case "a streamed upload is marked a transfer, and cannot be opened again" (fun _ ->
              let sent, fetch = recording ()
              let client = moving "http://api.test" [] [ fetch ]
              (move.Handle client).Put(BinarySource.Stream(client, seq [ content ])) |> ignore
              equal "write" (propAt [ "transfer"; "direction" ] sent[0])
              equal move.Slot (propAt [ "transfer"; "slot" ] sent[0])
              equal null (held "reopen" sent[0]))

          case "a stream source past limit.buffer still moves, unbuffered" (fun depot ->
              let client = depot.Client [] [ "limit", mapOf [ "buffer", 1024 ] ]
              let pieces = seq { for at in 0..63 -> Array.create 512 (byte at) }
              (move.Handle client).Put(BinarySource.Stream(client, pieces)) |> ignore
              equal (Array.concat pieces) (sent depot))

          case "a source that fails while it is sent, under its transfer limits, reports its own error" (fun depot ->
              let client = depot.Client [ "idle", 5000; "connect", 5000 ] []

              let breaks =
                  seq {
                      Array.zeroCreate<byte> 65536
                      failwith "the source broke mid-send"
                  }

              let put () = (move.Handle client).Put(BinarySource.Stream(client, breaks))
              let err = refused "binary_source_refused" put
              contains "the source broke mid-send" (string err.Cause)
              lacks "the source broke mid-send" (err.Message + Voxgig.Struct.StructUtils.jsonify (err.ToRecord()))
              equal 0 depot.Asked.Length)
      else
          case "BinarySource.Stream names the stream plugin" (fun depot ->
              let stream () = BinarySource.Stream(depot.Client [] [], Seq.empty<byte[]>)
              contains "stream plugin" (refused "binary_feature_inactive" stream).Message) ]

/// A point of a multipart body that has a field for a file, and that field's name.
let private multipart (block: Block) (name: string, op: string, point: Props, field: string) : Test =
    block.Case $"{labelOf name op point}: a multipart body carries its file part" (fun () ->
        use origin = new Origin(fun _ -> json 200 "{\"id\":\"p1\"}")
        use folder = new Folder()
        let content = latin.GetBytes("part\000\255" + name)
        let client = moving origin.Base [] []

        let source: BinarySourceBase =
            if has "fs" then
                BinarySource.Path(client, folder.With("part.bin", content), mediatype = "application/octet-stream")
            elif has "stream" then
                BinarySource.Stream(client, seq [ content ], name = "part.bin")
            else
                BinarySource.Bytes(content, name = "part.bin")

        operate (entityOf client name).Value op (pairs (dataOf point) @ [ field, source ]) |> ignore
        let body = latin.GetString (List.exactlyOne origin.Asked).Body
        contains "filename=\"part.bin\"" body
        contains (latin.GetString content) body

        let held' = (entityOf (moving origin.Base [ "write", false ] []) name).Value
        let args = pairs (dataOf point) @ [ field, BinarySource.Bytes content ]
        refused "binary_denied" (fun () -> operate held' op args) |> ignore
        equal 1 origin.Asked.Length)

let private moved = Block("", noMove)

let slots =
    moved.Suite(fun () ->
        [ for move in moves do
              yield! (if move.IsRead then reading moved move else writing moved move)

          for one in multiparts do
              multipart moved one ])

// ---- in test mode, against the mock's store of bytes

let private stored (move: Move) : byte[] = Array.init 1000 (fun at -> byte (at * 13 + move.Slot.Length))

let private seedOf (move: Move) (more: (string * obj) list) : Props =
    mapOf ([ "data", box (stored move); "type", move.Media ] @ more)

let private readingStore (block: Block) (move: Move) : Test list =
    let case (title: string) (body: unit -> unit) = block.Case $"{move.Label}: {title}" body
    let whole = stored move
    let handle () = move.Handle(seeding move (seedOf move []))

    [ case "Bytes reads the seeded slot, verified where it can be" (fun () ->
          let handle = handle ()
          equal whole (handle.Bytes())
          let info = handle.Info()
          equal whole.Length (held "size" info)
          let etag = textOf (held "etag" info)
          check $"no entity tag: {etag}" (Regex.IsMatch(etag, "^\"[0-9a-f]{32}\"$"))
          equal (has "digest") (propAt [ "digest"; "verified" ] info))

      case "a slot may be seeded with bytes of any form" (fun () ->
          let typed = mapOf [ "data", ReadOnlyMemory whole; "type", move.Media ]
          let forms: obj list = [ whole; ReadOnlyMemory whole; typed ]

          for seed in forms do
              equal whole ((move.Handle(seeding move seed)).Bytes()))

      case "Bytes reads a range of each form" (fun () ->
          let handle = handle ()
          equal whole[10..14] (handle.Bytes [ part 10 5 ])
          equal (mapOf [ "start", 10; "end", 14; "total", whole.Length ]) (held "range" (handle.Info()))
          equal whole[996..] (handle.Bytes [ "range", props [ "last", 4 ] ]))

      case "ifMatch reads the version named, and refuses another" (fun () ->
          let handle = handle ()
          handle.Bytes() |> ignore
          equal whole (handle.Bytes [ "ifMatch", held "etag" (handle.Info()) ])
          equal 412 (refused "request_status" (fun () -> handle.Bytes [ "ifMatch", "\"other\"" ])).Status)

      case "a seeded digest that does not match fails closed" (fun () ->
          let wrong = sha "sha-256" (latin.GetBytes "not the content")
          let handle = move.Handle(seeding move (seedOf move [ "digest", wrong ]))

          if has "digest" then
              refused "binary_digest_mismatch" handle.Bytes |> ignore
          else
              handle.Bytes() |> ignore
              equal false (propAt [ "digest"; "verified" ] (handle.Info())))

      if has "stream" then
          case "Stream and Pipe read the slot" (fun () ->
              let handle = handle ()
              use stream = handle.Stream()
              equal whole (contentIn stream)
              use into = new MemoryStream()
              handle.Pipe into |> ignore
              equal whole (into.ToArray()))

      if has "fs" then
          case "Save writes the slot to a file" (fun () ->
              use folder = new Folder()
              let entity, handle = move.On(seeding move (seedOf move []))
              check "Save gives another entity" (same entity (handle.Save(folder.File "saved.bin")))
              equal whole (File.ReadAllBytes(folder.File "saved.bin"))) ]

let private writingStore (block: Block) (read: Move) (write: Move) : Test list =
    let case (title: string) (body: ProjectNameSDK -> unit) =
        block.Case $"{write.Label}: {title}" (fun () -> body (seeding read (seedOf read [])))

    let content = latin.GetBytes("stored\000\255" + write.Slot)
    let given: obj = BinarySource.Bytes content

    /// The slot's handle on an entity that either endpoint can find.
    let on (client: ProjectNameSDK) : IBinaryHandle =
        let entity = placed client write.Entity read.Point
        entity.Match(pairs (over (matchOf read.Point) (matchOf write.Point))) |> ignore
        handleOf entity write.Slot

    [ case "Put stores what Bytes then reads, under its conditions" (fun client ->
          let handle = on client
          handle.Bytes() |> ignore
          let before = held "etag" (handle.Info())
          let status (opts: (string * obj) list) = (refused "request_status" (fun () -> handle.Put(given, opts))).Status
          equal 412 (status [ "ifMatch", "\"other\"" ])
          equal 412 (status [ "ifNoneMatch", "*" ])
          handle.Put(given, [ "ifMatch", before ]) |> ignore
          check "the stored version did not change" (before <> held "etag" (handle.Info()))
          equal content (handle.Bytes()))

      if has "digest" then
          case "Put with a digest is checked by the store" (fun client ->
              let handle = on client
              handle.Put(given, [ "digest", "sha-256" ]) |> ignore
              equal content (handle.Bytes()))

      if has "stream" then
          case "Put of a stream source stores it whole" (fun client ->
              let handle = on client
              handle.Put(BinarySource.Stream(client, seq [ content[..2]; content[3..] ])) |> ignore
              equal content (handle.Bytes()))

          case "Put of a source that reads from the same client stores it whole" (fun client ->
              let handle = on client
              let other = on client

              let source =
                  seq {
                      other.Bytes()
                      content
                  }

              handle.Put(BinarySource.Stream(client, source)) |> ignore
              equal (Array.append (stored read) content) (handle.Bytes())) ]

let private nested (block: Block) (name: string, op: string, point: Props, field: string) : Test =
    block.Case $"{labelOf name op point}: a part whose source writes with the same client is stored whole" (fun () ->
        let client = mocked [ "entity", mapOf [ name, mapOf [ "p1", matchOf point ] ] ]

        let write (chunks: seq<byte[]>) : ProjectNameEntityBase =
            let source = BinarySource.Stream(client, chunks, name = "part.bin")
            let entity = (entityOf client name).Value
            operate entity op (pairs (dataOf point) @ [ field, source ]) |> ignore
            entity

        let made =
            write (
                seq {
                    latin.GetBytes "whole "
                    write [ latin.GetBytes "other" ] |> ignore
                    latin.GetBytes "part"
                }
            )

        let id = textOf (held "id" (made.Data()))
        equal 10 (propAt [ id; field; "size" ] (storeOf client name)))

let private kept = Block("store", noRead)

let store =
    kept.Suite(fun () ->
        [ for read in reads do
              yield! readingStore kept read

          for write in moves do
              if not write.IsRead then
                  match reads |> List.tryFind (fun read -> read.Entity = write.Entity && read.Slot = write.Slot) with
                  | Some read -> yield! writingStore kept read write
                  | None -> ()

          if has "stream" then
              for one in multiparts do
                  nested kept one ])
