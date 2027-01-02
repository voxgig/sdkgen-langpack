// ProjectName SDK test: what a transfer must hold to where a server, a file system or a
// caller's own code misbehaves.

module ProjectNameSdk.Test.BinaryHardeningTest

open System
open System.Collections.Generic
open System.IO
open System.Text
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots
open ProjectNameSdk.Test.BinarySupport

let private block = Block("hardening", noMove)

/// A caller's stream that fails at its last flush, or at each write.
type private Full(isFlushed: bool) =
    inherit MemoryStream()
    let full () : unit = raise (IOException "No space left on device")

    override _.Write(data: byte[], offset: int, count: int) : unit =
        if isFlushed then base.Write(data, offset, count) else full ()

    override _.Flush() = if isFlushed then full ()

let private file = Array.init 1000 (fun at -> byte (at * 3 + 1))
let private failing' (_: Props) : unit = failwith "the caller's own fault"
let private raising: (string * obj) list = [ "progress", box failing' ]
let private names' (name: string) : string * obj = "content-disposition", box (named name)

let private reading (move: Move) : Test list =
    let case (title: string) (body: unit -> unit) = block.Case $"{move.Label}: {title}" body
    let typed (headers: (string * obj) list) = ("content-type", box move.Media) :: headers
    let answers (status: int) headers (body: obj) = Served(move, status, headers, body)
    let digested (value: string) = answers 200 [ "repr-digest", value ] file

    [ case "a 204, a 300 and a redirect past the limit are their status's errors" (fun () ->
          for status, body in [ 204, null; 300, box file ] do
              let err = refused "request_status" ((answers status [] body).On []).Bytes
              equal status err.Status

          let served = Served(move, (fun _ url _ -> carrying 302 (typed [ "location", url ]) file))
          let err = refused "request_status" (served.On []).Bytes
          equal (302, 6) (err.Status, served.Count))

      case "a Content-Range other than the range asked for, or that cannot be read, is refused" (fun () ->
          let ranged (range: (string * obj) list) (header: string) : byte[] =
              let served = answers 206 [ "content-range", header; "content-length", "10" ] file[..9]
              (served.On []).Bytes [ "range", props range ]

          let first: (string * obj) list = [ "start", 0; "length", 10 ]
          equal file[..9] (ranged first "bytes 0-9/1000")

          for range, header in
              [ [ "last", box 10 ], "bytes 0-9/*"
                first, "bytes 0-9/5"
                [ "start", 5; "length", 3 ], "bytes 7-5/*"
                first, "bytes 0-9/99999999999999999999"
                first, "bytes +0-9/10"
                first, "bytes 0x0-9/10" ] do
              equal (header, "binary_truncated") (header, codeOf (raised (fun () -> ranged range header))))

      case "a Content-Length not all digits is undeclared, and one that is too great is refused" (fun () ->
          equal file (((answers 200 [ "content-length", "0x10" ] file).On []).Bytes())
          let huge = answers 200 [ "content-length", "99999999999999999999" ] file
          refused "binary_too_large" (huge.On []).Bytes |> ignore)

      case "a body that breaks off is truncated, and its cause is never shown" (fun () ->
          let tape = new Tape(breaking file[..4])
          let err = refused "binary_truncated" ((answers 200 [ "content-length", "10" ] tape).On []).Bytes
          check "the cause is lost" (err.Cause :? IOException)
          lacks "/local/x" (quoted err))

      if has "stream" then
          case "a size.max that is no whole number takes its default" (fun () ->
              for most in [ -1.0; nan; infinity; 1.5 ] do
                  use stream = ((answers 200 [] file).On [ "size", mapOf [ "max", most ] ]).Stream()
                  equal file (contentIn stream))

      case "a range that ends past 2^53 is refused before any request" (fun () ->
          let served = answers 200 [] file
          let range = props [ "start", 9007199254740991L; "length", 2 ]
          refused "binary_range_invalid" (fun () -> (served.On []).Bytes [ "range", range ]) |> ignore
          equal 0 served.Count)

      case "a digest that cannot be read fails closed, and of two the last counts" (fun () ->
          refused "binary_digest_mismatch" ((digested "sha-256=:not base64!:").On []).Bytes |> ignore
          let other, right = sha "sha-256" [| 120uy |], sha "sha-256" file

          for value, algorithm in
              [ $"{other}, {right}", "sha-256"
                $"__proto__=:AAAA:, x=1, {right}", "sha-256"
                "SHA-256" + right.Substring 7, "sha-256"
                other + ", " + sha "sha-512" file, "sha-512" ] do
              let handle = (digested value).On []
              equal file (handle.Bytes())
              equal (mapOf [ "algorithm", algorithm; "verified", has "digest" ]) (held "digest" (handle.Info())))

      case "an error's body is read to 64 KiB, and the rest let go" (fun () ->
          let tape = new Tape(blank 1024 1024)
          let served = Served(move, (fun _ _ _ -> carrying 500 [ "content-type", "application/json" ] tape))
          let err = refused "request_status" (served.On []).Bytes
          equal 500 err.Status
          check $"{tape.Taken} KiB were read" (tape.Taken <= 64 + 3)
          soon (fun () -> 1 = tape.Released))

      case "the explain record holds neither the transfer nor its content" (fun () ->
          let content = latin.GetBytes "CANARY-h13-CANARY"
          let explain = Props()
          ((answers 200 [] content).On []).Bytes(ctrl = [ "explain", explain ]) |> ignore
          let fetchdef = asProps (held "fetchdef" explain)
          check "no explain record" (not (isNull fetchdef))
          equal [ false; false ] [ for name in [ "transfer"; "reopen" ] -> fetchdef.ContainsKey name ]
          lacks "CANARY" (Voxgig.Struct.StructUtils.jsonify explain))

      case "a download that is refused lets its body go" (fun () ->
          for status, media, code in
              [ 200, "text/html", "binary_type_unexpected"
                304, move.Media, "request_status" ] do
              let tape = new Tape(blank 10 100)
              let served = Served(move, (fun _ _ _ -> carrying status [ "content-type", media ] tape))
              refused code (served.On []).Bytes |> ignore
              soon (fun () -> 1 = tape.Released))

      for shape, wait in [ "as the connect limit lapses", 0; "after the connect limit", 50 ] do
          case $"an answer that comes {shape} is let go, once" (fun () ->
              let tape = new Tape(blank 4 100)

              let late (_: int) (_: string) (fetchdef: Props) : obj =
                  (signalOf fetchdef).WaitHandle.WaitOne 5000 |> ignore
                  Thread.Sleep wait
                  carrying 200 (typed []) tape

              refused "timeout" (Served(move, late).On [ "connect", 20 ]).Bytes |> ignore
              soon (fun () -> 0 < tape.Released)
              Thread.Sleep 20
              equal 1 tape.Released)

      case "the feature keeps nothing of a call that ended" (fun () ->
          let kept = List<WeakReference>()

          let fetch (_: string) (fetchdef: Props) : obj =
              kept.Add(WeakReference(held "transfer" fetchdef))
              carrying 200 (typed []) file

          let client = moving "http://api.test" [] (transport fetch :: single)

          // On a thread of its own, whose stack is gone with it.
          let run () =
              let entity, handle = move.On client
              handle.Bytes() |> ignore
              kept.Add(WeakReference entity)

          let apart = Thread run
          apart.Start()
          apart.Join()

          soon (fun () ->
              GC.Collect()
              GC.WaitForPendingFinalizers()
              kept |> Seq.exists _.IsAlive |> not)

          GC.KeepAlive client)

      case "a fetch of the caller's own is asked not to follow, and its own redirect is refused" (fun () ->
          let served = answers 302 [ "location", "http://elsewhere.test/f" ] null
          refused "binary_redirect_refused" (served.On []).Bytes |> ignore
          equal "manual" (held "redirect" (snd served.Calls.Head))

          let followed (_: int) (_: string) (_: Props) : obj =
              let answer = carrying 200 (typed []) file
              over answer (mapOf [ "redirected", true; "url", "http://elsewhere.test/f" ])

          refused "binary_redirect_refused" (Served(move, followed).On []).Bytes |> ignore)

      case "a coded answer's digest is never verified, and a coding of identity alone is none" (fun () ->
          let coded (coding: string) (size: int) =
              let digest = "repr-digest", box (sha "sha-256" file)
              answers 200 [ "content-encoding", coding; "content-length", string size; digest ] file

          // A coded answer declares the length of what was sent, not of the file.
          let handle = (coded "gzip" 20).On [ "identity", false ]
          equal file (handle.Bytes())
          let unverified = mapOf [ "algorithm", "sha-256"; "verified", false; "reason", "coded" ]
          equal unverified (held "digest" (handle.Info()))
          let strict = [ "identity", box false; "digest", mapOf [ "required", true ] ]
          refused "binary_digest_required" ((coded "gzip" 20).On strict).Bytes |> ignore

          for coding in [ "identity, identity"; " IDENTITY ,identity" ] do
              let handle = (coded coding file.Length).On []
              equal file (handle.Bytes())
              equal (has "digest") (propAt [ "digest"; "verified" ] (handle.Info())))

      if "" <> move.Slot then
          case "Info and Token refuse a slot that the entity does not have" (fun () ->
              let entity = placed (moving "http://api.test" [] []) move.Entity move.Point

              for slot in [ "toString"; "GetHashCode"; "__proto__" ] do
                  refused "binary_slot_unknown" (fun () -> (handleOf entity slot).Info()) |> ignore
                  refused "binary_slot_unknown" (fun () -> (handleOf entity slot).Token()) |> ignore)

      case "a progress function takes its record as any type that holds one" (fun () ->
          let mutable seen = 0
          let counts (record: obj) : unit = seen <- seen + toInt (prop "count" record)

          for progress in
              [ box counts
                box (fun (record: Props) -> counts record)
                box (fun (record: IDictionary<string, obj>) -> counts record) ] do
              seen <- 0
              (answers 200 [] file).On([]).Bytes(ctrl = [ "progress", progress ]) |> ignore
              check $"{seen} bytes were reported" (file.Length <= seen))

      case "a transfer that a caller states for a plain call is not the feature's, and sets no header" (fun () ->
          let own = props [ "direction", "read"; "ifMatch", "\"v1\""; "range", props [ "start", 0; "length", 4 ] ]
          let served = answers 200 [] file
          let entity = fst (move.On(served.Client [] []))
          operateWith [ "transfer", own ] entity move.Op (pairs (dataOf move.Point)) |> ignore
          let headers = held "headers" (snd served.Calls.Head)
          equal [ null; null ] [ for name in [ "if-match"; "range" ] -> prop name headers ]
          equal file (held "bytes" own :?> byte[]))

      case "a progress function that raises changes no read" (fun () ->
          let served = answers 200 [] file
          equal file ((served.On []).Bytes(ctrl = raising))

          if has "stream" then
              use stream = (served.On []).Stream(ctrl = raising)
              equal file (contentIn stream)

          equal (if has "stream" then 2 else 1) served.Count)

      if has "stream" then
          case "a Stream that is left, read or not, lets its body go once" (fun () ->
              for pieces, times in [ 0, 1; 0, 2; 1, 1 ] do
                  let tape = new Tape(blank 64 1024)
                  let stream = ((answers 200 [] tape).On []).Stream()
                  let buffer = Array.zeroCreate<byte> 1024

                  for _ in 1..pieces do
                      equal 1024 (stream.Read(buffer, 0, 1024))

                  for _ in 1..times do
                      stream.Dispose()

                  soon (fun () -> 1 = tape.Released))

          case "a slow reader holds the download back" (fun () ->
              let tape = new Tape(blank 64 1024)
              use stream = ((answers 200 [] tape).On []).Stream()
              let buffer = Array.zeroCreate<byte> 1024

              for _ in 1..3 do
                  equal 1024 (stream.Read(buffer, 0, 1024))
                  Thread.Sleep 5

              check $"{tape.Taken} pieces were taken for 3 read" (tape.Taken <= 3 + 3))

          case "a read of nothing waits for nothing" (fun () ->
              let late (_: int) : byte[] =
                  Thread.Sleep 1000
                  raise (IOException "late")

              use stream = ((answers 200 [] (new Tape(late))).On []).Stream()
              equal 0 (stream.Read([||], 0, 0)))

          case "Pipe into a function that raises is a failed call, and lets the body go" (fun () ->
              let tape = new Tape(blank 4 100)
              let pipe () = ((answers 200 [] tape).On []).Pipe(box (fun (_: byte[]) -> failwith "the sink's own": unit))
              contains "the sink's own" (raised pipe).Message
              soon (fun () -> 1 = tape.Released))

          case "Pipe into a stream whose last flush fails is the failure of a write" (fun () ->
              let piped (sink: Full) =
                  broken (fun () -> ((answers 200 [] file).On []).Pipe sink)

              let flushed = new Full(true)
              let atFlush, atWrite = piped flushed, piped (new Full(false))
              equal file (flushed.ToArray())
              equal (atWrite.Code, atWrite.Message) (atFlush.Code, atFlush.Message))

          case "a Stream that fails as it is read raises the SDK's own error, with its prefix" (fun () ->
              let served = answers 200 [ "content-length", "1001"; "repr-digest", sha "sha-256" [||] ] file
              use stream = (served.On []).Stream()
              let err = refused "binary_truncated" (fun () -> contentIn stream)
              contains "ProjectNameSDK: load: The server sent 1000 of the 1001 bytes" err.Message

              if has "digest" then
                  use stream = ((digested (sha "sha-256" [||])).On []).Stream()
                  let err = refused "binary_digest_mismatch" (fun () -> contentIn stream)
                  contains "ProjectNameSDK: load: The file does not match its sha-256 digest" err.Message)

          if carries "metrics" && carries "audit" then
              case "a Stream is recorded as handed over, without a count of its bytes" (fun () ->
                  let on = mapOf [ "active", true ]
                  let features = mapOf [ "retry", box off; "metrics", on; "audit", on ]
                  let client = (answers 200 [] file).Client [] [ "feature", features ]
                  let handle = move.Handle client

                  let total () = show (memberOf (shown client "metrics" "Total") "Bytes")
                  let last () = Seq.last (shown client "audit" "Records" :?> seq<Props>)
                  let recorded () = [ for name in [ "streamed"; "bytes" ] -> held name (last ()) ]
                  equal file (contentIn (handle.Stream()))
                  lacks "Read" (total ())
                  equal [ box true; null ] (recorded ())
                  handle.Bytes() |> ignore
                  contains "Read = 1000L" (total ())
                  equal [ null; box 1000 ] (recorded ())

                  if has "fs" then
                      use folder = new Folder()
                      handle.Save(folder.File "saved.bin") |> ignore
                      contains "Read = 2000L" (total ())) ]

let private saving (move: Move) : Test list =
    let case (title: string) (body: Folder -> unit) =
        block.Case $"{move.Label}: {title}" (fun () ->
            use folder = new Folder()
            body folder)

    let answers (status: int) headers (body: obj) = Served(move, status, headers, body)

    [ case "a 304 to a conditional Save leaves the file as it was" (fun folder ->
          let path = folder.With("keep.bin", latin.GetBytes "mine")
          let opts: (string * obj) list = [ "overwrite", true; "ifNoneMatch", "\"v1\"" ]
          let save () = ((answers 304 [ "etag", "\"v1\"" ] null).On []).Save(path, opts)
          equal 304 (refused "request_status" save).Status
          equal "mine" (File.ReadAllText path)
          equal [ "keep.bin" ] folder.Names)

      case "a path that is none is refused before any request" (fun _ ->
          for path in [ null; ""; "a\000b.bin" ] do
              let served = answers 200 [] file
              let err = refused "binary_path_refused" (fun () -> (served.On []).Save path)
              contains "takes the path of the file to write" err.Message
              equal 0 served.Count)

      case "a folder that is none and a long name are refused before any request, and no path is shown" (fun folder ->
          for path, secret, why in
              [ Path.Combine(folder.Path, "no-such-folder", "x.bin"), "no-such-folder", "cannot be used (ENOENT)"
                Path.Combine(folder.With("a-file", file), "x.bin"), "a-file", "is not a directory"
                folder.File(String('n', 300) + ".bin"), "nnnnnnnn", "cannot be inspected (ENAMETOOLONG)" ] do
              let served = answers 200 [] file
              let explain = Props()
              let save () = (served.On []).Save(path, ctrl = [ "explain", explain ])
              let err = refused "binary_path_refused" save
              contains why err.Message
              equal 0 served.Count
              let text = quoted err + Voxgig.Struct.StructUtils.jsonify explain
              lacks folder.Path text
              lacks secret text)

      if not (OperatingSystem.IsWindows()) then
          case "a special file is never a destination, nor a source" (fun folder ->
              let pipe = folder.File "pipe"
              use made = Diagnostics.Process.Start("mkfifo", [ pipe ])
              made.WaitForExit()
              let served = answers 200 [] file
              let save () = (served.On []).Save(pipe, [ "overwrite", true ])
              refused "binary_path_refused" save |> ignore
              equal 0 served.Count
              let client = served.Client [] []

              for path in [ pipe; "/dev/zero" ] do
                  refused "binary_source_refused" (fun () -> BinarySource.Path(client, path)) |> ignore)

          case "a SaveInto by a link writes into the folder that it led to before the request" (fun folder ->
              let first, second = folder.File "first", folder.File "second"
              let link = folder.File "link"
              let lead (aim: string) = Directory.CreateSymbolicLink(link, aim) |> ignore
              let held (path: string) = Directory.GetFiles path |> Array.map Path.GetFileName |> List.ofArray
              [ first; second ] |> List.iter (Directory.CreateDirectory >> ignore)
              lead first

              let reply (_: int) (_: string) (_: Props) : obj =
                  Directory.Delete link
                  lead second
                  answer 200 [ "content-type", move.Media; "content-disposition", "attachment; filename=a.bin" ] file

              (Served(move, reply).On []).SaveInto link |> ignore
              equal [ "a.bin" ] (held first)
              equal [] (held second))

      case "a server's name of 250 bytes saves whole, and one of 300 is cut at a character" (fun folder ->
          for name in [ String('a', 246) + ".bin"; String('é', 150) + ".bin" ] do
              use folder = new Folder()
              ((answers 200 [ names' name ] file).On []).SaveInto folder.Path |> ignore
              let saved = List.exactlyOne folder.Names
              check saved (Encoding.UTF8.GetByteCount saved <= 255)
              check saved (saved = name || name.StartsWith(saved, StringComparison.Ordinal)))

      for header, saved in
          [ "attachment; filename=\".bashrc\"", "bashrc"
            named "invoice\u202etxt.exe", "invoicetxt.exe"
            named "a\u0085b\u2028c\u2029d|e.bin", "abcde.bin"
            named "pay\u061cpal\u200b.exe", "paypal.exe"
            named "\ufeffreport.pdf", "report.pdf"
            "attachment; filename=\"report.pdf. .\"", "report.pdf"
            "attachment; filename=\"a\\\"b.bin\"", "ab.bin"
            "attachment; filename=first.bin; filename=second.bin", "first.bin"
            "attachment; inline; filename=\"a.bin\"", "a.bin"
            "attachment; filename=\"plain.bin\"; filename*=UTF-8''wide.bin", "wide.bin"
            "attachment; filename=\"plain.bin\"; filename*=UTF-8''bad%ZZ.bin", "plain.bin"
            "attachment; filename=\"plain.bin\"; filename*=UTF-8''bad%FF.bin", "plain.bin"
            "attachment; filename=\"safe.txt; filename*=UTF-8''evil.exe\"", "safe.txt; filename=UTF-8''evil.exe"
            "attachment; filename=\"a.bin\"; xfilename*=UTF-8''b.bin", "a.bin"
            "attachment; xfilename=evil.bin", null
            named "\u3000", null
            named "\u200b", null ] do
          let said = Voxgig.Struct.StructUtils.jsonify header

          case $"a name in {said} saves as {saved}" (fun folder ->
              let tape = new Tape(pieces [ file ])
              let save () = ((answers 200 [ "content-disposition", header ] tape).On []).SaveInto folder.Path

              if isNull saved then
                  refused "binary_path_refused" save |> ignore
                  equal [] folder.Names
                  soon (fun () -> 1 = tape.Released)
              else
                  save () |> ignore
                  equal [ saved ] folder.Names
                  equal file (File.ReadAllBytes(folder.File saved)))

      case "a progress function that raises changes no Save, and is told last once the record is kept" (fun folder ->
          let served = answers 200 [] file
          let handle = served.On []
          let statuses = List<obj>()

          let told (_: Props) : unit =
              statuses.Add(held "status" (handle.Info()))
              failwith "the caller's own fault"

          handle.Save(folder.File "p.bin", ctrl = [ "progress", box told ]) |> ignore
          equal file (File.ReadAllBytes(folder.File "p.bin"))
          equal [ "p.bin" ] folder.Names
          equal (1, 200) (served.Count, toInt (Seq.last statuses)))

      case "a body that breaks off leaves no partial file" (fun folder ->
          let tape = new Tape(breaking file[..99])
          let served = answers 200 [ "content-length", "1000" ] tape
          let save () = (served.On [ "attempts", 1 ]).Save(folder.File "p.bin")
          refused "binary_truncated" save |> ignore
          equal [] folder.Names)

      case "a file that took the partial's place is left there as the download fails" (fun folder ->
          let part = ref ""

          let swaps (_: Props) : unit =
              if "" = part.Value then
                  part.Value <- folder.File(List.exactlyOne folder.Names)
                  File.Move(part.Value, part.Value + ".away")
                  File.WriteAllText(part.Value, "mine")

          let served = answers 200 [ "content-length", "1000" ] (new Tape(breaking file[..99]))
          let ctrl: (string * obj) list = [ "progress", box swaps ]
          let save () = (served.On [ "attempts", 1 ]).Save(folder.File "p.bin", ctrl = ctrl)
          refused "binary_truncated" save |> ignore
          equal "mine" (File.ReadAllText part.Value))

      if not (OperatingSystem.IsWindows()) then
          case "a destination that became a link as the file came stays one" (fun folder ->
              let victim = folder.With("victim.bin", latin.GetBytes "mine")
              let path = folder.File "d.bin"

              let links (_: Props) : unit =
                  if not (File.Exists path) then
                      File.CreateSymbolicLink(path, victim) |> ignore

              let handle = (answers 200 [] file).On []
              let save () = handle.Save(path, [ "overwrite", true ], [ "progress", box links ])
              contains "became a link" (refused "binary_path_refused" save).Message
              equal victim (File.ResolveLinkTarget(path, false)).FullName
              equal "mine" (File.ReadAllText victim)
              equal [ "d.bin"; "victim.bin" ] folder.Names)

      case "a cancel from another thread ends a Save that stalls, and leaves nothing" (fun folder ->
          use depot = new Depot(move)
          depot.Fails Stall
          use stop = new CancellationTokenSource()
          let started = Environment.TickCount64
          let stops (_: Props) : unit = stop.CancelAfter 50
          let ctrl: (string * obj) list = [ "signal", stop.Token; "progress", box stops ]
          refused "request_aborted" (fun () -> (depot.Handle []).Save(folder.File "s.bin", ctrl = ctrl)) |> ignore
          let took = Environment.TickCount64 - started
          check $"it took {took} ms" (took < 5000L)
          equal [] folder.Names)

      case "a server's name never replaces a file, whatever overwrite says" (fun folder ->
          let path = folder.With("mine.bin", latin.GetBytes "mine")
          let named' = answers 200 [ names' "mine.bin" ] file

          for more in [ []; [ "name", box "mine.bin" ] ] do
              let opts = ("overwrite", box true) :: more
              let err = refused "binary_exists" (fun () -> (named'.On []).SaveInto(folder.Path, opts))
              contains "mine.bin" err.Message
              contains "server" err.Message
              lacks folder.Path (quoted err)
              equal "mine" (File.ReadAllText path)

          let opts: (string * obj) list = [ "overwrite", true; "name", "mine.bin" ]
          ((answers 200 [] file).On []).SaveInto(folder.Path, opts) |> ignore
          equal file (File.ReadAllBytes path)) ]

/// The answers of one Save in order: the first byte of each, and its body.
let private looped (move: Move) (folder: Folder) own ctrl (bodies: (int * (int -> byte[])) list) =
    let tapes = [ for _, piece in bodies -> new Tape(piece) ]
    let atAsk = List<int>()

    let reply (count: int) (_: string) (_: Props) : obj =
        if 1 < count then
            atAsk.Add tapes[count - 2].Released

        match fst bodies[count - 1] with
        | 0 -> opening move [] tapes[count - 1]
        | first -> continuing move first [] tapes[count - 1]

    let path = folder.File "r.bin"
    let save () = (Served(move, reply).On own).Save(path, ctrl = ctrl)

    // Each answer that the loop leaves is let go once, and before the rest is asked for.
    let letGo () =
        equal (List.replicate (bodies.Length - 1) 1) atAsk
        equal [ for _ in tapes -> 1 ] [ for tape in tapes -> tape.Released ]

    path, save, letGo

let private resuming (move: Move) : Test list =
    let case (title: string) (body: Folder -> unit) =
        block.Case $"{move.Label}: {title}" (fun () ->
            use folder = new Folder()
            body folder)

    let keeping (title: string) (body: Kept -> unit) =
        block.Case $"{move.Label}: {title}" (fun () ->
            use kept = new Kept(move)
            body kept)

    let cut (given: (string * obj) list) : obj = opening move given (new Tape(breaking full[..4999]))
    let rest (first: int) (given: (string * obj) list) : obj = continuing move first given full[first..]
    let head, tail = full[..4999], full[5000..]

    // A first answer that breaks off, and then these.
    let broken' (given: (string * obj) list) (next: unit -> obj) =
        Served(move, (fun count _ _ -> if 1 = count then cut given else next ()))

    let untouched (kept: Kept) : unit =
        equal head kept.Bytes
        equal [ Path.GetFileName kept.Part ] kept.Folder.Names

    [ for title, own, bodies in
          [ "two cuts", [], [ 0, breaking head; 5000, breaking full[5000..9999]; 10000, pieces [ full[10000..] ] ]
            "a body that only ends short", [], [ 0, pieces [ head ]; 5000, pieces [ tail ] ]
            "a stall past the idle limit",
            [ "idle", box 200 ],
            [ 0,
              (fun at ->
                  if 2 = at then
                      Thread.Sleep 600

                  pieces [ head; tail ] at)
              5000, pieces [ tail ] ] ] do
          case $"each answer that the loop leaves is let go once: {title}" (fun folder ->
              let path, save, letGo = looped move folder own [] bodies
              save () |> ignore
              equal full (File.ReadAllBytes path)
              letGo ())

      case "each answer that the loop leaves is let go once: a continuation that is refused" (fun folder ->
          let _, save, letGo = looped move folder [] [] [ 0, breaking head; 5001, pieces [ tail ] ]
          refused "binary_truncated" save |> ignore
          letGo ())

      case "each answer that the loop leaves is let go once: a cancel" (fun folder ->
          use stop = new CancellationTokenSource()
          let stops (_: Props) : unit = stop.Cancel()
          let ctrl: (string * obj) list = [ "signal", stop.Token; "progress", box stops ]
          let _, save, _ = looped move folder [] ctrl [ 0, pieces [ head; tail ] ]
          refused "request_aborted" save |> ignore
          equal [] folder.Names)

      case "a progress function that raises is no broken body" (fun folder ->
          let served = broken' [] (fun () -> rest 5000 [])
          (served.On []).Save(folder.File "g.bin", ctrl = raising) |> ignore
          equal full (File.ReadAllBytes(folder.File "g.bin"))
          equal 2 served.Count)

      for title, first, name, value in
          [ "no validator", 5000, "etag", null
            "a weak validator", 5000, "etag", box "W/\"k1\""
            "another validator", 5000, "etag", "\"k2\""
            "another first byte", 4000, "accept-ranges", "bytes"
            "another last byte", 5000, "content-range", "bytes 5000-18999/20000"
            "another total", 5000, "content-range", "bytes 5000-19999/30000"
            "no total", 5000, "content-range", "bytes 5000-19999/*" ] do
          keeping $"a token takes only its own continuation, and the partial stays as it was: {title}" (fun kept ->
              let tape = new Tape(pieces [ full[first..] ])
              let _, _, resume = kept.Resume [] (fun () -> continuing move first [ name, value ] tape)
              refused "binary_resume_invalid" resume |> ignore
              equal 1 tape.Released
              untouched kept)

      keeping "a token takes no other version where the restart option is false" (fun kept ->
          let _, _, resume = kept.Resume [ "restart", false ] (fun () -> opening move [ "etag", "\"k2\"" ] full)
          refused "binary_changed" resume |> ignore
          untouched kept)

      keeping "a token that does not fit the download is refused before any request, saying why" (fun kept ->
          let served, handle, _ = kept.Resume [] (fun () -> rest 5000 [])

          for name, value, why in
              [ "binary$", box "session", "it is not a resume token"
                "entity", "another", "it is for another entity or slot"
                "slot", "another", "it is for another entity or slot"
                "match", mapOf [ "id", "another" ], "it is for another record"
                "etag", "W/\"k1\"", "it holds no strong validator"
                "etag", null, "it holds no strong validator"
                "offset", 0, "its offset is not within its size"
                "offset", full.Length, "its offset is not within its size"
                "size", null, "its offset is not within its size"
                "sha256", "abc", "it does not bind its partial file's content" ] do
              let save () = handle.Save(kept.Path, [ "resume", over kept.Token (mapOf [ name, value ]) ])
              contains why (refused "binary_resume_invalid" save).Message

          equal 0 served.Count
          untouched kept)

      keeping "a token is for its record in any order of its names, and as an error shows it" (fun kept ->
          let matching = over (asProps (held "match" kept.Token)) (mapOf [ "zone", "z1" ])
          let hidden: (string * obj) list = [ "values", listOf [ yield! matching.Values ]; "min", 1 ]
          let served = Served(move, (fun _ _ _ -> rest 5000 []))
          let entity, handle = move.On(served.Client [] [ "clean", mapOf hidden ])
          entity.Match(pairs matching) |> ignore
          let turned = mapOf (List.rev (pairs matching))
          let shown = mapOf [ for name, _ in pairs matching -> name, box "[redacted]" ]

          for given in [ turned; shown ] do
              let token = over kept.Token (mapOf [ "match", given ])
              let seen = List<Props>()
              File.WriteAllBytes(kept.Part, head)
              handle.Save(kept.Path, [ "resume", token; "overwrite", true ], [ told seen ]) |> ignore
              equal full (File.ReadAllBytes kept.Path)
              equal [ box 1; false ] [ for name in [ "attempt"; "restarted" ] -> held name (Seq.last seen) ])

      keeping "an answer of 200 is a whole file, whatever range it names" (fun kept ->
          let given: (string * obj) list = [ "content-range", "bytes 5000-19999/20000" ]
          let _, _, resume = kept.Resume [] (fun () -> opening move given full)
          resume () |> ignore
          equal full (File.ReadAllBytes kept.Path))

      keeping "a new version in place of the rest starts the file again, and the progress says so" (fun kept ->
          let seen = List<Props>()
          let _, handle, _ = kept.Resume [] (fun () -> opening move [ "etag", "\"k2\"" ] full)
          handle.Save(kept.Path, [ "resume", kept.Token ], [ told seen ]) |> ignore
          equal full (File.ReadAllBytes kept.Path)
          equal [ box 1; true ] [ for name in [ "attempt"; "restarted" ] -> held name (Seq.last seen) ])

      case "a file that started again and broke keeps a partial that its token resumes" (fun folder ->
          let next: (string * obj) list = [ "etag", "\"k2\"" ]

          let served =
              Served(
                  move,
                  fun count _ _ ->
                      match count with
                      | 1 -> cut []
                      | 2 -> opening move next (new Tape(breaking head))
                      | _ -> rest 5000 next
              )

          let save (opts: (string * obj) list) () = (served.On [ "attempts", 2 ]).Save(folder.File "g.bin", opts)
          let err = refused "binary_truncated" (save [ "keepPartial", true ])
          save [ "resume", err.Resume ] () |> ignore
          equal full (File.ReadAllBytes(folder.File "g.bin"))
          equal [ "g.bin" ] folder.Names)

      case "a file that started again is gone on with under its new validator" (fun folder ->
          let next: (string * obj) list = [ "etag", "\"k2\"" ]

          let served =
              Served(
                  move,
                  fun count _ _ ->
                      match count with
                      | 1 -> cut []
                      | 2 -> opening move next (new Tape(breaking head))
                      | _ -> rest 5000 next
              )

          (served.On []).Save(folder.File "g.bin") |> ignore
          equal full (File.ReadAllBytes(folder.File "g.bin"))
          equal [ null; box "\"k1\""; "\"k2\"" ] (served.Header "if-range"))

      case "a range that the caller asked for is one answer, and no more is asked for" (fun folder ->
          let served =
              Served(move, (fun _ _ _ -> continuing move 5000 [] (new Tape(breaking full[5000..9999]))))

          let save () = (served.On []).Save(folder.File "g.bin", [ "range", mapOf [ "start", 5000; "length", 15000 ] ])
          refused "binary_truncated" save |> ignore
          equal 1 served.Count
          equal [] folder.Names)

      for attempts in [ 3; 4 ] do
          case $"a request for the rest that gets no answer is one of the attempts: {attempts}" (fun folder ->
              let served =
                  Served(
                      move,
                      fun count _ _ ->
                          match count with
                          | 1 -> cut []
                          | 4 -> rest 5000 []
                          | _ -> raise (IOException "no route")
                  )

              let save () = (served.On [ "attempts", attempts ]).Save(folder.File "g.bin")

              if 3 = attempts then
                  broken save |> ignore
              else
                  save () |> ignore

              equal attempts served.Count
              equal [ for _ in 4..attempts -> "g.bin" ] folder.Names)

      case "a cancel as the rest is asked for ends the loop" (fun folder ->
          use stop = new CancellationTokenSource()

          let served =
              Served(
                  move,
                  fun count _ _ ->
                      if 1 = count then
                          cut []
                      else
                          stop.Cancel()
                          raise (IOException "no route")
              )

          let save () = (served.On []).Save(folder.File "g.bin", ctrl = [ "signal", stop.Token ])
          refused "request_aborted" save |> ignore
          equal 2 served.Count
          equal [] folder.Names)

      for title, attempts, body in
          [ "none of it came", 3, (fun _ -> raise (IOException "cut at /local/x"))
            "all of it came", 1, breaking full ] do
          case $"a body that broke once {title} is not asked for again, and keeps no partial file" (fun folder ->
              let served = Served(move, (fun _ _ _ -> opening move [] (new Tape(body))))
              let handle = served.On [ "attempts", attempts ]
              let err = broken (fun () -> handle.Save(folder.File "g.bin", [ "keepPartial", true ]))
              equal 1 served.Count
              equal [ null; null ] [ err.Resume; handle.Token() ]
              equal [] folder.Names)

      keeping "a digest of the rest alone never verifies the file" (fun kept ->
          let _, handle, resume = kept.Resume [] (fun () -> rest 5000 [ "content-digest", sha "sha-256" tail ])
          resume () |> ignore
          equal full (File.ReadAllBytes kept.Path)
          equal [ "k.bin" ] kept.Folder.Names
          check "it is verified" (not (isTrue (propAt [ "digest"; "verified" ] (handle.Info())))))

      keeping "a continuation that sends more than it declared is final" (fun kept ->
          let more = Array.append tail (Array.zeroCreate 100)
          let served, _, resume = kept.Resume [] (fun () -> continuing move 5000 [] more)
          refused "binary_truncated" resume |> ignore
          equal 1 served.Count
          equal [] kept.Folder.Names)

      for title, given in
          [ "starts elsewhere", (fun () -> rest 6000 [])
            "ends before the file does",
            (fun () ->
                let range: (string * obj) list = [ "content-range", $"bytes 5000-7999/{full.Length}" ]
                continuing move 5000 range full[5000..7999]) ] do
          case $"a continuation that {title} is final" (fun folder ->
              let served = broken' [] given
              let err = refused "binary_truncated" (fun () -> (served.On []).Save(folder.File "g.bin"))
              contains "other than the rest" err.Message
              equal 2 served.Count
              equal [] folder.Names)

      for title, given in
          [ "another media type", [ "content-type", box "text/html" ]
            "a coded one", [ "content-encoding", box "gzip" ] ] do
          case $"a continuation is checked as the first answer is: {title}" (fun folder ->
              let save (opts: (string * obj) list) =
                  let served = broken' [] (fun () -> rest 5000 given)
                  let save () = (served.On []).Save(folder.File "g.bin", opts)
                  let err = refused "binary_type_unexpected" save
                  equal 2 served.Count
                  err

              save [] |> ignore
              equal [] folder.Names
              let err = save [ "keepPartial", true ]
              let part = textOf (held "part" err.Resume)
              equal [ part ] folder.Names
              equal head (File.ReadAllBytes(folder.File part))
              use kept = new Kept(move)
              let _, _, resume = kept.Resume [] (fun () -> rest 5000 given)
              refused "binary_type_unexpected" resume |> ignore
              untouched kept)

      if has "digest" then
          let wrong = sha "sha-256" [| 120uy |]
          let required: (string * obj) list = [ "digest", mapOf [ "required", true ] ]

          keeping "a wrong digest of the rest fails closed" (fun kept ->
              let _, _, resume = kept.Resume [] (fun () -> rest 5000 [ "content-digest", wrong ])
              refused "binary_digest_mismatch" resume |> ignore
              check "the file is there" (not (File.Exists kept.Path)))

          keeping "a digest with the rest of a file that cannot be read fails closed" (fun kept ->
              let keeps: (string * obj) list = [ "keepPartial", true ]

              let fails (name: string) (path: string) (opts: (string * obj) list) =
                  let unread () = rest 5000 [ name, "sha-256=:?:" ]
                  let served = if opts.IsEmpty then broken' [] unread else Served(move, (fun _ _ _ -> unread ()))
                  let handle = served.On []
                  refused "binary_digest_mismatch" (fun () -> handle.Save(path, opts @ keeps)) |> ignore
                  equal null (handle.Token())

              // The one of a part is read with the answer's head, before the partial is touched.
              fails "content-digest" kept.Path [ "resume", kept.Token ]
              untouched kept
              fails "repr-digest" kept.Path [ "resume", kept.Token ]
              equal [] kept.Folder.Names
              fails "content-digest" (kept.Folder.File "g.bin") []
              equal [] kept.Folder.Names)

          keeping "a coded rest's own digest is never verified" (fun kept ->
              let coded: (string * obj) list = [ "content-encoding", "gzip"; "content-digest", wrong ]
              let _, _, resume = kept.Resume [ "identity", false ] (fun () -> rest 5000 coded)
              resume () |> ignore
              equal full (File.ReadAllBytes kept.Path))

          keeping "a digest of the rest is not the one that digest.required asks for" (fun kept ->
              let _, _, resume = kept.Resume required (fun () -> rest 5000 [ "content-digest", sha "sha-256" tail ])
              refused "binary_digest_required" resume |> ignore
              untouched kept)

          for algorithm in [ "sha-256"; "sha-512" ] do
              keeping $"a digest of the whole file verifies what was resumed: {algorithm}" (fun kept ->
                  let verifiable () = rest 5000 [ "repr-digest", sha algorithm full ]
                  let _, handle, resume = kept.Resume required verifiable
                  resume () |> ignore
                  equal full (File.ReadAllBytes kept.Path)
                  equal (mapOf [ "algorithm", algorithm; "verified", true ]) (held "digest" (handle.Info())))

          keeping "a wrong digest of the whole file fails closed" (fun kept ->
              let _, _, resume = kept.Resume [] (fun () -> rest 5000 [ "repr-digest", wrong ])
              refused "binary_digest_mismatch" resume |> ignore
              check "the file is there" (not (File.Exists kept.Path)))

          case "the digests hold within the loop of one Save too" (fun folder ->
              let save (first: (string * obj) list) (next: (string * obj) list) () =
                  let handle = (broken' first (fun () -> rest 5000 next)).On []
                  handle.Save(folder.File "g.bin") |> ignore
                  handle

              refused "binary_digest_mismatch" (save [] [ "content-digest", wrong ]) |> ignore
              equal [] folder.Names
              let whole: (string * obj) list = [ "repr-digest", sha "sha-256" full ]
              let handle = save whole [ "content-digest", sha "sha-256" tail ] ()
              equal full (File.ReadAllBytes(folder.File "g.bin"))
              equal true (propAt [ "digest"; "verified" ] (handle.Info())))

      keeping "a partial that is a link, has a second name or other content is refused, unasked" (fun kept ->
          use elsewhere = new Folder()
          let served, handle, _ = kept.Resume [] (fun () -> rest 5000 [])

          let refuses (why: string) (path: string) (token: Props) : unit =
              let save () = handle.Save(path, [ "resume", token ])
              contains why (refused "binary_resume_invalid" save).Message
              equal 0 served.Count

          let part, away = kept.Part, kept.Part + ".away"
          let victim = elsewhere.With("victim.bin", kept.Bytes)
          File.Move(part, away)
          File.CreateSymbolicLink(part, victim) |> ignore
          refuses "cannot be opened (ELOOP)" kept.Path kept.Token
          equal head (File.ReadAllBytes victim)
          File.Delete part
          Directory.CreateDirectory part |> ignore
          refuses "not a file of this download alone" kept.Path kept.Token
          Directory.Delete part
          File.Move(away, part)

          if not (OperatingSystem.IsWindows()) then
              use linked = Diagnostics.Process.Start("ln", [ part; elsewhere.File "hard" ])
              linked.WaitForExit()
              refuses "not a file of this download alone" kept.Path kept.Token
              File.Delete(elsewhere.File "hard")

          let other = Array.mapi (fun at one -> if 100 = at then ~~~one else one) kept.Bytes
          File.WriteAllBytes(part, other)
          refuses "does not hold the bytes it was kept with" kept.Path kept.Token
          equal other kept.Bytes
          File.WriteAllBytes(part, head)
          refuses "no partial file of this destination" (kept.Folder.File "z.bin") kept.Token
          refuses "no partial file of this destination" (kept.Folder.File "k") kept.Token
          refuses "does not bind" kept.Path (over kept.Token (mapOf [ "sha256", null ]))
          untouched kept)

      keeping "a partial swapped for a link as it is written is never moved into place" (fun kept ->
          use elsewhere = new Folder()
          let victim = elsewhere.With("victim.bin", latin.GetBytes "mine")
          let _, handle, _ = kept.Resume [] (fun () -> rest 5000 [])
          let mutable isSwapped = false

          let swaps (_: Props) : unit =
              if not isSwapped then
                  isSwapped <- true
                  File.Move(kept.Part, kept.Part + ".away")
                  File.CreateSymbolicLink(kept.Part, victim) |> ignore

          File.WriteAllText(kept.Path, "old")
          let opts: (string * obj) list = [ "resume", kept.Token; "overwrite", true ]
          let save () = handle.Save(kept.Path, opts, [ "progress", box swaps ])
          refused "binary_resume_invalid" save |> ignore
          check "no progress was told" isSwapped
          equal [ "mine"; "old" ] [ File.ReadAllText victim; File.ReadAllText kept.Path ])

      case "a failed Save's token is on its error, and stays as the slot saves another file" (fun folder ->
          let served =
              Served(
                  move,
                  fun count _ fetchdef ->
                      if 1 = count then cut []
                      elif isNull (propAt [ "headers"; "range" ] fetchdef) then opening move [] full
                      else rest 5000 []
              )

          let handle = served.On [ "attempts", 1 ]
          let save () = handle.Save(folder.File "a.bin", [ "keepPartial", true ])
          let err = refused "binary_truncated" save
          equal 5000 (held "offset" err.Resume)
          lacks folder.Path (quoted err)

          // The error masks a credential that the token's match holds.
          let token = handle.Token()
          equal token (over err.Resume (mapOf [ "match", held "match" token ]))
          handle.Save(folder.File "b.bin") |> ignore
          equal token (handle.Token())
          handle.Save(folder.File "a.bin", [ "resume", err.Resume ]) |> ignore
          equal full (File.ReadAllBytes(folder.File "a.bin"))
          equal null (handle.Token())
          equal [ "a.bin"; "b.bin" ] folder.Names) ]

let private writing (move: Move) : Test list =
    let case (title: string) (body: unit -> unit) = block.Case $"{move.Label}: {title}" body
    let said (status: int) (headers: (string * obj) list) : obj =
        answer status (("content-type", box "application/json") :: headers) (mapOf [ "id", "p1" ])

    // A server that takes all that it is sent, in order.
    let taking (sent: List<byte[]>) =
        Served(
            move,
            fun _ _ fetchdef ->
                sent.Add(contentIn (held "body" fetchdef))
                said 200 []
        )

    let put (served: Served) ctrl (source: ProjectNameSDK -> obj) : IBinaryHandle =
        let client = served.Client [] []
        let handle = move.Handle client
        handle.Put(source client, ctrl = ctrl) |> ignore
        handle

    let streamed (size: int64 option) (given: obj) (client: ProjectNameSDK) : obj =
        BinarySource.Stream(client, given, ?size = size)

    let some (size: int) : byte[] = Array.zeroCreate size

    [ case "an upload that is answered 202 is done" (fun () ->
          let served = Served(move, (fun _ _ _ -> said 202 [ "retry-after", "0" ]))
          let handle = put served [] (fun _ -> file)
          equal (1, 202) (served.Count, toInt (held "status" (handle.Info()))))

      case "a transfer that a caller states for a plain call gets no header and no record" (fun () ->
          let own = props [ "direction", "write"; "ifMatch", "\"v1\"" ]
          let served = taking (List())
          let entity = fst (move.On(served.Client [] []))
          operateWith [ "transfer", own ] entity move.Op (pairs (dataOf move.Point) @ [ RawBody, file ]) |> ignore
          equal null (prop "if-match" (held "headers" (snd served.Calls.Head)))
          equal null (held "info" own))

      case "a progress function that raises changes no Put, and Info has the bytes sent" (fun () ->
          let sent = List<byte[]>()
          equal 300 (held "size" ((put (taking sent) raising (fun _ -> some 300)).Info()))

          if has "stream" then
              let handle = put (taking sent) raising (streamed (Some 400L) (seq [ some 400 ]))
              equal 400 (held "size" (handle.Info()))

          equal (if has "stream" then [ 300; 400 ] else [ 300 ]) [ for data in sent -> data.Length ])

      if carries "retry" && has "fs" then
          case "a file that is sent again is counted afresh, and told as restarted" (fun () ->
              use folder = new Folder()
              let retry = mapOf [ "active", box true; "delay", mapOf [ "min", 1; "max", 2 ] ]
              let sent = List<byte[]>()

              let content = some 200000
              let first = ref Stream.Null

              let served =
                  Served(
                      move,
                      fun count _ fetchdef ->
                          let body = held "body" fetchdef :?> Stream

                          if 1 = count then
                              first.Value <- body
                              body.ReadExactly(some 1000, 0, 1000)
                              said 503 []
                          else
                              sent.Add(contentIn body)
                              // A read of the first attempt that lands now is not counted.
                              contentIn first.Value |> ignore
                              said 200 []
                  )

              // By its key, a POST too may be sent again.
              let headers = mapOf [ "idempotency-key", "k1" ]
              let client = served.Client [] [ "headers", headers; "feature", mapOf [ "retry", retry ] ]
              let source = BinarySource.Path(client, folder.With("again.bin", content))
              let seen = List<Props>()
              (move.Handle client).Put(source, ctrl = [ told seen ]) |> ignore
              equal [ content ] (List.ofSeq sent)
              let last = Seq.last seen
              equal [ box content.Length; 2; true ] [ for name in [ "count"; "attempt"; "restarted" ] -> held name last ])

      if has "fs" then
          case "a source has the name given, else that of its file, and a path that is none is refused" (fun () ->
              use folder = new Folder()
              let path = folder.With("source.bin", file)
              let client = (taking (List())).Client [] []
              equal "source.bin" (BinarySource.Path(client, path)).Name
              equal "given.bin" (BinarySource.Path(client, path, name = "given.bin")).Name

              for path in [ null; "" ] do
                  let err = refused "binary_source_refused" (fun () -> BinarySource.Path(client, path))
                  contains "takes the path of a file" err.Message)

          case "a file that shrinks as it is read is refused, and let go" (fun () ->
              use folder = new Folder()
              let path = folder.With("source.bin", some 200000)

              let reply (_: int) (_: string) (fetchdef: Props) : obj =
                  let body = held "body" fetchdef :?> Stream
                  body.ReadExactly(some 1000, 0, 1000)
                  File.WriteAllBytes(path, some 70000)
                  contentIn body |> ignore
                  said 200 []

              let source (client: ProjectNameSDK) : obj = BinarySource.Path(client, path)
              let err = refused "binary_source_refused" (fun () -> put (Served(move, reply)) [] source)
              contains "changed size" err.Message
              equal 0 (holders path))

          case "an upload that is answered early lets its file go" (fun () ->
              use folder = new Folder()
              let path = folder.With("source.bin", some 200000)

              let reply (_: int) (_: string) (fetchdef: Props) : obj =
                  (held "body" fetchdef :?> Stream).ReadExactly(some 1000, 0, 1000)
                  said 413 []

              let source (client: ProjectNameSDK) : obj = BinarySource.Path(client, path)
              refused "request_status" (fun () -> put (Served(move, reply)) [] source) |> ignore
              equal 0 (holders path))

          case "a file that is gone since it was named is refused, and no path is shown" (fun () ->
              use folder = new Folder()
              let path = folder.With("secret-source.bin", file)

              let gone (client: ProjectNameSDK) : obj =
                  let source = BinarySource.Path(client, path)
                  File.Delete path
                  source

              let err = refused "binary_source_refused" (fun () -> put (taking (List())) [] gone)
              lacks folder.Path (quoted err)
              lacks "secret-source" (quoted err))

          case "a file that another took the place of, or a pipe, is refused at once" (fun () ->
              use folder = new Folder()
              let path = folder.With("source.bin", file)

              let replaced (replace: unit -> unit) (client: ProjectNameSDK) : obj =
                  let source = BinarySource.Path(client, path)
                  replace ()
                  source

              let refusal (replace: unit -> unit) : string =
                  (refused "binary_source_refused" (fun () -> put (taking (List())) [] (replaced replace))).Message

              let other () = File.Move(folder.With("other.bin", some file.Length), path, true)
              contains "no longer the file it named" (refusal other)

              if not (OperatingSystem.IsWindows()) then
                  let pipe () =
                      File.Delete path
                      use made = Diagnostics.Process.Start("mkfifo", [ path ])
                      made.WaitForExit()

                  let started = Environment.TickCount64
                  contains "no longer the file it named" (refusal pipe)
                  check "the open waited" (Environment.TickCount64 - started < 5000L))

          case "a file that has grown or shrunk since it was named is refused, and no body is whole" (fun () ->
              for size in [ file.Length + 10; file.Length - 1; 0 ] do
                  use folder = new Folder()
                  let path = folder.With("source.bin", file)
                  let sent = List<byte[]>()

                  let changed (client: ProjectNameSDK) : obj =
                      let source = BinarySource.Path(client, path)
                      File.WriteAllBytes(path, some size)
                      source

                  let err = refused "binary_source_refused" (fun () -> put (taking sent) [] changed)
                  contains "changed size" err.Message
                  equal 0 (holders path)
                  equal 0 sent.Count)

          for status, retry in
              [ 307, off
                if carries "retry" then
                    503, mapOf [ "active", true; "delay", mapOf [ "min", 1; "max", 2 ] ] ] do
              case $"an empty file that has grown as it is sent again is refused: {status}" (fun () ->
                  use folder = new Folder()
                  let path = folder.With("grown.bin", [||])

                  let served =
                      Served(
                          move,
                          fun _ _ _ ->
                              File.WriteAllText(path, "late")
                              said status [ "location", "/moved" ]
                      )

                  // By its key, a POST too may be sent again.
                  let headers = mapOf [ "idempotency-key", "k1" ]
                  let client = served.Client [] [ "headers", headers; "feature", mapOf [ "retry", retry ] ]
                  let source = BinarySource.Path(client, path)
                  let err = refused "binary_source_refused" (fun () -> (move.Handle client).Put source)
                  contains "changed size" err.Message
                  equal 1 served.Count)

      if has "stream" then
          for size in [ 10L; 3L ] do
              case $"a stream that declares {size} bytes and gives 5 is refused" (fun () ->
                  let source = streamed (Some size) (seq [ some 5 ])
                  let err = refused "binary_source_refused" (fun () -> put (taking (List())) [] source)
                  let what = if size < 5L then "more than" else "5 of"
                  contains $"gave {what} the {size} bytes it declared" err.Message)

          case "a source that fails as it is sent says why, whatever the transport makes of it" (fun () ->
              let reply (_: int) (_: string) (fetchdef: Props) : obj =
                  raised (fun () -> contentIn (held "body" fetchdef)) |> ignore
                  raise (IOException "broken pipe")

              let source = streamed (Some 10L) (seq [ some 5 ])
              let err = refused "binary_source_refused" (fun () -> put (Served(move, reply)) [] source)
              contains "gave 5 of the 10 bytes it declared" err.Message)

          case "a stream longer than it declares gives no request all of that length" (fun () ->
              let mutable got = 0

              let reads (_: int) (_: string) (fetchdef: Props) : obj =
                  let body = held "body" fetchdef :?> Stream
                  let mutable last = body.ReadByte()

                  while 0 <= last do
                      got <- got + 1
                      last <- body.ReadByte()

                  said 200 []

              let source = streamed (Some 3L) (seq [ some 3; some 2 ])
              refused "binary_source_refused" (fun () -> put (Served(move, reads)) [] source) |> ignore
              check $"{got} of the 3 bytes went" (got < 3))

          case "a size that is no count of bytes is refused" (fun () ->
              let source = streamed (Some(-1L)) (seq [ some 3 ])
              let err = refused "binary_source_refused" (fun () -> put (taking (List())) [] source)
              contains "whole number of bytes" err.Message)

          case "a stream that declares no bytes and gives some sends nothing" (fun () ->
              let served = taking (List())
              let source = streamed (Some 0L) (seq [ some 3 ])
              refused "binary_source_refused" (fun () -> put served [] source) |> ignore
              equal 0 served.Count)

          case "a source that fills one buffer again for each piece has each sent as it was given" (fun () ->
              let refilled () =
                  seq {
                      let piece = some 1000

                      for value in [ 1uy; 2uy; 3uy; 0uy ] do
                          Array.Fill(piece, value)

                          if 0uy < value then
                              piece
                  }

              let want = Array.concat [ for value in [ 1uy; 2uy; 3uy ] -> Array.replicate 1000 value ]

              for source in
                  [ streamed (Some 3000L) (refilled ())
                    streamed None (refilled ())
                    (fun _ -> refilled ()) ] do
                  let sent = List<byte[]>()
                  put (taking sent) [] source |> ignore
                  equal want (Seq.exactlyOne sent))

          for isAhead in [ true; false ] do
              let whence = if isAhead then "before it" else "as it stalls"

              case $"a bare stream ends with a call that is cancelled {whence}, and none of it is sent" (fun () ->
                  use stop = new CancellationTokenSource()

                  if isAhead then
                      stop.Cancel()

                  let stream = new Source("tape", stalls = true, ends = (fun _ -> stop.CancelAfter 20))
                  let served = taking (List())
                  let started = Environment.TickCount64
                  let send () = put served [ "signal", stop.Token ] (fun _ -> stream)
                  refused "request_aborted" send |> ignore
                  check "it waited" (Environment.TickCount64 - started < 5000L)
                  equal 0 served.Count

                  if not isAhead then
                      soon (fun () -> 0 < stream.Released))

          for size in [ 0L; 10L ] do
              case $"a Put given up on as its stream stalls ends at once: {size} bytes" (fun () ->
                  use depot = new Depot(move)
                  use stop = new CancellationTokenSource()
                  use never = new ManualResetEventSlim()

                  let stalls =
                      seq {
                          stop.CancelAfter 50
                          never.Wait 20000 |> ignore
                          some (int size)
                      }

                  let client = depot.Client [] []
                  let source = BinarySource.Stream(client, stalls, size = size)
                  let started = Environment.TickCount64
                  let send () = (move.Handle client).Put(source, ctrl = [ "signal", stop.Token ])
                  refused "request_aborted" send |> ignore
                  let took = Environment.TickCount64 - started
                  never.Set()
                  check $"it took {took} ms" (took < 5000L))

          case "an upload that is answered early lets its stream go" (fun () ->
              let tape = new Tape(fun _ -> some 1024)
              let served = Served(move, (fun _ _ _ -> said 413 []))
              equal 413 (refused "request_status" (fun () -> put served [] (streamed None tape))).Status
              soon (fun () -> 1 = tape.Released))

          case "a read that lands after its call ended is not reported" (fun () ->
              use arrives = new ManualResetEventSlim()

              let late =
                  seq {
                      some 1024
                      arrives.Wait 20000 |> ignore
                      some 1024
                  }

              let served =
                  Served(
                      move,
                      fun _ _ fetchdef ->
                          let body = held "body" fetchdef :?> Stream
                          body.Read(some 1024, 0, 1024) |> ignore
                          beside (fun () -> body.Read(some 1024, 0, 1024)) |> ignore
                          said 413 []
                  )

              let seen = List<Props>()
              refused "request_status" (fun () -> put served [ told seen ] (streamed None late)) |> ignore
              equal 1 seen.Count
              // Reports come at most ten a second.
              Thread.Sleep 150
              arrives.Set()
              Thread.Sleep 20
              equal 1 seen.Count)

          case "a slow transport holds the upload back" (fun () ->
              let tape = new Tape(fun _ -> some 1024)
              let mutable taken = 0

              let slow (_: int) (_: string) (fetchdef: Props) : obj =
                  let body = held "body" fetchdef :?> Stream

                  for _ in 1..2 do
                      body.Read(some 1024, 0, 1024) |> ignore
                      Thread.Sleep 5

                  taken <- tape.Taken
                  said 413 []

              refused "request_status" (fun () -> put (Served(move, slow)) [] (streamed None tape)) |> ignore
              check $"{taken} pieces were taken for 2 read" (1 <= taken && taken <= 2 + 3)) ]

let private posting (name: string, op: string, point: Props, field: string) : Test =
    block.Case $"{labelOf name op point}: a multipart body follows a 303 alone, as a GET" (fun () ->
        let post (status: int) : Script =
            let script =
                Script(fun count _ _ ->
                    let headers: (string * obj) list = [ "content-type", "application/json"; "location", "/elsewhere" ]
                    answer (if 1 = count then status else 200) headers (mapOf [ "id", "p1" ]))

            let entity = (entityOf (script.Client [] single) name).Value
            operate entity op (pairs (dataOf point) @ [ field, BinarySource.Bytes file ]) |> ignore
            script

        for status in [ 301; 302 ] do
            refused "binary_redirect_refused" (fun () -> post status) |> ignore

        equal [ "GET" ] [ for _, fetchdef in (post 303).Calls.Tail -> held "method" fetchdef ])

let hardening =
    block.Suite(fun () ->
        [ match reads with
          | [] -> ()
          | read :: _ ->
              yield! reading read

              if has "fs" then
                  yield! saving read

                  if has "resume" then
                      yield! resuming read

          match moves |> List.filter (_.IsRead >> not) with
          | [] -> ()
          | write :: _ -> yield! writing write

          for one in List.truncate 1 multiparts do
              posting one ])
