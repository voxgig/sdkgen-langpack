// ProjectName SDK test: a Save that outlives a broken body, against a server that cuts
// its answers, changes the file between two of them or lies about a range, and against
// the mock's store with its simulated faults.

module ProjectNameSdk.Test.BinaryResumeTest

open System
open System.Collections.Generic
open System.IO
open System.Text.Json
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots
open ProjectNameSdk.Test.BinarySupport

let private size = 70000
let private version (number: int) : byte[] = Array.init size (fun at -> byte (at * 7 + number * 31))

/// The range that asks for the rest of the file.
let private from (first: int) = $"bytes={first}-{size - 1}"

/// How a server keeps a case's file, and where its answers stop.
type private Plan =
    { Cuts: int list
      Changes: bool
      IsWeak: bool
      HasRanges: bool
      Lies: bool
      IsSized: bool
      HasDigest: bool
      /// How far before the file's end a range ends.
      EndsShort: int
      /// How far before the range's own end the first one's body stops, without a total.
      EndsOpen: int }

let private plan =
    { Cuts = []
      Changes = false
      IsWeak = false
      HasRanges = true
      Lies = false
      IsSized = true
      HasDigest = true
      EndsShort = 0
      EndsOpen = 0 }

type private Keeper(move: Move, plan: Plan) =
    let mutable count = 0

    let answer (asked: Asked) : Answer =
        let turn = Interlocked.Increment &count
        let number = if plan.Changes && 1 < turn then 2 else 1
        let file = version number
        let tag = (if plan.IsWeak then "W/" else "") + $"\"r{number}\""

        let headers =
            [ "Content-Type", move.Media
              "ETag", tag
              "Accept-Ranges", "bytes"
              if plan.HasDigest then
                  "Repr-Digest", sha "sha-256" file ]

        let isHonoured =
            plan.Lies || plan.HasRanges && List.contains (asked.Header "if-range") [ null; tag ]

        let status, headers, isSized, body =
            match rangeOf size (asked.Header "range") with
            | Some(first, last) when isHonoured ->
                let last = last - plan.EndsShort
                let left = if 2 = turn then plan.EndsOpen else 0
                let total = if 0 < left then "*" else string size
                let range = "Content-Range", $"bytes {first}-{last}/{total}"
                206, headers @ [ range ], 0 = left, file[first .. last - left]
            | _ -> 200, headers, plan.IsSized, file

        let sent =
            match List.tryItem (turn - 1) plan.Cuts with
            | Some cut -> body[.. cut - 1]
            | None -> body

        fun stream ->
            if isSized then
                send stream (head status (headers @ [ "Content-Length", string body.Length ]))
                stream.Write sent
            else
                // A body that ends with its connection would be whole wherever it is cut.
                send stream (head status (headers @ [ "Transfer-Encoding", "chunked" ]))
                send stream $"{body.Length:x}\r\n"
                stream.Write sent

                if sent.Length = body.Length then
                    send stream "\r\n0\r\n\r\n"

    let origin = new Origin(answer)
    member _.Asked = origin.Asked
    member _.Ranges: string list = [ for asked in origin.Asked -> asked.Header "range" ]
    member _.Handle(own: (string * obj) list) : IBinaryHandle = move.Handle(moving origin.Base own [])

    interface IDisposable with
        member _.Dispose() = (origin :> IDisposable).Dispose()

let private cases (block: Block) (move: Move) : Test list =
    let case (title: string) (plan: Plan) (body: Keeper -> Folder -> unit) : Test =
        block.Case title (fun () ->
            use keeper = new Keeper(move, plan)
            use folder = new Folder()
            body keeper folder)

    let saved (folder: Folder) : byte[] = File.ReadAllBytes(folder.File "r.bin")
    let keeps: (string * obj) list = [ "keepPartial", true ]
    let cutAt (at: int) = { plan with Cuts = [ at ] }

    /// Saves the whole file, and gives the last state that progress was told.
    let save (keeper: Keeper) (folder: Folder) (own: (string * obj) list) : Props =
        let seen = List<Props>()
        (keeper.Handle own).Save(folder.File "r.bin", ctrl = [ told seen ]) |> ignore
        equal [ "r.bin" ] folder.Names
        Seq.last seen

    /// A save that fails for good, and leaves nothing.
    let fails (code: string) (keeper: Keeper) (folder: Folder) (own: (string * obj) list) : unit =
        refused code (fun () -> (keeper.Handle own).Save(folder.File "r.bin")) |> ignore
        equal [] folder.Names

    [ case
          "a cut body is asked for again from where it stopped, if the file is the same"
          (cutAt 1000)
          (fun keeper folder ->
              let last = save keeper folder []
              equal (version 1) (saved folder)
              equal [ null; from 1000 ] keeper.Ranges
              equal "\"r1\"" (keeper.Asked[1].Header "if-range")
              equal [ box size; 2; false ] [ for name in [ "count"; "attempt"; "restarted" ] -> held name last ])

      case
          "three cuts at different offsets still make one whole file"
          { plan with Cuts = [ 500; 20000; 9000 ] }
          (fun keeper folder ->
              save keeper folder [] |> ignore
              equal (version 1) (saved folder)
              equal [ null; from 500; from 20500; from 29500 ] keeper.Ranges)

      case
          "a server that ignores the range restarts the file, and the progress says so"
          { cutAt 4000 with HasRanges = false }
          (fun keeper folder ->
              equal true (held "restarted" (save keeper folder []))
              equal (version 1) (saved folder))

      case
          "a file that changes between attempts is never joined: it restarts whole"
          { cutAt 30000 with Changes = true }
          (fun keeper folder ->
              save keeper folder [] |> ignore
              equal (version 2) (saved folder)
              equal "\"r1\"" (keeper.Asked[1].Header "if-range"))

      case
          "a changed file fails where the restart option is false, and leaves nothing"
          { cutAt 30000 with Changes = true }
          (fun keeper folder ->
              fails "binary_changed" keeper folder [ "restart", false ])

      case
          "a server that answers a resume with another version is refused"
          { cutAt 30000 with Changes = true; Lies = true }
          (fun keeper folder ->
              fails "binary_truncated" keeper folder [])

      case
          "a cut body of no declared length takes its length from the resume"
          { cutAt 1000 with IsSized = false }
          (fun keeper folder ->
              equal size (held "total" (save keeper folder []))
              equal (version 1) (saved folder)
              equal [ null; "bytes=1000-" ] keeper.Ranges)

      case
          "a resume of no declared length that stops short of the file is refused"
          { cutAt 1000 with IsSized = false; HasDigest = false; EndsShort = 100 }
          (fun keeper folder ->
              fails "binary_truncated" keeper folder [])

      case
          "a resume of unknown total is held to its own range, and asked for again"
          { cutAt 1000 with IsSized = false; HasDigest = false; EndsOpen = 2000 }
          (fun keeper folder ->
              save keeper folder [] |> ignore
              equal (version 1) (saved folder)
              equal [ null; "bytes=1000-"; from (size - 2000) ] keeper.Ranges)

      case
          "a weak validator means no resume: one request, and the failure is final"
          { cutAt 1000 with IsWeak = true }
          (fun keeper folder ->
              let handle = keeper.Handle []
              let err = broken (fun () -> handle.Save(folder.File "r.bin", keeps))
              equal 1 keeper.Asked.Length
              equal [] folder.Names
              equal null (handle.Token())
              equal null err.Resume)

      case
          "the attempts option bounds the loop"
          { plan with Cuts = [ 100; 100; 100; 100 ] }
          (fun keeper folder ->
              broken (fun () -> (keeper.Handle [ "attempts", 3 ]).Save(folder.File "r.bin")) |> ignore
              equal 3 keeper.Asked.Length
              equal [] folder.Names)

      if has "digest" then
          case
              "the digest is verified over the whole resumed file"
              (cutAt 33333)
              (fun keeper folder ->
                  let handle = keeper.Handle []
                  handle.Save(folder.File "r.bin") |> ignore
                  equal (mapOf [ "algorithm", "sha-256"; "verified", true ]) (held "digest" (handle.Info())))

      for form, kept in keptForms do
          case
              $"a kept partial resumes in another client from its token, {form}"
              (cutAt 5000)
              (fun keeper folder ->
                  let file = folder.File "r.bin"
                  let first = keeper.Handle [ "attempts", 1 ]
                  broken (fun () -> first.Save(file, keeps)) |> ignore
                  let token = first.Token()
                  equal [ box 5000; size; "\"r1\"" ] [ for name in [ "offset"; "size"; "etag" ] -> held name token ]
                  lacks folder.Path (JsonSerializer.Serialize token)
                  equal 1 folder.Names.Length
                  let other = keeper.Handle []
                  let resume (token: obj) () = other.Save(file, [ "resume", token ])

                  for name, value in [ "slot", box "other"; "offset", 4000; "etag", "W/\"r1\""; "part", "../x.part" ] do
                      let wrong = over token (mapOf [ name, value ])
                      refused "binary_resume_invalid" (resume (kept wrong)) |> ignore

                  equal 1 keeper.Asked.Length
                  resume (kept token) () |> ignore
                  equal (version 1) (saved folder)
                  equal [ null; from 5000 ] keeper.Ranges
                  equal "\"r1\"" (keeper.Asked[1].Header "if-range")
                  equal [ "r.bin" ] folder.Names)

      if has "stream" then
          case "Stream is not resumed: a cut one fails once" (cutAt 1000) (fun keeper _ ->
              use stream = (keeper.Handle []).Stream()
              refused "binary_truncated" (fun () -> stream.CopyTo Stream.Null) |> ignore
              equal 1 keeper.Asked.Length) ]

/// The same loop against the mock's store and its simulated faults.
let private offline (block: Block) (move: Move) : Test list =
    let file = version 3

    let handle (net: (string * obj) list) : IBinaryHandle =
        let seed = mapOf [ "data", box file; "type", move.Media ]
        move.Handle(mocked (seeds move seed @ [ "net", mapOf net ]))

    let fault (kind: string) (how: (string * obj) list) : string * obj = "body", box (mapOf [ kind, mapOf how ])

    [ block.Case "offline: a cut in the store's answer is resumed to the whole file" (fun () ->
          use folder = new Folder()
          let handle = handle [ fault "cut" [ "after", 12345; "times", 2 ] ]
          handle.Save(folder.File "r.bin") |> ignore
          equal file (File.ReadAllBytes(folder.File "r.bin"))
          equal (has "digest") (propAt [ "digest"; "verified" ] (handle.Info())))

      if has "digest" then
          block.Case "offline: a corrupt byte fails the digest, and nothing is kept" (fun () ->
              use folder = new Folder()
              let handle = handle [ fault "corrupt" [ "at", 777 ] ]
              let save () = handle.Save(folder.File "r.bin", [ "keepPartial", true ])
              refused "binary_digest_mismatch" save |> ignore
              equal [] folder.Names)

      block.Case "offline: a stall shorter than the idle limit is waited through" (fun () ->
          use folder = new Folder()
          let slept = List<int>()
          let handle = handle [ "sleep", box slept.Add; fault "stall" [ "after", 100; "ms", 5 ] ]
          handle.Save(folder.File "r.bin") |> ignore
          equal file (File.ReadAllBytes(folder.File "r.bin"))
          equal [ 5 ] slept) ]

let private without (block: Block) (move: Move) : Test =
    block.Case "without the resume plugin a cut Save fails once, and a token is refused" (fun () ->
        use keeper = new Keeper(move, { plan with Cuts = [ 1000 ] })
        use folder = new Folder()
        let handle = keeper.Handle []
        let save (opts: (string * obj) list) () = handle.Save(folder.File "r.bin", opts)
        broken (save [ "keepPartial", true ]) |> ignore
        equal 1 keeper.Asked.Length
        equal [] folder.Names
        let token = props [ "binary$", "resume" ]
        contains "resume plugin" (refused "binary_feature_inactive" (save [ "resume", token ])).Message)

let private block =
    Block("resume", (if has "fs" then noRead else Some "this SDK was generated without the fs plugin"))

let resumes =
    block.Suite(fun () ->
        let move = reads.Head

        if has "resume" then
            cases block move @ offline block move
        else
            [ without block move ])
