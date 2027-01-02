// ProjectName SDK test: the binary feature's fs plugin on a disk that fails.

module ProjectNameSdk.Test.BinaryDiskTest

open System.IO
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Feature
open ProjectNameSdk.Test.Slots
open ProjectNameSdk.Test.BinarySupport

let private block = Block("disk", noRead)
let private noSpace () : exn = IOException "No space left on device"
let private noDevice () : exn = IOException "Input/output error"

/// Runs this, and puts the disk's calls back as they were.
let private restoring (work: unit -> 'T) : 'T =
    let calls = Disk.calls

    try
        work ()
    finally
        Disk.calls <- calls

/// Runs this on a disk whose calls are changed so.
let private failing' (fault: DiskCalls -> DiskCalls) (work: unit -> 'T) : 'T =
    restoring (fun () ->
        Disk.calls <- fault Disk.calls
        work ())

/// The first write passes, the second writes half of what it is given before it fails,
/// and every one after fails.
let private full' (calls: DiskCalls) : DiskCalls =
    let count = ref 0

    { calls with
        Write =
            fun file data at ->
                count.Value <- count.Value + 1

                if count.Value <= 2 then
                    calls.Write file (Array.truncate (data.Length / count.Value) data) at

                if 1 < count.Value then
                    raise (noSpace ()) }

let private stuck (cuts: int ref) (calls: DiskCalls) : DiskCalls =
    { calls with
        Cut =
            fun _ _ ->
                cuts.Value <- cuts.Value + 1
                raise (noDevice ()) }

let private counting (syncs: int ref) (calls: DiskCalls) : DiskCalls =
    { calls with
        Sync =
            fun file ->
                syncs.Value <- syncs.Value + 1
                calls.Sync file }

let private unsynced (calls: DiskCalls) : DiskCalls =
    { calls with Sync = fun _ -> raise (noDevice ()) }

let private resuming (move: Move) : Test list =
    let case (title: string) (body: Folder -> unit) =
        block.Case $"{move.Label}: {title}" (fun () ->
            use folder = new Folder()
            body folder)

    // The whole file, a quarter at a time.
    let quarters () : obj = opening move [] (new Tape(pieces (List.ofArray (Array.splitInto 4 full))))
    let rest (first: int) : obj = continuing move first [] full[first..]
    let keeps: (string * obj) list = [ "keepPartial", true ]

    [ case "a write that fails partway through a chunk keeps the partial that its token resumes" (fun folder ->
          let path = folder.File "w.bin"
          let served = Served(move, (fun _ _ _ -> quarters ()))
          let save () = (served.On []).Save(path, keeps)
          let syncs = ref 0
          let err = failing' (full' >> counting syncs) (fun () -> refused "binary_path_refused" save)
          check "the error has no cause" (err.Cause :? IOException)
          equal (1, 1) (served.Count, syncs.Value)
          let offset = toInt (held "offset" err.Resume)
          check "the error holds no token" (0 < offset)
          let part = textOf (held "part" err.Resume)
          equal full[.. offset - 1] (File.ReadAllBytes(folder.File part))
          let served = Served(move, (fun _ _ _ -> rest offset))
          (served.On []).Save(path, [ "resume", err.Resume ]) |> ignore
          equal full (File.ReadAllBytes path)
          equal [ "w.bin" ] folder.Names)

      case "a partial that cannot be cut back is not kept" (fun folder ->
          let handle = Served(move, (fun _ _ _ -> quarters ())).On []
          let save () = handle.Save(folder.File "w.bin", keeps)
          let cuts = ref 0
          let err = failing' (full' >> stuck cuts) (fun () -> refused "binary_path_refused" save)
          equal [ null; null ] [ err.Resume; handle.Token() ]
          equal [] folder.Names
          equal 1 cuts.Value)

      case "a restart that cannot cut the partial back lets its answer go, and keeps nothing" (fun folder ->
          let again = new Tape(pieces [ full ])

          let reply (count: int) (_: string) (_: Props) : obj =
              if 1 = count then
                  opening move [] (new Tape(breaking full[..4999]))
              else
                  opening move [ "etag", "\"k2\"" ] again

          let served = Served(move, reply)
          let handle = served.On []
          let save () = handle.Save(folder.File "g.bin", keeps)
          let err = failing' (stuck (ref 0)) (fun () -> broken save)
          contains "Input/output error" err.Message
          equal (2, 1) (served.Count, again.Released)
          equal null (handle.Token())
          equal [] folder.Names)

      if has "digest" then
          block.Case $"{move.Label}: a partial that cannot be read again lets the answer go" (fun () ->
              use kept = new Kept(move)
              let tape = new Tape(pieces [ full[5000..] ])

              let reply () : obj =
                  Disk.calls <- { Disk.calls with Read = fun _ _ _ -> raise (noDevice ()) }
                  continuing move 5000 [ "repr-digest", sha "sha-256" full ] tape

              let _, _, resume = kept.Resume [] reply
              let err = restoring (fun () -> broken resume)
              contains "Input/output error" err.Message
              equal 1 tape.Released) ]

let disk =
    block.Suite(fun () ->
        [ for move in List.truncate 1 reads do
              block.Case $"{move.Label}: a Save whose last sync fails places nothing" (fun () ->
                  use folder = new Folder()
                  let handle = Served(move, (fun _ _ _ -> opening move [] full)).On []
                  let save () = handle.Save(folder.File "c.bin")
                  failing' unsynced (fun () -> refused "binary_path_refused" save) |> ignore
                  equal [] folder.Names

                  if has "resume" then
                      use kept = new Kept(move)
                      let _, _, resume = kept.Resume [] (fun () -> continuing move 5000 [] full[5000..])
                      failing' unsynced (fun () -> refused "binary_path_refused" resume) |> ignore
                      equal [] kept.Folder.Names)

              if has "resume" then
                  yield! resuming move

          // Two numbers that are one as doubles, as NTFS gives its files.
          block.Case "two files are told apart by the whole of their numbers" (fun () ->
              let one: FileStatus =
                  { Kind = FileKind.Regular
                    Size = 1L
                    Device = 1L
                    Inode = (4096L <<< 48) + 0x1234L }

              equal true (FileStat.isSame one one)
              equal false (FileStat.isSame one { one with Inode = one.Inode + 1L })) ])
