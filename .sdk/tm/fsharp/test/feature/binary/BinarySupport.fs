// ProjectName SDK test: what the suites of the binary feature share.

module ProjectNameSdk.Test.BinarySupport

open System
open System.Collections.Generic
open System.IO
open System.IO.Compression
open System.Security.Cryptography
open System.Text.Json
open System.Text.RegularExpressions
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots

/// The options of a client whose binary feature is on with settings of its own, and
/// which holds no credential. The servers of these suites find a file by its route, to
/// which a project may add a prefix.
let settings (at: string) (own: (string * obj) list) (more: (string * obj) list) : (string * obj) list =
    let more = mapOf more
    let binary = mapOf [ "binary", over (mapOf [ "active", true ]) (mapOf own) ]

    let given =
        mapOf [ "base", at; "auth", off; "path", mapOf [ "prefix", ""; "suffix", "" ] ]

    let features = over binary (asProps (held "feature" more) |> orElse Props)
    pairs (over (over given more) (mapOf [ "feature", features ]))

let moving (at: string) (own: (string * obj) list) (more: (string * obj) list) : ProjectNameSDK =
    client (settings at own more)

/// A transport of a case's own, which keeps each request. Its answer is made of how many
/// there were, the URL and the fetch definition.
type Script(reply: int -> string -> Props -> obj) =
    let calls = List<string * Props>()

    let fetch (url: string) (fetchdef: Props) : obj =
        let count =
            lock calls (fun () ->
                calls.Add(url, fetchdef)
                calls.Count)

        reply count url fetchdef

    member _.Calls: (string * Props) list = lock calls (fun () -> List.ofSeq calls)

    member _.Client (own: (string * obj) list) (more: (string * obj) list) : ProjectNameSDK =
        moving "http://api.test" own (transport fetch :: more)

    /// What each request had for this header, or null.
    member this.Header(name: string) : obj list =
        [ for _, fetchdef in this.Calls ->
              Feature.FeatureOptions.fheaderGet (held "headers" fetchdef) name |> Option.toObj ]

/// What a client is given besides where one body serves one attempt: a project may start
/// retry for every client.
let single: (string * obj) list = [ "feature", mapOf [ "retry", off ] ]

/// An answer whose body is bytes, a stream, or nothing.
let carrying (status: int) (headers: (string * obj) list) (body: obj) : Props =
    let stream: Stream =
        match body with
        | :? (byte[]) as data -> new MemoryStream(data, false)
        | _ -> body :?> Stream

    mapOf
        [ "status", status
          "statusText", (if status < 400 then "OK" else "ERR")
          "headers", mapOf headers
          "stream", stream ]

/// A client in test mode, of the mock's own options, whose binary feature is on.
let mocked (given: (string * obj) list) : ProjectNameSDK =
    ProjectNameSDK.TestSDK(given, pairs (atPath (mapOf [ "feature", mapOf [ "binary", mapOf [ "active", true ] ] ])))

/// The mock's options where a slot holds this seed.
let seeds (move: Move) (seed: obj) : (string * obj) list =
    let slot = if "" = move.Slot then RawBody else move.Slot
    let record (held: Props) = mapOf [ move.Entity, mapOf [ "p1", held ] ]
    [ "entity", record (matchOf move.Point); "binary", record (mapOf [ slot, seed ]) ]

let seeding (move: Move) (seed: obj) : ProjectNameSDK = mocked (seeds move seed)

/// The plugins that this SDK was generated with.
let private plugins =
    lazy
        (let held = (moving "http://api.test" [] []).Binary

         [ "stream"; "fs"; "digest"; "resume"; "session-tus"; "session-rufh" ]
         |> List.filter held.Has)

let has (plugin: string) : bool = List.contains plugin plugins.Value

/// A block of cases, which says at its end how many ran, or why none could.
type Block(name: string, lack: string option) =
    let at = "binary: " + (if "" = name then "" else name + " ")
    let mutable ran = 0
    let mutable failed = 0

    member _.Case (title: string) (body: unit -> unit) : Test =
        test title (fun () ->
            ran <- ran + 1
            failed <- failed + 1
            body ()
            failed <- failed - 1)

    member this.Suite(cases: (unit -> Test list)) : Suite =
        suite
            (if "" = name then "binary" else "binary: " + name)
            [ if lack.IsNone then
                  yield! cases ()

              test "what ran" (fun () ->
                  lack |> Option.iter (fun why -> printfn $"{at}skipped, {why}")
                  printfn $"{at}ran {ran} case(s), {failed} failed") ]

/// Why a block of reads has nothing to drive, if so.
let noRead = if reads.IsEmpty then Some "this SDK declares no binary slot to read" else None

/// What a call raised, where any of the SDK's own errors will do.
let broken (call: unit -> 'T) : ProjectNameError =
    match raised call with
    | :? ProjectNameError as err -> err
    | err -> raise err

/// A token as a program may keep it.
let keptForms: (string * (Props -> obj)) list =
    [ "as it is", box
      "read back from JSON", (fun token -> box (readJson (JsonSerializer.Serialize token)))
      "read back by .NET", (fun token -> box (JsonSerializer.SerializeToElement token)) ]

/// A body given piece by piece, the first by 1 and its end by an empty one. It counts
/// the pieces taken and the times it was let go.
type Tape(piece: int -> byte[]) =
    inherit ReadStream()
    let mutable held: byte[] = [||]
    let mutable taken = 0
    let mutable released = 0
    member _.Taken = Volatile.Read &taken
    member _.Released = Volatile.Read &released

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        if 0 = held.Length then
            taken <- taken + 1
            held <- piece taken

        let size = min held.Length count
        Array.blit held 0 buffer offset size
        held <- held[size..]
        size

    override _.Dispose(disposing: bool) =
        if disposing then
            Interlocked.Increment &released |> ignore

        base.Dispose disposing

let pieces (parts: byte[] list) (at: int) : byte[] = if at <= parts.Length then parts[at - 1] else [||]
let blank (count: int) (size: int) : int -> byte[] = pieces (List.replicate count (Array.zeroCreate size))

/// These bytes, and then a connection that broke.
let breaking (part: byte[]) (at: int) : byte[] = if 1 = at then part else raise (IOException "cut at /local/x")

let sha (algorithm: string) (data: byte[]) : string =
    let hash = if "sha-512" = algorithm then SHA512.HashData data else SHA256.HashData data
    $"{algorithm}=:{Convert.ToBase64String hash}:"

/// A folder of a case's own, removed with all that it holds.
type Folder() =
    let path = (Directory.CreateTempSubdirectory "binary-test-").FullName
    member _.Path = path
    member _.File(name: string) : string = Path.Combine(path, name)

    member _.Names: string list =
        List.sort [ for entry in Directory.GetFileSystemEntries path -> Path.GetFileName entry ]

    member this.With(name: string, data: byte[]) : string =
        File.WriteAllBytes(this.File name, data)
        this.File name

    interface IDisposable with
        member _.Dispose() =
            try
                Directory.Delete(path, true)
            with :? IOException ->
                ()

/// How many times this process holds a file open, where the system tells.
let holders (path: string) : int =
    let fds = "/proc/self/fd"

    if not (Directory.Exists fds) then
        0
    else
        Directory.GetFiles fds
        |> Array.filter (fun fd ->
            try
                path = FileInfo(fd).LinkTarget
            with :? IOException ->
                false)
        |> Array.length

/// What a control's progress function was told, in order.
let told (seen: List<Props>) : string * obj = "progress", box (fun (state: Props) -> seen.Add state)

/// All that an error shows of what went wrong.
let quoted (err: ProjectNameError) : string = err.ToString() + Voxgig.Struct.StructUtils.jsonify (err.ToRecord())

let gzipped (data: byte[]) : byte[] =
    use held = new MemoryStream()

    (use zip = new GZipStream(held, CompressionLevel.Fastest, true)
     zip.Write(data, 0, data.Length))

    held.ToArray()

/// A Content-Disposition with this file name, whatever it holds.
let named (name: string) : string =
    if name |> Seq.forall (fun letter -> ' ' <= letter && letter <= '~') then
        "attachment; filename=\"" + Regex.Replace(name, @"[""\\]", @"\$&") + "\""
    else
        "attachment; filename*=UTF-8''" + Uri.EscapeDataString name

/// The bytes that a request asks for, where it asks for a part of a file this long.
let rangeOf (size: int) (header: string) : (int * int) option =
    let found = Regex.Match(textOr "" header, @"^bytes=(\d*)-(\d*)$")

    if not found.Success then
        None
    elif "" = found.Groups[1].Value then
        Some(size - int found.Groups[2].Value, size - 1)
    elif "" = found.Groups[2].Value then
        Some(int found.Groups[1].Value, size - 1)
    else
        Some(int found.Groups[1].Value, min (int found.Groups[2].Value) (size - 1))

/// Holds the connection open until the client goes.
let hang (stream: Stream) : unit =
    stream.ReadTimeout <- 10000
    stream.ReadByte() |> ignore

/// How a server's answer to a download is at fault.
type Fault =
    | Sound
    | NoRange
    | OtherRange
    | OtherType
    | Corrupt
    | NoDigest
    | Sha512
    | Gzip
    | Stall
    | Unsized

/// A server that keeps one file, honours ranges and validators, states the file's
/// digest and its name, and misbehaves where a case asks it to.
type Depot(move: Move) =
    static let size = 70000
    static let file = Array.init size (fun at -> byte (at * 7 + 3))
    let mutable fault = Sound
    let mutable name = "take.bin"

    let read (asked: Asked) : Answer =
        let headers =
            [ "Content-Type", (if OtherType = fault then "text/html" else move.Media)
              "ETag", "\"v1\""
              "Accept-Ranges", "bytes"
              "Content-Disposition", named name
              match fault with
              | NoDigest -> ()
              | Sha512 -> "Content-Digest", sha "sha-512" file
              | Corrupt -> "Repr-Digest", sha "sha-256" [| 120uy |]
              | _ -> "Repr-Digest", sha "sha-256" file ]

        match rangeOf size (asked.Header "range"), fault with
        | Some(first, last), fault when NoRange <> fault ->
            let first, last = if OtherRange = fault then first + 1, last + 1 else first, last
            bytes 206 (headers @ [ "Content-Range", $"bytes {first}-{last}/{size}" ]) file[first..last]
        | _, Gzip -> bytes 200 (headers @ [ "Content-Encoding", "gzip" ]) (gzipped file)
        | _, Unsized ->
            fun stream ->
                send stream (head 200 headers)
                stream.Write file
        | _, Stall ->
            fun stream ->
                send stream (head 200 (headers @ [ "Content-Length", string size ]))
                stream.Write(file, 0, 1000)
                stream.Flush()
                hang stream
        | _ -> bytes 200 headers file

    let write (asked: Asked) : Answer =
        let match' = asked.Header "if-match"

        if (not (isNull match') && "\"v1\"" <> match') || "*" = asked.Header "if-none-match" then
            json 412 "{\"error\":\"precondition\"}"
        else
            bytes 200 [ "Content-Type", "application/json"; "ETag", "\"v2\"" ] (latin.GetBytes "{\"id\":\"p1\"}")

    let origin = new Origin(fun asked -> if move.IsRead then read asked else write asked)
    member _.File = file
    member _.Base = origin.Base
    member _.Asked = origin.Asked

    member _.Fails(next: Fault) : unit = fault <- next
    member _.Names(next: string) : unit = name <- next

    /// A client of this server, by the feature's own settings, and the slot on it.
    member _.Client (own: (string * obj) list) (more: (string * obj) list) : ProjectNameSDK =
        moving origin.Base own more

    member this.On (own: (string * obj) list) (more: (string * obj) list) : ProjectNameEntityBase * IBinaryHandle =
        move.On(this.Client own more)

    member this.Handle(own: (string * obj) list) : IBinaryHandle = snd (this.On own [])

    interface IDisposable with
        member _.Dispose() = (origin :> IDisposable).Dispose()

/// A scripted server of one slot.
type Served(move: Move, reply: int -> string -> Props -> obj) =
    let script = Script reply

    member _.Calls = script.Calls
    member _.Count = script.Calls.Length
    member _.Header(name: string) = script.Header name
    member _.Client (own: (string * obj) list) (more: (string * obj) list) = script.Client own (single @ more)
    member this.On(own: (string * obj) list) : IBinaryHandle = move.Handle(this.Client own [])

    /// Every request answered alike.
    new(move: Move, status: int, headers: (string * obj) list, body: obj) =
        Served(move, (fun _ _ _ -> carrying status (("content-type", box move.Media) :: headers) body))

/// A file that takes some answers to arrive.
let full: byte[] = Array.init 20000 (fun at -> byte (at * 11 + 17))

/// The whole of it under a strong validator, each header as the case says.
let opening (move: Move) (given: (string * obj) list) (body: obj) : obj =
    let headers =
        mapOf [ "content-type", move.Media; "etag", "\"k1\""; "content-length", string full.Length ]

    carrying 200 (pairs (over headers (mapOf given))) body

/// The rest of it from this byte on, each header as the case says, and left out as null.
let continuing (move: Move) (first: int) (given: (string * obj) list) (body: obj) : obj =
    let headers =
        mapOf
            [ "content-type", move.Media
              "etag", "\"k1\""
              "content-range", $"bytes {first}-{full.Length - 1}/{full.Length}"
              "content-length", string (full.Length - first) ]

    let headers = pairs (over headers (mapOf given)) |> List.filter (snd >> isNull >> not)
    carrying 206 headers body

/// A Save that broke at 5,000 bytes and kept its partial file.
type Kept(move: Move) =
    let folder = new Folder()
    let path = folder.File "k.bin"

    let handle =
        Served(move, (fun _ _ _ -> opening move [] (new Tape(breaking full[..4999])))).On [ "attempts", 1 ]

    let err =
        refused "binary_truncated" (fun () -> handle.Save(path, [ "keepPartial", true ]))

    let token = handle.Token()

    member _.Folder = folder
    member _.Path = path
    member _.Error = err
    member _.Token = token
    member _.Part = folder.File(textOf (held "part" token))
    member this.Bytes = File.ReadAllBytes this.Part

    /// A Save that goes on from the token, on a server that answers so.
    member _.Resume (own: (string * obj) list) (reply: unit -> obj) : Served * IBinaryHandle * (unit -> IEntity) =
        let served = Served(move, (fun _ _ _ -> reply ()))
        let handle = served.On own
        served, handle, (fun () -> handle.Save(path, [ "resume", token ]))

    interface IDisposable with
        member _.Dispose() = (folder :> IDisposable).Dispose()

/// An argument that an endpoint takes outside its path, with a value of its own.
type Arg =
    { Kind: string
      Name: string
      Wire: string
      IsNeeded: bool
      Value: obj }

    member this.Changed: Arg =
        let value: obj =
            match this.Value with
            | :? int as number -> box (number + 100)
            | :? string as text -> $"{text}x"
            | value -> value

        { this with Value = value }

let private routed = [ "query"; "header"; "cookie" ]
let declared (kind: string) (point: Props) : Props list = mapsIn (propAt [ "args"; kind ] point)
let allOf (point: Props) : Props list = "params" :: routed |> List.collect (fun kind -> declared kind point)
let nameOf (arg: Props) : string = textOf (held "name" arg)

/// The nth argument's value, where its type is a plain one.
let plainValue (arg: Props) (at: int) : obj =
    match Regex.Replace(textOf (held "type" arg), "[^A-Z]", "") with
    | "STRING"
    | "ANY" -> $"a{at}"
    | "INTEGER"
    | "NUMBER" -> box (10 + at)
    | "BOOLEAN" -> true
    | _ -> null

/// Those that hold one plain value, each by a name that no other has.
let argsOf (point: Props) : Arg list =
    let names = allOf point |> List.map nameOf

    [ for kind in routed do
          for arg in declared kind point do
              kind, arg ]
    |> List.fold
        (fun args (kind, arg) ->
            let name = nameOf arg
            let value = plainValue arg args.Length
            let isSet = isTransferHeader arg || List.contains (lower (wireOf arg)) setHeaders

            if isNull value || ("header" = kind && isSet) || 1 <> (names |> List.filter ((=) name)).Length then
                args
            else
                args
                @ [ { Kind = kind
                      Name = name
                      Wire = wireOf arg
                      IsNeeded = List.contains name (chosenBy point)
                      Value = value } ])
        []

let private cased (kind: string) (name: string) : string = if "header" = kind then lower name else name

/// What a request carries of these arguments, each under any name of its own.
let carried (args: Arg list) (url: string) (headers: Props) : string list =
    let pairsOf (kind: string) (between: char) (text: string) =
        [ for pair in text.Split between do
              let at = pair.IndexOf '='

              if 0 < at then
                  let name = Uri.UnescapeDataString(pair.Substring(0, at).Trim())
                  kind, name, Uri.UnescapeDataString(pair.Substring(at + 1)) ]

    let isAsked (kind: string) (name: string) =
        not ("header" = kind && List.contains name setHeaders)
        && args
           |> List.exists (fun arg -> kind = arg.Kind && (name = cased kind arg.Name || name = cased kind arg.Wire))

    List.sort
        [ for kind, name, value in
              [ yield! pairsOf "query" '&' (url.Substring(url.IndexOf '?' + 1))

                for kv in headers do
                    "header", lower kv.Key, textOf kv.Value

                    if "cookie" = lower kv.Key then
                        yield! pairsOf "cookie" ';' (textOf kv.Value) ] do
              if isAsked kind name then
                  $"{kind} {name}={value}" ]

let expected (args: Arg list) : string list =
    List.sort [ for arg in args -> $"{arg.Kind} {cased arg.Kind arg.Wire}={wireText arg.Value}" ]

/// Each operation whose multipart body has a file part, and that part's field.
let multiparts: (string * string * Props * string) list =
    [ for name in names do
          for op in writes do
              for point in pointsOf name op |> List.filter (isReached name op) do
                  if "multipart" = kindIn "body" point then
                      let files = mapsIn (propAt [ "body"; "fields" ] point) |> List.filter (held "binary" >> isTrue)

                      match files with
                      | field :: _ -> name, op, point, textOf (held "name" field)
                      | [] -> () ]

/// Why a block of every kind of transfer has nothing to drive, if so.
let noMove =
    if moves.IsEmpty && multiparts.IsEmpty then
        Some "this SDK declares no binary slot"
    else
        None

/// Fewer bytes than the answer declares, as a stream that only ends.
let short (size: int) (headers: (string * obj) list) : string -> Props -> obj =
    fun _ _ ->
        let given = mapOf (("content-length", box (string (size + 1))) :: headers)

        mapOf
            [ "status", 200
              "statusText", "OK"
              "headers", given
              "stream", new MemoryStream(Array.zeroCreate<byte> size) ]
