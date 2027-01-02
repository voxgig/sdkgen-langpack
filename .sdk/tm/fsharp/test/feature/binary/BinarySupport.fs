// ProjectName SDK test: what the suites of the binary feature share.

module ProjectNameSdk.Test.BinarySupport

open System
open System.Collections.Generic
open System.IO
open System.IO.Compression
open System.Security.Cryptography
open System.Text.RegularExpressions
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
        [ for _, fetchdef in this.Calls -> Feature.FeatureOptions.fheaderGet (held "headers" fetchdef) name |> Option.toObj ]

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

/// Fewer bytes than the answer declares, as a stream that only ends.
let short (size: int) (headers: (string * obj) list) : string -> Props -> obj =
    fun _ _ ->
        let given = mapOf (("content-length", box (string (size + 1))) :: headers)

        mapOf
            [ "status", 200
              "statusText", "OK"
              "headers", given
              "stream", new MemoryStream(Array.zeroCreate<byte> size) ]
