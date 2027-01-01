// ProjectName SDK - file content that a caller hands the SDK, and the body that
// a request streams from it.

namespace ProjectNameSdk

open System
open System.Collections.Generic
open System.IO
open System.Text
open System.Text.Json.Serialization
open System.Threading
open Voxgig.Struct

/// Content held as it was given. A text is content, sent as its UTF-8: nothing
/// here reads a path.
[<AllowNullLiteral; Sealed; JsonConverter(typeof<ContentJson<BinarySource>>)>]
type BinarySource private (data: byte[], name: string, mediatype: string) =
    inherit BinarySourceBase("bytes", name, mediatype)

    static let chunk = 65536

    static let pluginOf (client: SdkClient) (plugin: string) (call: string) : IBinaryTransfers =
        let feature = client.Binary

        if isNull feature || not (feature.Has plugin) then
            raise (
                client
                    .GetRootCtx()
                    .MakeError(
                        "binary_feature_inactive",
                        $"BinarySource.{call}() needs the binary feature's {plugin} plugin, which this SDK does "
                        + "not have active."
                    )
            )

        feature

    member _.Data = data
    override _.Size = Some data.LongLength
    override _.Replayable = true
    override _.Open _ = Seq.singleton data

    override _.OpenAt(_, offset) =
        seq {
            for at in int offset .. chunk .. data.Length - 1 do
                data[at .. min (at + chunk) data.Length - 1]
        }

    static member Bytes(data: byte[], ?name: string, ?mediatype: string) : BinarySource =
        BinarySource(data, Option.toObj name, Option.toObj mediatype)

    static member Bytes(data: ReadOnlyMemory<byte>, ?name: string, ?mediatype: string) : BinarySource =
        BinarySource(data.ToArray(), Option.toObj name, Option.toObj mediatype)

    static member Bytes(data: string, ?name: string, ?mediatype: string) : BinarySource =
        BinarySource(Encoding.UTF8.GetBytes data, Option.toObj name, Option.toObj mediatype)

    /// Content read once, as it is sent: a readable System.IO.Stream, or a
    /// sequence of byte arrays or texts. It takes the binary feature's stream plugin.
    static member Stream
        (client: SdkClient, stream: obj, ?size: int64, ?name: string, ?mediatype: string)
        : BinarySourceBase =
        (pluginOf client "stream" "Stream")
            .Source(client.GetRootCtx(), "stream", stream, size, Option.toObj name, Option.toObj mediatype)

    /// A file named in code, which is the only path the SDK reads. It takes the
    /// binary feature's fs plugin.
    static member Path(client: SdkClient, path: string, ?name: string, ?mediatype: string) : BinarySourceBase =
        (pluginOf client "fs" "Path")
            .Source(client.GetRootCtx(), "path", path, None, Option.toObj name, Option.toObj mediatype)

/// A piece of a body: bytes as they stand, or a source to read.
type internal BodyPart =
    | Plain of byte[]
    | Read of BinarySourceBase

/// A stream that is only read.
[<AbstractClass>]
type internal ReadStream() =
    inherit Stream()
    override _.CanRead = true
    override _.CanSeek = false
    override _.CanWrite = false
    override _.Length = raise (NotSupportedException())

    override _.Position
        with get () = raise (NotSupportedException())
        and set _ = raise (NotSupportedException())

    override _.Flush() = ()
    override _.Seek(_, _) = raise (NotSupportedException())
    override _.SetLength _ = raise (NotSupportedException())
    override _.Write(_: byte[], _: int, _: int) : unit = raise (NotSupportedException())

/// A body that streams from its sources, read part by part for each attempt.
/// Only a source of the binary feature's plugins makes one.
[<AllowNullLiteral; Sealed; JsonConverter(typeof<ContentJson<BodyPlan>>)>]
type BodyPlan internal (parts: BodyPart list, mediatype: string) =
    let opened = List<Stream>()

    // The attempt whose reads count: one that lands after its request is over
    // changes nothing.
    let mutable attempt = 0

    let sources =
        parts
        |> List.choose (function
            | Read source -> Some source
            | Plain _ -> None)

    member internal _.Parts = parts
    member _.Type = mediatype

    /// What a source raised while the transport read it, which the transport
    /// reports as a failure of its own.
    member val Failure: exn = null with get, set

    member _.Size: int64 option =
        (Some 0L, parts)
        ||> List.fold (fun total part ->
            let size =
                match part with
                | Plain data -> Some data.LongLength
                | Read source -> source.Size

            Option.map2 (+) total size)

    member _.Replayable = sources |> List.forall _.Replayable
    member _.Spent = sources |> List.exists _.Spent

    /// Runs where the attempt is the current one.
    member internal _.Current(mine: int, run: unit -> unit) : unit =
        lock opened (fun () ->
            if mine = attempt then
                run ())

    member this.Open(ctx: Context) : Stream =
        lock opened (fun () ->
            let transfer = ctx.Transfer

            if not (isNull transfer) then
                transfer["attempt"] <- max 0L (toLong (held "attempt" transfer)) + 1L
                transfer["count"] <- 0L

            attempt <- attempt + 1
            let stream = new PlanStream(this, attempt, ctx, transfer)
            opened.Add stream
            stream)

    /// Lets go every reader the plan opened, then every source it holds.
    member _.Release() : unit =
        let readers =
            lock opened (fun () ->
                attempt <- attempt + 1
                let readers = List.ofSeq opened
                opened.Clear()
                readers)

        for reader in readers do
            try
                reader.Dispose()
            with _ ->
                ()

        for source in sources do
            try
                source.Release()
            with _ ->
                ()

    member this.Describe() : Props =
        mapOf
            [ "binary$", "stream"
              match this.Size with
              | Some size -> "size", size
              | None -> ()
              if not (isNull mediatype) then
                  "type", mediatype ]

    override this.ToString() = StructUtils.jsonify (this.Describe(), 0)

    interface IContent with
        member this.Describe() = this.Describe()

/// One attempt's body, at constant memory: each chunk is counted into the
/// transfer as the transport reads it.
and [<Sealed>] internal PlanStream(plan: BodyPlan, mine: int, ctx: Context, transfer: Props) =
    inherit ReadStream()

    let mutable parts = plan.Parts
    let mutable reader: IEnumerator<byte[]> = null
    let mutable chunk = Array.empty<byte>
    let mutable at = 0

    let counted (size: int64) : unit =
        let mutable report: (unit -> unit) option = None

        plan.Current(
            mine,
            fun () ->
                if not (isNull transfer) then
                    transfer["count"] <- max 0L (toLong (held "count" transfer)) + size

                    report <-
                        match held "due" transfer with
                        | :? (bool -> (unit -> unit) option) as due -> due false
                        | _ -> None
        )

        // The caller's function runs outside the lock: one that waits never
        // holds up the call.
        report |> Option.iter (fun run -> run ())

    let rec next () : byte[] option =
        // Held here, as the end of the request clears the field under a read
        // in progress.
        let current = reader

        if isNull current then
            match parts with
            | [] -> None
            | part :: rest ->
                parts <- rest

                match part with
                | Plain data when 0 < data.Length -> Some data
                | Plain _ -> next ()
                | Read source ->
                    reader <- source.Open(ctx).GetEnumerator()
                    next ()
        elif current.MoveNext() then
            if 0 < current.Current.Length then Some current.Current else next ()
        else
            current.Dispose()
            reader <- null
            next ()

    let rec fill () : bool =
        if at < chunk.Length then
            true
        else
            match next () with
            | None -> false
            | Some data ->
                chunk <- data
                at <- 0
                counted data.LongLength
                fill ()

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        try
            if 0 = count || not (fill ()) then
                0
            else
                let size = min count (chunk.Length - at)
                Array.Copy(chunk, at, buffer, offset, size)
                at <- at + size
                size
        with err ->
            plan.Current(mine, fun () -> plan.Failure <- err)
            reraise ()

    override _.Dispose(disposing: bool) =
        if disposing then
            let current = Interlocked.Exchange(&reader, null)

            if not (isNull current) then
                current.Dispose()

        base.Dispose disposing

/// An upload session's entity: Send moves a whole source, from the offset the
/// server holds, and Token is plain data that Resume takes in another process.
[<AllowNullLiteral>]
type IBinarySession =
    abstract Send: source: obj * ?opts: (string * obj) list * ?ctrl: (string * obj) list -> IEntity
    abstract Token: unit -> Props
    abstract Resume: token: obj -> IEntity

/// The reader of a download's Stream: what the server said of the file.
[<AllowNullLiteral>]
type IBinaryInfo =
    abstract Info: Props

/// An entity's binary slot, whatever the entity's class.
[<AllowNullLiteral>]
type IBinaryHandle =
    abstract Name: string
    abstract Bytes: ?opts: (string * obj) list * ?ctrl: (string * obj) list -> byte[]
    abstract Put: source: obj * ?opts: (string * obj) list * ?ctrl: (string * obj) list -> IEntity
    abstract Stream: ?opts: (string * obj) list * ?ctrl: (string * obj) list -> Stream
    abstract Open: ?opts: (string * obj) list * ?ctrl: (string * obj) list -> Stream
    abstract Pipe: sink: obj * ?opts: (string * obj) list * ?ctrl: (string * obj) list -> IEntity
    abstract Save: path: string * ?opts: (string * obj) list * ?ctrl: (string * obj) list -> IEntity
    abstract SaveInto: dir: string * ?opts: (string * obj) list * ?ctrl: (string * obj) list -> IEntity
    abstract Info: unit -> Props
    abstract Token: unit -> Props

/// An encoded request body, and the content type it must be sent with.
[<NoEquality; NoComparison>]
type internal BodyEncoded = { Type: string; Body: obj }

/// An encoder of the codec registry: of a form, or of a multipart body.
type internal BodyEncoder = Context -> obj -> Props -> BodyEncoded
