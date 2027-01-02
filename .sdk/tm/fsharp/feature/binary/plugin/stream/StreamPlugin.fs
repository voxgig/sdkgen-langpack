// ProjectName SDK feature: binary, plugin stream - stream sources, the sinks of
// Pipe(), and the reader that Stream() gives.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.IO
open System.Runtime.ExceptionServices
open System.Text
open System.Text.Json.Serialization
open ProjectNameSdk
open ProjectNameSdk.Util

/// Content read as it is sent, once: a readable Stream, or a sequence of byte arrays
/// or texts. It is never held in memory so that it can be sent again.
[<Sealed; JsonConverter(typeof<ContentJson<StreamSource>>)>]
type internal StreamSource(ctx: Context, content: obj, size: int64 option, name: string, mediatype: string) =
    inherit BinarySourceBase("stream", name, mediatype)

    static let chunkSize = 65536

    let chunks: seq<byte[]> =
        match content with
        | :? Stream as stream when stream.CanRead ->
            seq {
                let buffer = Array.zeroCreate<byte> chunkSize
                let mutable count = stream.Read(buffer, 0, chunkSize)

                while 0 < count do
                    Array.sub buffer 0 count
                    count <- stream.Read(buffer, 0, chunkSize)
            }
        | :? seq<byte[]> as chunks -> chunks
        | :? seq<string> as texts -> texts |> Seq.map Encoding.UTF8.GetBytes
        | _ ->
            raise (
                ctx.MakeError(
                    "binary_source_refused",
                    "BinarySource.Stream() takes a readable Stream or a sequence of byte arrays or texts."
                )
            )

    do
        match size with
        | Some size when size < 0L ->
            raise (
                ctx.MakeError(
                    "binary_source_refused",
                    "The size given to BinarySource.Stream() is not a whole number of bytes."
                )
            )
        | _ -> ()

    let mutable isSpent = false
    let mutable isEnded = false

    let advance (ctx: Context) (chunks: IEnumerator<byte[]>) : bool =
        try
            chunks.MoveNext()
        with
        | :? ProjectNameError -> reraise ()
        | err ->
            let failed =
                ctx.MakeError(
                    "binary_source_refused",
                    $"The stream source failed while it was sent ({errorName err})."
                )

            failed.Cause <- err
            raise failed

    override _.Size = size
    override _.Replayable = false
    override _.Spent = isSpent

    override _.Open ctx =
        if isSpent then
            raise (
                ctx.MakeError(
                    "binary_source_spent",
                    "A stream source is read once, and this one has been: build a new one to send it again."
                )
            )

        isSpent <- true

        let refuse (what: string) (declared: int64) =
            raise (
                ctx.MakeError(
                    "binary_source_refused",
                    $"A stream source gave {what} the {declared} bytes it declared."
                )
            )

        seq {
            let mutable count = 0L
            let mutable last: byte[] = null
            use chunks = chunks.GetEnumerator()

            while advance ctx chunks do
                let chunk = chunks.Current
                count <- count + chunk.LongLength

                match size with
                | Some size when size < count -> refuse "more than" size
                | Some size when size = count ->
                    // A request is whole with the bytes declared, so the last go once the
                    // source has ended. It may fill the same array again.
                    if isNull last || 0 = last.Length then
                        last <- Array.copy chunk
                | _ -> chunk

            if not (isNull last) then
                last

            isEnded <- true

            match size with
            | Some size when size <> count -> refuse $"{count} of" size
            | _ -> ()
        }

    /// The caller's stream, left part read or unread, is closed.
    override _.Release() =
        match content with
        | :? Stream as stream when not isEnded ->
            isEnded <- true
            stream.Dispose()
        | _ -> ()

/// A download as it arrives, one chunk in memory. Its last read verifies the length
/// and the digest, and it does not resume. Disposing it cancels the body.
[<Sealed>]
type internal DownloadStream(chunks: IEnumerator<byte[]>, transfer: Props) =
    inherit BinaryDownload()

    let mutable chunk = Array.empty<byte>
    let mutable at = 0
    let mutable isDone = false
    let mutable failure: exn = null

    let rec fill () : bool =
        if at < chunk.Length then
            true
        elif isDone then
            // A body that broke is never read as one that ended.
            if not (isNull failure) then
                ExceptionDispatchInfo.Throw failure

            false
        else
            let isMore =
                try
                    chunks.MoveNext()
                with err ->
                    isDone <- true
                    failure <- err
                    reraise ()

            if isMore then
                chunk <- chunks.Current
                at <- 0
            else
                isDone <- true
                tick transfer true

            fill ()

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        if 0 = count || not (fill ()) then
            0
        else
            let size = min count (chunk.Length - at)
            Array.Copy(chunk, at, buffer, offset, size)
            at <- at + size
            size

    override _.Dispose(disposing: bool) =
        if disposing then
            isDone <- true
            chunks.Dispose()

            match held "release" transfer with
            | :? (unit -> unit) as release -> release ()
            | _ -> ()

        base.Dispose disposing

    override _.Info = asProps (held "info" transfer)

[<RequireQualifiedAccess>]
module internal BinaryStream =
    let private into (write: byte[] -> unit) (commit: unit -> unit) : ISink =
        { new ISink with
            member _.Write chunk = write chunk
            member _.Commit() = commit ()
            member _.Abort() = () }

    /// Where Pipe() writes: a stream is flushed at the end, and left open.
    let private sink (ctx: Context) (target: obj) : ISink =
        match target with
        | :? Stream as stream when stream.CanWrite ->
            into (fun chunk -> stream.Write(chunk, 0, chunk.Length)) stream.Flush
        | :? (byte[] -> unit) as each -> into each ignore
        | :? Action<byte[]> as each -> into each.Invoke ignore
        | _ ->
            raise (
                ctx.MakeError(
                    "binary_sink_required",
                    "Pipe() takes a writable Stream or a function of each chunk (byte[] -> unit)."
                )
            )

    let plugin =
        Streams
            { Source = fun ctx content size name mediatype -> StreamSource(ctx, content, size, name, mediatype)
              Sink = sink
              Readable = fun chunks transfer -> new DownloadStream(chunks, transfer) }
