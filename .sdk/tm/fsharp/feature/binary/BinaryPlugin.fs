// ProjectName SDK feature: binary - what the feature and its plugins are to each
// other, and how they read an answer that carries a file.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.IO
open System.Text.RegularExpressions
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

/// Where a download is copied: committed whole, or aborted and removed.
type internal ISink =
    abstract Write: chunk: byte[] -> unit
    abstract Commit: unit -> unit
    abstract Abort: unit -> unit

/// A sink whose partial file can be kept for a later call.
type internal IPartSink =
    inherit ISink

    /// The partial's base name.
    abstract Part: string
    abstract Size: int64
    abstract Truncate: unit -> unit

    /// The partial's bytes so far.
    abstract Read: unit -> seq<byte[]>

    /// Closes the partial and leaves it in place.
    abstract Keep: unit -> unit

    /// The SHA-256 of what the partial holds, in base64.
    abstract Sha256: unit -> string

type internal IHasher =
    abstract Update: chunk: byte[] -> unit

    /// In base64, once.
    abstract Digest: unit -> string

type internal StatedDigest = { Algorithm: string; Value: string }

/// The strongest SHA-2 digest that a field offers. One whose value is no base64 is
/// refused, never read as none.
type internal OfferedDigest =
    | NoDigest
    | Malformed of algorithm: string
    | Offered of StatedDigest

/// What a body must add up to: its declared length, else a bound named by the option
/// that sets it, and the digest to verify.
type internal Expect =
    { Length: int64 option
      Cap: int64 option
      CapName: string
      Digest: StatedDigest option
      IsCoded: bool }

[<AutoOpen>]
module internal BinaryParts =
    let private digestForm =
        Regex(
            @"^:(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}==|[A-Za-z0-9+/]{3}=|[A-Za-z0-9+/]{4}):\z",
            RegexOptions.CultureInvariant
        )

    /// The last of a repeated algorithm counts.
    let offeredDigest (header: string) : OfferedDigest =
        let stated =
            [ for item in header.Split ',' do
                  match item.Split('=', 2) with
                  | [| name; value |] -> lower (name.Trim()), value.Trim()
                  | _ -> () ]

        let offered =
            [ "sha-512"; "sha-256" ]
            |> List.choose (fun name -> List.tryFindBack (fst >> (=) name) stated)

        match offered |> List.tryFind (fun (_, value) -> not (digestForm.IsMatch value)), offered with
        | Some(name, _), _ -> Malformed name
        | _, (name, value) :: _ ->
            Offered
                { Algorithm = name
                  Value = value.Substring(1, value.Length - 2) }
        | _ -> NoDigest

    let malformedDigest (ctx: Context) (algorithm: string) : ProjectNameError =
        ctx.MakeError("binary_digest_mismatch", $"The server's {algorithm} digest is not a base64 value.")

    /// A number that a transfer's record holds, and 0 where it holds none.
    let counted (name: string) (transfer: Props) : int64 = max 0L (toLong (held name transfer))

    /// Reports the transfer to the caller, where a report is due.
    let tick (transfer: Props) (isLast: bool) : unit =
        match held "due" transfer with
        | :? (bool -> (unit -> unit) option) as due -> due isLast |> Option.iter (fun report -> report ())
        | _ -> ()

    /// The caller's progress function, called at most once in 100 ms and for the last
    /// report. One that raises changes nothing of the transfer that it is told of.
    let reporter (ctrl: Props) : bool -> (unit -> Props) -> (unit -> unit) option =
        match held "progress" ctrl with
        | :? (Props -> unit) as progress ->
            let last = ref -100L

            fun isLast state ->
                let now = Environment.TickCount64

                if isLast || 100L <= now - last.Value then
                    last.Value <- now
                    let state = state ()

                    Some(fun () ->
                        try
                            progress state
                        with _ ->
                            ())
                else
                    None
        | _ -> fun _ _ -> None

    let inactive (ctx: Context) (what: string) (plugin: string) : ProjectNameError =
        ctx.MakeError(
            "binary_feature_inactive",
            $"{what} needs the binary feature's {plugin} plugin, which this SDK does not have active."
        )

    let denied (ctx: Context) (way: string) : ProjectNameError =
        let what = if "read" = way then "download" else "upload"

        ctx.MakeError(
            "binary_denied",
            $"This SDK's binary feature is set not to {what} bytes (option {way}: false)."
        )

    /// The feature's switch for the direction that bytes move, `read` or `write`.
    let allowed (ctx: Context) (settings: Props) (way: string) : unit =
        if isFalse (held way settings) then
            raise (denied ctx way)

    /// Another origin's URL as the client's own secret, masked for as long as it lives.
    let registerForms (ctx: Context) (url: Uri) : unit =
        capabilityForms ctx url |> List.iter (box >> ctx.Utility.CleanAdd ctx)

/// An answer that carries a file: its body chunk by chunk, let go once.
[<Sealed>]
type internal FileAnswer(ctx: Context, response: Response) =
    static let size = 65536
    let signal = ctx.Ctrl.Token
    let reading = new Reading(response.Stream, signal)
    let mutable released = 0

    /// An array of its own, as a read that was given up can still write to its buffer.
    let next () : byte[] =
        try
            reading.Run(fun read ->
                let buffer = Array.zeroCreate<byte> size
                let count = read buffer 0 size
                if count = size then buffer else Array.sub buffer 0 (max 0 count))
        with _ when signal.IsCancellationRequested ->
            raise (abortError ctx)

    member _.Response = response
    member _.Status = response.Status
    member _.Header(name: string) : string = Response.HeaderValue(response.Headers, name)
    member this.Etag = this.Header("etag").Trim()

    member _.Release() : unit =
        if 0 = Interlocked.Exchange(&released, 1) then
            if isNull response.Stream then
                release response
            else
                (reading :> IDisposable).Dispose()

    /// Lets the answer go where this fails.
    member this.Guard(work: unit -> 'T) : 'T =
        try
            work ()
        with _ ->
            this.Release()
            reraise ()

    member this.Chunks: seq<byte[]> =
        seq {
            try
                if isNull response.Stream then
                    bodyBytes response.Body
                else
                    let mutable chunk = next ()

                    while 0 < chunk.Length do
                        chunk
                        chunk <- next ()
            finally
                this.Release()
        }

[<NoEquality; NoComparison>]
type internal StreamPlugin =
    { Source: Context -> obj -> int64 option -> string -> string -> BinarySourceBase
      Sink: Context -> obj -> ISink
      Readable: IEnumerator<byte[]> -> Props -> BinaryDownload }

[<NoEquality; NoComparison>]
type internal FsPlugin =
    { Source: Context -> string -> string -> string -> BinarySourceBase

      /// The file that a path names, by its directory's own path, and whether another
      /// there may be replaced.
      Target: Context -> string -> bool -> string
      Folder: Context -> string -> string
      Inside: Context -> string -> string -> string

      /// The partial that a resume token names, opened and checked before any request.
      ResumePart: Context -> string -> Props -> IDisposable

      /// A new partial beside the file, or the one that ResumePart opened.
      Sink: Context -> string -> bool -> IDisposable option -> ISink

      /// Whether this platform reports a file's type and identity, and an open file's
      /// link count and owner.
      HasIdentity: unit -> bool
      HasLinks: unit -> bool }

/// What the loop of a download that is resumed needs of the feature, for one call.
[<NoEquality; NoComparison>]
type internal ResumeEnv =
    { Options: Props
      Hasher: (string -> IHasher) option
      Expect: FileAnswer -> Expect
      KeepToken: Props -> unit
      DropToken: string -> unit }

[<NoEquality; NoComparison>]
type internal ResumePlugin =
    { /// A token that the caller kept, checked against the call that would use it.
      Check: BinaryCall -> obj -> Props
      Receive: ResumeEnv -> Context -> FileAnswer -> Props -> Expect -> IPartSink -> unit }

/// An upload session's wire dialect, over an answer's headers by lowercase name.
[<NoEquality; NoComparison>]
type internal SessionDialect =
    { Plugin: string
      Dialect: string
      OffsetHeaders: (string * string) list

      /// Of an append at this offset, of this length, and the last one or not.
      AppendHeaders: int64 -> int64 -> bool -> (string * string) list
      Offset: Props -> HeaderNumber
      Size: Props -> HeaderNumber

      /// The most bytes that an append may carry.
      Limit: Props -> int64 option

      /// What an answer says of the upload being complete, where the dialect says it
      /// at all.
      Complete: (Props -> bool option) option }

/// A plugin, as the generated config lists it.
[<NoEquality; NoComparison>]
type internal BinaryPlugin =
    | Streams of StreamPlugin
    | Files of FsPlugin
    | Digests of (string -> IHasher)
    | Resumes of ResumePlugin
    | Sessions of SessionDialect
