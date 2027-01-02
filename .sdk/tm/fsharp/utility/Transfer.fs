// ProjectName SDK utility: transfer - what a file transfer is held to on the
// wire: the rule for a redirect's hop, connect and idle limits in place of a
// deadline, a retry that never replays a spent stream, and the bytes it moved.

[<AutoOpen>]
module ProjectNameSdk.Util.Transfer

open System
open System.Collections
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Runtime.CompilerServices
open System.Text
open System.Text.RegularExpressions
open System.Threading
open System.Threading.Tasks
open Voxgig.Struct
open ProjectNameSdk

// ---- whole numbers

/// The largest whole number that every target holds exactly: no length, offset
/// or range past it is taken.
[<Literal>]
let internal MaxSafeInteger = 9007199254740991L

/// A whole number within MaxSafeInteger, and at least `least`. Anything else, a
/// text included, takes the default, and never "no limit".
let internal wholeFrom (least: int64) (value: obj) (alt: int64) : int64 =
    let within (number: double) =
        if number = Math.Truncate number && abs number <= double MaxSafeInteger then
            Some(int64 number)
        else
            None

    let number =
        match value with
        | :? int as n -> Some(int64 n)
        | :? int64 as n -> Some n
        | :? int16 as n -> Some(int64 n)
        | :? double as n -> within n
        | :? single as n -> within (double n)
        | :? decimal as n when n = Decimal.Truncate n && abs n <= decimal MaxSafeInteger -> Some(int64 n)
        | _ -> None

    match number with
    | Some n when least <= n && n <= MaxSafeInteger -> n
    | _ -> alt

let internal wholeOr (value: obj) (alt: int64) : int64 = wholeFrom 0L value alt

let private digits = Regex(@"^[0-9]+\z", RegexOptions.CultureInvariant)

let private safe (text: string) : int64 option =
    match Int64.TryParse(text, NumberStyles.None, CultureInfo.InvariantCulture) with
    | true, n when n <= MaxSafeInteger -> Some n
    | _ -> None

/// A header that holds a whole number: none where it is absent or has more than
/// digits.
type internal HeaderNumber =
    | NoNumber
    | Number of int64
    | PastSafe

let internal headerNumber (headers: obj) (name: string) : HeaderNumber =
    let text = Response.HeaderValue(headers, name).Trim()

    if not (digits.IsMatch text) then
        NoNumber
    else
        match safe text with
        | Some n -> Number n
        | None -> PastSafe

[<NoComparison>]
type internal ContentRange =
    { First: int64
      Last: int64
      Total: int64 option }

let private rangeForm =
    Regex(@"^bytes ([0-9]+)-([0-9]+)/([0-9]+|\*)\z", RegexOptions.CultureInvariant)

/// `bytes <first>-<last>/<total or *>`, where first <= last < total.
let internal contentRange (header: string) : ContentRange option =
    let found = rangeForm.Match(header.Trim())

    if not found.Success then
        None
    else
        match safe found.Groups[1].Value, safe found.Groups[2].Value, found.Groups[3].Value with
        | Some first, Some last, "*" when first <= last ->
            Some
                { First = first
                  Last = last
                  Total = None }
        | Some first, Some last, total when first <= last ->
            safe total
            |> Option.filter (fun total -> last < total)
            |> Option.map (fun total ->
                { First = first
                  Last = last
                  Total = Some total })
        | _ -> None

/// Whether a 206's range is the one asked for: { start, length } from its start
/// to its end, or to the file's; { last } the file's last bytes, all of them.
let internal isRangeAnswered (asked: Props) (answered: ContentRange option) : bool =
    match answered with
    | Some answered when not (isNull asked) ->
        match held "last" asked with
        | null ->
            let start = toLong (held "start" asked)
            let until = start + toLong (held "length" asked) - 1L

            let until =
                match answered.Total with
                | Some total -> min until (total - 1L)
                | None -> until

            answered.First = start && answered.Last = until
        | last ->
            match answered.Total with
            | Some total -> answered.Last = total - 1L && answered.First = max 0L (total - toLong last)
            | None -> false
    | _ -> false

// ---- the record of a transfer

/// The transfer that a request carries: the fetch definition's mark, else the
/// call's own.
let internal transferOf (ctx: Context) (fetchdef: Props) : Props =
    asProps (held "transfer" fetchdef)
    |> orElse (fun () -> if isNull ctx then null else ctx.Transfer)
    |> orElse (fun () -> if isNull ctx || isNull ctx.Ctrl then null else ctx.Ctrl.Transfer)

let private binaryOption (ctx: Context) (name: string) : obj =
    held name (SdkOption.featureOptions ctx "binary")

let private connectLimit = 10000
let private idleLimit = 30000

/// A transfer's connect and idle limits, in milliseconds. Zero is none.
let internal transferLimits (ctx: Context) : struct (int * int) =
    // A timer holds no more than an int of milliseconds.
    let limit (name: string) (alt: int) =
        match wholeOr (binaryOption ctx name) (int64 alt) with
        | n when n <= int64 Int32.MaxValue -> int n
        | _ -> alt

    struct (limit "connect" connectLimit, limit "idle" idleLimit)

let internal transferHosts (ctx: Context) : string list =
    textsIn (binaryOption ctx "hosts")
    |> List.map (_.Trim() >> lower)
    |> List.filter ((<>) "")

let internal isUpload (transfer: Props) (fetchdef: Props) : bool =
    isText "write" (held "direction" transfer) || not (isNull (held "body" fetchdef))

/// The slot of an entity that bytes moved through, and how many; None for a
/// stream, which hands the body over and counts nothing.
[<NoComparison>]
type internal Moved =
    { Slot: string
      Direction: string
      Bytes: int64 option }

/// What a transfer moved, for a record of it, and never the bytes themselves.
let internal transferMoved (ctx: Context) : Moved option =
    match transferOf ctx null with
    | null -> None
    | transfer ->
        let direction = textOr "" (held "direction" transfer)

        let counted =
            match held "count" transfer with
            | :? int64 as count -> count
            | :? int as count -> int64 count
            | _ ->
                let body: obj =
                    if "read" = direction then held "bytes" transfer
                    elif isNull ctx.Spec then null
                    else ctx.Spec.Body

                match body with
                | :? string as text -> int64 (Encoding.UTF8.GetByteCount text)
                | :? (byte[]) as data -> data.LongLength
                | :? ReadOnlyMemory<byte> as data -> int64 data.Length
                | _ -> 0L

        Some
            { Slot = textOr "" (held "slot" transfer)
              Direction = direction
              Bytes = if isTrue (held "streamed" transfer) then None else Some counted }

// ---- bodies let go

let internal letGo (body: obj) : unit =
    match body with
    | :? IDisposable as body ->
        try
            body.Dispose()
        with _ ->
            ()
    | _ -> ()

/// Lets go a body that is not read, whatever carries it: the answer that the
/// transport gave, or a Response. A reader held as both its stream and its body
/// is disposed once.
let internal release (answer: obj) : unit =
    let both (stream: obj) (body: obj) =
        letGo stream

        if not (same body stream) then
            letGo body

    match answer with
    | :? Response as response -> both response.Stream response.Body
    | :? Props as answer -> both (held "stream" answer) (held "body" answer)
    | _ -> ()

// ---- bodies read

/// Runs this beside its caller, on a thread of its own: a busy pool would use up the
/// time that it has.
let internal beside (work: unit -> 'T) : Task<'T> =
    let apart = TaskCreationOptions.LongRunning ||| TaskCreationOptions.DenyChildAttach

    try
        Task.Factory.StartNew(work, CancellationToken.None, apart, TaskScheduler.Default)
    with :? TaskSchedulerException ->
        // No thread is to be had.
        Task.Run work

/// A stream whose read ends by itself once this signal is cancelled.
type internal IHearing =
    abstract Hears: signal: CancellationToken -> bool

/// A stream that is read until the signal is cancelled, and then let go.
[<Sealed>]
type internal Reading(source: Stream, signal: CancellationToken) =
    let mutable under: Task = Task.CompletedTask

    let isHeard =
        match box source with
        | :? IHearing as source -> source.Hears signal
        | _ -> not signal.CanBeCanceled

    // A stream that was let go gives its end, as if it were whole.
    let read (buffer: byte[]) (offset: int) (count: int) : int =
        signal.ThrowIfCancellationRequested()
        let n = source.Read(buffer, offset, count)
        signal.ThrowIfCancellationRequested()
        n

    /// What `take` makes of the stream by the read that it is given. A cancel gives it
    /// up at once, however long the stream stalls.
    member _.Run(take: (byte[] -> int -> int -> int) -> 'T) : 'T =
        if isHeard then
            take read
        else
            let taking = beside (fun () -> take read)
            under <- taking

            try
                taking.WaitAsync(signal).GetAwaiter().GetResult()
            with _ when signal.IsCancellationRequested ->
                // Seen here, for no one waits for it any more.
                taking.ContinueWith(fun (late: Task<'T>) -> late.Exception |> ignore) |> ignore
                raise (OperationCanceledException signal)

    interface IDisposable with
        member _.Dispose() =
            if not signal.IsCancellationRequested then
                letGo source
            else
                // A read that stalls ends with its stream, and may hold its lock. One that
                // decodes is waited for: .NET's decoders end the program where another
                // thread frees them in use.
                Task.Run(fun () ->
                    Task.WaitAny([| under |], 200) |> ignore
                    letGo source)
                |> ignore

// ---- failures

let internal abortError (ctx: Context) : ProjectNameError =
    ctx.MakeError("request_aborted", "request aborted")

/// A failure while a body was read, as the SDK's own: one that it has coded
/// stands, and anything else is a transfer cut short, its cause kept unseen.
let internal bodyFailure (ctx: Context) (err: exn) (count: int64) (total: int64 option) : ProjectNameError =
    match err with
    | :? ProjectNameError as coded when
        coded.Code.StartsWith("binary_", StringComparison.Ordinal)
        || "timeout" = coded.Code
        || "request_aborted" = coded.Code
        ->
        coded
    | _ ->
        let whole = total |> Option.map (fun total -> $" of {total}") |> Option.defaultValue ""
        let failed = ctx.MakeError("binary_truncated", $"The transfer stopped after {count}{whole} bytes.")
        failed.Cause <- err
        failed

/// A body's count against its declared length: past it as it arrives, and short
/// of it at the end.
let internal lengthFailure
    (ctx: Context)
    (count: int64)
    (length: int64 option)
    (ended: bool)
    : ProjectNameError option =
    match length with
    | Some length when length < count ->
        Some(ctx.MakeError("binary_truncated", $"The server sent more than the {length} bytes it declared."))
    | Some length when ended && count <> length ->
        Some(ctx.MakeError("binary_truncated", $"The server sent {count} of the {length} bytes it declared."))
    | _ -> None

/// An errno's name. ENAMETOOLONG and ELOOP differ between Linux and the BSDs.
let internal errnoName (errno: int) : string =
    let linux = OperatingSystem.IsLinux()

    match errno with
    | 1 -> "EPERM"
    | 2 -> "ENOENT"
    | 5 -> "EIO"
    | 6 -> "ENXIO"
    | 13 -> "EACCES"
    | 16 -> "EBUSY"
    | 17 -> "EEXIST"
    | 18 -> "EXDEV"
    | 20 -> "ENOTDIR"
    | 21 -> "EISDIR"
    | 22 -> "EINVAL"
    | 24 -> "EMFILE"
    | 28 -> "ENOSPC"
    | 30 -> "EROFS"
    | 31 -> "EMLINK"
    | _ when errno = (if linux then 36 else 63) -> "ENAMETOOLONG"
    | _ when errno = (if linux then 40 else 62) -> "ELOOP"
    | _ -> "E" + string errno

/// A platform error by its errno, else by its kind, and never by its text,
/// which holds the path.
let internal errorName (err: exn) : string =
    match err with
    | null -> "Error"
    | :? FileNotFoundException
    | :? DirectoryNotFoundException -> "ENOENT"
    | :? PathTooLongException -> "ENAMETOOLONG"
    | :? UnauthorizedAccessException -> "EACCES"
    | :? IOException as err when 0 < err.HResult && err.HResult < 256 -> errnoName err.HResult
    | _ -> err.GetType().Name

// ---- what an answer is

let internal essence (mediatype: string) : string =
    if isNull mediatype then "" else mediatype.Split(';')[0] |> _.Trim() |> lower

/// The codings that an answer lists, and "" where it lists none but identity.
let internal contentCoding (headers: obj) : string =
    Response.HeaderValue(headers, "content-encoding").Split(',')
    |> Seq.map (_.Trim() >> lower)
    |> Seq.filter (fun coding -> "" <> coding && "identity" <> coding)
    |> String.concat ", "

/// Every response type that a point declares, in the model's order.
let internal declaredMedia (point: Props) : string list =
    let response = prop "response" point

    prop "media" response :: [ for other in itemsIn (prop "alternatives" response) -> prop "media" other ]
    |> List.choose (function
        | Filled media -> Some media
        | _ -> None)

/// Whether the answered type is one that the point declares, or one of a
/// declared `type/*` or `*/*`.
let internal isDeclaredType (point: Props) (answered: string) : bool =
    "" <> answered
    && declaredMedia point
       |> List.map essence
       |> List.exists (fun media ->
           media = answered
           || "*/*" = media
           || (media.EndsWith("/*", StringComparison.Ordinal)
               && answered.StartsWith(media.Substring(0, media.Length - 1), StringComparison.Ordinal)))

/// What a file answer must be before a byte of it is taken: uncoded where
/// identity holds, and of a type that the operation declares. Gives that type.
let internal answeredFile (ctx: Context) (headers: obj) (identity: bool) : string =
    let coding = contentCoding headers

    if "" <> coding && identity then
        raise (
            ctx.MakeError(
                "binary_type_unexpected",
                $"The server answered a file compressed (content-encoding {coding}), which a file transfer "
                + "never decodes."
            )
        )

    let mediatype = essence (Response.HeaderValue(headers, "content-type"))

    if not (isDeclaredType ctx.Point mediatype) then
        let answered = if "" = mediatype then "no media type" else mediatype
        let declared = essence (textOr "" (propAt [ "response"; "media" ] ctx.Point))

        raise (
            ctx.MakeError(
                "binary_type_unexpected",
                $"The server answered {answered} where the operation declares {declared}."
            )
        )

    mediatype

/// An error answer to a file point is read this far for its message.
[<Literal>]
let internal ErrorBodyMax = 65536

let internal isBinaryPoint (ctx: Context) : bool =
    not (isNull ctx)
    && (let response = prop "response" ctx.Point
        isText "raw" (prop "kind" response) && isTrue (prop "binary" response))

/// At most this many bytes of a body as text, or none where its read fails. The rest
/// is never read.
let internal boundedText (body: Stream) (most: int) (signal: CancellationToken) : string =
    use reading = new Reading(body, signal)

    try
        reading.Run(fun read ->
            let buffer = Array.zeroCreate<byte> most

            let rec fill got =
                match (if got < most then read buffer got (most - got) else 0) with
                | n when 0 < n -> fill (got + n)
                | _ -> got

            Encoding.UTF8.GetString(buffer, 0, fill 0))
    with _ when not signal.IsCancellationRequested ->
        ""

/// The longest start of a text within this many bytes of UTF-8, never inside a
/// character.
let internal cutUtf8 (text: string) (most: int) : string =
    let mutable size = 0
    let out = StringBuilder()

    for rune in text.EnumerateRunes() |> Seq.takeWhile (fun rune ->
        size <- size + rune.Utf8SequenceLength
        size <= most) do
        out.Append(rune.ToString()) |> ignore

    out.ToString()

// ---- where a request goes

let internal isSameOrigin (here: Uri) (next: Uri) : bool =
    here.Scheme = next.Scheme
    && here.Port = next.Port
    && String.Equals(here.Host, next.Host, StringComparison.OrdinalIgnoreCase)

let internal absolute (url: string) : Uri option =
    match Uri.TryCreate(url, UriKind.Absolute) with
    | true, url -> Some url
    | _ -> None

let internal relativeTo (here: Uri) (location: string) : Uri option =
    match Uri.TryCreate(here, location) with
    | true, url -> Some url
    | _ -> None

let private isLoopback (url: Uri) : bool =
    List.contains (lower url.Host) [ "127.0.0.1"; "[::1]"; "::1"; "localhost" ]

// The shortest text in a URL's query that is taken for a secret by its length.
let private secretLength = 16

let private mediaStart =
    Regex("^(application|audio|font|image|message|model|multipart|text|video)/", RegexOptions.CultureInvariant)

/// By its name, or as text too long for a word. A signed URL states plain values
/// too, such as `host` and `3600`, which a mask would hide wherever they occur.
let private isSecretValue (ctx: Context) (name: string) (value: string) : bool =
    ctx.Utility.CleanSecret ctx name ""
    || (secretLength <= value.Length
        && not (Seq.exists Char.IsWhiteSpace value)
        && not (mediaStart.IsMatch value))

/// What a capability URL holds that is a secret: the whole of it, its query, and
/// each value there that may be one. Uri decodes some escapes, such as `%7E`, so
/// the text that a server wrote counts as well.
let internal capabilityForms (ctx: Context) (url: Uri) : string list =
    let said (text: string) =
        Uri.UnescapeDataString(text.Replace('+', ' '))

    let came = url.OriginalString

    [ url.AbsoluteUri
      url.Authority + url.AbsolutePath + url.Query
      came
      if 1 < url.Query.Length then
          let query = url.Query.Substring 1
          query
          came.Split('#')[0] |> _.Split('?', 2) |> Array.last

          for pair in query.Split '&' do
              let field = pair.Split('=', 2)
              let value = if field.Length < 2 then "" else said field[1]

              if isSecretValue ctx (said field[0]) value then
                  value ]

/// A capability URL at another origin is a secret of this call from the moment
/// it is seen.
let internal registerCapability (ctx: Context) (url: Uri) : unit =
    if not (isNull ctx || isNull ctx.Utility) then
        capabilityForms ctx url |> List.iter (box >> ctx.Utility.CleanAddCall ctx)

/// A Location that an answer gives at another origin than the request's names a
/// resource there, such as an upload session: a capability from the moment that
/// the answer arrives.
let internal registerLocation (ctx: Context) (requested: string) (headers: obj) : unit =
    match Response.HeaderValue(headers, "location"), absolute requested with
    | "", _
    | _, None -> ()
    | location, Some here ->
        match relativeTo here location with
        | Some next when here.Scheme <> next.Scheme || here.Authority <> next.Authority -> registerCapability ctx next
        | _ -> ()

/// Whether the binary feature's hosts option names a URL's host, with its port or without.
let internal isListedHost (ctx: Context) (url: Uri) : bool =
    let hosts = transferHosts ctx
    List.contains (lower url.Host) hosts || List.contains (lower url.Authority) hosts

/// Why a file transfer may not take a redirect's hop.
let internal hopRefusal (ctx: Context) (transfer: Props) (fetchdef: Props) (here: Uri) (next: Uri) : string option =
    let listed = isListedHost ctx next

    if next.Scheme <> Uri.UriSchemeHttp && next.Scheme <> Uri.UriSchemeHttps then
        Some "it leaves http and https"
    elif here.Scheme = Uri.UriSchemeHttps && next.Scheme = Uri.UriSchemeHttp then
        Some "it leaves https for http"
    elif isSameOrigin here next then
        None
    elif isUpload transfer fetchdef && not listed then
        Some "an upload never follows a redirect to another origin"
    elif not (transferHosts ctx).IsEmpty && not listed then
        Some "its host is not one the binary feature's hosts option names"
    elif
        next.Scheme = Uri.UriSchemeHttp
        && not listed
        && not (isLoopback here && isLoopback next)
    then
        Some "another origin is reached only over https"
    else
        None

/// The SDK's error, where there may be no context to make it of.
let internal errorFor (ctx: Context) (code: string) (message: string) : ProjectNameError =
    if isNull ctx then ProjectNameError(code, message, null) else ctx.MakeError(code, message)

let internal redirectRefused (ctx: Context) (status: int) (why: string) : ProjectNameError =
    errorFor
        ctx
        "binary_redirect_refused"
        $"The file transfer was answered by a redirect ({status}) that it does not follow: {why}."

// ---- sending again

/// Whether a request may be sent again with the same effect: by its method, or
/// by the key that the idempotency feature gave it.
let internal isIdempotent (ctx: Context) (fetchdef: Props) : bool =
    let method =
        match held "method" fetchdef with
        | Filled method -> upper method
        | _ -> "GET"

    List.contains method [ "GET"; "HEAD"; "OPTIONS"; "PUT"; "DELETE"; "TRACE" ]
    || (let name =
            match SdkOption.featureOption ctx "idempotency" "header" with
            | Filled header -> lower header
            | _ -> "idempotency-key"

        match held "headers" fetchdef with
        | :? Props as headers -> headers.Keys |> Seq.exists (fun key -> name = lower key)
        | _ -> false)

/// The body for another attempt.
[<NoEquality; NoComparison>]
type internal Resent =
    | Again of obj
    | Spent

/// A stream goes again only from its reopen: it is never read twice, and never
/// held in memory so that it can be.
let internal resendBody (fetchdef: Props) : Resent =
    match held "body" fetchdef, held "reopen" fetchdef with
    | (:? Stream), (:? (unit -> Stream) as reopen) -> Again(reopen ())
    | (:? Stream), _ -> Spent
    | body, _ -> Again body

/// A request that failed and cannot go again, with its failure as the cause.
let internal bodySpent (ctx: Context) (answer: obj) (err: exn) (again: string) : ProjectNameError =
    let failed =
        if isNull err then
            "status " + string (max 0 (toInt (held "status" (asProps answer))))
        else
            err.Message

    let spent =
        ctx.MakeError(
            "binary_source_spent",
            $"The request failed ({failed}) and is not {again}: its body is a stream, which cannot be sent again."
        )

    spent.Cause <- if isNull err then answer else err
    spent

/// The caller's cancellation, which a fetch definition carries to the transport.
let internal signalOf (fetchdef: Props) : CancellationToken =
    match held "signal" fetchdef with
    | :? CancellationToken as signal -> signal
    | _ -> CancellationToken.None

/// Reads a body that should hold nothing, until the caller's signal ends it.
let internal readOut (ctx: Context) (body: Stream) (signal: CancellationToken) : unit =
    try
        (beside body.ReadByte).WaitAsync(signal).GetAwaiter().GetResult()
        |> ignore
    with :? OperationCanceledException when signal.IsCancellationRequested ->
        raise (abortError ctx)

/// A request that states no bytes is whole with its headers, so what its body
/// gives is read before they go.
let internal checkEmpty (ctx: Context) (fetchdef: Props) : unit =
    match held "body" fetchdef with
    | :? Stream as body when isText "0" (held "content-length" (asProps (held "headers" fetchdef))) ->
        readOut ctx body (signalOf fetchdef)
    | _ -> ()

// ---- limits

let internal transferTimeout (ctx: Context) (kind: string) (ms: int) : ProjectNameError =
    let what =
        if "connect" = kind then
            "did not start within its connect timeout"
        else
            "moved no byte within its idle timeout"

    let err = errorFor ctx "timeout" $"File transfer {what} of {ms}ms"
    err.Timeout <- mapOf [ "kind", kind; "ms", ms ]
    err

/// The bytes that a body held in memory is sent by at a time.
let internal bodyPiece = 65536

// A timer takes no more.
let private mostWait = 4294967294L

/// The timer behind one timed exchange.
[<Sealed>]
type private TransferWatch(ctx: Context, connect: int, idle: int, caller: CancellationToken) =
    let signal () =
        TaskCompletionSource<bool> TaskCreationOptions.RunContinuationsAsynchronously

    let cancel = new CancellationTokenSource()
    let lapse = signal ()
    let quit = signal ()

    let follow =
        caller.Register(fun () ->
            cancel.Cancel()
            quit.TrySetResult true |> ignore)

    let guard = obj ()
    let mutable timer: Timer = null
    let mutable settled = false

    [<VolatileField>]
    let mutable expired: ProjectNameError = null

    let stop () =
        if not (isNull timer) then
            timer.Dispose()
            timer <- null

    let expire (kind: string) (ms: int) =
        let first =
            lock guard (fun () ->
                let first = isNull expired && not settled

                if first then
                    expired <- transferTimeout ctx kind ms

                first)

        if first then
            cancel.Cancel()
            lapse.TrySetResult true |> ignore

    let limit (kind: string) : int = if "connect" = kind then connect else idle

    let arm (kind: string) (wait: int64) : unit =
        let ms = limit kind

        lock guard (fun () ->
            stop ()

            if isNull expired && not settled && 0 < ms then
                timer <- new Timer((fun _ -> expire kind ms), null, min wait mostWait, -1L))

    member _.Token = cancel.Token
    member _.Hears(signal: CancellationToken) : bool = not signal.CanBeCanceled || caller = signal
    member _.Lapse: Task = lapse.Task

    /// Done once the caller gave the call up.
    member _.Quit: Task = quit.Task

    member _.Expired = expired

    member _.Arm(kind: string) : unit = arm kind (int64 (limit kind))

    /// Where nothing tells how far a body held in memory has got, its answer has the
    /// time that its bytes may take.
    member _.ArmUnseen(bytes: int) : unit =
        let pieces = (int64 bytes + int64 bodyPiece - 1L) / int64 bodyPiece
        arm "idle" (int64 connect + pieces * int64 idle)

    member this.Moved() : unit = this.Arm "idle"
    member _.Disarm() : unit = lock guard stop

    member _.Settle() : unit =
        lock guard (fun () ->
            settled <- true
            stop ())

        follow.Dispose()

/// A request's body arms the idle limit anew with each chunk that passes. An
/// answer's arms it for each read, and clears it when the read returns. A lapse
/// or a cancel fails the read that waits, and the stream reads nothing more.
[<Sealed>]
type private TickingStream(inner: Stream, watch: TransferWatch, settles: bool) =
    inherit ReadStream()

    // A read that was given up on goes on, so what it writes to is no one else's: the
    // transport uses its own buffers again.
    let mutable held: byte[] = Array.empty

    let mutable ended = false
    let mutable released = 0

    // The body is let go once, by a failed read or by this reader's dispose.
    let letGoOnce () =
        if 0 = Interlocked.Exchange(&released, 1) then
            inner.Dispose()

    let finish () =
        ended <- true

        if settles then
            watch.Settle()

        try
            letGoOnce ()
        with _ ->
            ()

    let read (buffer: byte[]) (offset: int) (count: int) =
        try
            if settles then
                watch.Arm "idle"

            if held.Length < count then
                held <- Array.zeroCreate count

            let pending = inner.ReadAsync(held, 0, count, watch.Token)
            Task.WaitAny(pending, watch.Lapse, watch.Quit) |> ignore

            if not (isNull watch.Expired) then
                raise watch.Expired

            if not pending.IsCompleted then
                raise (OperationCanceledException watch.Token)

            let n = pending.GetAwaiter().GetResult()
            Buffer.BlockCopy(held, 0, buffer, offset, n)
            n
        with _ ->
            finish ()

            if not (isNull watch.Expired) then
                raise watch.Expired

            reraise ()

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        if not (isNull watch.Expired) then
            raise watch.Expired

        if ended then
            0
        else
            let n = read buffer offset count

            if 0 = n then
                ended <- true

                if settles then
                    watch.Settle()
            elif settles then
                watch.Disarm()
            else
                watch.Moved()

            n

    override _.Dispose(disposing: bool) =
        if disposing then
            if settles then
                watch.Settle()

            letGoOnce ()

        base.Dispose disposing

    interface IHearing with
        member _.Hears signal = watch.Hears signal

let private timed = ConditionalWeakTable<Props, TransferWatch>()

/// Runs one exchange of a file transfer under its limits: connect until the
/// first byte moves either way (a piece of the request's body taken, or the
/// answer's headers read: HttpClient does not show the connection itself), then
/// idle between bytes, those of the answer's body included. A lapse cancels the
/// exchange, and fails it with `timeout`. A transport that `tells` calls the
/// context's Moved for each piece of a body held in memory.
let internal timedTransfer (ctx: Context) (fetchdef: Props) (tells: bool) (send: Context -> Props -> obj) : obj =
    let struct (connect, idle) = transferLimits ctx
    let signal = signalOf fetchdef
    let isEndless = connect <= 0 && idle <= 0 && not signal.CanBeCanceled

    match timed.TryGetValue fetchdef with
    | true, watch ->
        // The transport may sit below a clock that another started: that one is told.
        if tells then
            watch.Arm "connect"

        send ctx fetchdef
    | _ when isEndless -> send ctx fetchdef
    | _ ->
        let watch = TransferWatch(ctx, connect, idle, signal)

        let ticking (body: Stream) : Stream =
            new TickingStream(body, watch, false)

        let def = shallow fetchdef
        def["signal"] <- watch.Token

        match held "body" def with
        | :? Stream as body -> def["body"] <- ticking body
        | _ -> ()

        match held "reopen" fetchdef with
        | :? (unit -> Stream) as reopen -> def["reopen"] <- reopen >> ticking
        | _ -> ()

        timed.AddOrUpdate(def, watch)

        // Past a limit the exchange can go on beside its call, so what it writes
        // there is its own until the call takes its answer.
        let own = ctx.Copy()
        own.Out <- shallow ctx.Out
        own.Links <- callLinks ctx
        own.Moved <- watch.Moved

        match held "body" def with
        | :? (byte[]) as body when not tells && 0 < body.Length -> watch.ArmUnseen body.Length
        | _ -> watch.Arm "connect"

        let answer =
            try
                let sent = beside (fun () -> send own def)
                Task.WaitAny(sent, watch.Lapse) |> ignore

                if not (isNull watch.Expired) then
                    // An answer that lands once the timer has lapsed is let go.
                    sent.ContinueWith(
                        (fun (late: Task<obj>) -> release late.Result),
                        TaskContinuationOptions.OnlyOnRanToCompletion
                    )
                    |> ignore

                    raise watch.Expired

                for kv in own.Out do
                    ctx.Out[kv.Key] <- kv.Value

                sent.GetAwaiter().GetResult()
            with _ ->
                watch.Settle()

                if not (isNull watch.Expired) then
                    raise watch.Expired

                reraise ()

        // From the answer's headers on, the idle limit runs only while a read of
        // its body waits on the network.
        watch.Disarm()
        let name = if held "stream" (asProps answer) :? Stream then "stream" else "body"

        match held name (asProps answer) with
        | :? Stream as body when not (List.contains (toInt (prop "status" answer)) [ 101; 103; 204; 205; 304 ]) ->
            let answer = shallow answer
            answer[name] <- new TickingStream(body, watch, true)
            answer
        | _ ->
            watch.Settle()
            answer

// ---- faults

/// A body read up to each mark and no further in one read, so that a cut or a
/// stall falls on its byte whatever the chunks are.
[<Sealed>]
type private FaultyBody(ctx: Context, source: Stream, faults: Map<string, Props>, sleep: int -> unit) =
    inherit ReadStream()

    let mark (kind: string) (name: string) =
        faults |> Map.tryFind kind |> Option.map (fun fault -> wholeOr (held name fault) 0L)

    let cut = mark "cut" "after"
    let stall = mark "stall" "after"
    let corrupt = mark "corrupt" "at"
    let mutable stalled = false
    let mutable at = 0L

    let reached (mark: int64 option) =
        mark |> Option.exists (fun mark -> mark <= at)

    let cutOff () : exn =
        let message = $"Simulated connection cut after {Option.get cut} bytes"

        if isNull ctx then
            IOException message
        else
            ctx.MakeError("netsim_cut", message)

    override _.Position
        with get () = at
        and set _ = raise (NotSupportedException())

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        if 0 = count then
            0
        else
            if reached cut then
                raise (cutOff ())

            if reached stall && not stalled then
                stalled <- true
                sleep (int (min (int64 Int32.MaxValue) (mark "stall" "ms" |> Option.defaultValue 0L)))

            let limit =
                (count, [ cut; stall ])
                ||> List.fold (fun limit mark ->
                    match mark with
                    | Some mark when at < mark -> int (min (int64 limit) (mark - at))
                    | _ -> limit)

            let n = source.Read(buffer, offset, limit)

            match corrupt with
            | Some flip when at <= flip && flip < at + int64 n ->
                let place = offset + int (flip - at)
                buffer[place] <- buffer[place] ^^^ 0xffuy
            | _ -> ()

            at <- at + int64 (max 0 n)
            max 0 n

    override _.Dispose(disposing: bool) =
        if disposing then
            source.Dispose()

        base.Dispose disposing

/// Faults inside an answer's body, for a simulated network: the body fails after
/// N bytes, waits T ms after N bytes, or has byte N flipped. Each kind applies to
/// the next `times` answers (1 by default) to a file transfer that have a 2xx
/// status and a body of bytes. Any other answer passes untouched, and leaves the
/// count as it was.
let internal bodyFaults (spec: obj) (sleep: int -> unit) : Context -> obj -> Props -> obj =
    let faults =
        [ "cut"; "stall"; "corrupt" ]
        |> List.choose (fun kind ->
            held kind (asProps spec)
            |> asProps
            |> Option.ofObj
            |> Option.map (fun fault -> kind, fault))

    let left = Dictionary<string, int64>()

    for kind, fault in faults do
        left[kind] <- wholeFrom 1L (held "times" fault) 1L

    let taken () =
        lock left (fun () ->
            faults
            |> List.filter (fun (kind, _) ->
                let due = 0L < left[kind]

                if due then
                    left[kind] <- left[kind] - 1L

                due)
            |> Map.ofList)

    fun ctx answer fetchdef ->
        let map = asProps answer
        let name = if isNull (held "stream" map) then "body" else "stream"
        let status = toInt (held "status" map)

        let source: Stream =
            match held name map with
            | :? Stream as body -> body
            | :? (byte[]) as data -> new MemoryStream(data, false)
            | _ -> null

        if isNull source || isNull (transferOf ctx fetchdef) || status < 200 || 300 <= status then
            answer
        else
            let faults = taken ()

            if faults.IsEmpty then
                answer
            else
                let body = new FaultyBody(ctx, source, faults, sleep)
                let copy = shallow map
                copy["body"] <- body
                copy[name] <- body
                copy
