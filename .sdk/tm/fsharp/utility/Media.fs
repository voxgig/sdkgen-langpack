// ProjectName SDK utility: media - the types a point declares: its response's
// for the accept header, and its body's for the request.

[<AutoOpen>]
module ProjectNameSdk.Util.Media

open System
open System.Globalization
open System.IO
open System.Text
open System.Text.RegularExpressions
open System.Threading
open System.Threading.Tasks
open ProjectNameSdk

let internal isJsonMedia (mediatype: obj) : bool =
    let mediatype = essence (textOr "" mediatype)

    "application/json" = mediatype
    || "text/json" = mediatype
    || mediatype.EndsWith("+json", StringComparison.Ordinal)

/// The json of an answer whose text its transport has read already.
[<Sealed>]
type internal TextJson(text: string, value: obj) =
    inherit FSharpFunc<unit, obj>()

    [<VolatileField>]
    let mutable taken = false

    member private _.IsUnread(body: string) = not taken && text = body

    override _.Invoke(()) =
        taken <- true
        value

    /// Whether a reading of the answer's text would give what its json is to
    /// give. One who took that value may have changed it, so not once it is taken.
    static member IsUnread(answer: Props) : bool =
        match held "json" answer with
        | :? TextJson as json -> json.IsUnread(textOr null (held "body" answer))
        | _ -> false

let private fixdate =
    Regex(
        @"^(?:Mon|Tue|Wed|Thu|Fri|Sat|Sun), ([0-9]{2}) ([A-Z][a-z]{2}) ([0-9]{4}) "
        + @"([0-9]{2}):([0-9]{2}):([0-9]{2}) GMT\z",
        RegexOptions.CultureInvariant
    )

let private months =
    "Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec".Split ' ' |> List.ofArray

/// The wait that a Retry-After header asks for, in milliseconds: so many seconds,
/// or until a date as RFC 9110 writes one.
let internal retryAfterMs (value: string) (now: int64) : int64 option =
    let text = value.Trim(' ', '\t')

    if "" <> text && Seq.forall Char.IsAsciiDigit text then
        match Int64.TryParse(text, NumberStyles.None, CultureInfo.InvariantCulture) with
        | true, seconds when seconds < Int64.MaxValue / 1000L -> Some(seconds * 1000L)
        | _ -> Some Int64.MaxValue
    else
        let parts = fixdate.Match text
        let number (at: int) = int64 parts.Groups[at].Value

        match List.tryFindIndex ((=) parts.Groups[2].Value) months with
        | Some month when
            1L <= number 1 && number 1 <= 31L && number 4 <= 23L && number 5 <= 59L && number 6 <= 60L
            ->
            // A day past its month's last is one of the next, and a second may leap.
            let first = DateTime(max 1 (int (number 3)), month + 1, 1)
            let days = int64 (first - DateTime.UnixEpoch).TotalDays + number 1 - 1L
            let at = (((days * 24L + number 4) * 60L + number 5) * 60L + number 6) * 1000L
            Some(max 0L (at - now))
        | _ -> None

/// A server's event stream: text, and no record. A 204 or a 304 has no body.
let internal isEventStream (status: int) (headers: obj) : bool =
    status < 400
    && 204 <> status
    && 304 <> status
    && "text/event-stream" = essence (Response.HeaderValue(headers, "content-type"))

/// The declared type that a call names with its control's accept, as the model
/// spells it.
let internal chosenMedia (point: Props) (accept: string) : string option =
    let wanted = lower (accept.Trim())
    declaredMedia point |> List.tryFind (fun media -> wanted = lower media)

/// The declared JSON type alone, else every declared type in the model's order.
/// None where no success response declares a body.
let internal acceptOf (point: Props) : string option =
    let response = prop "response" point

    match prop "media" response with
    | Filled media when isText "json" (prop "kind" response) -> Some media
    | Filled _ -> Some(String.concat ", " (declaredMedia point))
    | _ -> None

let internal bodyKind (point: Props) : string =
    textOr "" (prop "kind" (prop "body" point))

let internal isRawRequest (point: Props) : bool = "raw" = bodyKind point

let internal isJsonRequest (point: Props) : bool = "json" = bodyKind point

/// Bytes, a stream and a text go as given, but a text on a point that declares a
/// JSON body is JSON, as every other value is. Where it declares none, a body
/// that JSON has no form for is the transport's to send, but not a file source.
let internal requestBody (point: Props) (body: obj) : obj =
    let json = isJsonRequest point

    match body with
    | :? (byte[])
    | :? Stream -> body
    | :? seq<byte> when not json -> body
    | :? string
    | :? StringBuilder when not json -> textOf body
    | _ -> jsonBody body json

let private hasHeader (headers: Props) (name: string) : bool =
    headers.Keys |> Seq.exists (fun key -> name = lower key)

/// A caller's accept wins. A declared request type replaces each JSON
/// content-type, the SDK's default, and leaves any other that the caller set.
let internal mediaHeaders (point: Props) (headers: Props) : Props =
    match acceptOf point with
    | Some accept when not (hasHeader headers "accept") -> headers["accept"] <- accept
    | _ -> ()

    match bodyKind point, prop "media" (prop "body" point) with
    | ("raw" | "json"), Filled media ->
        for key in List.ofSeq headers.Keys do
            if "content-type" = lower key && isJsonMedia headers[key] then
                headers.Remove key |> ignore

        if not (hasHeader headers "content-type") then
            headers["content-type"] <- media
    | _ -> ()

    headers

/// The bound on a body held in memory: the client's limit.buffer option, else
/// the option spec's.
let internal maxBuffer (ctx: Context) : int64 =
    wholeOr (SdkOption.walk (SdkOption.path "limit.buffer") SdkSchema.optspec) 16777216L
    |> wholeOr (SdkOption.option ctx "limit.buffer")

/// The whole of a bare stream, or None once past `most` bytes or cancelled, read no
/// further.
let private readWithin (body: obj) (most: int64) (signal: CancellationToken) : byte[] option =
    use buffer = new MemoryStream()

    let isWithin (chunk: byte[]) (count: int) =
        let within =
            not signal.IsCancellationRequested && buffer.Length + int64 count <= most

        if within then
            buffer.Write(chunk, 0, count)

        within

    let whole =
        match body with
        | :? Stream as body ->
            use stream = body
            let chunk = Array.zeroCreate<byte> 65536

            let rec read () =
                match stream.Read(chunk, 0, chunk.Length) with
                | n when 0 < n -> isWithin chunk n && read ()
                | _ -> true

            read ()
        | _ -> body :?> seq<byte[]> |> Seq.forall (fun part -> isWithin part part.Length)

    if whole then Some(buffer.ToArray()) else None

/// The same, given up once the call is cancelled, however long the stream stalls.
let private readBare (ctx: Context) (body: obj) (most: int64) : byte[] option =
    match ctx.Ctrl.Signal with
    | None -> readWithin body most CancellationToken.None
    | Some signal ->
        let read =
            try
                let reading = Task.Run((fun () -> readWithin body most signal), signal)
                reading.WaitAsync(signal).GetAwaiter().GetResult()
            with :? OperationCanceledException when signal.IsCancellationRequested ->
                // A read that stalls may hold the stream's own lock.
                Task.Run(fun () -> letGo body) |> ignore
                None

        if signal.IsCancellationRequested then
            raise (ctx.MakeError("request_aborted", "request aborted"))

        read

/// Bytes, a stream, a source or a text, sent as they are. A caller's bare
/// stream, or sequence of byte arrays, can be read once, so it is read here,
/// within the buffer's limit, before the first attempt, and a retry sends the
/// same bytes again. A source's stream is never held.
let internal rawBodyOf (ctx: Context) (sources: Props) : obj =
    match held RawBody sources with
    | :? BinarySource as source -> source.Data
    | :? BinarySourceBase as source -> BodyPlan([ Read source ], source.Type)
    | :? Stream
    | :? seq<byte[]> as body ->
        let most = maxBuffer ctx

        match readBare ctx body most with
        | Some data -> data
        | None ->
            raise (
                ctx.MakeError(
                    "binary_too_large",
                    "A stream given as the body is read into memory before it is sent, and this one is longer than "
                    + $"""{SdkOption.path "limit.buffer"} ({most} bytes): send it as BinarySource.Stream(...), """
                    + "which the binary feature streams."
                )
            )
    | body when isBytes body -> bytesOf body
    | body -> body
