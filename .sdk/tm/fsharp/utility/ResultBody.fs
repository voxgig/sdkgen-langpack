// ProjectName SDK utility: resultBody - the body of an answer, by the reader
// that takes it.

[<AutoOpen>]
module ProjectNameSdk.Util.ResultBody

open System
open System.IO
open System.Runtime.ExceptionServices
open System.Text
open System.Threading
open Voxgig.Struct
open ProjectNameSdk

/// An answer's stream, else the body that stands for one.
let private bodyOf (response: Response) : obj =
    if isNull response then null
    elif isNull response.Stream then response.Body
    else response.Stream

/// The bytes of a body that is no stream.
let internal bodyBytes (body: obj) : byte[] =
    match body with
    | null -> Array.empty
    | _ when isBytes body -> toBytes body
    | _ when StructUtils.isnode body -> Encoding.UTF8.GetBytes(StructUtils.jsonify (body, 0))
    | _ -> Encoding.UTF8.GetBytes(textOf body)

// ---- reading within a bound

/// The whole body, refused past the bound: by its declared length before a byte
/// is read, else by the count as it arrives. A file is also held to its declared
/// length, and a read of one that fails is a truncated transfer.
let internal readBounded (ctx: Context) (response: Response) (most: int64) (code: string) (file: bool) : byte[] =
    let body = bodyOf response
    let bound = SdkOption.path "limit.buffer" + $" ({most} bytes)"

    let refuse (text: string) = raise (ctx.MakeError(code, "response: body " + text))

    let declared () =
        match headerNumber (if isNull response then null else response.Headers) "content-length" with
        | PastSafe -> refuse "declares a length that does not fit a safe integer"
        | Number declared when most < declared -> refuse $"of {declared} bytes exceeds {bound}"
        | Number declared -> Some declared
        | NoNumber -> None

    let check (length: int64 option) (count: int64) (ended: bool) =
        lengthFailure ctx count length ended |> Option.iter raise

        if most < count then
            refuse $"is longer than {bound}"

    let readAll (length: int64 option) (read: byte[] -> int -> int -> int) : byte[] =
        use all = new MemoryStream()
        let chunk = Array.zeroCreate<byte> 8192

        let rec fill (count: int64) =
            let n =
                try
                    read chunk 0 chunk.Length
                with err when file ->
                    raise (bodyFailure ctx err count length)

            if 0 < n then
                let count = count + int64 n
                check length count false
                all.Write(chunk, 0, n)
                fill count

        fill 0L
        all.ToArray()

    let whole (taken: int64 option -> byte[]) : byte[] =
        let length = declared () |> Option.filter (fun _ -> file)
        let data = taken length
        check length data.LongLength true
        data

    match body with
    | :? Stream as stream ->
        use reading = new Reading(stream, ctx.Ctrl.Token)
        whole (fun length -> reading.Run(readAll length))
    | _ -> whole (fun _ -> bodyBytes body)

/// The whole body as text, within the bound.
let internal readText (ctx: Context) (response: Response) : string =
    try
        let text =
            readBounded ctx response (maxBuffer ctx) "response_too_large" false
            |> Encoding.UTF8.GetString

        if text.StartsWith '\uFEFF' then text.Substring 1 else text
    with err ->
        if isNull response then
            raise (readError ctx -1 null err)
        else
            raise (readError ctx response.Status response.Headers err)

// ---- the reader of an answer

type private Reader =
    | Json
    | Text
    | Events
    | File
    | Failed

/// An event stream where the model gives JSON. A list keeps its error: a stream
/// is no list of records.
let private isEventAnswer (ctx: Context) (status: int) (headers: obj) : bool =
    "list" <> ctx.Op.Name
    && not (isText "raw" (prop "kind" (prop "response" ctx.Point)))
    && isEventStream status headers

/// Which reader takes an answer's body, and the most bytes that it takes: none of
/// a text whose stated length is past the bound, and of a longer one the byte that
/// refuses it. A raw request reads every answer whole.
let private readerOf (ctx: Context) (status: int) (headers: obj) : struct (Reader * int64) =
    let text = status < 400 && isText "raw" (prop "kind" (prop "response" ctx.Point))

    if isBinaryPoint ctx && 400 <= status then
        struct (Failed, int64 ErrorBodyMax)
    elif isBinaryPoint ctx then
        struct (File, 0L)
    elif not text && (ctx.Out.ContainsKey "direct" || not (isEventAnswer ctx status headers)) then
        struct (Json, Int64.MaxValue)
    else
        let most = maxBuffer ctx

        let takes =
            match headerNumber headers "content-length" with
            | PastSafe -> 0L
            | Number declared when most < declared -> 0L
            | _ -> most + 1L

        struct ((if text then Text else Events), takes)

/// Whether the result step reads an answer as an event stream.
let internal isReadAsEvents (ctx: Context) (status: int) (headers: obj) : bool =
    let struct (reader, _) = readerOf ctx status headers
    Events = reader

/// An event stream's text as the record. JSON sent under this type is read as
/// JSON. A stream is read once, so its text comes first.
let private readEvents (ctx: Context) (response: Response) (result: Result) : unit =
    match response.JsonFunc with
    | Some json when isNull response.Stream ->
        try
            result.Body <- json ()
        with err ->
            if not (isJsonFailure err) then
                result.Err <- readError ctx response.Status response.Headers err
    | _ -> ()

    if not (isNull result.Body) then
        result.Text <- textOr null response.Body
    elif isNull result.Err then
        try
            let text = readText ctx response
            result.Text <- text
            result.Body <- jsonOrNull text |> orElse (fun () -> mapOf [ RawBody, text ])
        with :? ProjectNameError as err ->
            result.Err <- err

/// Whether the record is an event stream's text, which no response transform reads.
let internal isEventRecord (ctx: Context) : bool =
    not (isNull ctx.Response || isNull ctx.Result)
    && "string" = SdkOption.kindOf (held RawBody (asProps ctx.Result.Body))
    && isEventAnswer ctx ctx.Result.Status ctx.Response.Headers

let private readWhole (ctx: Context) (response: Response) (result: Result) : unit =
    let sent: obj = if isNull ctx.Spec then null else ctx.Spec.Headers

    let unread =
        match response.JsonFunc with
        | Some json when response.JsonOnly || not (isNull response.Body) ->
            try
                result.Body <- json ()
                false
            with err ->
                result.Err <- bodyError ctx result.Status result.Headers sent result.Err err
                true
        | _ ->
            if not (isNull result.Err) then
                release response

            false

    match response.Body with
    | :? string as text -> result.Text <- text
    | _ -> ()

    if response.Unreadable && not unread then
        result.Err <- unreadableBody ctx result.Status result.Headers response.Body sent result.Err

let internal resultBody (ctx: Context) : Result =
    let response = ctx.Response
    let result = ctx.Result

    if not (isNull result || isNull response) then
        let struct (reader, _) = readerOf ctx result.Status response.Headers

        let codec =
            if isNull ctx.Utility then
                null
            else
                held "raw" ctx.Utility.Codec

        match reader, codec, bodyOf response with
        | (Text | File), (:? (Context -> unit) as readRaw), _ when isNull result.Err && isNull response.Err ->
            readRaw ctx
        | Failed, _, (:? Stream as body) ->
            let preview =
                try
                    boundedText body ErrorBodyMax ctx.Ctrl.Token
                with err ->
                    raise (readError ctx response.Status response.Headers err)

            result.Text <- preview
            result.Body <- jsonOrNull preview
        | Events, _, body when isNull result.Err && not (isNull body) -> readEvents ctx response result
        | _ -> readWhole ctx response result

    result

// ---- reading ahead

/// What was read of a body, then the failure that came or what is still unread.
/// Its source is let go once.
[<Sealed>]
type private HeldBody(source: Stream, lapse: CancellationToken) =
    inherit ReadStream()

    let reading = new Reading(source, lapse)
    let mutable ahead = new MemoryStream()
    let mutable failed: exn = null
    let mutable ended = false

    member _.Fill(most: int64) : unit =
        let taken = new MemoryStream()

        try
            reading.Run(fun read ->
                let chunk = Array.zeroCreate<byte> 8192

                while not ended && taken.Length < most do
                    let n = read chunk 0 chunk.Length
                    ended <- n <= 0
                    taken.Write(chunk, 0, max 0 n))
        with err ->
            failed <- err

        taken.Position <- 0L
        ahead <- taken

    override this.Read(buffer: byte[], offset: int, count: int) : int =
        match ahead.Read(buffer, offset, count) with
        | 0 when 0 < count && not ended ->
            if not (isNull failed) then
                ExceptionDispatchInfo.Throw failed

            this.Fill 1L
            this.Read(buffer, offset, count)
        | n -> n

    override _.Dispose(disposing: bool) =
        if disposing then
            (reading :> IDisposable).Dispose()

        base.Dispose disposing

/// An answer whose body is read now, as far as its reader takes it and until `lapse` is
/// cancelled, and read again by whoever comes next, the failure of this read included.
let internal readAhead (ctx: Context) (answer: obj) (lapse: CancellationToken) : obj =
    let map = asProps answer

    if isNull map || lapse.IsCancellationRequested || TextJson.IsUnread map then
        answer
    else
        let status = toInt (held "status" map)
        let headers = held "headers" map
        let struct (reader, most) = readerOf ctx status headers

        let source =
            match held "stream" map, held "body" map with
            | (:? Stream as stream), _
            | _, (:? Stream as stream) -> stream
            | _ -> null

        let isEmpty =
            204 = status
            || 304 = status
            || Number 0L = headerNumber headers "content-length"

        if isEmpty || File = reader || (0L = most && not (isNull source)) then
            answer
        else
            let again = shallow map
            let body = if isNull source then None else Some(new HeldBody(source, lapse))

            for name in [ "stream"; "body" ] do
                if body.IsSome && same source (held name map) then
                    again[name] <- body.Value

            match body, held "json" map with
            | Some body, _ when Json <> reader -> body.Fill most
            | _, (:? (unit -> obj) as json) when Text <> reader && Response.HasBody map ->
                let value = lazy (json ())
                again["json"] <- box (fun () -> value.Value)

                // The pipeline meets a failure when it asks for the value.
                try
                    value.Force() |> ignore
                with _ ->
                    ()
            | _ -> ()

            again
