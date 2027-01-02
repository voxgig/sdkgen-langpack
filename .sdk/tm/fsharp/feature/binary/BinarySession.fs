// ProjectName SDK feature: binary - upload sessions. Send() is a loop over the entity's
// own operations, which reads the offset and appends from it in chunks, each one run of
// the pipeline. The dialect's plugin says what goes on the wire.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.Runtime.CompilerServices
open System.Runtime.ExceptionServices
open System.Security.Cryptography
open System.Text.Json.Serialization
open System.Text.RegularExpressions
open System.Threading
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

/// What the SDK knows of one session, for as long as its entity lives: where the create
/// said it is, and how far it has gone.
[<AllowNullLiteral; Sealed>]
type internal SessionState() =
    member val Location: Uri = null with get, set
    member val Origin = "" with get, set
    member val Size: int64 option = None with get, set
    member val Offset: int64 option = None with get, set

    /// Of the bytes before the offset, in base64.
    member val Sha256: string = null with get, set

    member val IsResumed = false with get, set
    member val Refused: int option = None with get, set

[<RequireQualifiedAccess>]
module internal Session =
    let private coded (ctx: Context) (code: string) (status: int) (message: string) : ProjectNameError =
        let err = ctx.MakeError(code, message)
        err.Status <- status
        err

    let isGone (status: int) : bool = 404 = status || 410 = status

    let gone (ctx: Context) (status: int) : ProjectNameError =
        coded
            ctx
            "binary_session_expired"
            status
            $"The upload session is gone (HTTP {status}): it expired or was abandoned; open a new one."

    let conflict (ctx: Context) (why: string) : ProjectNameError =
        coded ctx "binary_session_conflict" 409 $"The session {why}."

    let spent (ctx: Context) : ProjectNameError =
        ctx.MakeError(
            "binary_source_spent",
            "A stream source is read once: an append that failed after its bytes left cannot be sent again. "
            + "Send a source that can be read again (bytes or a file) to resume."
        )

    let statusOf (err: exn) : int =
        match err with
        | :? ProjectNameError as err -> err.Status
        | _ -> -1

    let codeOf (err: exn) : string =
        match err with
        | :? ProjectNameError as err -> err.Code
        | _ -> ""

    let wholeOf (value: obj) : int64 option =
        match wholeOr value -1L with
        | -1L -> None
        | number -> Some number

    /// What a request of a session puts on the wire, and where its answer is kept.
    let transfer (dialect: SessionDialect) (phase: string) (headers: (string * string) list) : Props =
        mapOf
            [ "slot", ""
              "direction", "write"
              "count", 0L
              "attempt", 0L
              "session",
              mapOf
                  [ "dialect", dialect.Dialect
                    "phase", phase
                    "headers", mapOf [ for name, value in headers -> name, box value ] ] ]

    let keepAnswer (transfer: Props) (headers: obj) : unit =
        match asProps (held "session" transfer), headers with
        | null, _ -> ()
        | session, (:? Props as headers) ->
            session["answer"] <- mapOf [ for kv in headers -> lower kv.Key, box (textOf kv.Value) ]
        | session, _ -> session["answer"] <- Props()

    let answerOf (transfer: Props) : Props =
        asProps (propAt [ "session"; "answer" ] transfer) |> orElse Props

/// A running SHA-256 of a source's bytes from its start. The transport feeds it as it
/// reads them, on another thread.
[<Sealed>]
type internal Prefix(source: BinarySourceBase) =
    let guard = obj ()
    let start () = IncrementalHash.CreateHash HashAlgorithmName.SHA256
    let mutable hash = start ()
    let mutable at = 0L

    member _.Feed(from: int64, chunk: byte[]) : unit =
        lock guard (fun () ->
            let reach = from + chunk.LongLength

            if from <= at && at < reach then
                hash.AppendData(chunk, int (at - from), int (reach - at))
                at <- reach)

    /// The digest of the bytes before an offset, in base64. None where they did not pass
    /// and cannot be read again.
    member _.DigestAt(ctx: Context, offset: int64) : string option =
        lock guard (fun () ->
            if offset <> at && source.Replayable then
                // A running hash goes on and never back.
                if offset < at then
                    hash.Dispose()
                    hash <- start ()
                    at <- 0L

                use chunks = source.OpenAt(ctx, at).GetEnumerator()

                while at < offset && chunks.MoveNext() do
                    let size = min chunks.Current.LongLength (offset - at)
                    hash.AppendData(chunks.Current, 0, int size)
                    at <- at + size

            if offset = at then
                Some(Convert.ToBase64String(hash.GetCurrentHash()))
            else
                None)

/// A source's bytes from an offset, for one attempt each. A source that can be read again
/// opens there anew. A stream is read once, by every slice in turn, and is spent the
/// moment that a slice it fed fails.
[<Sealed>]
type internal SourceCursor(source: BinarySourceBase) =
    let guard = obj ()
    let mutable prefix = Some(Prefix source)
    let mutable reader: IEnumerator<byte[]> = null
    let mutable pending: byte[] = null
    let mutable at = 0L

    [<VolatileField>]
    let mutable isSpent = false

    let feed (from: int64) (chunk: byte[]) : unit =
        prefix |> Option.iter (fun prefix -> prefix.Feed(from, chunk))

    let cut (chunk: byte[]) (most: int64) : byte[] =
        if most < chunk.LongLength then
            Array.sub chunk 0 (int most)
        else
            chunk

    /// The next bytes of a stream, no more than this, and null at its end.
    let next (ctx: Context) (from: int64) (most: int64) : byte[] =
        lock guard (fun () ->
            if isNull reader && not isSpent then
                reader <- source.OpenAt(ctx, from).GetEnumerator()
                at <- from

            if isSpent || from <> at then
                raise (Session.spent ctx)

            let chunk =
                match pending with
                | null -> if reader.MoveNext() then reader.Current else null
                | rest -> rest

            pending <- null

            if isNull chunk then
                null
            else
                let part = cut chunk most

                if part.Length < chunk.Length then
                    pending <- chunk[part.Length ..]

                feed at part
                at <- at + part.LongLength
                part)

    member _.Source = source
    member _.Spend() : unit = isSpent <- true

    /// The digest of the source up to an offset. Once it cannot be had, it is never had
    /// again.
    member _.DigestAt(ctx: Context, offset: int64) : string option =
        let digest = prefix |> Option.bind (fun prefix -> prefix.DigestAt(ctx, offset))

        if digest.IsNone then
            prefix <- None

        digest

    member _.Read(ctx: Context, start: int64, length: int64) : seq<byte[]> =
        seq {
            let mutable left = length

            if source.Replayable then
                use chunks = source.OpenAt(ctx, start).GetEnumerator()

                while 0L < left && chunks.MoveNext() do
                    let part = cut chunks.Current left
                    feed (start + length - left) part
                    left <- left - part.LongLength
                    part
            else
                let mutable isMore = true

                while 0L < left && isMore do
                    match next ctx (start + length - left) left with
                    | null -> isMore <- false
                    | part ->
                        left <- left - part.LongLength
                        part

            if 0L < left then
                raise (
                    ctx.MakeError(
                        "binary_source_refused",
                        $"The source ended {left} bytes before the size the session was given."
                    )
                )
        }

    /// No append reads a source that declares no bytes: what it gives is seen here.
    member _.CheckEmpty(ctx: Context, signal: CancellationToken) : unit =
        if Some 0L = source.Size then
            let plan = BodyPlan([ Read source ], null)

            try
                readOut ctx (plan.Open ctx) signal
            finally
                plan.Release()

    /// Lets the caller's source go: a stream is closed, which ends a read that stalls
    /// there, and the reader of a sequence disposed of once no read is in it.
    member _.Release() : unit =
        isSpent <- true

        try
            source.Release()
        with _ ->
            ()

        if Monitor.TryEnter(guard, 200) then
            try
                letGo reader
                reader <- null
            finally
                Monitor.Exit guard

/// One append's share of a source. It lets nothing go of its own, so a request that ends
/// never closes the caller's stream between appends.
[<Sealed; JsonConverter(typeof<ContentJson<SliceSource>>)>]
type internal SliceSource(cursor: SourceCursor, start: int64, length: int64) =
    inherit BinarySourceBase("bytes", null, cursor.Source.Type)
    override _.Size = Some length
    override _.Replayable = cursor.Source.Replayable
    override _.Open ctx = cursor.Read(ctx, start, length)

/// What an offset read was answered.
type private Held =
    { Offset: int64
      Size: int64 option
      Limit: int64 option
      Completes: bool option }

/// One Send(): appends from the offset that the server holds, until the upload is whole.
[<Sealed>]
type private Upload
    (
        call: BinarySession,
        dialect: SessionDialect,
        own: Props -> unit,
        settings: Props,
        state: SessionState,
        cursor: SourceCursor,
        opts: Props,
        ctrl: Props
    ) =

    /// The least that a server may hold an append to while more than that is left.
    static let least = 1024L

    let ctx = call.Ctx
    let settings = asProps (held "session" settings)
    let attempts = wholeFrom 1L (held "attempts" settings) 5L
    let report = reporter ctrl
    let refused (why: string) : exn = Session.conflict ctx why

    let unfit () : exn =
        refused "answered an offset or a length that does not fit a safe integer"

    let mutable chunk =
        wholeFrom 1L (held "chunk" opts) (wholeFrom 1L (held "chunk" settings) 8388608L)

    let mutable size = 0L
    let mutable offset = 0L

    // The furthest offset that the server stated, and the end of the furthest append.
    let mutable acked = 0L
    let mutable sent = 0L
    let mutable failures = 0L
    let mutable rewinds = 0L
    let mutable attempt = 1L
    let mutable isComplete = false

    let tell (isLast: bool) : unit =
        report isLast (fun () ->
            mapOf
                [ "slot", ""
                  "direction", "write"
                  "count", offset
                  "total", size
                  "attempt", attempt
                  "restarted", 1L < attempt ])
        |> Option.iter (fun report -> report ())

    /// Runs one of the entity's own operations. Its progress is the upload's, and its
    /// failure is seen here, whatever the caller's control says of a throw.
    let run (operate: Props -> Props -> obj) (args: Props) (transfer: Props) : unit =
        own transfer
        let ctrl = shallow ctrl
        ctrl.Remove "progress" |> ignore
        ctrl["throw"] <- true
        ctrl["transfer"] <- transfer
        operate args ctrl |> ignore

    let completes (answer: Props) : bool option =
        dialect.Complete |> Option.bind (fun complete -> complete answer)

    let read () : Held =
        let transfer = Session.transfer dialect "offset" dialect.OffsetHeaders

        try
            run call.Offset (Props()) transfer
        with err when Session.isGone (Session.statusOf err) ->
            raise (Session.gone ctx (Session.statusOf err))

        let answer = Session.answerOf transfer
        let record = asProps (call.Entity.Data())

        let number (said: HeaderNumber) (name: string) : int64 option =
            match said with
            | PastSafe -> raise (unfit ())
            | Number number -> Some number
            | NoNumber -> Session.wholeOf (held name record)

        { Offset = number (dialect.Offset answer) "offset" |> Option.defaultValue 0L
          Size = number (dialect.Size answer) "size"
          Limit = dialect.Limit answer
          Completes = completes answer }

    /// An offset that the server states: within what was sent and the size. One behind
    /// what it acknowledged is a rewind, which no later success forgives.
    let stated (said: HeaderNumber) : int64 =
        match said with
        | PastSafe -> raise (unfit ())
        | Number at when at <= size && at <= max sent acked ->
            if at < acked then
                rewinds <- rewinds + 1L

                if attempts <= rewinds then
                    raise (
                        refused (
                            "moved its offset back behind bytes it had acknowledged, more often than the "
                            + "attempts option allows"
                        )
                    )

            acked <- max acked at
            at
        | _ -> raise (refused "answered an offset past the bytes sent or the size of the upload")

    /// The server's word completes an upload at its last byte, and is refused before it.
    let judge (said: bool option) : unit =
        if Some true = said && offset < size then
            raise (refused "marked the upload complete before its last byte")

        isComplete <- offset = size && (dialect.Complete.IsNone || Some true = said)

    let settle (at: int64) : unit =
        let digest = cursor.DigestAt(ctx, at)
        offset <- at
        state.Offset <- Some at
        state.Sha256 <- Option.toObj digest

    let reread () : unit =
        let now = read ()
        settle (stated (Number now.Offset))
        judge now.Completes

    /// Asks the server once more, where an append with the last byte left it open.
    let confirm () : unit =
        reread ()

        if not isComplete then
            raise (refused "did not confirm the upload complete")

    /// One more in a row that did not move the offset, raised once there are too many.
    let fails (failure: unit -> unit) : unit =
        failures <- failures + 1L
        attempt <- attempt + 1L

        if attempts <= failures then
            failure ()

    let failed (answer: Props) (err: exn) : unit =
        let status = Session.statusOf err
        let again () : unit = ExceptionDispatchInfo.Throw err

        if "request_aborted" = Session.codeOf err || (signalOf ctrl).IsCancellationRequested then
            again ()
        elif 400 <= status && Some true = completes answer then
            // The upload is whole, and what it was for refused it: no append changes that.
            state.Refused <- Some status
            again ()
        elif Session.isGone status then
            raise (Session.gone ctx status)
        elif not cursor.Source.Replayable then
            cursor.Spend()

            if "binary_source_spent" = Session.codeOf err then
                again ()
            else
                raise (Session.spent ctx)
        else
            fails again
            reread ()

    let moved (answer: Props) (reach: int64) : unit =
        let isLast = reach = size
        let confirms = completes answer

        let said =
            match dialect.Offset answer with
            // An answer that says only whether the upload is complete took the whole append.
            | NoNumber when not isLast && confirms.IsSome -> Number reach
            | NoNumber when not isLast || dialect.Complete.IsNone ->
                raise (refused "answered an append without the offset it reached")
            | NoNumber when Some true = confirms -> Number size
            | said -> said

        match said with
        | NoNumber -> confirm ()
        | _ ->
            let before = offset
            settle (stated said)

            if Some true = confirms then
                judge confirms

            if isLast && offset = size then
                if Some false = confirms then confirm () else isComplete <- true
                tell false
            elif offset <= before then
                fails (fun () ->
                    raise (refused "took no bytes of an append, more often than the attempts option allows"))
            else
                failures <- 0L
                tell false

    let append () : unit =
        let length = min chunk (size - offset)
        let reach = offset + length
        sent <- max sent reach

        let transfer =
            Session.transfer dialect "append" (dialect.AppendHeaders offset length (reach = size))

        transfer["total"] <- length

        let failure =
            try
                run call.Append (mapOf [ RawBody, SliceSource(cursor, offset, length) ]) transfer
                null
            with err ->
                err

        let answer = Session.answerOf transfer
        if isNull failure then moved answer reach else failed answer failure

    /// The sizes that are known of the upload, which must agree.
    let sizeOf (first: Held) : int64 =
        let known =
            [ Session.wholeOf (held "size" opts); cursor.Source.Size; state.Size; first.Size ]
            |> List.choose id

        match List.distinct known with
        | [] ->
            raise (
                ctx.MakeError(
                    "binary_source_refused",
                    "Send() needs the size of what it sends: give a source that knows it, or the size option."
                )
            )
        | [ size ] -> size
        | _ when state.IsResumed ->
            raise (
                ctx.MakeError(
                    "binary_resume_invalid",
                    "The source is not the file the session holds: their sizes differ."
                )
            )
        | _ ->
            raise (
                ctx.MakeError(
                    "binary_source_refused",
                    "The source's size, the size option and the session's size do not agree."
                )
            )

    /// A source that can be read from its start must begin with the bytes that the
    /// session holds already, as far as a digest of them was kept.
    let verify () : unit =
        match state.Sha256, state.Offset with
        | null, _
        | _, None -> ()
        | digest, Some kept when cursor.Source.Replayable && Some digest <> cursor.DigestAt(ctx, kept) ->
            raise (
                ctx.MakeError(
                    "binary_resume_invalid",
                    $"The source is not the file the session holds: its first {kept} bytes differ."
                )
            )
        | _ -> ()

    member _.Run() : unit =
        match state.Refused with
        | Some status ->
            raise (refused $"ended with HTTP {status} and takes no more bytes: open a new one")
        | None -> ()

        let first = read ()
        size <- sizeOf first

        if size < first.Offset then
            raise (refused "answered an offset past the size of the upload")

        match first.Limit with
        | Some limit when limit < least && limit < size - first.Offset ->
            raise (refused $"limits an append to {limit} bytes, below the least this SDK sends ({least})")
        | Some limit -> chunk <- min chunk limit
        | None -> ()

        state.Size <- Some size
        verify ()
        settle first.Offset
        cursor.CheckEmpty(ctx, signalOf ctrl)
        acked <- offset
        sent <- offset
        judge first.Completes

        while not isComplete do
            append ()

        tell true

/// The upload sessions of one client.
[<Sealed>]
type internal BinarySessions(settings: Props, dialects: SessionDialect list, own: Props -> unit) =
    static let digestForm = Regex(@"^[A-Za-z0-9+/]{43}=\z", RegexOptions.CultureInvariant)
    static let plugins = Map [ "tus", "session-tus"; "ietf", "session-rufh" ]

    let states = ConditionalWeakTable<IEntity, SessionState>()
    let stateOf (entity: IEntity) : SessionState = states.GetOrCreateValue entity

    let isSimple (value: obj) : bool = not (StructUtils.isnode value)

    /// At the client's base, or a server that one of the entity's operations declares.
    let isOwn (ctx: Context) (entity: string) (url: Uri) : bool =
        let origins =
            [ for op in Seq.map snd (StructUtils.items (propAt [ "entity"; entity; "op" ] ctx.Config)) do
                  for point in itemsIn (prop "points" op) do
                      for server in itemsIn (prop "servers" point) do
                          box (fst (serverUrl ctx server)) ]

        isApiOrigin ctx url.AbsoluteUri (mapOf [ "origins", listOf origins ])

    /// A token's URL is a capability, and its match can hold one.
    let register (ctx: Context) (url: Uri) (matching: Props) : unit =
        if not (isNull url) then
            registerForms ctx url

        for value in matching.Values do
            if value :? string then
                ctx.Utility.CleanAdd ctx value

    let token (call: BinarySession) : Props =
        let state = stateOf call.Entity
        let record = asProps (call.Entity.Data())

        let matching =
            mapOf
                [ match held "id" record with
                  | null -> ()
                  | id -> "id", id
                  for kv in asProps (call.Entity.Match()) |> orElse Props do
                      // Resume takes no list and no map there.
                      if isSimple kv.Value then
                          kv.Key, kv.Value ]

        let offset = defaultArg state.Offset 0L
        let size = state.Size |> Option.orElse (Session.wholeOf (held "size" record))
        register call.Ctx state.Location matching

        mapOf
            [ "binary$", "session"
              "entity", call.Entity.GetName()
              "dialect", call.Dialect
              "match", matching
              "offset", offset
              match size with
              | Some size -> "size", size
              | None -> ()
              if not (isNull state.Location) then
                  "url", state.Location.AbsoluteUri
              if state.Offset.IsSome && not (isNull state.Sha256) then
                  "sha256", state.Sha256
              match state.Refused with
              | Some status -> "refused", status
              | None -> () ]

    let resume (call: BinarySession) (given: obj) : IEntity =
        let ctx = call.Ctx
        let token = nameMap (formed given)

        let refuse (why: string) : 'a =
            raise (ctx.MakeError("binary_resume_invalid", $"The resume token {why}."))

        let matching = asProps (held "match" token)
        let size, offset = held "size" token, Session.wholeOf (held "offset" token)

        if not (isText "session" (held "binary$" token)) then
            refuse "is not an upload session's"

        if not (isNull (held "slot" token)) then
            refuse "is a binary slot's"

        if
            not (isText (call.Entity.GetName()) (held "entity" token))
            || not (isText call.Dialect (held "dialect" token))
        then
            refuse "is for another entity or dialect"

        if isNull matching || not (Seq.forall isSimple matching.Values) then
            refuse "names no record"

        if offset.IsNone || (not (isNull size) && (Session.wholeOf size).IsNone) then
            refuse "holds no whole offset and size"

        if not (isNull size) && Session.wholeOf size < offset then
            refuse "holds an offset past its size"

        match held "sha256" token with
        | null -> ()
        | :? string as digest when digestForm.IsMatch digest -> ()
        | _ -> refuse "holds a digest that is not a SHA-256 value"

        if not (isNull (held "refused" token)) then
            refuse "is of an upload that was refused: open a new one"

        let url =
            match held "url" token with
            | null -> null
            | url ->
                match absolute (textOr null url) with
                | Some url when "http" = url.Scheme || "https" = url.Scheme -> url
                | _ -> refuse "holds a session URL that is not http or https"

        if not (isNull url) then
            if "" <> url.UserInfo then
                refuse "holds a session URL with credentials in it"

            if not (isOwn ctx (call.Entity.GetName()) url || isListedHost ctx url) then
                refuse "holds a session URL on an origin this client does not reach"

        register ctx url matching
        let entity = call.Entity.Make()
        entity.Match matching |> ignore
        entity.Data matching |> ignore
        let state = stateOf entity
        state.Offset <- offset
        state.Size <- Session.wholeOf size
        state.Sha256 <- textOr null (held "sha256" token)
        state.Location <- url
        state.Origin <- if isNull url then "" else originOf url.AbsoluteUri
        state.IsResumed <- true
        entity

    let send (call: BinarySession) (given: obj) (opts: Props) (ctrl: Props) : IEntity =
        let ctx = call.Ctx
        let state = stateOf call.Entity

        let dialect =
            match dialects |> List.tryFind (fun dialect -> call.Dialect = dialect.Dialect) with
            | Some dialect -> dialect
            | None ->
                let plugin = Map.tryFind call.Dialect plugins |> Option.defaultValue "session"
                raise (inactive ctx "Send()" plugin)

        allowed ctx settings "write"

        // A session's URL is a capability that no request goes by. One on another origin
        // refuses the session all the same, but for a host that the hosts option names.
        match state.Location with
        | null -> ()
        | url when state.Origin = originOf url.AbsoluteUri || isListedHost ctx url -> ()
        | _ ->
            raise (
                ctx.MakeError(
                    "binary_redirect_refused",
                    "The upload session is on another origin, which no append reaches unless the binary "
                    + "feature's hosts option names it."
                )
            )

        let source: BinarySourceBase =
            match given with
            | :? BinarySourceBase as source -> source
            | :? string -> BinarySource.Bytes(toBytes given)
            | _ when isBytes given -> BinarySource.Bytes(toBytes given)
            | _ ->
                raise (
                    ctx.MakeError(
                        "binary_source_refused",
                        "Send() takes bytes, a string or a source built by BinarySource."
                    )
                )

        let cursor = SourceCursor source

        try
            Upload(call, dialect, own, settings, state, cursor, opts, ctrl).Run()
        finally
            cursor.Release()

        call.Entity

    /// A create of a session's entity says where the session is.
    member _.Done(ctx: Context) : unit =
        match ctx.Entity with
        | :? IBinarySession when "create" = ctx.Op.Name && not (isNull ctx.Result) && ctx.Result.Ok ->
            let state = stateOf ctx.Entity
            let location = Response.HeaderValue(ctx.Result.Headers, "location")

            match absolute ctx.Spec.Url with
            | None -> ()
            | Some from ->
                state.Origin <- originOf from.AbsoluteUri

                match (if "" = location then None else relativeTo from location) with
                | None -> ()
                | Some next ->
                    state.Location <- next

                    // The session keeps this URL, so its mask outlives the call that met it.
                    if state.Origin <> originOf next.AbsoluteUri then
                        registerForms ctx next
        | _ -> ()

    /// Made for each call, as it holds the entity.
    member _.Driver(call: BinarySession) : IBinarySessionDriver =
        { new IBinarySessionDriver with
            member _.Send(source, opts, ctrl) = send call source opts ctrl
            member _.Token() = token call
            member _.Resume given = resume call given }
