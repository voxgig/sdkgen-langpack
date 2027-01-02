// ProjectName SDK feature: binary - an entity's bytes moved through its binary handle:
// ranges, conditional requests, verified downloads into memory or a plugin's sink,
// uploads from any source, progress and cancellation. Each call is one run of the
// entity's own operation.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Runtime.CompilerServices
open System.Text
open System.Text.RegularExpressions
open ProjectNameSdk
open ProjectNameSdk.Util

/// The name that a server gives a file, which a path is made of.
[<RequireQualifiedAccess>]
module internal FileName =
    let private reserved =
        Regex(
            @"^(con|prn|aux|nul|com[0-9]|lpt[0-9])(\.|\z)",
            RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant
        )

    /// Controls, separators of lines, marks of format (those that turn a text's
    /// direction and those of no width among them), and what a file system reserves.
    let private isUnsafe (rune: Rune) : bool =
        rune.Value <= 0x1f
        || (0x7f <= rune.Value && rune.Value <= 0x9f)
        || 0x2028 = rune.Value
        || 0x2029 = rune.Value
        || UnicodeCategory.Format = Rune.GetUnicodeCategory rune
        || (rune.IsAscii && ":*?\"<>|".Contains(char rune.Value))

    /// Safe to join to a directory: the base name, and never a dotfile, `.` or `..`.
    let safe (name: string) : string option =
        let kept = StringBuilder()

        for rune in (Array.last (name.Split('/', '\\'))).EnumerateRunes() do
            if not (isUnsafe rune) then
                kept.Append(rune.ToString()) |> ignore

        let name = kept.ToString().TrimStart('.').TrimEnd('.', ' ')

        if Seq.forall (fun letter -> '.' = letter || Char.IsWhiteSpace letter) name then
            None
        else
            Some(cutUtf8 (if reserved.IsMatch name then "_" + name else name) 255)

    /// The parameters after a Content-Disposition type, by lowercase name: each value a
    /// token or a quoted string, so a quoted value never holds a parameter. The first of
    /// a repeated name counts.
    let parameters (header: string) : Map<string, string> =
        let rec quoted (value: StringBuilder) (at: int) : struct (string * int) =
            if header.Length <= at || '"' = header[at] then
                struct (value.ToString(), at)
            else
                let at = if '\\' = header[at] && at + 1 < header.Length then at + 1 else at
                quoted (value.Append header[at]) (at + 1)

        let rec from (found: Map<string, string>) (at: int) : Map<string, string> =
            match (if at < 0 then -1 else header.IndexOf('=', at + 1)) with
            | -1 -> found
            | equals ->
                // A semicolon before the equals sign begins another parameter.
                let start = header.LastIndexOf(';', equals) + 1
                let name = lower (header.Substring(start, equals - start).Trim())
                let rest = header.Substring(equals + 1)
                let begins = equals + 1 + rest.Length - rest.TrimStart(' ', '\t').Length

                let struct (value, ends) =
                    if begins < header.Length && '"' = header[begins] then
                        quoted (StringBuilder()) (begins + 1)
                    else
                        match header.IndexOf(';', begins) with
                        | -1 -> struct (header.Substring(begins).Trim(), header.Length)
                        | ends -> struct (header.Substring(begins, ends - begins).Trim(), ends)

                from (if found.ContainsKey name then found else Map.add name value found) (header.IndexOf(';', ends))

        from Map.empty (header.IndexOf ';')

    let private extended =
        Regex("^utf-8'[^']*'(.*)\\z", RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant)

    let private brokenEscape = Regex("%(?![0-9A-Fa-f]{2})", RegexOptions.CultureInvariant)
    let private escapes = Regex("(?:%[0-9A-Fa-f]{2})+", RegexOptions.CultureInvariant)
    let private strict = UTF8Encoding(false, true)

    let private decoded (text: string) : string option =
        try
            if brokenEscape.IsMatch text then
                None
            else
                Some(
                    escapes.Replace(
                        text,
                        fun (run: Match) -> strict.GetString(Convert.FromHexString(run.Value.Replace("%", "")))
                    )
                )
        with :? ArgumentException ->
            None

    /// RFC 6266: an extended `filename*` wins over a plain `filename`. One that is no
    /// UTF-8 falls back to it.
    let stated (header: string) : string option =
        let given = parameters header

        let wide =
            Map.tryFind "filename*" given
            |> Option.map extended.Match
            |> Option.filter _.Success
            |> Option.bind (fun found -> decoded found.Groups[1].Value)

        match wide with
        | Some name -> safe name
        | None -> Map.tryFind "filename" given |> Option.bind safe

/// The part of a file that a call asks for: `{ start, length }`, or `{ last }` of its
/// bytes.
[<RequireQualifiedAccess>]
module private Part =
    let taken (ctx: Context) (given: obj) : Props =
        let asked = asProps (formed given)

        let whole (least: int64) (name: string) : int64 option =
            match wholeFrom least (held name asked) -1L with
            | -1L -> None
            | number -> Some number

        let isAbsent (name: string) : bool = isNull (held name asked)

        match whole 0L "start", whole 1L "length", whole 1L "last" with
        | None, None, Some last when isAbsent "start" && isAbsent "length" -> mapOf [ "last", last ]
        | Some start, Some length, None when isAbsent "last" && start <= MaxSafeInteger - length + 1L ->
            mapOf [ "start", start; "length", length ]
        | _ ->
            raise (
                ctx.MakeError(
                    "binary_range_invalid",
                    "A range is { start, length } or { last }, in whole bytes, with length and last at least 1."
                )
            )

    let text (range: Props) : string =
        match held "last" range with
        | null ->
            let start, length = toLong (held "start" range), toLong (held "length" range)
            $"{start}-{start + length - 1L}"
        | last -> $"-{toLong last}"

/// Where a download's bytes go, made once its answer is known to be the file.
type private SinkMaker = Context -> Props -> ISink

[<AllowNullLiteral>]
type BinaryFeature() =
    inherit BaseFeature(Name = "binary", Version = "0.1.0")

    let mutable options = Props()
    let mutable streams: StreamPlugin option = None
    let mutable files: FsPlugin option = None
    let mutable digests: (string -> IHasher) option = None
    let mutable resumes: ResumePlugin option = None
    let mutable dialects: SessionDialect list = []
    let mutable sessions: BinarySessions option = None

    // The records that this feature made: a caller's own control is not one.
    let mine = ConditionalWeakTable<Props, obj>()

    // By entity and slot: what the last whole transfer was, and the last kept partial.
    let infos = ConditionalWeakTable<IEntity, Dictionary<string, Props>>()
    let tokens = ConditionalWeakTable<IEntity, Dictionary<string, Props>>()

    let own (transfer: Props) : unit = mine.AddOrUpdate(transfer, null)
    let isMine (transfer: Props) : bool = not (isNull transfer) && fst (mine.TryGetValue transfer)

    let keep (kept: ConditionalWeakTable<IEntity, Dictionary<string, Props>>) entity (slot: string) (record: Props) =
        let slots = kept.GetOrCreateValue entity
        lock slots (fun () -> slots[slot] <- record)

    let keptOf (kept: ConditionalWeakTable<IEntity, Dictionary<string, Props>>) entity (slot: string) : Props =
        match kept.TryGetValue entity with
        | true, slots ->
            lock slots (fun () ->
                match slots.TryGetValue slot with
                | true, record -> asProps (copied record)
                | _ -> null)
        | _ -> null

    /// A call forgets the slot's token only where it is that call's own partial.
    let dropToken (entity: IEntity) (slot: string) (part: string) : unit =
        match tokens.TryGetValue entity with
        | true, slots ->
            lock slots (fun () ->
                match slots.TryGetValue slot with
                | true, token when isText part (held "part" token) -> slots.Remove slot |> ignore
                | _ -> ())
        | _ -> ()

    let isOn (name: string) : bool = not (isFalse (held name options))

    let needed (call: BinaryCall) (plugin: 'P option) (name: string) (what: string) : 'P =
        match plugin with
        | Some plugin -> plugin
        | None -> raise (inactive call.Ctx what name)

    /// How a request moves bytes, and null where it moves none.
    let movesOf (ctx: Context) : string =
        let isBinary (part: string) =
            isText "raw" (propAt [ part; "kind" ] ctx.Point)
            && isTrue (propAt [ part; "binary" ] ctx.Point)

        if isBinary "response" && not (isNull ctx.Transfer) then
            "read"
        elif isBinary "body" || (not (isNull ctx.Sources) && 0 < ctx.Sources.Count) then
            "write"
        else
            null

    // ---- the record of one call

    let transferOf (call: BinaryCall) (opts: Props) (ctrl: Props) : Props =
        let transfer =
            mapOf
                [ "slot", call.Slot
                  "direction", call.Direction
                  "count", 0L
                  "attempt", 0L
                  for name in [ "ifMatch"; "ifNoneMatch" ] do
                      match held name opts with
                      | :? string as tag -> name, tag
                      | _ -> () ]

        let report = reporter ctrl

        let due (isLast: bool) =
            report isLast (fun () ->
                mapOf
                    [ "slot", call.Slot
                      "direction", call.Direction
                      "count", counted "count" transfer
                      "total", held "total" transfer
                      "attempt", counted "attempt" transfer
                      "restarted",
                      (held "restarted" transfer
                       |> orElse (fun () -> box (1L < counted "attempt" transfer))) ])

        transfer["due"] <- due
        own transfer
        transfer

    let withTransfer (ctrl: Props) (transfer: Props) : Props =
        let ctrl = shallow ctrl
        ctrl["transfer"] <- transfer
        ctrl

    /// The record is kept before the last report, which may read it.
    let finish (call: BinaryCall) (transfer: Props) : unit =
        match asProps (held "info" transfer) with
        | null -> ()
        | info -> keep infos call.Entity call.Slot info

        tick transfer true

    /// An upload whose body went from memory counts its bytes as sent once the answer
    /// arrives, before anything records the count.
    let sent (transfer: Props) : unit =
        if 0L = counted "attempt" transfer then
            transfer["attempt"] <- 1L
            transfer["count"] <- counted "total" transfer

    // ---- a download

    /// The digest to hold the file to, of those that its answer states.
    let digestOf (ctx: Context) (answer: FileAnswer) (transfer: Props) (isCoded: bool) (info: Props) =
        let isPart = 206 = answer.Status

        let offered =
            match offeredDigest (answer.Header "content-digest") with
            | NoDigest when not isPart -> offeredDigest (answer.Header "repr-digest")
            | offered -> offered

        let isRequired = isTrue (held "requireDigest" options)

        let refuseNone (why: string) =
            // Of the rest of a file the resume plugin asks for a digest of the whole.
            if isRequired && not (isPart && not (isNull (held "resumeFrom" transfer))) then
                raise (
                    ctx.MakeError(
                        "binary_digest_required",
                        $"The server {why}, and this SDK requires one (option "
                        + SdkOption.featurePath "binary" "requireDigest"
                        + ")."
                    )
                )

        // Both fields cover the coded bytes (RFC 9530), and a coded answer reaches the
        // SDK decoded: neither can be compared.
        match offered with
        | _ when isCoded ->
            refuseNone "answered a coded file, whose digest cannot be verified"

            match offered with
            | Offered digest ->
                info["digest"] <- mapOf [ "algorithm", digest.Algorithm; "verified", false; "reason", "coded" ]
            | _ -> ()

            None
        | Malformed algorithm -> raise (malformedDigest ctx algorithm)
        | NoDigest ->
            refuseNone "offered no SHA-256 or SHA-512 digest"
            None
        | Offered digest ->
            if digests.IsNone && isRequired then
                raise (inactive ctx "A digest" "digest")

            info["digest"] <- mapOf [ "algorithm", digest.Algorithm; "verified", false ]
            if digests.IsNone then None else Some digest

    /// The checks that an answer must pass before a byte of it is taken, and what its
    /// body must then add up to.
    let expect (ctx: Context) (answer: FileAnswer) (transfer: Props) (isMemory: bool) : Expect =
        let headers = answer.Response.Headers
        let info = mapOf [ "status", answer.Status ]
        transfer["status"] <- answer.Status
        transfer["info"] <- info

        // Any other answer is its status's error, before a sink exists.
        if 200 <> answer.Status && 206 <> answer.Status then
            raise (ctx.MakeError("request_status", $"request: {answer.Status}: {answer.Response.StatusText}"))

        info["type"] <- answeredFile ctx headers (isOn "identity")
        let isCoded = "" <> contentCoding headers

        match answer.Header "etag" with
        | "" -> ()
        | etag -> info["etag"] <- etag

        FileName.stated (answer.Header "content-disposition")
        |> Option.iter (fun name -> info["name"] <- name)

        let declared =
            match headerNumber headers "content-length" with
            | _ when isCoded -> None
            | PastSafe ->
                raise (
                    ctx.MakeError(
                        "binary_too_large",
                        "response: body declares a length that does not fit a safe integer"
                    )
                )
            | Number length -> Some length
            | NoNumber -> None

        let range = asProps (held "range" transfer)

        let length =
            if 206 = answer.Status then
                match contentRange (answer.Header "content-range") with
                | Some answered when isRangeAnswered range (Some answered) ->
                    let span = mapOf [ "start", answered.First; "end", answered.Last ]
                    info["range"] <- span

                    answered.Total
                    |> Option.iter (fun total ->
                        span["total"] <- total
                        info["size"] <- total)

                    Some(answered.Last - answered.First + 1L)
                | _ when not (isNull (held "resumeFrom" transfer)) ->
                    raise (
                        ctx.MakeError(
                            "binary_resume_invalid",
                            "The resume token does not fit this download: the server answered a range other "
                            + "than the rest of the file."
                        )
                    )
                | _ ->
                    let asked =
                        if isNull range then
                            "part of a file where the whole was asked for."
                        else
                            $"a range other than the one asked for ({Part.text range})."

                    raise (ctx.MakeError("binary_truncated", "The server answered " + asked))
            elif not (isNull range) && not (isTrue (held "acceptWhole" transfer)) then
                raise (
                    ctx.MakeError(
                        "binary_range_ignored",
                        "The server answered the whole file where a range was asked for; pass acceptWhole: true "
                        + "to take it."
                    )
                )
            else
                declared |> Option.iter (fun length -> info["size"] <- length)
                declared

        transfer["total"] <- length |> Option.map box |> Option.toObj
        let most = maxBuffer ctx
        let bound = SdkOption.path "limit.buffer"

        match length with
        | Some length when isMemory && most < length ->
            raise (
                ctx.MakeError("binary_too_large", $"response: body of {length} bytes exceeds {bound} ({most} bytes)")
            )
        | _ -> ()

        let digest = digestOf ctx answer transfer isCoded info

        { Length = length
          Cap =
            if isMemory then Some most
            elif length.IsNone then Some(wholeOr (held "maxBytes" options) 1073741824L)
            else None
          CapName = if isMemory then bound else SdkOption.featurePath "binary" "maxBytes"
          Digest = digest
          IsCoded = isCoded }

    /// The body's chunks, counted and hashed as they pass. The last read fails where the
    /// count or the digest is not what the answer declared.
    let verified (ctx: Context) (answer: FileAnswer) (transfer: Props) (expect: Expect) : seq<byte[]> =
        let count () = counted "count" transfer

        let advance (chunks: IEnumerator<byte[]>) : bool =
            try
                chunks.MoveNext()
            with err ->
                raise (bodyFailure ctx err (count ()) expect.Length)

        let check (isEnded: bool) : unit =
            lengthFailure ctx (count ()) expect.Length isEnded |> Option.iter raise

            match expect.Cap with
            | Some cap when cap < count () ->
                raise (
                    ctx.MakeError(
                        "binary_too_large",
                        $"response: body is longer than {expect.CapName} ({cap} bytes)"
                    )
                )
            | _ -> ()

        seq {
            let hashing =
                Option.map2 (fun hasher (digest: StatedDigest) -> hasher digest.Algorithm, digest) digests expect.Digest

            transfer["attempt"] <- counted "attempt" transfer + 1L
            transfer["count"] <- 0L
            use chunks = answer.Chunks.GetEnumerator()

            while advance chunks do
                let chunk = chunks.Current
                transfer["count"] <- count () + chunk.LongLength
                check false
                hashing |> Option.iter (fun (hash: IHasher, _) -> hash.Update chunk)
                tick transfer false
                chunk

            check true

            match hashing with
            | Some(hash, digest) when hash.Digest() <> digest.Value ->
                raise (
                    ctx.MakeError("binary_digest_mismatch", $"The file does not match its {digest.Algorithm} digest.")
                )
            | Some _ -> (asProps (propAt [ "info"; "digest" ] transfer))["verified"] <- true
            | None -> ()
        }

    /// A Stream() completes its operation before it is read, so a failure while it is
    /// read takes the operation's prefix here, as any other call's does.
    let reported (ctx: Context) (chunks: seq<byte[]>) : seq<byte[]> =
        let prefix =
            "ProjectNameSDK: "
            + (if isNull ctx.Op || "" = ctx.Op.Name then "unknown operation" else ctx.Op.Name)
            + ": "

        let advance (chunks: IEnumerator<byte[]>) : bool =
            try
                chunks.MoveNext()
            with :? ProjectNameError as err when not (err.Message.StartsWith(prefix, StringComparison.Ordinal)) ->
                err.SetMessage(prefix + err.Message)
                reraise ()

        seq {
            use chunks = chunks.GetEnumerator()

            while advance chunks do
                chunks.Current
        }

    let receive (transfer: Props) (isMemory: bool) (sink: SinkMaker option) (ctx: Context) (response: Response) =
        let answer = FileAnswer(ctx, response)
        let expected = answer.Guard(fun () -> expect ctx answer transfer isMemory)

        match sink with
        | None ->
            transfer["chunks"] <- (reported ctx (verified ctx answer transfer expected)).GetEnumerator()
            transfer["release"] <- answer.Release
        | Some sink ->
            let out = answer.Guard(fun () -> sink ctx transfer)

            match resumes, out with
            | Some plugin, (:? IPartSink as part) ->
                let slot = textOr "" (held "slot" transfer)
                let entity = ctx.Entity

                let env =
                    { Options = options
                      Hasher = digests
                      Expect = fun answer -> expect ctx answer transfer false
                      KeepToken = keep tokens entity slot
                      DropToken = dropToken entity slot }

                plugin.Receive env ctx answer transfer expected part
            | _ ->
                try
                    for chunk in verified ctx answer transfer expected do
                        out.Write chunk

                    out.Commit()
                with _ ->
                    try
                        out.Abort()
                    with _ ->
                        ()

                    answer.Release()
                    reraise ()

    let read (call: BinaryCall) opts ctrl (isMemory: bool) (sink: SinkMaker option) (more: Props) : Props =
        allowed call.Ctx options call.Direction

        let range =
            match held "range" opts with
            | null -> null
            | given -> Part.taken call.Ctx given

        let transfer = transferOf call opts ctrl

        if not (isNull range) then
            transfer["range"] <- range

        transfer["acceptWhole"] <- isTrue (held "acceptWhole" opts)
        transfer["keepPartial"] <- isTrue (held "keepPartial" opts)

        if sink.IsNone then
            transfer["streamed"] <- true

        for kv in more do
            transfer[kv.Key] <- kv.Value

        transfer["receive"] <- receive transfer isMemory sink
        call.Run call.Select (withTransfer ctrl transfer) |> ignore

        if sink.IsSome then
            finish call transfer

        transfer

    /// A download kept in memory, joined once it is whole.
    let inMemory: SinkMaker =
        fun _ transfer ->
            let chunks = new MemoryStream()

            { new ISink with
                member _.Write chunk = chunks.Write(chunk, 0, chunk.Length)
                member _.Commit() = transfer["bytes"] <- chunks.ToArray()
                member _.Abort() = chunks.SetLength 0L }

    /// The Repr-Digest of an upload, whose source is read once for it alone.
    let uploadDigest (call: BinaryCall) (source: obj) (algorithm: obj) : string =
        let hasher = needed call digests "digest" "Put() with a digest"

        let refuse (why: string) : exn =
            call.Ctx.MakeError("binary_source_refused", why)

        if not (isText "sha-256" algorithm || isText "sha-512" algorithm) then
            raise (refuse "A digest is sha-256 or sha-512.")

        let content: BinarySourceBase =
            match source with
            | :? BinarySourceBase as source -> source
            | :? string -> BinarySource.Bytes(toBytes source)
            | _ when isBytes source -> BinarySource.Bytes(toBytes source)
            | _ -> null

        if isNull content || not content.Replayable then
            raise (refuse "A digest is sent only for a source that can be read twice: bytes or a file.")

        let hash = hasher (string algorithm)

        for chunk in content.Open call.Ctx do
            hash.Update chunk

        $"{algorithm}=:{hash.Digest()}:"

    /// Set by the generated configuration: the plugins that the model switches on.
    member val internal Plugins: BinaryPlugin list = [] with get, set

    override this.Init(ctx, given) =
        options <- given |> orElse Props

        for plugin in this.Plugins do
            match plugin with
            | Streams plugin -> streams <- Some plugin
            | Files plugin -> files <- Some plugin
            | Digests plugin -> digests <- Some plugin
            | Resumes plugin -> resumes <- Some plugin
            | Sessions plugin -> dialects <- plugin :: dialects

        sessions <- Some(BinarySessions(options, dialects, own))
        ctx.Client.Binary <- this

    /// A plain operation that moves bytes is held to the switches too. A transfer of this
    /// feature's gets its headers.
    override _.PreRequest ctx =
        let transfer = ctx.Transfer

        match movesOf ctx with
        | way when not (isNull way) && isFalse (held way options) -> ctx.Out["request"] <- denied ctx way
        | _ when isMine transfer && not (isNull ctx.Spec) ->
            let headers = ctx.Spec.Headers
            let isRead = isText "read" (held "direction" transfer)

            let set (name: string) (value: obj) =
                if not (isNull value) then
                    for given in List.ofSeq headers.Keys do
                        if name = lower given then
                            headers.Remove given |> ignore

                    headers[name] <- textOf value

            for name, value in entriesOf (asProps (propAt [ "session"; "headers" ] transfer) |> orElse Props) do
                set name value

            if isRead then
                match asProps (held "range" transfer) with
                | null -> ()
                | range -> set "range" ("bytes=" + Part.text range)

                if isOn "identity" then
                    set "accept-encoding" "identity"

                set "if-range" (held "ifRange" transfer)
            else
                set "repr-digest" (held "reprDigest" transfer)

            set "if-match" (held "ifMatch" transfer)
            set "if-none-match" (held "ifNoneMatch" transfer)
        | _ -> ()

    /// What an upload's answer says of the stored version.
    override _.PreDone ctx =
        let transfer = ctx.Transfer
        let result = ctx.Result
        Session.keepAnswer transfer (if isNull result then null else result.Headers)
        sessions |> Option.iter (fun sessions -> sessions.Done ctx)

        if isMine transfer && isText "write" (held "direction" transfer) then
            sent transfer
            let status = if isNull result then -1 else result.Status
            transfer["status"] <- status

            transfer["info"] <-
                mapOf
                    [ "status", status
                      "size", counted "count" transfer
                      match (if isNull result then "" else Response.HeaderValue(result.Headers, "etag")) with
                      | "" -> ()
                      | etag -> "etag", etag ]

    interface IBinaryTransfers with
        member _.Has plugin =
            match plugin with
            | "stream" -> streams.IsSome
            | "fs" -> files.IsSome
            | "digest" -> digests.IsSome
            | "resume" -> resumes.IsSome
            | _ -> dialects |> List.exists (fun dialect -> plugin = dialect.Plugin)

        member _.Source(ctx, kind, from, size, name, mediatype) =
            match kind, streams, files with
            | "stream", Some plugin, _ -> plugin.Source ctx from size name mediatype
            | _, _, Some plugin -> plugin.Source ctx (textOr null from) name mediatype
            | _ -> raise (inactive ctx $"BinarySource of a {kind}" (if "stream" = kind then "stream" else "fs"))

        member _.Bytes(call, opts, ctrl) =
            match held "bytes" (read call opts ctrl true (Some inMemory) (Props())) with
            | :? (byte[]) as data -> data
            | _ -> Array.empty

        member _.Stream(call, opts, ctrl) =
            let plugin = needed call streams "stream" "Stream()"
            let transfer = read call opts ctrl false None (Props())

            match asProps (held "info" transfer) with
            | null -> ()
            | info -> keep infos call.Entity call.Slot info

            match held "chunks" transfer with
            | :? IEnumerator<byte[]> as chunks -> plugin.Readable chunks transfer
            | _ -> plugin.Readable (Seq.empty.GetEnumerator()) transfer

        member _.Pipe(call, sink, opts, ctrl) =
            let plugin = needed call streams "stream" "Pipe()"
            let target = plugin.Sink call.Ctx sink
            read call opts ctrl false (Some(fun _ _ -> target)) (Props()) |> ignore

        member _.Save(call, path, opts, ctrl) =
            let plugin = needed call files "fs" "Save()"
            allowed call.Ctx options call.Direction

            // The token is checked against this call before any file is touched.
            let token =
                match held "resume" opts with
                | null -> null
                | given -> (needed call resumes "resume" "Save() with a resume token").Check call given

            let overwrite = isTrue (held "overwrite" opts)
            let file = plugin.Target call.Ctx path overwrite

            if isNull token then
                read call opts ctrl false (Some(fun ctx _ -> plugin.Sink ctx file overwrite None)) (Props())
                |> ignore
            else
                use kept = plugin.ResumePart call.Ctx file token
                let start = toLong (held "offset" token)
                let rest = toLong (held "size" token) - start
                let opts = shallow opts
                opts["range"] <- mapOf [ "start", start; "length", rest ]
                opts["acceptWhole"] <- true

                read
                    call
                    opts
                    ctrl
                    false
                    (Some(fun ctx _ -> plugin.Sink ctx file overwrite (Some kept)))
                    (mapOf [ "ifRange", held "etag" token; "resumeFrom", token ])
                |> ignore

        member _.SaveInto(call, dir, opts, ctrl) =
            let plugin = needed call files "fs" "SaveInto()"
            allowed call.Ctx options call.Direction

            if not (isNull (held "resume" opts)) then
                raise (
                    call.Ctx.MakeError(
                        "binary_resume_invalid",
                        "SaveInto() takes no resume token: resume with Save() and the path the partial belongs to."
                    )
                )

            let folder = plugin.Folder call.Ctx dir

            let into (ctx: Context) (transfer: Props) : ISink =
                let given = textOr null (propAt [ "info"; "name" ] transfer)

                let name =
                    match given, held "name" opts with
                    | null, (:? string as own) -> FileName.safe own
                    | null, _ -> None
                    | name, _ -> Some name

                match name with
                | None ->
                    raise (
                        ctx.MakeError(
                            "binary_path_refused",
                            "The server gave no usable file name, and SaveInto() was given none in its name option."
                        )
                    )
                | Some name ->
                    // overwrite is the caller's say over the caller's own name only.
                    let overwrite = isNull given && isTrue (held "overwrite" opts)

                    let file =
                        try
                            plugin.Target ctx (plugin.Inside ctx folder name) overwrite
                        with :? ProjectNameError as err when not (isNull given) && "binary_exists" = err.Code ->
                            raise (
                                ctx.MakeError(
                                    "binary_exists",
                                    $"The server named the file \"{name}\", and a file of that name exists: a name "
                                    + "the server gives never replaces a file."
                                )
                            )

                    plugin.Sink ctx file overwrite None

            read call opts ctrl false (Some into) (Props()) |> ignore

        member _.Put(call, source, opts, ctrl) =
            allowed call.Ctx options call.Direction
            let transfer = transferOf call opts ctrl

            let size =
                match source with
                | :? BinarySourceBase as source -> source.Size
                | _ when isBytes source -> Some (toBytes source).LongLength
                | _ -> None

            transfer["total"] <- size |> Option.map box |> Option.toObj

            match held "digest" opts with
            | null -> ()
            | algorithm -> transfer["reprDigest"] <- uploadDigest call source algorithm

            let args = shallow call.Select
            args[RawBody] <- source
            call.Run args (withTransfer ctrl transfer) |> ignore
            sent transfer
            finish call transfer

        member _.Info(entity, slot) = keptOf infos entity slot
        member _.Token(entity, slot) = keptOf tokens entity slot

        member _.Session session =
            match sessions with
            | Some sessions -> sessions.Driver session
            | None -> null
