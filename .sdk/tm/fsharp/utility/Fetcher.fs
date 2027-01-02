// ProjectName SDK utility: fetcher - the transport: HttpClient's, or the one that
// the system.fetch option gives.

[<AutoOpen>]
module ProjectNameSdk.Util.Fetcher

open System
open System.Collections
open System.Collections.Concurrent
open System.Collections.Generic
open System.Globalization
open System.IO
open System.IO.Compression
open System.Net
open System.Net.Http
open System.Net.Http.Headers
open System.Net.Security
open System.Net.Sockets
open System.Security.Cryptography
open System.Security.Cryptography.X509Certificates
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open System.Threading
open System.Threading.Tasks
open ProjectNameSdk

// ---- trust

/// The tls option: a certificate's SHA-256, and a PEM trusted as the authority,
/// each "" where it is unset.
type internal Trust = { Pin: string; Authority: string }

let private fingerprint = Regex(@"^[0-9a-f]{64}\z", RegexOptions.CultureInvariant)

let internal tlsTrust (ctx: Context) : Trust option =
    let text (id: string) = (SdkOption.text ctx id).Trim()

    if isNull ctx || isNull ctx.Client then
        None
    else
        match text "tls.fingerprint", text "tls.ca" with
        | "", "" -> None
        | given, authority ->
            let given = lower given

            let pin =
                (if given.StartsWith("sha256:", StringComparison.Ordinal) then
                     given.Substring 7
                 else
                     given)
                    .Replace(":", "")

            if "" <> given && not (fingerprint.IsMatch pin) then
                raise (
                    ctx.MakeError(
                        "fetch_tls",
                        SdkOption.path "tls.fingerprint" + " is not a SHA-256 fingerprint of 64 hex digits"
                    )
                )

            Some { Pin = pin; Authority = authority }

/// Verification is replaced, never dropped: under a pin the certificate must be the
/// pinned one, which stands in for the trust store, and its name and dates are still
/// checked. An authority given is the only one.
let private trustCheck (trust: Trust) : X509Certificate2 -> X509Chain -> SslPolicyErrors -> bool =
    let roots = X509Certificate2Collection()

    if "" <> trust.Authority then
        roots.ImportFromPem trust.Authority

    let isAnchored (cert: X509Certificate2) (chain: X509Chain) =
        use anchored = new X509Chain()
        let policy = anchored.ChainPolicy
        policy.TrustMode <- X509ChainTrustMode.CustomRootTrust
        policy.CustomTrustStore.AddRange roots
        policy.RevocationMode <- X509RevocationMode.NoCheck

        if not (isNull chain) then
            for element in chain.ChainElements do
                policy.ExtraStore.Add element.Certificate |> ignore

        anchored.Build cert

    let isPinned (cert: X509Certificate2) =
        let now = DateTime.Now

        trust.Pin = lower (Convert.ToHexString(SHA256.HashData cert.RawData))
        && cert.NotBefore <= now
        && now <= cert.NotAfter

    let unnamed =
        SslPolicyErrors.RemoteCertificateNotAvailable
        ||| SslPolicyErrors.RemoteCertificateNameMismatch

    fun cert chain errors ->
        not (isNull cert)
        && SslPolicyErrors.None = (errors &&& unnamed)
        && ("" = trust.Authority || isAnchored cert chain)
        && ("" = trust.Pin || isPinned cert)

// ---- clients

/// What gzip data ends with once `closing` follows it, where every member of it is
/// whole. The bytes stand twice, so that the closing member does not hold them as
/// they come out.
let private ending =
    let half = RandomNumberGenerator.GetBytes 16
    Array.append half half

let private closing =
    use held = new MemoryStream()
    let gzip = new GZipStream(held, CompressionLevel.Optimal)
    gzip.Write(ending, 0, ending.Length)
    gzip.Dispose()
    held.ToArray()

/// A stream, then the closing member.
[<Sealed>]
type private Closed(source: Stream) =
    inherit ReadStream()
    let mutable at = -1

    member _.Ended = 0 <= at

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        let n = if at < 0 then source.Read(buffer, offset, count) else 0

        if 0 < n || 0 = count then
            n
        else
            at <- max 0 at
            let size = min count (closing.Length - at)
            Array.blit closing at buffer offset size
            at <- at + size
            size

    override _.Dispose(disposing: bool) =
        if disposing then
            source.Dispose()

        base.Dispose disposing

/// Gzip data, decoded. .NET's own decoder takes data that stops early for whole, so
/// what is left once its source has ended is given only after a look at the end. It
/// also ends the program where another thread frees it in use, as a cancelled request
/// would, so whoever lets go of this lets go of the source alone.
[<Sealed>]
type private GzipBody(source: Stream) =
    inherit ReadStream()
    let sent = new Closed(source)
    let decoder = new GZipStream(sent, CompressionMode.Decompress)
    let mutable rest: MemoryStream = null

    override _.Read(buffer: byte[], offset: int, count: int) : int =
        let n = if isNull rest then decoder.Read(buffer, offset, count) else 0

        if isNull rest && sent.Ended then
            let last = new MemoryStream()
            last.Write(buffer, offset, n)
            decoder.CopyTo last
            decoder.Dispose()
            let size = int last.Length - ending.Length

            if size < 0 || not (last.GetBuffer().AsSpan(size, ending.Length).SequenceEqual ending) then
                raise (IOException "The gzip data of the body broke off.")

            last.SetLength(int64 size)
            last.Position <- 0L
            rest <- last

        if isNull rest then n else rest.Read(buffer, offset, count)

    override _.Dispose(disposing: bool) =
        if disposing then
            source.Dispose()

        base.Dispose disposing

let private isGzip (coding: string) : bool = "gzip" = lower coding

/// The content that HttpClient's own decoder would make of an encoded one: without
/// the coding that is undone, and without the length of what was sent.
let private decoded (content: HttpContent) : HttpContent =
    let codings = List.ofSeq content.Headers.ContentEncoding

    match List.tryLast codings with
    | Some coding when isGzip coding ->
        let plain = new StreamContent(new GzipBody(content.ReadAsStream()))

        for header in content.Headers do
            if not (List.contains (lower header.Key) [ "content-encoding"; "content-length" ]) then
                plain.Headers.TryAddWithoutValidation(header.Key, header.Value) |> ignore

        for coding in List.truncate (codings.Length - 1) codings do
            plain.Headers.ContentEncoding.Add coding

        plain
    | _ -> content

let private arrival = HttpRequestOptionsKey<HttpResponseMessage -> unit> "arrival"

/// HttpClient reads the body of a record request whole before it answers. Whoever
/// sent the request sees the headers first, and may take the body from it unread.
[<Sealed>]
type private ArrivalHandler(inner: HttpMessageHandler, decodes: bool) =
    inherit DelegatingHandler(inner)

    override _.Send(request, token) =
        let accepted = request.Headers.AcceptEncoding

        if decodes && not (accepted |> Seq.exists (fun one -> isGzip one.Value)) then
            accepted.Add(StringWithQualityHeaderValue "gzip")

        let response = base.Send(request, token)

        if decodes then
            response.Content <- decoded response.Content

        match request.Options.TryGetValue arrival with
        | true, arrived -> arrived response
        | _ -> ()

        response

/// What of a request chooses the HttpClient that sends it.
type private Route =
    { Proxy: string
      Trust: Trust option
      File: bool }

/// The connection to a proxy of https. The platform's trust judges its certificate:
/// the client's own belongs to the API.
let private secured (host: string) (ctx: SocketsHttpConnectionContext) (token: CancellationToken) : Task<Stream> =
    task {
        let client = new TcpClient(NoDelay = true)

        try
            do! client.ConnectAsync(ctx.DnsEndPoint.Host, ctx.DnsEndPoint.Port, token)
            let stream = new SslStream(client.GetStream())
            do! stream.AuthenticateAsClientAsync(SslClientAuthenticationOptions(TargetHost = host), token)
            return stream :> Stream
        with err ->
            client.Dispose()
            return raise err
    }

let private useProxy (handler: SocketsHttpHandler) (url: string) (trusts: bool) : unit =
    let proxy = WebProxy url
    let address = proxy.Address

    // .NET passes over the user and the password that a proxy's URL holds.
    if "" <> address.UserInfo then
        let parts = address.UserInfo.Split(':', 2) |> Array.map Uri.UnescapeDataString
        proxy.Credentials <- NetworkCredential(parts[0], String.Concat(Array.skip 1 parts))

    if trusts && address.Scheme = Uri.UriSchemeHttps then
        proxy.Address <- UriBuilder(address, Scheme = Uri.UriSchemeHttp).Uri
        handler.ConnectCallback <- fun ctx token -> ValueTask<Stream>(secured address.IdnHost ctx token)

    handler.Proxy <- proxy
    handler.UseProxy <- true

let private clientOf (route: Route) : HttpClient =
    // No client keeps a cookie: the whole program shares it, and .NET adds its own
    // to a request that sends a Cookie header. Each redirect is followed in this SDK.
    // .NET would hear an answer that is let go for two seconds more, to use its
    // connection again.
    let handler =
        new SocketsHttpHandler(AllowAutoRedirect = false, UseCookies = false, ResponseDrainTimeout = TimeSpan.Zero)

    // .NET decodes a body only where it is asked to, and a server may compress an
    // answer whatever the request accepts. A file is read as its bytes are stored,
    // so that an encoded one is seen and refused.
    if not route.File then
        handler.AutomaticDecompression <- DecompressionMethods.Deflate

    if "" <> route.Proxy then
        useProxy handler route.Proxy route.Trust.IsSome

    match route.Trust with
    | Some trust ->
        let check = trustCheck trust

        handler.SslOptions.RemoteCertificateValidationCallback <-
            fun _ cert chain errors -> check (cert :?> X509Certificate2) chain errors
    | None -> ()

    let client = new HttpClient(new ArrivalHandler(handler, not route.File))

    // A file's connect and idle limits stand in for HttpClient's deadline on the
    // whole exchange, which a large one would outlast.
    if route.File then
        client.Timeout <- Timeout.InfiniteTimeSpan

    client

let private clients = ConcurrentDictionary<Route, Lazy<HttpClient>>()

let private clientFor (route: Route) : HttpClient =
    clients.GetOrAdd(route, (fun route -> lazy (clientOf route))).Value

// ---- redirects

/// Set to TRUE for a live run that is to change nothing.
[<Literal>]
let internal GetOnlyEnv = "VOXGIG_GETONLY_GUARD"

let private origin = Regex(@"\A[^/?#]*://[^/?#]*", RegexOptions.CultureInvariant)

/// A GET-only live run refuses any other method before it is sent. The error
/// names the path alone: the query can carry a credential.
let internal getOnlyRefusal (url: string) (method: string) : ProjectNameError option =
    let method = upper method

    if "GET" = method || "TRUE" <> Environment.GetEnvironmentVariable GetOnlyEnv then
        None
    else
        let route, _, _ = partUrl (origin.Replace(url, ""))
        let path = if "" = route then "/" else route
        Some(ProjectNameError("fetch_getonly_block", $"[GET-ONLY GUARD] blocked {method} {path}", null))

/// 300 as HttpClient follows it, beside the statuses that every target follows.
let private redirects = [ 300; 301; 302; 303; 307; 308 ]

let internal mostHops = 5

/// What another origin is not sent: the names that every client drops, and
/// whatever the SDK holds as a secret, by its name or by its value. Without a
/// context, by the option spec's sensitive names.
let internal isCredential (ctx: Context) (name: string) (value: obj) : bool =
    let isSecret =
        if isNull ctx || isNull ctx.Utility then
            cleanSecret
        else
            ctx.Utility.CleanSecret

    List.contains (lower name) [ "authorization"; "cookie"; "proxy-authorization" ]
    || isSecret ctx name value

[<NoEquality; NoComparison>]
type private Hop =
    { Here: Uri
      Next: Uri
      ToGet: bool
      Crosses: bool
      Leaves: bool
      Body: obj }

/// The hop that an answer asks for, and None where its location is no URL.
let private hopOf (ctx: Context) (url: string) (def: Props) (answer: Props) : Hop option =
    let status = toInt (held "status" answer)
    let method = methodOf def

    // As HttpClient rewrites it: a 303, and any other but a 307 or a 308 that
    // answers a POST, become a GET without the body.
    let toGet =
        if 303 = status then
            "HEAD" <> method && "GET" <> method
        else
            "POST" = method && 307 <> status && 308 <> status

    let to' (here: Uri) (next: Uri) =
        let crosses = not (isSameOrigin here next)

        { Here = here
          Next = next
          ToGet = toGet
          Crosses = crosses
          // A credential crosses origins only between two of the API's own.
          Leaves = crosses && not (isApiOrigin ctx url null && isApiOrigin ctx next.AbsoluteUri null)
          Body = if toGet then null else held "body" def }

    match absolute url, Response.HeaderValue(held "headers" answer, "location") with
    | Some here, location when "" <> location -> relativeTo here location |> Option.map (to' here)
    | _ -> None

/// The request that a hop sends, checked by the GET-only guard. A body left behind
/// takes its headers with it, and no credential leaves the API's origins. A
/// signature covers one request, so a hop is signed afresh while the chain stays on
/// those origins; once it has left them no hop is signed, and a bare request never is.
let private defFor (ctx: Context) (def: Props) (hop: Hop) (body: obj) (left: bool) : Props =
    let url = hop.Next.AbsoluteUri
    let next = shallow def

    let isDropped (name: string) (value: obj) =
        (hop.ToGet && name.StartsWith("content-", StringComparison.OrdinalIgnoreCase))
        || (hop.Leaves && isCredential ctx name value)

    next["method"] <- if hop.ToGet then "GET" else methodOf def

    next["headers"] <-
        mapOf
            [ for name, value in pairs (asProps (held "headers" def)) do
                  if not (isDropped name value) then
                      name, value ]

    if isNull body then
        next.Remove "body" |> ignore
        next.Remove "reopen" |> ignore
    else
        next["body"] <- body

    getOnlyRefusal url (methodOf next) |> Option.iter raise

    match (if isNull ctx || isNull ctx.Client then None else ctx.Client.Signer) with
    | Some sign when not (left || isBare def) -> sign ctx url next
    | _ -> next

/// Left to follow, HttpClient sends another origin every header but Authorization,
/// and a 307's body with them. Followed here instead: past the limit, or where a
/// body would go to another origin, the 3xx is the answer.
let internal followRecord (ctx: Context) (send: string -> Props -> Props) (url: string) (def: Props) : Props =
    // `manual`, which the station feature sets under a policy of hosts, is answered
    // by the 3xx, like any other response.
    let manual = isText "manual" (held "redirect" def)

    let rec follow (hops: int) (left: bool) (url: string) (def: Props) : Props =
        getOnlyRefusal url (methodOf def) |> Option.iter raise
        let answer = send url def

        let isFollowed (hop: Hop) =
            // As HttpClient refuses to: from https to any other scheme.
            (hop.Here.Scheme <> Uri.UriSchemeHttps || hop.Next.Scheme = Uri.UriSchemeHttps)
            // A stream is read once, so it cannot be sent again either.
            && (isNull hop.Body || not (hop.Crosses || hop.Body :? Stream))

        let hop =
            if manual || mostHops <= hops || not (List.contains (toInt (held "status" answer)) redirects) then
                None
            else
                hopOf ctx url def answer |> Option.filter isFollowed

        match hop with
        | None -> answer
        | Some hop ->
            release answer
            let left = left || hop.Leaves
            follow (hops + 1) left hop.Next.AbsoluteUri (defFor ctx def hop hop.Body left)

    follow 0 false url def

/// Whether the request's body was built from a file source.
let internal carriesFile (ctx: Context) : bool =
    not (isNull ctx || isNull ctx.Sources) && 0 < ctx.Sources.Count

/// Followed here, whatever fetch sends the request, for a transfer or a request
/// that carries a file: each hop passes the transfer's rule and the GET-only guard.
/// A redirect that the fetch followed itself is refused, and one that leaves a file
/// behind is never the answer.
let internal followFile (ctx: Context) (send: string -> Props -> obj) (url: string) (def: Props) : obj =
    let rec follow (hops: int) (left: bool) (url: string) (def: Props) : obj =
        match send url def with
        | :? Props as answer -> answered hops left url def answer
        | other -> other

    and answered (hops: int) (left: bool) (url: string) (def: Props) (answer: Props) : obj =
        let status = toInt (held "status" answer)

        let refuse (why: string) =
            release answer
            raise (redirectRefused ctx status why)

        let isLeft =
            isNull (transferOf ctx def)
            && carriesFile ctx
            && List.contains status [ 301; 302; 307; 308 ]

        let stop (why: string) : obj = if isLeft then refuse why else answer
        let came = textOr "" (held "url" answer)

        if
            isTrue (held "redirected" answer)
            || ("" <> came && originOf came <> originOf url)
        then
            refuse "the transport followed a redirect itself"

        if "" = Response.HeaderValue(held "headers" answer, "location") then
            stop "it names no location"
        elif 300 = status || mostHops <= hops || not (List.contains status redirects) then
            stop "it is past the redirect limit"
        else
            match hopOf ctx url def answer with
            | None -> stop "its location is not a URL"
            | Some hop ->
                if hop.ToGet && 303 <> status && carriesFile ctx then
                    refuse "it would send the request again without its file"

                let transfer =
                    match transferOf ctx def with
                    | null when carriesFile ctx && not (isNull hop.Body) -> mapOf [ "direction", "write" ]
                    | transfer -> transfer

                if isNull transfer && not (isNull hop.Body) && (hop.Crosses || hop.Body :? Stream) then
                    answer
                else
                    let body =
                        if isNull transfer then
                            hop.Body
                        else
                            if hop.Crosses then
                                registerCapability ctx hop.Next

                            hopRefusal ctx transfer def hop.Here hop.Next |> Option.iter refuse

                            match (if isNull hop.Body then Again null else resendBody def) with
                            | Again body -> body
                            | Spent -> refuse "its body, a stream, cannot be sent again"

                    release answer
                    let left = left || hop.Leaves
                    follow (hops + 1) left hop.Next.AbsoluteUri (defFor ctx def hop body left)

    let first = shallow def
    first["redirect"] <- "manual"
    follow 0 false url first

// ---- one request

/// A body held in memory, in pieces, each told of as the connection takes it.
[<Sealed>]
type private PieceContent(data: byte[], moved: unit -> unit) =
    inherit HttpContent()

    override _.TryComputeLength(length: byref<int64>) : bool =
        length <- data.LongLength
        true

    override _.SerializeToStream(stream: Stream, _: TransportContext, _: CancellationToken) : unit =
        for at in 0..bodyPiece .. data.Length - 1 do
            stream.Write(data, at, min bodyPiece (data.Length - at))
            moved ()

    override this.SerializeToStreamAsync(stream: Stream, context: TransportContext) : Task =
        this.SerializeToStream(stream, context, CancellationToken.None)
        Task.CompletedTask

let private contentOf (ctx: Context) (body: obj) : HttpContent =
    match body with
    | null -> null
    | Filled text -> new StringContent(text, Encoding.UTF8, "application/json")
    | :? string -> null
    | :? (byte[]) as data -> new PieceContent(data, (if isNull ctx then ignore else ctx.Moved))
    | :? Stream as stream -> new StreamContent(stream)
    | _ -> raise (ProjectNameError("request_body_encode", formless body "", null))

let private setHeader (request: HttpRequestMessage) (name: string) (text: string) : unit =
    match lower name, Int64.TryParse(text, NumberStyles.None, CultureInfo.InvariantCulture) with
    | "content-length", (true, length) when not (isNull request.Content) ->
        request.Content.Headers.ContentLength <- length
    | "content-type", _ ->
        // HttpClient keeps a body's own headers with the body.
        if isNull request.Content then
            request.Content <- new StringContent("", Encoding.UTF8)

        request.Content.Headers.Remove "Content-Type" |> ignore
        request.Content.Headers.TryAddWithoutValidation("Content-Type", text) |> ignore
    | _ -> request.Headers.TryAddWithoutValidation(name, text) |> ignore

let private setHeaders (request: HttpRequestMessage) (fetchdef: Props) : unit =
    let headers = asProps (held "headers" fetchdef)
    let sent = pairs headers |> List.filter (snd >> isNull >> not)

    for name, value in sent do
        setHeader request name (headerText name value)

    // Some servers refuse a request without an agent, so the project's goes where the
    // caller names none, unless the request is bare. It is recorded with the headers
    // that the request sent.
    if
        not (isBare fetchdef)
        && not (sent |> List.exists (fun (name, _) -> "user-agent" = lower name))
    then
        let agent = "PROJECTUSERAGENT"
        setHeader request "User-Agent" agent

        if not (isNull headers) then
            headers["user-agent"] <- agent

let private headersOf (response: HttpResponseMessage) : Props =
    mapOf
        [ for kv in Seq.append response.Headers response.Content.Headers ->
              lower kv.Key, box (String.concat ", " kv.Value) ]

let private sendOnce (ctx: Context) (trust: Trust option) (url: string) (fetchdef: Props) : Props =
    let method =
        match held "method" fetchdef with
        | Filled method -> method
        | _ -> "GET"

    use request = new HttpRequestMessage(HttpMethod method, url)
    request.Content <- contentOf ctx (held "body" fetchdef)
    setHeaders request fetchdef

    let signal = signalOf fetchdef

    let raw =
        not (isNull ctx) && isText "raw" (prop "kind" (prop "response" ctx.Point))

    let arrived: Props ref = ref null
    let events: HttpContent ref = ref null

    // A raw answer is left unread for its codec, which reads it within its bound and
    // lets it go, and an event stream for the result step. Any other is read here.
    request.Options.Set(
        arrival,
        fun response ->
            let status = int response.StatusCode
            let headers = headersOf response

            arrived.Value <-
                mapOf
                    [ "status", status
                      "statusText", textOr "" response.ReasonPhrase
                      "headers", headers
                      // Where the answer came from, which the cost feature checks
                      // before it reads a price.
                      "url", url ]

            if not (raw || isNull ctx) && isReadAsEvents ctx status headers then
                events.Value <- response.Content
                response.Content <- new ByteArrayContent(Array.empty)
    )

    let client =
        clientFor
            { Proxy = textOr "" (held "proxy" fetchdef)
              Trust = trust
              File = not (isNull (held "transfer" fetchdef)) }

    let ended (err: exn) : exn =
        if signal.IsCancellationRequested then
            errorFor ctx "request_aborted" "The request was aborted."
        else
            err

    let response =
        try
            let whole =
                if raw then
                    HttpCompletionOption.ResponseHeadersRead
                else
                    HttpCompletionOption.ResponseContentRead

            client.Send(request, whole, signal)
        with
        | :? OperationCanceledException as err -> raise (ended err)
        // Once the headers are here, only the read of the body can fail.
        | err when not (isNull arrived.Value) ->
            arrived.Value["json"] <- box (fun () -> (raise err: obj))
            null

    let answer = arrived.Value
    let status = toInt answer["status"]

    if not (isNull events.Value) then
        answer["body"] <- events.Value.ReadAsStream()
    elif raw && 200 <= status && status < 300 then
        answer["body"] <- response.Content.ReadAsStream()
    elif not (isNull response) then
        use _ = response

        let text =
            if 400 <= status && isBinaryPoint ctx then
                try
                    boundedText (response.Content.ReadAsStream()) ErrorBodyMax signal
                with err ->
                    raise (ended err)
            else
                response.Content.ReadAsStringAsync().GetAwaiter().GetResult()

        let json, unreadable =
            try
                readJson text, false
            with :? JsonException ->
                null, true

        answer["json"] <- TextJson(text, json)
        answer["body"] <- text
        answer["unreadable"] <- unreadable

    answer

/// HttpClient's own transport, without a context for a request that is no call's.
let internal defaultFetch (ctx: Context) (url: string) (fetchdef: Props) : Props =
    let trust = tlsTrust ctx

    let send (at: string) (def: Props) =
        sendOnce ctx (trust |> Option.filter (fun _ -> trustHolds ctx at url def)) at def

    followRecord ctx send url fetchdef

// ---- the transport of a call

/// A caller's fetch: an F# function of a URL and a fetch definition, or a delegate,
/// that gives either a map or any value.
let internal fetchOf (given: obj) : (string -> Props -> obj) option =
    match given with
    | :? (string -> Props -> obj) as fetch -> Some fetch
    | :? (string -> Props -> Props) as fetch -> Some(fun url fetchdef -> fetch url fetchdef)
    | :? Func<string, Props, obj> as fetch -> Some(fun url fetchdef -> fetch.Invoke(url, fetchdef))
    | _ -> None

let internal fetcher (ctx: Context) (url: string) (fetchdef: Props) : obj =
    let fetchdef = bareChecked ctx url fetchdef
    let mode = ctx.Client.Mode

    if "live" <> mode then
        raise (ctx.MakeError("fetch_mode_block", $"Request blocked by mode: \"{mode}\" (URL was: \"{url}\")"))

    if isTrue (SdkOption.featureOption ctx "test" "active") then
        raise (
            ctx.MakeError("fetch_test_block", $"Request blocked as test feature is active (URL was: \"{url}\")")
        )

    let supplied = SdkOption.option ctx "system.fetch"

    let fetch: Context -> string -> Props -> obj =
        match supplied with
        | null -> fun ctx url def -> defaultFetch ctx url def
        | given ->
            match fetchOf given with
            | Some fetch -> fun _ url def -> fetch url def
            | None ->
                raise (ctx.MakeError("fetch_invalid", SdkOption.path "system.fetch" + " is not a valid function"))

    // Every attempt and every hop: a file can have grown since the last one.
    let sendOne (ctx: Context) (url: string) (def: Props) =
        checkEmpty ctx def
        fetch ctx url def

    // A transfer, or a request that carries a file, is held to the hop rule whatever
    // fetch sends it. One supplied is asked not to follow.
    let transfer = transferOf ctx fetchdef

    let follows =
        List.contains (textOr "" (held "redirect" fetchdef)) [ ""; "follow" ]
        && (carriesFile ctx || not (isNull transfer))

    let send (ctx: Context) (def: Props) =
        if follows then
            followFile ctx (sendOne ctx) url def
        else
            sendOne ctx url def

    if isNull transfer then
        send ctx fetchdef
    else
        timedTransfer ctx fetchdef (isNull supplied) send

// ---- requests to another origin

let private schemeToken =
    Regex(@"^[A-Za-z][\w.+-]*\s+(\S+)$", RegexOptions.ECMAScript)

/// Registers for its call the whole of a stated value, and the token after the word
/// of a scheme.
let private registerStated (ctx: Context) (value: string) : unit =
    if not (isNull ctx.Utility) then
        ctx.Utility.CleanAddCall ctx value
        let token = schemeToken.Match(value.Trim())

        if token.Success then
            ctx.Utility.CleanAddCall ctx token.Groups[1].Value

/// The one way to send a request to another origin: bare, with the headers given
/// and nothing of the client's. A credential among them is the link's own, sent as
/// stated and masked for its call.
let internal bareRequest (ctx: Context) (url: string) (spec: Props) : obj =
    let headers = Props()

    match held "headers" spec with
    | :? IDictionary as given ->
        for name, item in entriesOf given do
            let value = if isNull item then "null" else headerText name item
            headers[lower name] <- value

            if isCredential ctx name value then
                registerStated ctx value
    | _ -> ()

    let fetchdef =
        mapOf
            [ "method", methodOf spec
              "headers", headers
              for name in [ "body"; "signal"; "transfer" ] do
                  match held name spec with
                  | null -> ()
                  | value -> name, value ]

    let record = (markBare url fetchdef)["bare"] :?> Bare

    let calls =
        match held "bare" ctx.Out with
        | :? List<Bare> as calls -> calls
        | _ ->
            let calls = List<Bare>()
            ctx.Out["bare"] <- calls
            calls

    lock calls (fun () -> calls.Add record)

    try
        ctx.Utility.Fetcher ctx url fetchdef
    finally
        lock calls (fun () -> calls.RemoveAll(fun one -> same one record) |> ignore)
