// ProjectName SDK feature: secrets - finds the credential through a chain of stores,
// in which the one given in code comes first, and with the exchange on refreshes the
// short-lived token that the API asks for. A miss falls through; a store that fails
// fails the call, which never goes out without its credential for it.

namespace ProjectNameSdk.Feature

open System
open System.Threading
open System.Threading.Tasks
open Voxgig.Plugin
open Voxgig.Sekreto
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

/// What the chain holds, by the id of each option, and the token that requests
/// carry. Each call keeps the one it was sent with: a later call may find others.
[<Sealed; AllowNullLiteral>]
type internal Found(values: Map<string, string>, token: string, renewed: bool) =
    member _.Values = values
    member _.Token = token

    /// Whether the call refreshed the token since its request was made.
    member _.Renewed = renewed

/// One run of work that calls share.
[<Sealed; AllowNullLiteral>]
type private Flight<'T>(work: unit -> 'T) =
    let landed = TaskCompletionSource<Result<'T, exn>>()
    let mutable taken = 0
    let mutable worker = 0

    let fly () : unit =
        Volatile.Write(&worker, Environment.CurrentManagedThreadId)
        let outcome = fattempt work
        Volatile.Write(&worker, 0)
        landed.SetResult outcome

    /// Whether the work is over within so many milliseconds. The first who waits runs
    /// it, and on a thread of its own where that caller may leave, since it goes on for
    /// the others.
    member _.Wait(ms: int, signal: CancellationToken) : bool =
        if 0 = Interlocked.Exchange(&taken, 1) then
            if ms = Timeout.Infinite && not signal.CanBeCanceled then
                fly ()
            else
                beside fly |> ignore
        elif Environment.CurrentManagedThreadId = Volatile.Read &worker then
            // A store or a transport of the caller's that asks its own client.
            failwith "secrets: what finds the credential makes a request that needs it"

        0 = Task.WaitAny([| landed.Task :> Task |], ms, signal)

    member _.Outcome: Result<'T, exn> = landed.Task.Result

/// Work that all who ask while it runs share: its answer, or its failure. An answer
/// that is kept serves everyone after as well.
[<Sealed>]
type private Flights<'T>(gate: obj, work: unit -> 'T, isKept: 'T -> bool) =
    let mutable running: Flight<'T> = null

    let fly () : 'T =
        let mutable kept = false

        try
            let answer = work ()
            kept <- isKept answer
            answer
        finally
            if not kept then
                lock gate (fun () -> running <- null)

    member _.Join() : Flight<'T> =
        lock gate (fun () ->
            if isNull running then
                running <- Flight fly

            running)

/// How the exchange is asked. Each text has its option's default already.
[<NoEquality; NoComparison>]
type private Exchange =
    { ByClient: bool
      Path: string
      Url: string
      Method: string
      Request: string
      Response: string
      Scope: string
      Statuses: int list
      Retries: int
      SameOrigin: bool }

module private Exchanges =

    /// Renewed a minute early, as sekreto renews its own tokens, and never within a
    /// second of the refresh. An answer without expires_in sets no expiry.
    let expiry (payload: Props) : float =
        match fnumber (held "expires_in" payload) with
        | Some seconds when 0.0 < seconds ->
            float (DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()) + 1000.0 * max (seconds - 60.0) 1.0
        | _ -> infinity

    /// The next URL of a redirect that keeps its method, where that is on the
    /// exchange's own origin. Any other would drop the body, or leave the origin.
    let moved (url: string) (at: string) (answer: obj) : string option =
        match fresStatus answer, fresHeader answer "location", absolute at, absolute url with
        | Some(307 | 308), Some location, Some here, Some own when "" <> location ->
            relativeTo here location |> Option.filter (isSameOrigin own) |> Option.map _.AbsoluteUri
        | _ -> None

    /// The refresh token that an answer gives in place of the one sent, by the name
    /// that one had, else `refresh_token`. An exchange can also send a key or a
    /// password, which it is asked with again whatever the answer holds.
    let reissued (exchange: Exchange) (payload: Props) : string option =
        if (lower exchange.Request).Contains "refresh" then
            [ exchange.Request; "refresh_token" ]
            |> List.filter (fun name -> exchange.Response <> name)
            |> List.tryPick (fun name -> held name payload |> (|Filled|_|))
        else
            None

    /// The URL with the credential's pair in its query, as makeUrl writes one, in
    /// place of the one that the API refused.
    let requery (url: string) (name: string) (token: string) : string =
        let key = StructUtils.escurl name
        let route, query, fragment = partUrl url
        let isOther (pair: string) = key <> pair.Split('=')[0]

        let parts =
            if query.Length < 2 then
                []
            else
                List.ofArray (query.Substring(1).Split '&')

        let before = List.takeWhile isOther parts
        let after = parts |> List.skip before.Length |> List.filter isOther
        let pair = key + "=" + StructUtils.escurl token
        route + "?" + String.concat "&" (before @ [ pair ] @ after) + fragment

/// The client's credentials: the chain, and the token that an exchange gives.
[<Sealed; AllowNullLiteral>]
type internal Credentials(root: Context, options: Props, plugins: Definition list) =
    let gate = obj ()
    let option (id: string) : obj = if isNull id then null else SdkOption.option root id

    let register (value: string) : unit = root.Utility.CleanAdd root value

    // ---- what the client's set sends

    let set = SdkOption.declaredSet root
    let schemes = SdkOption.setSchemes set
    let lone = 1 = schemes.Length
    let refreshes (scheme: Props) : bool = isText "secrets" (held "feature" scheme)

    /// A refreshed token goes to the scheme that refreshes its token, else to the
    /// set's first that sends a credential.
    let target =
        schemes
        |> List.tryFind refreshes
        |> Option.orElse (schemes |> List.tryFind (fun scheme -> not (isText "hmac" (held "kind" scheme))))
        |> Option.toObj

    let tokenId = SdkOption.credentialId target

    /// The id of the option that a slot of the scheme that refreshes its token reads.
    let slot (name: string) : string = if refreshes target then SdkOption.slotId name target else null

    // ---- the names that the chain is asked for

    let named = foptStr options "name" ""

    /// The id of its option, or for the one credential of a set of one scheme the
    /// name that the caller gives.
    let nameOf (scheme: Props) (id: string) : string =
        if lone && "" <> named && id = SdkOption.credentialId scheme then named else id

    let secretName = if isNull tokenId then named else nameOf target tokenId

    let refreshName =
        match slot "refresh" with
        | null -> secretName
        | _ when lone && "" <> named -> named
        | id -> id

    let clientName = slot "id" |> orElse (fun () -> "client.id")
    let clientSecretName = slot "secret" |> orElse (fun () -> "client.secret")

    // ---- the exchange

    let asked = asProps (held "exchange" options)

    let exchange =
        if isNull target || not (isTrue (held "active" asked)) then
            None
        else
            let text (key: string) (alt: string) = textOr alt (held key asked)

            Some
                { ByClient = isText "client_credentials" (held "grant" asked)
                  Path = text "path" "auth/token"
                  Url = text "url" ""
                  Method = text "method" "POST"
                  Request = text "request" "refresh_token"
                  Response = text "response" "access_token"
                  Scope =
                    (match slot "scope" with
                     | null -> text "scope" ""
                     | id -> textOr "" (option id))
                  Statuses =
                    (match held "statuses" asked with
                     | :? Items as statuses -> statuses |> Seq.map toInt |> List.ofSeq
                     | _ -> [ 401 ])
                  Retries = foptInt asked "retries" 1
                  SameOrigin = isText "same-origin" (held "redirect" asked) }

    /// A record of the scheme that refreshes its token, else the feature's own option.
    let exchanges (name: string) (key: string) : obj =
        match slot name with
        | null -> held key asked
        | id -> option id

    // ---- the chain

    /// Each record that the chain is asked for, by its option's id, with the name it
    /// is asked by, and whether its scheme sends it. A scheme that refreshes its token
    /// is asked for that token alone, and with the exchange on the chain holds what
    /// refreshes it instead.
    let records: (string * string * bool) list =
        [ for scheme in schemes do
              if exchange.IsNone || not (same scheme target) then
                  let sent = SdkOption.credentialId scheme

                  let ids =
                      if refreshes scheme then
                          [ sent ]
                      else
                          pairs (asProps (held "slot" scheme)) |> List.map (snd >> textOr null)

                  for id in ids do
                      if not (isNull id) then
                          id, nameOf scheme id, id = sent ]
        |> List.distinctBy (fun (id, _, _) -> id)

    /// What the caller gives in code: the chain's first store.
    let given: Map<string, string> =
        [ for id, name, _ in records do
              name, option id

          match exchange with
          | None -> ()
          | Some exchange when exchange.ByClient ->
              clientName, exchanges "id" "clientid"
              clientSecretName, exchanges "secret" "clientsecret"
          | Some _ -> refreshName, exchanges "refresh" "refresh" ]
        |> List.choose (function
            | name, Filled value ->
                register value
                if "" = name then None else Some(name, value)
            | _ -> None)
        |> Map.ofList

    let cache = not (isFalse (held "cache" options))

    let chain =
        let entries =
            [ if not given.IsEmpty then
                  ProviderEntry.Live
                      { Lookup = fun name -> Map.tryFind name given
                        Describe = fun () -> "options" }

              for entry in itemsIn (held "providers" options) do
                  match entry with
                  | :? Provider as provider -> ProviderEntry.Live provider
                  // What is no map names no kind, which sekreto refuses.
                  | _ -> ProviderEntry.Spec(namesOf entry |> orElse Props) ]

        // A store's own requests meet the GET-only guard too.
        let refuse: Refuse =
            fun method url -> getOnlyRefusal url method |> Option.map (fun err -> err)

        Sekreto
            { Providers = entries
              Plugins = plugins
              Cache = cache
              Refuse = Some refuse }

    let ask (name: string) : string option =
        let value = chain.TryGet name
        Option.iter register value
        value

    // ---- what was found

    let mutable found = Found(Map.empty, "", false)
    let mutable renewAt = infinity
    let mutable client: string option * string option = None, None

    // The refresh token held, and the one that the chain gave last.
    let mutable refresh: string option = None
    let mutable stored: string option = None

    let isExpired () : bool =
        renewAt <= float (DateTimeOffset.UtcNow.ToUnixTimeMilliseconds())

    /// As prepareAuth decides: auth that the config declares, and that the caller has
    /// not switched off.
    let isAuthOn () : bool =
        not (isNull (SdkOption.configOption root "auth") || isFalse (option "auth.active"))

    // ---- one refresh

    /// Asks the token endpoint, and gives what its answer holds.
    let post (exchange: Exchange) (url: string) (headers: Props) (body: string) : Props =
        use limit = new CancellationTokenSource(TimeSpan.FromSeconds 30.0)

        let fetchdef =
            mapOf
                [ "method", exchange.Method
                  "headers", headers
                  "body", body
                  // Never followed by the transport: a redirect would carry the
                  // refresh token on.
                  "redirect", "manual"
                  // Its own bound: the timeout feature's wrapper is above it.
                  "signal", limit.Token ]

        // By option alone, and only while the exchange stays on its own origin. This is
        // the SDK's transport beneath every wrapper, and what it refuses fails the call.
        let rec send (hops: int) (at: string) : obj =
            let answer = fetcher root at fetchdef

            match (if exchange.SameOrigin && hops < mostHops then Exchanges.moved url at answer else None) with
            | Some next ->
                release answer
                send (hops + 1) next
            | None -> answer

        try
            let answer = send 0 url
            let status = fresStatus answer |> Option.defaultValue 0

            if status < 200 || 300 <= status then
                release answer
                failwith $"secrets: token exchange failed: {status} from {url}"

            match prop "json" answer with
            | :? (unit -> obj) as json -> namesOf (json ())
            | _ ->
                let payload = namesOf (prop "body" answer)
                release answer
                payload
        with err when limit.IsCancellationRequested ->
            raise (Exception($"secrets: token exchange failed: no answer within 30 seconds from {url}", err))

    let refreshed (exchange: Exchange) () : string =
        let (id, secret), sent = lock gate (fun () -> client, refresh)

        /// The path that a caller sets an option at.
        let pathOf (name: string) (key: string) : string =
            match slot name with
            | null -> SdkOption.featurePath "secrets" key
            | id -> SdkOption.path id

        let needed (value: string option) (what: string) (names: string) (path: string) : string =
            match value with
            | Some value when "" <> value -> value
            | _ -> failwith $"secrets: no {what}: the provider chain has no '{names}', and {path} is unset"

        let endpoint =
            if "" <> exchange.Url then
                exchange.Url
            else
                (SdkOption.text root "base").TrimEnd '/' + "/" + exchange.Path.TrimStart '/'

        let media, body =
            if exchange.ByClient then
                let what = "client credentials"
                let id = needed id what clientName (pathOf "id" "exchange.clientid")
                let secret = needed secret what clientSecretName (pathOf "secret" "exchange.clientsecret")

                // RFC 6749 section 2.3.1: each half form-encoded before the pair is joined.
                let part (text: string) = formEscape (toBytes text)
                let scope = if "" = exchange.Scope then "" else "&scope=" + part exchange.Scope

                [ "content-type", "application/x-www-form-urlencoded"
                  "authorization", "Basic " + basicPair root (part id) (part secret) ],
                "grant_type=client_credentials" + scope
            else
                let names =
                    if "" = secretName || refreshName = secretName then
                        refreshName
                    else
                        refreshName + "' or '" + secretName

                let token = needed sent "refresh token" names (pathOf "refresh" "exchange.refresh")
                [ "content-type", "application/json" ], jsonText (mapOf [ exchange.Request, token ])

        let payload = post exchange endpoint (mapOf [ for name, value in media -> name, value ]) body

        match held exchange.Response payload with
        | Filled token ->
            register token
            // The endpoint may refuse the token sent from now on, or revoke both.
            let next = if exchange.ByClient then None else Exchanges.reissued exchange payload
            Option.iter register next

            lock gate (fun () ->
                if next.IsSome && sent = refresh then
                    refresh <- next

                found <- Found(found.Values, token, false)
                renewAt <- Exchanges.expiry payload)

            token
        | _ -> failwith $"secrets: token exchange returned no '{exchange.Response}' field from {endpoint}"

    let refreshing =
        exchange
        |> Option.map (fun exchange -> Flights<string>(gate, refreshed exchange, (fun _ -> false)))

    /// A token that is neither the one refused nor past its time: the one held, else
    /// what the refresh that runs brings, else a new refresh's. The wait raises where
    /// the call ends before the refresh does.
    let renew (exchange: Exchange) (refused: string) (wait: Flight<string> -> unit) : Result<string, exn> =
        if "live" <> root.Client.Mode then
            let token = "test-" + exchange.Response
            lock gate (fun () -> found <- Found(found.Values, token, false))
            Ok token
        else
            let held, flight =
                lock gate (fun () ->
                    if "" = found.Token || refused = found.Token || isExpired () then
                        "", refreshing |> Option.map _.Join()
                    else
                        found.Token, None)

            match flight with
            | None -> Ok held
            | Some flight ->
                wait flight
                flight.Outcome

    // ---- one look through the chain

    /// Whether each credential that is sent was found: a miss is never kept.
    let look () : bool =
        if not (isAuthOn ()) then
            false
        else
            let values =
                [ for id, name, _ in records do
                      match ask name with
                      | Some value -> id, value
                      | None -> () ]
                |> Map.ofList

            match exchange with
            | None ->
                let token = if isNull tokenId then None else Map.tryFind tokenId values
                lock gate (fun () -> found <- Found(values, Option.defaultValue "" token, false))
            | Some exchange ->
                if exchange.ByClient then
                    let id = ask clientName
                    let secret = ask clientSecretName
                    lock gate (fun () -> client <- (id, secret))
                else
                    // A miss is no failure: what the caller set as the credential may
                    // be a usable access token.
                    let token =
                        match ask refreshName with
                        | None when "" <> secretName && refreshName <> secretName -> ask secretName
                        | token -> token

                    // A chain that answers as before leaves the token that an exchange
                    // gave in place of it.
                    lock gate (fun () ->
                        if token <> stored then
                            stored <- token
                            refresh <- token)

                // A starting access token is used before one is refreshed: where it is
                // stale, the API's refusal refreshes it.
                let isHeld =
                    lock gate (fun () ->
                        let token = if "" = found.Token then textOr "" (option tokenId) else found.Token
                        found <- Found(values, token, false)
                        "" <> token)

                if not isHeld then
                    renew exchange "" (fun flight -> flight.Wait(Timeout.Infinite, CancellationToken.None) |> ignore)
                    |> fsettle
                    |> ignore

            records |> List.forall (fun (id, _, isSent) -> not isSent || values.ContainsKey id)

    let looking = Flights<bool>(gate, look, (fun hit -> cache && hit))

    // ---- a call

    /// A wait that the call leaves once the signal is cancelled.
    let leaving (ctx: Context) (signal: CancellationToken) (wait: unit -> unit) : unit =
        try
            wait ()
        with :? OperationCanceledException when signal.IsCancellationRequested ->
            raise (faborted ctx)

    /// Before its request a call waits until it is cancelled, or past its deadline.
    let before (ctx: Context) (flight: Flight<'T>) : unit =
        leaving ctx ctx.Ctrl.Token (fun () -> ctx.Client.Await ctx (fun ms signal -> flight.Wait(ms, signal)))

    /// The request's signal is cancelled at the deadline of its attempt as well.
    let within (ctx: Context) (signal: CancellationToken) (flight: Flight<'T>) : unit =
        leaving ctx signal (fun () -> flight.Wait(Timeout.Infinite, signal) |> ignore)

    let noteOf (ctx: Context) : Found =
        match held "secrets" ctx.Out with
        | :? Found as note -> note
        | _ -> lock gate (fun () -> found)

    /// Whether a call passes the credential itself.
    let isOwned (ctx: Context) : bool =
        let own = ownNames ctx

        not (isNull target)
        && schemeNames ctx [ target ] lone |> List.exists (fun name -> List.contains name own)

    /// The chain, for any other secret that it holds.
    member _.Chain = chain

    interface ICredentials with
        member _.Resolve(ctx) =
            // A call that passes the client's one credential itself needs none found.
            if not (lone && isOwned ctx) then
                let look = looking.Join()
                before ctx look
                look.Outcome |> fsettle |> ignore

                // A renewal that fails leaves the token for the API to judge.
                if lock gate isExpired then
                    exchange |> Option.iter (fun exchange -> renew exchange "" (before ctx) |> ignore)

                ctx.Out["secrets"] <- lock gate (fun () -> found)

        member _.Held(ctx, id) =
            let note = noteOf ctx

            if id = tokenId then
                note.Token
            else
                Map.tryFind id note.Values |> Option.defaultValue ""

    /// Puts the token where prepareAuth placed the credential that the API refused: a
    /// header, the cookie, or the query of the URL that this gives.
    member private _.Place(ctx: Context, url: string, fetchdef: Props, token: string) : string =
        let at = placement ctx target lone

        if "query" = at.Where then
            Exchanges.requery url at.Name token
        else
            let text =
                if isText "basic" (held "kind" target) then
                    // The token is the user half of the pair.
                    let pass = SdkOption.slotId "pass" target |> SdkOption.heldOption ctx
                    basicPair ctx token (textOr "" pass)
                else
                    token

            match held "headers" fetchdef with
            | :? Props as headers -> placeHeader headers at text
            | _ -> ()

            url

    /// The transport, with a token refreshed where the API refuses a request's.
    member this.Wrap(inner: Context -> string -> Props -> obj) : Context -> string -> Props -> obj =
        let send (exchange: Exchange) (ctx: Context) (url: string) (fetchdef: Props) : obj =
            let rec attempt (count: int) (url: string) (fetchdef: Props) (token: string) : obj =
                let answer = inner ctx url fetchdef
                let isSpent = fresStatus answer |> Option.exists (fun status -> List.contains status exchange.Statuses)

                let renewed =
                    if isSpent && count < exchange.Retries then
                        try
                            // The API's own refusal is the more useful answer: a failure
                            // of the exchange is a symptom.
                            renew exchange token (within ctx (signalOf fetchdef)) |> Result.toOption
                        with _ ->
                            release answer
                            reraise ()
                    else
                        None

                match renewed with
                | None -> answer
                | Some token ->
                    ctx.Out["secrets"] <- Found((noteOf ctx).Values, token, true)
                    release answer

                    // The token is there for the calls after this one even where this
                    // one's stream is spent.
                    match resendBody fetchdef with
                    | Spent -> raise (bodySpent ctx answer null "repeated with the new token")
                    | Again body ->
                        let next = shallow fetchdef

                        if not (isNull body) then
                            next["body"] <- body

                        attempt (count + 1) (this.Place(ctx, url, next, token)) next token

            // A wrapper above this one may send the request again as it was made.
            let note = noteOf ctx
            let url = if note.Renewed then this.Place(ctx, url, fetchdef, note.Token) else url
            attempt 0 url fetchdef note.Token

        fun ctx url fetchdef ->
            match exchange with
            | Some exchange when (bareOf ctx url fetchdef).IsNone && isAuthOn () && not (isOwned ctx) ->
                send exchange ctx url fetchdef
            | _ -> inner ctx url fetchdef

type SecretsFeature() =
    inherit BaseFeature(Name = "secrets", Version = "0.1.0")
    let mutable credentials: Credentials = null

    /// The kinds of store that the chain can name beside the built-in ones.
    member val Plugins: Definition list = [] with get, set

    override this.Init(ctx, options) =
        credentials <- Credentials(ctx, options, this.Plugins)
        ctx.Client.Credentials <- credentials
        ctx.Utility.Fetcher <- credentials.Wrap ctx.Utility.Fetcher

    override _.PreSpec(ctx) =
        (credentials :> ICredentials).Resolve ctx
