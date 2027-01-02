// ProjectName SDK test: the secrets feature. The API and its token endpoint are one
// function here, but for a redirect, which real servers answer.

module ProjectNameSdk.Test.SecretsFeatureTest

open System
open System.Collections
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

// ---- where the credential goes

/// Read from the config: an SDK whose config declares no auth places no credential.
let private isDeclared =
    not (isNull (asProps (held "options" config) |> atHome |> held "auth"))

/// The one scheme that the clients of these tests send.
let private scheme: Props =
    if isDeclared then
        keyed placing (Props()) |> Option.bind schemeOf |> Option.toObj
    else
        null

let private place (scheme: Props) : string =
    propAt [ "auth"; "in" ] scheme |> textOr "header"

/// A test of where the credential goes.
let private case (name: string) (body: unit -> unit) : Test =
    test name (fun () ->
        if not isDeclared then
            skip "this SDK's config declares no auth, so it places no credential"

        if isNull scheme then
            skip unkeyed

        body ())

/// A client in test mode, with its credential alone where this SDK places one so.
let private mocked (given: Props) : ProjectNameSDK =
    let given = atPath given
    ProjectNameSDK.TestSDK([], pairs (keyed placing given |> Option.defaultValue given))

/// The scheme, by the name and the prefix that a client's own options give it.
let private own: Props =
    if isNull scheme then
        null
    else
        let root = (mocked (Props())).GetRootCtx()
        let auth = shallow (held "auth" scheme)

        for key in [ "name"; "prefix" ] do
            auth[key] <- SdkOption.text root ("auth." + key)

        over scheme (mapOf [ "auth", auth ])

/// What a request carries where a scheme sends its credential: every copy, since a
/// refused one can be left beside the one that replaces it.
let private carried (scheme: Props) (url: string) (headers: Props) : string option =
    let name = propAt [ "auth"; "name" ] scheme |> textOr "authorization"

    let valuesOf (header: string) =
        [ for given, value in pairs headers do
              if lower header = lower given then
                  textOf value ]

    let named (pieces: string seq) =
        [ for piece in pieces do
              match piece.Trim().Split('=', 2) with
              | [| key; value |] when name = Uri.UnescapeDataString key -> Uri.UnescapeDataString value
              | _ -> () ]

    let found =
        match place scheme with
        | "query" ->
            let _, query, _ = partUrl url
            named (query.TrimStart('?').Split '&')
        | "cookie" -> valuesOf "cookie" |> Seq.collect _.Split(';') |> named
        | _ -> valuesOf name

    if found.IsEmpty then None else Some(String.concat ", " found)

/// A credential as its scheme sends it. The password goes with HTTP Basic alone.
let private formed (scheme: Props) (token: string) (pass: string) : string option =
    let value =
        if isText "basic" (held "kind" scheme) then
            Convert.ToBase64String(Encoding.UTF8.GetBytes(token + ":" + pass))
        else
            token

    match propAt [ "auth"; "prefix" ] scheme with
    | Filled prefix when "header" = place scheme -> Some(prefix + " " + value)
    | _ -> Some value

let private formedAs (token: string) : string option = formed own token ""

// ---- the two ends

/// A request as it was sent: a retry rewrites the map of its headers.
type private Call =
    { Url: string
      Method: obj
      Headers: Props
      Body: obj
      Redirect: obj
      Signal: CancellationToken }

    member this.Auth = carried own this.Url this.Headers
    member this.Fields = readJson (textOf this.Body)

/// The API and its token endpoint behind one transport. The API answers with each
/// status in turn, and then with the last one. The endpoint answers with the next
/// token, as often as it grants one.
type private Wire(?statuses: int list, ?grants: int, ?path: string, ?field: string, ?life: int) =
    let statuses = defaultArg statuses [ 200 ]
    let field = defaultArg field "access_token"
    let calls = List<Call>()
    let mutable granted = 0
    let mutable asked = 0

    let isRefresh (url: string) =
        url.EndsWith("/" + defaultArg path "auth/token", StringComparison.Ordinal)

    /// What is answered in place of this.
    member val Reply: Call -> Props -> obj = (fun _ answer -> answer) with get, set

    member _.Calls = lock calls (fun () -> List.ofSeq calls)
    member this.Refreshes = this.Calls |> List.filter (fun call -> isRefresh call.Url)
    member this.Api = this.Calls |> List.filter (fun call -> not (isRefresh call.Url))

    member this.Fetch (url: string) (fetchdef: Props) : obj =
        let call =
            { Url = url
              Method = held "method" fetchdef
              Headers = shallow (held "headers" fetchdef)
              Body = held "body" fetchdef
              Redirect = held "redirect" fetchdef
              Signal = signalOf fetchdef }

        let answer =
            lock calls (fun () ->
                calls.Add call

                if not (isRefresh url) then
                    let status = statuses[min asked (statuses.Length - 1)]
                    asked <- asked + 1
                    answer status [] (mapOf [ "ok", status < 400 ])
                elif granted < defaultArg grants Int32.MaxValue then
                    granted <- granted + 1

                    mapOf
                        [ field, $"ACCESS0{granted}"
                          match life with
                          | Some seconds -> "expires_in", seconds
                          | None -> () ]
                    |> answer 200 []
                else
                    answer 500 [] (Props()))

        this.Reply call answer

/// A store of the test's own.
type private Store(values: (string * string) list) =
    let values = ConcurrentDictionary<string, string>(dict values)
    let asked = ConcurrentQueue<string>()

    /// Done before each answer.
    member val Before: string -> unit = ignore with get, set

    member _.Asked = List.ofSeq asked
    member _.Set(name: string, value: string) : unit = values[name] <- value

    member this.Provider: Voxgig.Sekreto.Provider =
        { Lookup =
            fun name ->
                asked.Enqueue name
                this.Before name

                match values.TryGetValue name with
                | true, value when not (isNull value) -> Some value
                | _ -> None
          Describe = fun () -> "store" }

/// Runs this while these variables are set.
let private withEnv (variables: (string * string) list) (body: unit -> 'a) : 'a =
    let before =
        [ for name, _ in variables -> name, Environment.GetEnvironmentVariable name ]

    let set = List.iter (fun (name: string, value: string) -> Environment.SetEnvironmentVariable(name, value))
    set variables

    try
        body ()
    finally
        set before

let private envPrefix = "PROJECTENV_TEST_SECRETS_"
let private envOf (id: string) : string = envPrefix + upper (id.Replace('.', '_'))

let private envChain: string * obj =
    "providers", items [ mapOf [ "kind", "env"; "prefix", envPrefix ] ]

let private chainOf (store: Store) : string * obj = "providers", items [ store.Provider ]

// ---- the clients

let private credId = slotIds scheme |> List.tryHead |> Option.defaultValue "apikey"

/// Options that hold these values, by the ids of their options.
let private holding (values: (string * string) list) : Props =
    let map = Props()

    for id, value in values do
        if not (isNull value) then
            Runner.place map (settingPath id) value

    map

/// Options that hold a credential of the clients' scheme.
let private cred (token: string) (pass: string) : Props =
    holding (List.ofSeq (Seq.zip (slotIds scheme) [ token; pass ]))

/// The feature with these options of its own, and none that sends a request again or
/// keeps an answer, as a project may start for every client.
let private withSecrets (options: (string * obj) list) : string * obj =
    "feature", mapOf [ "retry", off; "cache", off; "secrets", mapOf (("active", box true) :: options) ]

let private at = "http://secrets.test/api"

let private live (wire: Wire) (given: Props) (options: (string * obj) list) : ProjectNameSDK =
    keyedClient (over given (mapOf [ "base", at; transport wire.Fetch; withSecrets options ]))

let private test' (given: Props) (options: (string * obj) list) : ProjectNameSDK =
    mocked (over given (mapOf [ withSecrets options ]))

let private direct (client: ProjectNameSDK) (path: string) : Props = client.Direct [ "path", path ]

/// Requires that a raw request succeeded.
let private succeeds (client: ProjectNameSDK) (path: string) : unit =
    let answer = direct client path
    let err = held "err" answer
    check $"{path} failed: {err}" (isTrue (held "ok" answer))

/// The message of a raw request that failed.
let private fails (client: ProjectNameSDK) (path: string) : string =
    let answer = direct client path
    check $"{path} did not fail" (isFalse (held "ok" answer))

    match held "err" answer with
    | :? exn as err -> err.Message
    | _ -> ""

/// What a request of this client would carry.
let private prepared (client: ProjectNameSDK) : string option =
    let fetchdef = client.Prepare [ "path", "/" ]
    carried own (textOf (held "url" fetchdef)) (asProps (held "headers" fetchdef))

/// The credential that a client holds, as its auth step reads it.
let private heldBy (client: ProjectNameSDK) : string =
    client.Credentials.Held(client.GetRootCtx(), SdkOption.credentialId (SdkOption.authScheme (client.GetRootCtx())))

let private cleaned (client: ProjectNameSDK) (text: string) : string =
    let root = client.GetRootCtx()
    textOf (root.Utility.Clean root text)

/// What the first operation that reached the API raised, or null.
let private firstCall (wire: Wire) (client: ProjectNameSDK) : exn =
    if not hasCalls then
        skip uncalled

    calls client
    |> List.tryPick (fun (_, call) ->
        let before = wire.Api.Length

        let err =
            try
                call () |> ignore
                null
            with err ->
                err

        if before < wire.Api.Length then Some err else None)
    |> Option.defaultWith (fun () -> failwith "no operation of this SDK reached the API")

// ---- the chain

let chain =
    suite
        "secrets"
        [ case "off, the credential option goes out as ever, and there is no chain" (fun () ->
              for token in [ "OPTKEY01"; null ] do
                  let client = mocked (over (cred token null) (mapOf [ "feature", mapOf [ "secrets", off ] ]))
                  equal (Option.bind formedAs (Option.ofObj token)) (prepared client)
                  check "it has a chain" (client.Secrets()).IsNone)

          case "the credential option wins over the chain, as its first store" (fun () ->
              let client = test' (cred "OPTKEY01" null) [ chainOf (Store [ credId, "STOREKEY01" ]) ]
              equal (formedAs "OPTKEY01") (prepared client)
              equal "OPTKEY01" ((client.Secrets()).Value.GetFrom("options", credId)))

          case "one that is left out, or empty, is found in the chain, beside the password given" (fun () ->
              withEnv [ envOf credId, "ENVKEY01" ] (fun () ->
                  equal (formedAs "ENVKEY01") (prepared (test' (Props()) [ envChain ]))
                  equal (formedAs "ENVKEY01") (prepared (test' (cred "" null) [ envChain ]))
                  equal (formed own "ENVKEY01" "PASS01") (prepared (test' (cred null "PASS01") [ envChain ]))))

          case "with auth switched off neither goes out" (fun () ->
              for token in [ "OPTKEY01"; null ] do
                  let store = Store [ credId, "STOREKEY01" ]
                  let client = test' (over (cred token null) (mapOf [ "auth", off ])) [ chainOf store ]
                  equal null (prepared client)
                  equal [] store.Asked
                  equal false (propAt [ "auth"; "active" ] (atHome (client.Options()))))

          case "a store is asked for each record of the scheme, by its id" (fun () ->
              let store = Store [ credId, "STOREKEY01" ]
              equal (formedAs "STOREKEY01") (prepared (test' (Props()) [ chainOf store ]))
              equal (slotIds scheme) store.Asked)

          case "what no store holds is left out" (fun () ->
              let client = test' (Props()) [ chainOf (Store []) ]
              equal null (prepared client)
              equal "" (heldBy client))

          case "a store that fails fails the call, which sends nothing, and the next one asks again" (fun () ->
              let store = Store [ credId, "STOREKEY01" ]
              store.Before <- fun _ -> failwith "vault unreachable"
              let wire = Wire()
              let client = live wire (Props()) [ chainOf store ]
              contains "vault unreachable" (raised (fun () -> client.Prepare [ "path", "/" ])).Message
              contains "vault unreachable" (fails client "/one")
              equal 0 wire.Calls.Length
              store.Before <- ignore
              succeeds client "/two"
              equal (formedAs "STOREKEY01") wire.Api.Head.Auth)

          case "a hit is kept, a miss is not, and without the cache each request asks" (fun () ->
              let asked (options: (string * obj) list) (values: string list) : string option list * int =
                  let store = Store []
                  let wire = Wire()
                  let client = live wire (Props()) (chainOf store :: options)

                  for value in values do
                      store.Set(credId, value)
                      succeeds client "/thing"

                  [ for call in wire.Api -> call.Auth ],
                  store.Asked |> List.filter ((=) credId) |> List.length

              equal ([ formedAs "KEY01"; formedAs "KEY01" ], 1) (asked [] [ "KEY01"; "KEY02" ])
              equal ([ None; formedAs "KEY02" ], 2) (asked [] [ null; "KEY02" ])
              let always = [ "cache", box false ]
              equal ([ formedAs "KEY01"; formedAs "KEY02" ], 2) (asked always [ "KEY01"; "KEY02" ])
              // One that is revoked stops going out.
              equal ([ formedAs "KEY01"; None ], 2) (asked always [ "KEY01"; null ])

              // A password alone is a part of one, which is asked for again.
              match slotIds scheme with
              | [ user; pass ] ->
                  let store = Store [ pass, "PASS01" ]
                  let wire = Wire()
                  let client = live wire (Props()) [ chainOf store ]
                  succeeds client "/one"
                  store.Set(user, "USER01")
                  succeeds client "/two"
                  equal [ None; formed own "USER01" "PASS01" ] [ for call in wire.Api -> call.Auth ]
              | _ -> ())

          case "the chain is asked by the name that the option gives" (fun () ->
              withEnv [ envOf "api.token", "ENVKEY01"; envOf credId, "OTHER01" ] (fun () ->
                  equal (formedAs "ENVKEY01") (prepared (test' (Props()) [ envChain; "name", "api.token" ]))))

          case "it gives any other secret that it holds, and hides it in a text" (fun () ->
              let memory = mapOf [ "kind", "memory"; "values", mapOf [ "DB_PASSWORD", "dbpass01" ] ]
              let secrets = (test' (Props()) [ "providers", items [ memory ] ]).Secrets().Value
              equal "dbpass01" (secrets.Get "db.password")
              equal "the password is [redacted]" (secrets.Redact "the password is dbpass01"))

          case "an operation has the credential before its request is made, and the options never" (fun () ->
              let wire = Wire()
              let client = live wire (Props()) [ chainOf (Store [ credId, "STOREKEY01" ]) ]
              equal "" (heldBy client)
              firstCall wire client |> ignore
              equal (formedAs "STOREKEY01") wire.Api.Head.Auth
              equal "STOREKEY01" (heldBy client)
              lacks "STOREKEY01" (show (client.Options()))
              lacks "STOREKEY01" (cleaned client "sent STOREKEY01"))

          case "a kind of store that there is none of is refused as the client is made" (fun () ->
              let make (provider: obj) = raised (fun () -> test' (Props()) [ "providers", items [ provider ] ])
              contains "unknown provider kind: nosuch" (make (mapOf [ "kind", "nosuch" ])).Message
              contains "unknown provider kind" (make (Props())).Message)

          case "a name that no store can hold fails each request, and none goes out" (fun () ->
              let wire = Wire()
              let client = live wire (cred "OPTKEY01" null) [ "name", "Not Valid!" ]
              contains "invalid name: Not Valid!" (fails client "/thing")
              equal 0 wire.Calls.Length)

          case "each kind of store that the model selects can be named" (fun () ->
              // Found in the assembly: a kind that is compiled in and not passed on to the
              // chain is refused there as unknown.
              let compiled =
                  [ for kind in typeof<SecretsFeature>.Assembly.GetTypes() do
                        if "Voxgig.Sekreto.Plugins" = kind.Namespace then
                            for held in kind.GetProperties(BindingFlags.Static ||| BindingFlags.Public) do
                                match held.GetValue null with
                                | :? Voxgig.Plugin.Definition as plugin -> plugin.Name
                                | _ -> () ]
                  |> List.sort

              let listed = [ for plugin in (SdkConfig.makeFeature "secrets" :?> SecretsFeature).Plugins -> plugin.Name ]
              equal compiled (List.sort listed)
              let store = Store [ for id in slotIds scheme -> id, "KEY01" ]

              for kind in listed do
                  let named =
                      mapOf
                          [ "kind", box kind
                            "addr", "http://127.0.0.1:9"
                            for key in
                                [ "token"; "project"; "config"; "environment"; "region"; "vault"; "account" ]
                                @ [ "accesskey"; "secretkey"; "file"; "passphrase"; "key" ] do
                                key, "x" ]

                  let wire = Wire()
                  // The first store answers, so that the other one is never asked.
                  let client = live wire (Props()) [ "providers", items [ store.Provider; named ] ]
                  succeeds client "/thing"
                  equal (formed own "KEY01" "KEY01") wire.Api.Head.Auth

              printfn $"secrets: {listed.Length} plugin definition(s) selected by the model") ]

// ---- the exchange

let private refresh = "REFRESH01"

/// A client whose chain holds a refresh token, by the name that its option gives.
let private exchanging (wire: Wire) (given: Props) (exchange: (string * obj) list) : ProjectNameSDK =
    let store = Store [ "refresh_token", refresh ]
    live wire given [ chainOf store; "name", "refresh_token"; "exchange", mapOf (("active", box true) :: exchange) ]

/// Where these clients refresh their token. A scheme that refreshes its own does so
/// where its definition says, unless the option does.
let private endpoint: string * obj = "url", box (at + "/auth/token")

/// A client with a token that the API refuses, as it does no other.
let private stale (wire: Wire) : ProjectNameSDK =
    wire.Reply <-
        fun call reply ->
            if formedAs "STALE01" = call.Auth then
                answer 401 [] (Props())
            else
                reply

    exchanging wire (cred "STALE01" null) [ endpoint ]

/// Sends a request on, in the place of a wrapper above the feature.
let private wrapping (client: ProjectNameSDK) (wrap: (string -> Props -> obj) -> string -> Props -> obj) : unit =
    let utility = client.GetRootCtx().Utility
    let inner = utility.Fetcher
    utility.Fetcher <- fun ctx url fetchdef -> wrap (inner ctx) url fetchdef

let exchange =
    suite
        "secrets: exchange"
        [ case "a refresh token gets an access token, which every request carries" (fun () ->
              let wire = Wire()
              let client = exchanging wire (Props()) []

              for path in [ "/one"; "/two"; "/three" ] do
                  succeeds client path

              equal [ mapOf [ "refresh_token", refresh ] ] [ for call in wire.Refreshes -> call.Fields ]
              let call = wire.Refreshes.Head
              equal ("POST", "manual") (call.Method, call.Redirect)
              equal "application/json" (held "content-type" call.Headers)
              check "nothing bounds the refresh" call.Signal.CanBeCanceled
              equal [ for _ in 1..3 -> formedAs "ACCESS01" ] [ for call in wire.Api -> call.Auth ])

          case "one given in code wins over the chain" (fun () ->
              let wire = Wire()
              succeeds (exchanging wire (mapOf [ "refresh", "EXPLICIT01" ]) [ endpoint ]) "/thing"
              equal [ mapOf [ "refresh_token", "EXPLICIT01" ] ] [ for call in wire.Refreshes -> call.Fields ])

          case "a token past its life is renewed before it is sent, and no other" (fun () ->
              let lasting = Wire(life = 3600)
              let client = exchanging lasting (Props()) []
              List.iter (succeeds client) [ "/one"; "/two" ]
              equal 1 lasting.Refreshes.Length

              // It is renewed a minute early.
              let wire = Wire(life = 61)
              let client = exchanging wire (Props()) []
              succeeds client "/one"
              let before = wire.Refreshes.Length
              Thread.Sleep 1100
              succeeds client "/two"
              let renewed = wire.Refreshes.Length - before
              check "a token past its life went out" (0 < renewed)
              let field = mapOf [ "refresh_token", refresh ]
              equal [ for _ in wire.Refreshes -> field ] [ for call in wire.Refreshes -> call.Fields ]
              let last = formedAs $"ACCESS0{wire.Refreshes.Length}"
              equal [ formedAs "ACCESS01"; last ] [ for call in wire.Api -> call.Auth ]
              printfn $"secrets: refresh grant renewed {renewed} token(s) on expiry")

          case "a renewal that fails leaves the token held for the API to judge" (fun () ->
              let wire = Wire(life = 1, grants = 1)
              let client = exchanging wire (Props()) []
              succeeds client "/one"
              Thread.Sleep 1100
              succeeds client "/two"
              check "the token was not renewed" (1 < wire.Refreshes.Length)
              equal [ formedAs "ACCESS01"; formedAs "ACCESS01" ] [ for call in wire.Api -> call.Auth ])

          case "a refused request is sent again with a new token, where the refused one stood" (fun () ->
              let wire = Wire(statuses = [ 401; 200 ])
              succeeds (exchanging wire (cred null "PASS01") []) "/thing?q=1#end"
              equal 2 wire.Refreshes.Length
              let tokens = [ for token in [ "ACCESS01"; "ACCESS02" ] -> formed own token "PASS01" ]
              equal tokens [ for call in wire.Api -> call.Auth ]

              for call in wire.Api do
                  contains "q=1" call.Url)

          case "whatever the scheme, it goes where the auth step places one" (fun () ->
              let others =
                  schemes
                  |> List.filter (fun one ->
                      not (isText "" (held "name" one))
                      && textOf (held "name" one) <> textOf (held "name" scheme)
                      && List.contains (textOf (held "kind" one)) placing
                      && place one = place schemes.Head)

              let auths = (Props(), scheme) :: [ for one in others -> mapOf [ "scheme", held "name" one ], one ]

              for auth, chosen in auths do
                  let options (token: string) =
                      over (credentialOf chosen [ token; "PASS01" ]) (mapOf [ "auth", auth ])

                  let wire = Wire(statuses = [ 401; 200 ])
                  succeeds (exchanging wire (options null) []) "/thing"
                  equal (prepared (mocked (options "ACCESS02"))) wire.Api[1].Auth

              printfn
                  $"secrets: re-placed {auths.Length} refreshed token(s) in the {place own} as prepareAuth places one")

          case "a refused stream goes out again from a fresh copy, or not at all" (fun () ->
              let sent (given: (string * obj) list) =
                  let wire = Wire(statuses = [ 401; 200 ])
                  let bodies = List<string>()

                  wire.Reply <-
                      fun call reply ->
                          if call.Url.Contains "/thing" then
                              match call.Body with
                              | :? Stream as body -> bodies.Add((new StreamReader(body)).ReadToEnd())
                              | body -> bodies.Add(textOf body)

                          reply

                  let client = exchanging wire (Props()) []
                  let fetchdef = client.Prepare [ "path", "/thing" ]
                  let root = client.GetRootCtx()
                  let ctx = root.Utility.MakeContext (mapOf [ "opname", "direct" ]) root
                  let fetchdef = over fetchdef (mapOf (("method", box "PUT") :: given))
                  let got = fattempt (fun () -> root.Utility.Fetcher ctx (textOf (held "url" fetchdef)) fetchdef)
                  client, wire, List.ofSeq bodies, got

              let reopen = "reopen", box (fun () -> streamOf "FILE")

              match sent [ "body", streamOf "FILE"; reopen ] with
              | _, wire, bodies, Ok got ->
                  equal (200, [ "FILE"; "FILE" ], 2) (held "status" (got :?> Props), bodies, wire.Refreshes.Length)
                  equal (formedAs "ACCESS02") wire.Api[1].Auth
              | _, _, _, Error err -> raise err

              match sent [ "body", streamOf "FILE" ] with
              | client, wire, bodies, Error err ->
                  equal ("binary_source_spent", [ "FILE" ], 2) (codeOf err, bodies, wire.Refreshes.Length)
                  contains "(status 401)" err.Message
                  // The next request has the token that was refreshed for this one.
                  succeeds client "/thing"
                  equal (2, formedAs "ACCESS02") (wire.Refreshes.Length, wire.Api[1].Auth)
              | _ -> failwith "a spent stream went out again"

              match sent [] with
              | _, _, bodies, Ok got -> equal (200, [ ""; "" ]) (held "status" (got :?> Props), bodies)
              | _, _, _, Error err -> raise err)

          case "a request is sent again once, and for a status of the option alone" (fun () ->
              for statuses, options, sent in
                  [ [ 401 ], [], 2
                    [ 403 ], [], 1
                    [ 403; 200 ], [ "statuses", box (items [ 403 ]) ], 2
                    [ 401 ], [ "statuses", box (items [ 403 ]) ], 1
                    [ 401 ], [ "retries", box 3 ], 4
                    [ 401 ], [ "retries", box 0 ], 1 ] do
                  let wire = Wire(statuses = statuses)
                  direct (exchanging wire (Props()) options) "/thing" |> ignore
                  equal (sent, sent) (wire.Api.Length, wire.Refreshes.Length))

          case "the endpoint and the names of its fields are the options'" (fun () ->
              for path in [ "oauth/grant"; "/oauth/grant" ] do
                  let wire = Wire(path = "oauth/grant", field = "token")
                  let options = [ "path", path; "request", "grant"; "response", "token"; "method", "PUT" ]
                  succeeds (exchanging wire (Props()) [ for name, value in options -> name, box value ]) "/thing"
                  let call = List.exactlyOne wire.Refreshes
                  equal (at + "/oauth/grant", "PUT", mapOf [ "grant", refresh ]) (call.Url, call.Method, call.Fields)
                  equal (formedAs "ACCESS01") wire.Api.Head.Auth)

          case "a url is the endpoint whatever the path, and one that is not absolute is refused" (fun () ->
              let url = "https://auth.example.com/auth/token"
              let wire = Wire()
              succeeds (exchanging wire (Props()) [ "url", url; "path", "not/here" ]) "/thing"
              equal [ url ] [ for call in wire.Refreshes -> call.Url ]
              check $"the API left its base: {wire.Api.Head.Url}" (wire.Api.Head.Url.StartsWith(at + "/"))
              equal (formedAs "ACCESS01") wire.Api.Head.Auth

              let bad =
                  [ "auth/token"; "/auth/token"; "ftp://auth.example.com/token"; "https://" ]
                  @ [ "auth.example.com/token"; "http://?x" ]

              for url in bad do
                  let message = (raised (fun () -> exchanging (Wire()) (Props()) [ "url", url ])).Message
                  contains "feature.secrets" message
                  contains ("url:" + url) message

              printfn
                  "%s"
                  ($"secrets: exchange.url refreshed {wire.Refreshes.Length} token(s) at its endpoint, "
                   + $"and construction refused {bad.Length} url(s)"))

          case "a token given in code is sent before any is refreshed" (fun () ->
              let wire = Wire()
              succeeds (exchanging wire (cred "HELDTOKEN01" null) []) "/thing"
              equal (0, formedAs "HELDTOKEN01") (wire.Refreshes.Length, wire.Api.Head.Auth)

              let wire = Wire()
              succeeds (stale wire) "/thing"
              equal [ formedAs "STALE01"; formedAs "ACCESS01" ] [ for call in wire.Api -> call.Auth ])

          case "without a refresh token the request fails, and names where one is looked for" (fun () ->
              let wire = Wire()
              let options = [ "name", box "refresh_token"; "exchange", mapOf [ "active", true ] ]
              let message = fails (live wire (Props()) (chainOf (Store []) :: options)) "/thing"
              contains "secrets: no refresh token: the provider chain has no 'refresh_token'" message
              contains " is unset" message
              equal 0 wire.Calls.Length)

          case "an exchange that fails fails the first request, and leaves a later refusal as it is" (fun () ->
              let wire = Wire(grants = 0)
              let message = fails (exchanging wire (Props()) []) "/thing"
              contains $"secrets: token exchange failed: 500 from {at}/auth/token" message
              equal (1, 0) (wire.Refreshes.Length, wire.Api.Length)

              let wire = Wire(statuses = [ 401 ], grants = 1)
              equal 401 (held "status" (direct (exchanging wire (Props()) []) "/thing"))
              equal (2, 1) (wire.Refreshes.Length, wire.Api.Length)

              let wire = Wire(field = "other")
              let message = fails (exchanging wire (Props()) []) "/thing"
              contains "secrets: token exchange returned no 'access_token' field from" message)

          case "an answer that is not handed on is let go once" (fun () ->
              let released (wire: Wire) (options: (string * obj) list) (reply: Call -> Props -> Props) =
                  let bodies = List<string * Counted>()

                  wire.Reply <-
                      fun call given ->
                          let answer = reply call given
                          let body = new Counted()
                          answer["body"] <- body
                          let path = call.Url.Substring(at.Length).Split '?'
                          bodies.Add($"""{held "status" answer} {path[0]}""", body)
                          answer

                  let client = exchanging wire (mapOf [ "path", mapOf [ "prefix", "" ] ]) options
                  direct client "/thing" |> ignore
                  [ for name, body in bodies -> $"{name}: {body.Released}" ]

              let asIs _ answer = answer

              equal
                  [ "200 /auth/token: 0"; "401 /thing: 1"; "200 /auth/token: 0"; "200 /thing: 1" ]
                  (released (Wire(statuses = [ 401; 200 ])) [] asIs)

              equal
                  [ "200 /auth/token: 0"; "401 /thing: 1"; "500 /auth/token: 1" ]
                  (released (Wire(statuses = [ 401 ], grants = 1)) [] asIs)

              equal
                  [ "307 /auth/token: 1"; "200 /moved/token: 0"; "200 /thing: 1" ]
                  (released (Wire()) [ "redirect", "same-origin" ] (fun call given ->
                      if call.Url.EndsWith "/auth/token" then
                          answer 307 [ "location", "/api/moved/token" ] null
                      elif call.Url.EndsWith "/moved/token" then
                          answer 200 [] (mapOf [ "access_token", "ACCESS01" ])
                      else
                          given)))

          case "an answer without its json is read as it is, and let go" (fun () ->
              let sent (body: obj) : Wire * string =
                  let wire = Wire()

                  wire.Reply <-
                      fun call reply ->
                          if call.Url.EndsWith "/auth/token" then
                              mapOf [ "status", 200; "headers", Props(); "body", body ]
                          else
                              reply

                  let answer = direct (exchanging wire (Props()) []) "/thing"
                  wire, textOf (held "err" answer)

              let wire, _ = sent (mapOf [ "access_token", "ACCESS01" ])
              equal (formedAs "ACCESS01") wire.Api.Head.Auth
              let body = new Counted()
              contains "returned no 'access_token' field" (snd (sent body))
              equal 1 body.Released)

          case "with auth switched off nothing is refreshed, and nothing is sent again" (fun () ->
              let wire = Wire(statuses = [ 401 ])
              direct (exchanging wire (mapOf [ "auth", off ]) []) "/thing" |> ignore
              equal (1, 0, null) (wire.Api.Length, wire.Refreshes.Length, wire.Api.Head.Auth))

          case "a refusal is about the token that the request carried" (fun () ->
              let wire = Wire()
              let client = stale wire

              // Another request refreshes the token once this one is made, and before it is sent.
              wrapping client (fun send url fetchdef ->
                  if url.Contains "/held" then
                      succeeds client "/other"

                  send url fetchdef)

              succeeds client "/held"
              let held = wire.Api |> List.filter _.Url.Contains("/held")
              equal [ formedAs "STALE01"; formedAs "ACCESS01" ] [ for call in held -> call.Auth ]
              equal 1 wire.Refreshes.Length

              printfn
                  "%s"
                  ("secrets: a request refused on the token it carried took the "
                   + $"one refreshed since: {wire.Refreshes.Length} exchange(s)"))

          case "a call keeps what it was sent with, whatever a later one finds" (fun () ->
              let wire = Wire()
              let client = stale wire
              let root = client.GetRootCtx()

              let asking () : Context =
                  let ctx = root.Utility.MakeContext (mapOf [ "opname", "load" ]) root
                  root.Utility.FeatureHook ctx "PreSpec"
                  ctx

              let first = asking ()
              succeeds client "/other"
              let second = asking ()
              equal [ "STALE01"; "ACCESS01" ] [ for ctx in [ first; second ] -> SdkOption.heldOption ctx credId ])

          case "a token that the project's own model gives is hidden in a text" (fun () ->
              if "secrets" = textOf (held "feature" scheme) then
                  skip "the scheme of these clients has its refresh token in an option of its own"

              let client = live (Wire()) (Props()) []
              let exchange = mapOf [ "active", box true; "refresh", "MODELREFRESH01" ]
              SecretsFeature().Init(client.GetRootCtx(), mapOf [ "exchange", exchange ])
              equal "probe [redacted]" (cleaned client "probe MODELREFRESH01"))

          case "a refused credential that a wrapper wrote its own way is replaced" (fun () ->
              let wire = Wire()
              let mutable newest = ref "ACCESS01"

              wire.Reply <-
                  fun call reply ->
                      let sent = call.Auth |> Option.map _.Replace("hook.", "")

                      if call.Url.EndsWith "/auth/token" || formedAs newest.Value = sent then
                          reply
                      else
                          answer 401 [] (Props())

              let client = exchanging wire (cred "STALE01" null) [ endpoint ]

              wrapping client (fun send url fetchdef ->
                  let headers = asProps (held "headers" fetchdef)
                  let sent = carried own url headers |> Option.get
                  let form (value: obj) = (textOf value).Replace(sent, "hook." + sent)
                  let headers = mapOf [ for name, value in pairs headers -> name, form value ]
                  send (form url) (over fetchdef (mapOf [ "headers", headers ])))

              for token in [ "ACCESS01"; "ACCESS02" ] do
                  newest.Value <- token
                  succeeds client "/planet"

              let own = wire.Api |> List.filter (fun call -> call.Auth |> Option.exists _.StartsWith("hook."))
              equal (2, 2) (own.Length, wire.Refreshes.Length))

          case "a wrapper that sends a request again sends the token refreshed since" (fun () ->
              let wire = Wire(statuses = [ 401; 503; 200 ])
              let client = exchanging wire (Props()) []

              wrapping client (fun send url fetchdef ->
                  let answer = send url fetchdef
                  if 503 = toInt (prop "status" answer) then send url fetchdef else answer)

              succeeds client "/thing"

              equal
                  [ for token in [ "ACCESS01"; "ACCESS02"; "ACCESS02" ] -> formedAs token ]
                  [ for call in wire.Api -> call.Auth ]

              equal 2 wire.Refreshes.Length)

          case "a refusal from another origin refreshes nothing, and hears of no credential" (fun () ->
              let wire = Wire(statuses = [ 403; 200; 403 ])
              let client = exchanging wire (Props()) [ "statuses", items [ 401; 403 ] ]
              succeeds client "/thing"
              equal 2 wire.Refreshes.Length
              let root = client.GetRootCtx()
              let ctx = root.Utility.MakeContext (mapOf [ "opname", "load" ]) root
              let spec = mapOf [ "headers", mapOf [ "Range", "bytes=0-9" ] ]
              equal 403 (prop "status" (bareRequest ctx "http://elsewhere.test/denied" spec))
              equal (2, 3) (wire.Refreshes.Length, wire.Api.Length)
              let sent = wire.Api[2].Url + show wire.Api[2].Headers
              contains "bytes=0-9" sent

              for secret in [ refresh; "ACCESS0" ] do
                  lacks secret sent)

          case "the refresh token that an answer gives is sent next, until the store changes its own" (fun () ->
              let sentNext = Dictionary(dict [ "held", 0; "uncached", 0; "changed", 0; "kept", 0 ])
              let add (name: string) (count: int) = sentNext[name] <- sentNext[name] + count

              for cache in [ true; false ] do
                  let store = Store [ "refresh_token", refresh ]
                  let wire = Wire(statuses = [ 401; 200; 401; 200; 401; 200 ])
                  let sent = List<string>()
                  let takes = ref refresh

                  // Takes each refresh token once, and answers with the next.
                  wire.Reply <-
                      fun call reply ->
                          if not (call.Url.EndsWith "/auth/token") then
                              reply
                          else
                              let token = textOf (prop "refresh_token" call.Fields)
                              sent.Add token

                              if takes.Value <> token then
                                  answer 401 [] (Props())
                              else
                                  takes.Value <- $"ROTATED0{sent.Count}"
                                  let access = (held "json" reply :?> (unit -> obj)) () :?> Props
                                  answer 200 [] (over access (mapOf [ "refresh_token", takes.Value ]))

                  let exchange = "exchange", box (mapOf [ "active", true ])
                  let options = [ chainOf store; "name", box "refresh_token"; "cache", box cache; exchange ]
                  let client = live wire (Props()) options
                  List.iter (succeeds client) [ "/one"; "/two" ]
                  equal [ refresh; "ROTATED01"; "ROTATED02" ] sent
                  add (if cache then "held" else "uncached") 2
                  lacks "ROTATED0" (cleaned client "sent ROTATED01, then ROTATED02")

                  if not cache then
                      takes.Value <- "REFRESH02"
                      store.Set("refresh_token", takes.Value)
                      succeeds client "/three"
                      equal "REFRESH02" sent[3]
                      add "changed" 1

              // What each kind of request sends next, by what its answer holds.
              for request, held', next in
                  [ "refresh", [ "refresh", "NEXT01" ], "NEXT01"
                    "refreshToken", [ "refreshToken", "NEXT01"; "refresh_token", "OTHER01" ], "NEXT01"
                    "refreshToken", [ "refresh_token", "NEXT01" ], "NEXT01"
                    "refresh_token", [ "refresh_token", "" ], refresh
                    "api_key", [ "api_key", "OTHER01"; "refresh_token", "OTHER01" ], refresh ] do
                  let wire = Wire(statuses = [ 401; 200 ])

                  wire.Reply <-
                      fun call reply ->
                          if call.Url.EndsWith "/auth/token" then
                              let access = (held "json" reply :?> (unit -> obj)) () :?> Props
                              answer 200 [] (over access (mapOf [ for name, value in held' -> name, value ]))
                          else
                              reply

                  succeeds (exchanging wire (Props()) [ "request", request ]) "/thing"
                  let fields = [ for token in [ refresh; next ] -> mapOf [ request, token ] ]
                  equal fields [ for call in wire.Refreshes -> call.Fields ]
                  add "kept" (if refresh = next then 1 else 0)

              printfn
                  "%s"
                  ($"""secrets: rotated refresh tokens: sent next {sentNext["held"]} of 2, """
                   + $"""with cache off {sentNext["uncached"]} of 2, """
                   + $"""a changed store's {sentNext["changed"]} of 1, another kind's kept {sentNext["kept"]} of 2"""))

          case "a refreshed token is the feature's, never in the options, and hidden in a text" (fun () ->
              let wire = Wire(statuses = [ 401; 200 ])
              let client = exchanging wire (Props()) []
              succeeds client "/thing"
              equal "ACCESS02" (heldBy client)
              let options = show (client.Options())

              for secret in [ refresh; "ACCESS01"; "ACCESS02" ] do
                  lacks secret options

              lacks "ACCESS0" (cleaned client "refreshed ACCESS01, then ACCESS02"))

          case "test mode refreshes nothing, and asks no endpoint" (fun () ->
              let wire = Wire()
              let store = Store [ "refresh_token", refresh ]

              let client =
                  test'
                      (mapOf [ "base", at; transport wire.Fetch ])
                      [ chainOf store; "name", "refresh_token"; "exchange", mapOf [ "active", true ] ]

              equal (formedAs "test-access_token") (prepared client)
              equal 0 wire.Calls.Length) ]

// ---- a call that waits

/// An API whose token endpoint answers once it is let go, with a refresh token as well.
type private Withheld(?life: int) =
    let wire = Wire(?life = life)
    let entered = new SemaphoreSlim 0
    let release = new ManualResetEventSlim()
    let bodies = ConcurrentQueue<Counted>()

    member val Refused = "STALE01" with get, set

    /// The body of each refusal.
    member _.Bodies = List.ofSeq bodies

    member _.Wire = wire
    member _.Entered = entered
    member _.Release = release

    member this.Client (given: Props) (features: (string * obj) list) : ProjectNameSDK =
        wire.Reply <-
            fun call reply ->
                if call.Url.EndsWith "/auth/token" then
                    entered.Release() |> ignore
                    release.Wait()
                    let access = (held "json" reply :?> (unit -> obj)) () :?> Props
                    let next = (textOf access["access_token"]).Replace("ACCESS", "NEXT")
                    answer 200 [] (over access (mapOf [ "refresh_token", next ]))
                elif formedAs this.Refused = call.Auth then
                    let body = new Counted()
                    bodies.Enqueue body
                    over (answer 401 [] null) (mapOf [ "body", body ])
                else
                    reply

        let store = Store [ "refresh_token", refresh ]
        let exchange = mapOf [ "active", box true; endpoint ]
        let _, own = withSecrets [ chainOf store; "name", "refresh_token"; "exchange", exchange ]
        let feature = over (asProps own) (mapOf features)
        keyedClient (over given (mapOf [ "base", at; transport wire.Fetch; "feature", feature ]))

/// Each reason for a call to wait for a refresh, with a client whose next call has it.
let private reasons: (string * ((string * obj) list -> Withheld * ProjectNameSDK)) list =
    [ "no token yet",
      fun features ->
          let api = Withheld()
          api, api.Client (Props()) features
      "a refused token",
      fun features ->
          let api = Withheld()
          api, api.Client (cred "STALE01" null) features
      "a token past its life",
      fun features ->
          let api = Withheld(61)
          let client = api.Client (Props()) features
          api.Release.Set()
          succeeds client "/before"
          api.Entered.Wait()
          api.Release.Reset()
          Thread.Sleep 1100
          api, client ]

/// Requires that what the refresh brought serves the next calls: its token, and after
/// a refusal of that its refresh token.
let private isKept (api: Withheld) (client: ProjectNameSDK) : unit =
    let count = api.Wire.Refreshes.Length
    succeeds client "/next"
    equal count api.Wire.Refreshes.Length
    api.Refused <- $"ACCESS0{count}"
    succeeds client "/refused"
    let last = List.last api.Wire.Refreshes
    equal (count + 1, $"NEXT0{count}") (api.Wire.Refreshes.Length, textOf (prop "refresh_token" last.Fields))

let waits =
    suite
        "secrets: a call that waits"
        [ case "leaves a refresh once it is cancelled, and the others get what it brings" (fun () ->
              let left =
                  [ for reason, make in reasons do
                        for starts in [ true; false ] do
                            let api, client = make []
                            use source = new CancellationTokenSource()
                            let ctrl = mapOf [ "signal", source.Token ]
                            let leaves () = client.Direct [ "path", "/left"; "ctrl", ctrl ]
                            let stays () = direct client "/stays"
                            let one = beside (if starts then leaves else stays)
                            api.Entered.Wait()
                            let other = beside (if starts then stays else leaves)
                            Thread.Sleep 50
                            source.Cancel()
                            let left, stayed = if starts then one, other else other, one
                            check $"{reason}: the cancelled call waits on" (left.Wait 5000)
                            equal (reason, "request_aborted") (reason, codeOf (held "err" left.Result))
                            check $"{reason}: the other call left too" (not stayed.IsCompleted)
                            api.Release.Set()
                            equal (reason, null) (reason, held "err" stayed.Result)
                            isKept api client
                            check $"{reason}: a refusal is held" (api.Bodies |> List.forall (fun body -> 1 = body.Released))
                            reason ]

              printfn $"secrets: {left.Length} cancelled call(s) left a refresh, which went on")

          if carries "timeout" then
              case "leaves it at the deadline of timeout too" (fun () ->
                  for reason, make in reasons do
                      let api, client = make [ "timeout", mapOf [ "active", true; "ms", 1000 ] ]
                      let answer = direct client "/left"
                      equal (reason, "timeout") (reason, codeOf (held "err" answer))
                      api.Release.Set()
                      isKept api client)

              case "has one deadline for its wait and its request" (fun () ->
                  let api = Withheld()
                  let client = api.Client (Props()) [ "timeout", mapOf [ "active", true; "ms", 900 ] ]
                  let reply = api.Wire.Reply
                  api.Release.Set()

                  api.Wire.Reply <-
                      fun call given ->
                          Thread.Sleep 600
                          reply call given

                  equal "timeout" (codeOf (held "err" (direct client "/thing"))))

          case "leaves a lookup once it is cancelled, which goes on for the others" (fun () ->
              let entered, release = new ManualResetEventSlim(), new ManualResetEventSlim()

              let store =
                  Store(
                      [ for id in slotIds scheme -> id, "CHAIN01" ],
                      Before =
                          fun _ ->
                              entered.Set()
                              release.Wait()
                  )

              let wire = Wire()
              let client = live wire (Props()) [ chainOf store ]
              use source = new CancellationTokenSource()
              let ctrl = mapOf [ "signal", source.Token ]
              let left = beside (fun () -> client.Direct [ "path", "/left"; "ctrl", ctrl ])
              entered.Wait()
              let stayed = beside (fun () -> direct client "/stays")
              source.Cancel()
              check "the cancelled call waits on" (left.Wait 5000)
              equal "request_aborted" (codeOf (held "err" left.Result))
              release.Set()
              equal null (held "err" stayed.Result)
              equal (1, slotIds scheme) (wire.Api.Length, store.Asked))

          case "is refused where the lookup itself makes it" (fun () ->
              let said = ref ""
              let own = ref null

              let store =
                  Store(
                      [ for id in slotIds scheme -> id, "CHAIN01" ],
                      Before = fun _ -> said.Value <- fails own.Value "/inner"
                  )

              own.Value <- live (Wire()) (Props()) [ chainOf store ]
              succeeds own.Value "/outer"
              contains "secrets: what finds the credential makes a request that needs it" said.Value) ]

// ---- a redirect of the exchange

/// An origin whose token endpoint answers with a redirect, and another origin. Each
/// has a token for whoever asks it elsewhere.
type private Redirecting(status: int, location: string -> string -> string) =
    let away = new Origin(fun _ -> json 200 """{"access_token":"ELSEWHERE01"}""")

    let origin =
        new Origin(fun asked ->
            if "/api/auth/token" = asked.Target then
                moved status (location ("http://" + asked.Header "host") (away.Base + "/api/auth/token"))
            else
                json 200 """{"access_token":"MOVED01"}""")

    member _.Base = origin.Base + "/api"
    member _.Away = away
    /// How often the endpoint was asked, and what else arrived.
    member _.Exchanged = origin.Asked |> List.filter (fun asked -> "/api/auth/token" = asked.Target) |> List.length

    member _.Followed =
        [ for asked in origin.Asked do
              if "/api/auth/token" <> asked.Target then
                  $"{asked.Method} {asked.Target} {asked.Text}".Trim() ]

    interface IDisposable with
        member _.Dispose() =
            (origin :> IDisposable).Dispose()
            (away :> IDisposable).Dispose()

let private redirected (at: string) (url: string) (exchange: (string * obj) list) : ProjectNameSDK =
    let exchange = mapOf ([ "active", box true; "url", url ] @ exchange)
    let given = mapOf [ "base", at; "refresh", refresh; "path", mapOf [ "prefix", "" ] ]
    keyedClient (over given (mapOf [ withSecrets [ "name", "refresh_token"; "exchange", exchange ] ]))

let redirects =
    suite
        "secrets: a redirect of the exchange"
        [ case "is a failure, and nothing follows it" (fun () ->
              let mutable refused, followed = 0, 0

              let answers: (int * (string -> string -> string)) list =
                  [ 307, (fun _ away -> away)
                    308, (fun _ away -> away)
                    302, (fun _ away -> away)
                    307, (fun _ _ -> "/api/moved/token") ]

              for status, location in answers do
                  use servers = new Redirecting(status, location)
                  let url = servers.Base + "/auth/token"
                  let client = redirected servers.Base url []
                  contains $"token exchange failed: {status} from {url}" (fails client "/thing")
                  refused <- refused + 1
                  followed <- followed + servers.Away.Asked.Length + servers.Followed.Length

              printfn $"secrets: exchange refused {refused} redirect(s), {followed} followed"
              equal (4, 0) (refused, followed))

          case "is followed on its own origin alone, where the option says so" (fun () ->
              let mutable refused, followed, elsewhere = 0, 0, 0
              let sent = $"""{{"refresh_token":"{refresh}"}}"""

              let cases: (int * (string -> string -> string) * string option) list =
                  [ 307, (fun _ _ -> "/api/moved/token"), Some "/api/moved/token"
                    308, (fun own _ -> own + "/api/moved/token"), Some "/api/moved/token"
                    // A Location of a query alone keeps the path that answered.
                    307, (fun _ _ -> "?step=2"), Some "/api/auth/token?step=2"
                    307, (fun _ away -> away), None
                    302, (fun _ _ -> "/api/moved/token"), None
                    307, (fun _ _ -> "/api/auth/token"), None ]

              for status, location, path in cases do
                  use servers = new Redirecting(status, location)
                  let url = servers.Base + "/auth/token"
                  let client = redirected servers.Base url [ "redirect", "same-origin" ]

                  match path with
                  | Some path ->
                      succeeds client "/thing"
                      equal (2, $"POST {path} {sent}") (servers.Followed.Length, servers.Followed.Head)
                      followed <- followed + 1
                  | None ->
                      contains $"token exchange failed: {status} from {url}" (fails client "/thing")
                      equal [] servers.Followed
                      refused <- refused + 1

                  elsewhere <- elsewhere + servers.Away.Asked.Length

                  // One to itself ends at the limit.
                  if "/api/auth/token" = location "" "" then
                      equal 6 servers.Exchanged

              printfn
                  "%s"
                  ($"secrets: exchange opt-in followed {followed} redirect(s) on its own origin, "
                   + $"refused {refused}, {elsewhere} elsewhere")

              equal (3, 3, 0) (followed, refused, elsewhere))

          case "is judged by the url of the exchange, not by the base" (fun () ->
              for isOwn in [ true; false ] do
                  use servers =
                      new Redirecting(307, (fun _ away -> if isOwn then "/api/moved/token" else away))

                  let url = servers.Base + "/auth/token"
                  let client = redirected (servers.Away.Base + "/api") url [ "redirect", "same-origin" ]

                  if isOwn then
                      succeeds client "/thing"
                      equal 1 servers.Followed.Length
                      equal [ "/api/thing" ] [ for asked in servers.Away.Asked -> asked.Path ]
                  else
                      contains $"token exchange failed: 307 from {url}" (fails client "/thing")
                      equal ([], 0) (servers.Followed, servers.Away.Asked.Length)) ]

// ---- the client's own credentials

let private clientId = "CLIENT01"

// Each half is form-encoded before the pair is joined: its colon, its slash and its
// space are not in the pair.
let private clientSecret = "S3CR:ET/01 x"
let private clientPair = "CLIENT01:S3CR%3AET%2F01+x"

let private basicOf (pair: string) : string = "Basic " + Convert.ToBase64String(Encoding.UTF8.GetBytes pair)

let private granting (wire: Wire) (given: Props) (store: Store) (options: (string * obj) list) : ProjectNameSDK =
    let exchange = mapOf [ "active", true; "grant", "client_credentials" ]
    live wire given (chainOf store :: ("exchange", box exchange) :: options)

let private clientStore () : Store =
    Store [ "client.id", clientId; "client.secret", clientSecret ]

let clientCredentials =
    let mutable refreshed, refusals, expiries, blocked, leaks = ref 0, ref 0, ref 0, ref 0, ref 0
    let add (count: int ref) (more: int) = count.Value <- count.Value + more

    /// Requires each refresh to have been the grant: this form, and the client's pair.
    let granted (wire: Wire) (body: string) (pair: string) : unit =
        for call in wire.Refreshes do
            equal ("POST", "manual", body) (call.Method, call.Redirect, call.Body)
            equal "application/x-www-form-urlencoded" (held "content-type" call.Headers)
            equal (basicOf pair) (held "authorization" call.Headers)

        add refreshed wire.Refreshes.Length

    suite
        "secrets: client credentials"
        [ case "the grant is a form, sent with the client's own pair" (fun () ->
              let wire = Wire()
              let scope = mapOf [ "client", mapOf [ "scope", "payments:read accounts" ] ]
              succeeds (granting wire scope (clientStore ()) []) "/thing"
              equal 1 wire.Refreshes.Length
              granted wire "grant_type=client_credentials&scope=payments%3Aread+accounts" clientPair
              equal (formedAs "ACCESS01") wire.Api.Head.Auth)

          case "without a scope it is the grant alone, and its token serves the next request" (fun () ->
              let wire = Wire(life = 3600)
              let client = granting wire (Props()) (clientStore ()) []
              List.iter (succeeds client) [ "/one"; "/two" ]
              equal 1 wire.Refreshes.Length
              granted wire "grant_type=client_credentials" clientPair
              equal (formedAs "ACCESS01") wire.Api[1].Auth)

          case "a pair given in code wins over the chain" (fun () ->
              let pair = mapOf [ "client", mapOf [ "id", "EXPLICITID01"; "secret", "EXPLICITSECRET01" ] ]

              // It can meet a set whose scheme declares an exchange of its own.
              let exchange =
                  setOf (atPath (over pair (mapOf [ "base", at ])))
                  |> Option.bind (held "scheme" >> mapsIn >> List.tryPick (held "exchange" >> asProps >> Option.ofObj))
                  |> Option.toObj

              let wire =
                  match held "url" exchange with
                  | Filled url -> Wire(path = Uri(url).AbsolutePath.TrimStart '/')
                  | _ -> Wire()

              let client = granting wire pair (clientStore ()) []
              succeeds client "/thing"
              equal 1 wire.Refreshes.Length

              let scope =
                  match held "scope" exchange with
                  | Filled scope -> "&scope=" + Uri.EscapeDataString(scope).Replace("%20", "+")
                  | _ -> ""

              granted wire ("grant_type=client_credentials" + scope) "EXPLICITID01:EXPLICITSECRET01"
              equal "EXPLICITID01" ((client.Secrets()).Value.GetFrom("options", "client.id")))

          case "a refusal gets a new token by the grant" (fun () ->
              let wire = Wire(statuses = [ 401; 200 ])
              succeeds (granting wire (Props()) (clientStore ()) []) "/thing"
              equal [ formedAs "ACCESS01"; formedAs "ACCESS02" ] [ for call in wire.Api -> call.Auth ]
              equal 2 wire.Refreshes.Length
              granted wire "grant_type=client_credentials" clientPair
              add refusals 1)

          case "a refresh never sends half of one pair with half of another" (fun () ->
              let wire = Wire(statuses = [ 401; 200 ])
              let store = Store [ "client.id", "ID01"; "client.secret", "SECRET01" ]
              use halfway = new ManualResetEventSlim()
              use go = new ManualResetEventSlim()
              let client = granting wire (Props()) store [ "cache", false ]
              succeeds client "/one"

              // Without the cache each request asks for the pair, one half at a time. This one
              // has the first half of a changed pair as another refresh is sent.
              let refreshed = ref 0

              wire.Reply <-
                  fun call reply ->
                      if call.Url.Contains "/two" && 0 = refreshed.Value then
                          refreshed.Value <- 1
                          store.Set("client.id", "ID02")
                          store.Set("client.secret", "SECRET02")

                          store.Before <-
                              fun name ->
                                  if "client.secret" = name then
                                      halfway.Set()
                                      go.Wait()

                          beside (fun () -> direct client "/three") |> ignore
                          check "the chain was not asked" (halfway.Wait 5000)
                          answer 401 [] (Props())
                      else
                          reply

              succeeds client "/two"
              go.Set()
              let pairs = [ for call in wire.Refreshes -> held "authorization" call.Headers ]
              check $"half of a pair went out: {pairs}" (pairs |> List.forall ((=) (box (basicOf "ID01:SECRET01")))))

          case "a token past its life is renewed before it is sent" (fun () ->
              let wire = Wire(life = 1)
              let client = granting wire (Props()) (clientStore ()) []
              succeeds client "/one"
              let before = wire.Refreshes.Length
              Thread.Sleep 1100
              succeeds client "/two"
              check "a token past its life went out" (before < wire.Refreshes.Length)
              granted wire "grant_type=client_credentials" clientPair
              equal (2, formedAs $"ACCESS0{wire.Refreshes.Length}") (wire.Api.Length, wire.Api[1].Auth)
              add expiries 1)

          case "without its pair a request fails, and none goes out" (fun () ->
              let wire = Wire()
              let store = Store [ "client.id", clientId ]
              let message = fails (granting wire (Props()) store []) "/thing"
              contains "secrets: no client credentials: the provider chain has no 'client.secret'" message
              equal 0 wire.Calls.Length)

          case "a GET-only run refuses the refresh" (fun () ->
              withEnv [ GetOnlyEnv, "TRUE" ] (fun () ->
                  // Nothing listens there, so one that the guard lets through fails otherwise.
                  let exchange = mapOf [ "active", true; "grant", "client_credentials" ]
                  let options = withSecrets [ chainOf (clientStore ()); "exchange", exchange ]
                  let client = keyedClient (mapOf [ "base", "http://127.0.0.1:9/api"; options ])

                  match held "err" (direct client "/thing") with
                  | :? ProjectNameError as err ->
                      equal "fetch_getonly_block" err.Code
                      contains "blocked POST /api/auth/token" err.Message
                      add blocked 1
                  | err -> failwith $"expected a refusal, got {err}"))

          case "a GET-only run refuses the login of a store" (fun () ->
              let plugins = (SdkConfig.makeFeature "secrets" :?> SecretsFeature).Plugins

              if plugins |> List.forall (fun plugin -> "hashicorp" <> plugin.Name) then
                  skip "the model selects no store that logs in"

              withEnv [ GetOnlyEnv, "TRUE" ] (fun () ->
                  let login = mapOf [ "method", "approle"; "roleid", "role"; "secretid", "VAULTSECRET01" ]
                  let vault = mapOf [ "kind", box "hashicorp"; "addr", "http://127.0.0.1:9"; "auth", login ]
                  let client = live (Wire()) (Props()) [ "providers", items [ vault ] ]

                  match held "err" (direct client "/thing") with
                  | :? ProjectNameError as err ->
                      equal "fetch_getonly_block" err.Code
                      contains "blocked POST /v1/auth/approle/login" err.Message
                  | err -> failwith $"expected a refusal, got {err}"))

          case "the pair is in no option and no error" (fun () ->
              // Refreshed, refused, and then the endpoint fails: the refusal stands.
              let wire = Wire(statuses = [ 401 ], grants = 1)
              let client = granting wire (Props()) (clientStore ()) []
              let failed = direct client "/thing"
              equal (2, 401) (wire.Refreshes.Length, held "status" failed)

              let broken = direct (granting (Wire(grants = 0)) (Props()) (clientStore ()) []) "/thing"
              contains "token exchange failed: 500" (held "err" broken :?> exn).Message

              let surfaces =
                  [ show (client.Options())
                    show failed
                    show broken
                    string (held "err" broken)
                    cleaned client $"id {clientId}, secret {clientSecret}, basic {basicOf clientPair}" ]

              let leaked =
                  surfaces
                  |> List.filter (fun text ->
                      [ clientId; clientSecret; (basicOf clientPair).Substring 6 ] |> List.exists text.Contains)

              add leaks leaked.Length
              equal [] leaked

              printfn
                  "%s"
                  ($"secrets: client credentials grant refreshed {refreshed.Value} token(s), "
                   + $"renewed {refusals.Value} on a refusal and {expiries.Value} on expiry, "
                   + $"refused {blocked.Value} under GET-only, {leaks.Value} leak(s)")) ]

// ---- auth switched off

let authOff =
    let sent = List<Call>()
    let mutable refreshed, unnamed = ref 0, ref 0
    let secrets = [ "OFFKEY01"; "OFFKEY02"; "OFFREFRESH01"; "ACCESS01" ]

    /// Whether a request has a credential in its place, or a secret anywhere.
    let carries (call: Call) : bool =
        (not (isNull own) && call.Auth.IsSome)
        || [ call.Url; yield! Seq.map textOf call.Headers.Values ]
           |> List.exists (fun text -> secrets |> List.exists (fun secret -> text.Contains(secret: string)))

    /// A request of a client without auth, by the config where it declares none.
    let asked (wire: Wire) (given: Props) (options: (string * obj) list) : ProjectNameSDK =
        let given = if isDeclared then over given (mapOf [ "auth", off ]) else given
        let client = client (pairs (over given (mapOf [ "base", at; transport wire.Fetch; withSecrets options ])))
        direct client "/thing" |> ignore
        sent.AddRange wire.Api
        refreshed.Value <- refreshed.Value + wire.Refreshes.Length
        equal (1, 0) (wire.Api.Length, wire.Refreshes.Length)
        check "a credential was sent" (not (carries wire.Api.Head))
        client

    suite
        "secrets: with auth off"
        [ test "no key goes out, whether the chain or the options hold it" (fun () ->
              let client = asked (Wire()) (Props()) [ chainOf (Store [ credId, "OFFKEY01" ]) ]
              equal "" (client.Credentials.Held(client.GetRootCtx(), credId))
              asked (Wire()) (credential [ "OFFKEY02" ]) [] |> ignore)

          test "a refusal refreshes nothing, and is not asked again" (fun () ->
              let store = Store [ "refresh_token", "OFFREFRESH01" ]
              let options = [ chainOf store; "name", "refresh_token"; "exchange", mapOf [ "active", true ] ]
              asked (Wire(statuses = [ 401 ])) (Props()) options |> ignore)

          // The scheme names the secret as with auth on, and an API without one does not.
          test "an exchange that no name is given for builds a client" (fun () ->
              let pair = mapOf [ "client", mapOf [ "id", "OFFKEY01"; "secret", "OFFKEY02" ] ]

              for given, grant in
                  [ mapOf [ "refresh", "OFFREFRESH01" ], "refresh_token"; pair, "client_credentials" ] do
                  let exchange = mapOf [ "active", true; "grant", grant ]
                  asked (Wire(statuses = [ 401 ])) given [ "exchange", exchange ] |> ignore
                  unnamed.Value <- unnamed.Value + 1

              let by = if isDeclared then "option" else "config"
              let credentials = sent |> Seq.filter carries |> Seq.length

              printfn
                  "%s"
                  ($"secrets: auth off by {by}: {sent.Count} request(s), "
                   + $"{credentials} credential(s), {refreshed.Value} token(s)")

              printfn $"secrets: auth off with an unnamed exchange: {unnamed.Value} client(s) built") ]

// ---- what the error of a refused operation says

let refusals =
    suite
        "secrets: a refusal"
        [ // The credential is placed after the auth step has left its mark, so the error
          // says no more than the server did.
          case "reads as the server sent it, whatever the chain found" (fun () ->
              let bare = Regex(@"request: 401: [^:]*\z")

              let refused (wire: Wire) (store: Store) (options: (string * obj) list) : unit =
                  match firstCall wire (live wire (Props()) (chainOf store :: options)) with
                  | null -> failwith "the operation did not fail"
                  | err -> check $"it says more: {err.Message}" (bare.IsMatch err.Message)

              let wire = Wire(statuses = [ 401 ])
              refused wire (Store [ credId, "BAREKEY01" ]) []
              equal (formedAs "BAREKEY01") wire.Api.Head.Auth

              let wire = Wire(statuses = [ 401 ])
              let options = [ "name", box "refresh_token"; "exchange", mapOf [ "active", true ] ]
              refused wire (Store [ "refresh_token", refresh ]) options
              equal (2, 2, formedAs "ACCESS02") (wire.Refreshes.Length, wire.Api.Length, wire.Api[1].Auth)

              let wire = Wire(statuses = [ 401 ])
              refused wire (Store []) []
              equal null wire.Api.Head.Auth
              printfn "secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1") ]

// ---- a credential that the caller sets

/// The options that set a value under a scheme's name for every request: a header or a
/// cookie, by each spelling of the header, or the default of a parameter.
let private ways (scheme: Props) (value: string) : Props list =
    let name = propAt [ "auth"; "name" ] scheme |> textOr "Authorization"

    let spelled (header: string) (value: string) =
        [ for header in [ lower header; upper (header.Substring(0, 1)) + lower (header.Substring 1) ] ->
              mapOf [ "headers", mapOf [ header, value ] ] ]

    match place scheme with
    | "query" -> [ mapOf [ "params", mapOf [ name, value ] ] ]
    | "cookie" -> spelled "cookie" $"theme=dark; {name}={value}"
    | _ -> spelled name value

/// An operation whose endpoint declares the scheme's name as an argument, which its
/// match gives or not, as far as its answer.
let private requested (client: ProjectNameSDK) (scheme: Props) (given: (string * obj) list) : unit =
    let name = propAt [ "auth"; "name" ] scheme |> textOr "Authorization"
    let arg = mapOf [ "name", name; "orig", name; "kind", place scheme ]

    let point =
        mapOf
            [ "parts", items [ "thing" ]
              "args", mapOf [ "params", Items(); place scheme, items [ arg ] ]
              "params", Items()
              "alias", Props()
              "transform", Props() ]

    let root = client.GetRootCtx()
    let map = mapOf [ "opname", "load"; "point", point; "reqmatch", mapOf given ]
    let ctx = root.Utility.MakeContext map root
    root.Utility.FeatureHook ctx "PreSpec"
    root.Utility.MakeSpec ctx |> ignore
    root.Utility.MakeRequest ctx |> ignore

let ownCredentials =
    /// The key as the client's option with the feature off, or the feature with a chain
    /// that holds nothing, the key, or a refresh token.
    let holdings: (string * Props * (string * obj)) list =
        let named = [ "name", box "refresh_token"; "exchange", mapOf [ "active", true ] ]

        [ "option", cred "HELDKEY01" "PASS01", ("feature", mapOf [ "retry", off; "cache", off; "secrets", off ])
          "empty", Props(), withSecrets [ chainOf (Store []) ]
          "key", Props(), withSecrets [ chainOf (Store [ credId, "HELDKEY01" ]) ]
          "token", Props(), withSecrets (chainOf (Store [ "refresh_token", refresh ]) :: named) ]

    let owning (wire: Wire) (given: Props) (holding: Props, feature: string * obj) : ProjectNameSDK =
        keyedClient (over (over given holding) (mapOf [ "base", at; transport wire.Fetch; feature ]))

    suite
        "secrets: a credential that the caller sets"
        [ case "goes out as the call passes it, and its refusal refreshes nothing" (fun () ->
              let name = textOf (propAt [ "auth"; "name" ] own)
              let mutable asked, kept = 0, 0

              for state, holding, feature in holdings do
                  for way in ways own "OWN01" do
                      let wire = Wire(statuses = [ 401 ])
                      let client = owning wire (Props()) (holding, feature)

                      let calls: (string * obj) list list =
                          if "query" = place own then
                              [ [ "path", "/thing"; "query", mapOf [ name, "OWN01" ] ]
                                [ "path", $"/thing?{name}=OWN01" ] ]
                          else
                              [ [ "path", "/thing"; "ctrl", way ]; [ "path", "/thing"; yield! pairs way ] ]

                      for call in calls do
                          client.Direct call |> ignore

                      // A query argument is not the call's own.
                      if "query" <> place own then
                          requested client own [ name, "OWN01" ]

                      equal (state, 0) (state, wire.Refreshes.Length)
                      equal (state, (if "query" = place own then 2 else 3)) (state, wire.Api.Length)
                      asked <- asked + wire.Api.Length

                      for call in wire.Api do
                          equal (state, Some "OWN01") (state, call.Auth)
                          kept <- kept + 1

              printfn $"secrets: the call's own {place own} kept on {kept} of {asked} request(s)")

          case "is no reason to refresh the client's own, which earlier requests carried" (fun () ->
              let name = textOf (propAt [ "auth"; "name" ] own)
              let _, holding, feature = List.last holdings

              for way in ways own "OWN01" do
                  let wire = Wire(statuses = [ 200; 401 ])
                  let client = owning wire (Props()) (holding, feature)
                  succeeds client "/first"

                  if "query" = place own then
                      client.Direct [ "path", "/thing"; "query", mapOf [ name, "OWN01" ] ] |> ignore
                  else
                      client.Direct [ "path", "/thing"; "ctrl", way ] |> ignore

                  equal [ formedAs "ACCESS01"; Some "OWN01" ] [ for call in wire.Api -> call.Auth ]
                  equal 1 wire.Refreshes.Length)

          case "for every request gives way to one that the client holds, and to nothing else" (fun () ->
              let name = textOf (propAt [ "auth"; "name" ] own)
              let mutable sent, replaced = 0, 0

              let given =
                  [ for way in ways own "OWN01" do
                        way, []
                    // A query argument does as the client's own parameter.
                    if "query" = place own then
                        Props(), [ name, box "OWN01" ] ]

              for isOn in [ true; false ] do
                  for state, holding, feature in holdings do
                      for way, match' in given do
                          let wire = Wire(statuses = [ 401 ])
                          let way = if isOn then way else over way (mapOf [ "auth", off ])
                          let client = owning wire way (holding, feature)
                          requested client own match'
                          let isHeld = isOn && "empty" <> state
                          let isRefused = isHeld && "token" = state
                          let which = $"auth {isOn}, {state}, {show way}"
                          let count = if isRefused then 2, 2 else 0, 1
                          equal (which, count) (which, (wire.Refreshes.Length, wire.Api.Length))

                          for n, call in List.indexed wire.Api do
                              if isHeld then
                                  let token = if isRefused then $"ACCESS0{n + 1}" else "HELDKEY01"
                                  let pass = if "option" = state then "PASS01" else ""
                                  equal (which, formed own token pass) (which, call.Auth)
                                  replaced <- replaced + 1
                              else
                                  equal (which, Some "OWN01") (which, call.Auth)
                                  sent <- sent + 1

                          // One that went out as a credential is masked from then on.
                          if not match'.IsEmpty then
                              equal (which, isHeld) (which, (cleaned client "probe OWN01").Contains "OWN01")

              printfn $"secrets: the client's {place own} sent on {sent} request(s), replaced on {replaced}") ]

// ---- a prepared request

let preparing =
    let asked (store: Store) =
        store.Asked |> List.filter ((=) credId) |> List.length

    suite
        "secrets: a prepared request"
        [ case "has what a call would send, and nothing is sent" (fun () ->
              let mutable shown, missed, own', refreshed, sent = 0, 0, 0, 0, 0

              for cache, held, want, count in
                  [ true, [ "KEY01"; "KEY02" ], [ "KEY01"; "KEY01" ], 1
                    true, [ null; "KEY02" ], [ null; "KEY02" ], 2
                    false, [ "KEY01"; "KEY02" ], [ "KEY01"; "KEY02" ], 2 ] do
                  let store, wire = Store [], Wire()
                  let client = live wire (Props()) [ chainOf store; "cache", cache ]

                  for value, want in List.zip held want do
                      store.Set(credId, value)
                      equal (Option.bind formedAs (Option.ofObj want)) (prepared client)
                      if isNull want then missed <- missed + 1 else shown <- shown + 1

                  equal count (asked store)
                  equal "" (textOf (SdkOption.option (client.GetRootCtx()) credId))
                  sent <- sent + wire.Calls.Length

              // One that the call passes goes out as it is, so no store is asked.
              for way in ways own "OWN01" do
                  let name = textOf (propAt [ "auth"; "name" ] own)

                  let calls: (string * obj) list list =
                      if "query" = place own then
                          [ [ "path", "/thing"; "query", mapOf [ name, "OWN01" ] ]
                            [ "path", $"/thing?{name}=OWN01" ] ]
                      else
                          [ [ "path", "/thing"; "ctrl", way ]; [ "path", "/thing"; yield! pairs way ] ]

                  for call in calls do
                      let store, wire = Store [ credId, "KEY01" ], Wire()
                      let fetchdef = (live wire (Props()) [ chainOf store ]).Prepare call
                      let url, headers = textOf (held "url" fetchdef), asProps (held "headers" fetchdef)
                      equal (Some "OWN01", 0) (carried own url headers, asked store)
                      own' <- own' + 1
                      sent <- sent + wire.Calls.Length

              let wire = Wire()
              let client = exchanging wire (Props()) []
              equal (formedAs "ACCESS01") (prepared client)
              refreshed <- wire.Refreshes.Length
              sent <- sent + wire.Api.Length
              succeeds client "/thing"
              equal (1, [ formedAs "ACCESS01" ]) (wire.Refreshes.Length, [ for call in wire.Api -> call.Auth ])
              equal 0 sent

              printfn
                  $"secrets: Prepare showed {shown} credential(s) of the chain, {missed} miss(es), {own'} of the call's own and {refreshed} refreshed token(s), and sent {sent} request(s)")

          case "fails with a store's error, without the secrets that it quotes" (fun () ->
              let store, wire = Store [ credId, "KEY01" ], Wire()
              store.Before <- fun _ -> failwith "vault unreachable with vaultpass01"
              let clean = mapOf [ "clean", mapOf [ "values", items [ "vaultpass01" ] ] ]
              let client = live wire clean [ chainOf store ]
              let err = raised (fun () -> client.Prepare [ "path", "/thing" ])
              contains "vault unreachable with [redacted]" err.Message
              lacks "vaultpass01" (err.ToString())
              store.Before <- ignore
              equal (formedAs "KEY01") (prepared client)) ]

// ---- the sets of schemes that this SDK chooses between

let private schemesOf (set: Props) : Props list = mapsIn (held "scheme" set)
let private kindIn (kinds: string list) (scheme: Props) : bool = List.contains (textOf (held "kind" scheme)) kinds
let private slotOf (scheme: Props) (slot: string) : string = textOf (propAt [ "slot"; slot ] scheme)

let private nameOfSet (set: Props) : (string * obj) =
    "auth", mapOf [ "scheme", held "name" set ]

/// Whether each record of a set is another variable of an env store.
let private isApart (set: Props) : bool =
    let ids = setIds set
    ids.Length = (ids |> List.map envOf |> List.distinct |> List.length)

/// Where a set's exchange refreshes its token, below the host.
let private tokenPath (scheme: Props) : string =
    match propAt [ "exchange"; "url" ] scheme with
    | Filled url -> Uri(url).AbsolutePath.TrimStart '/'
    | _ -> "auth/token"

/// A client of a set, whose credential is given or in the env store.
let private setClient (wire: Wire) (set: Props) (given: Props) (options: (string * obj) list) : ProjectNameSDK =
    over given (mapOf [ "base", at; transport wire.Fetch; nameOfSet set; withSecrets options ])
    |> pairs
    |> client

/// A scheme's credential as a request of these carries it.
let private carriedBy (scheme: Props) (call: Call) : string option = carried scheme call.Url call.Headers

let private exchangeOn: string * obj = "exchange", mapOf [ "active", true ]

let setsOfSchemes =
    let seen =
        Dictionary(
            dict
                [ for name in
                      [ "records"; "several"; "basic"; "signing"; "first"; "refresh"; "credname"; "given" ]
                      @ [ "scope"; "again"; "beside"; "gave"; "alone" ] do
                      name, 0 ]
        )

    let add (name: string) (count: int) = seen[name] <- seen[name] + count

    /// A test of a set that not every SDK has.
    let case (name: string) (body: unit -> unit) : Test =
        test name (fun () ->
            if isNull scheme then
                skip "no set of this SDK places a credential alone"

            body ())

    suite
        "secrets: sets"
        [ case "each record of several schemes is found by its own id" (fun () ->
              match
                  sets
                  |> List.tryFind (fun set ->
                      1 < (schemesOf set).Length && List.forall (kindIn raw) (schemesOf set) && isApart set)
              with
              | None -> skip "no set of this SDK sends several schemes that each place a key"
              | Some set ->
                  let ids = setIds set
                  let values = ids |> List.mapi (fun n id -> id, $"CHAINED0{n}")

                  withEnv [ for id, value in values -> envOf id, value ] (fun () ->
                      let wire = Wire()
                      succeeds (setClient wire set (Props()) [ envChain ]) "/thing"

                      for scheme in schemesOf set do
                          let value = List.find (fst >> (=) (slotIds scheme).Head) values |> snd
                          equal (formed scheme value "") (carriedBy scheme wire.Api.Head))

                  add "records" ids.Length
                  add "several" 1)

          case "such a set takes no one name" (fun () ->
              match sets |> List.tryFind (fun set -> 1 < (schemesOf set).Length) with
              | None -> skip "every set of this SDK holds one scheme"
              | Some set ->
                  let err =
                      refused "secrets_name" (fun () ->
                          setClient (Wire()) set (Props()) [ envChain; "name", "zzname" ])

                  contains ("'" + textOf (held "name" set) + "'") err.Message

                  // One that the project's own model gives is for a set of one scheme.
                  if List.forall (kindIn raw) (schemesOf set) then
                      let store = Store []
                      let client = setClient (Wire()) set (Props()) []
                      SecretsFeature().Init(client.GetRootCtx(), mapOf [ "name", "zzname"; chainOf store ])
                      direct client "/thing" |> ignore
                      equal (List.sort (setIds set)) (List.sort store.Asked))

          case "HTTP Basic has its user and its password by their ids" (fun () ->
              match
                  sets
                  |> List.tryFind (fun set ->
                      match schemesOf set with
                      | [ one ] -> kindIn [ "basic" ] one
                      | _ -> false)
              with
              | None -> skip "no set of this SDK sends HTTP Basic alone"
              | Some set ->
                  let scheme = (schemesOf set).Head

                  withEnv
                      [ for id, value in List.zip (slotIds scheme) [ "CHAINUSER01"; "CHAINPASS01" ] -> envOf id, value ]
                      (fun () ->
                          let wire = Wire()
                          succeeds (setClient wire set (Props()) [ envChain ]) "/thing"
                          equal (formed scheme "CHAINUSER01" "CHAINPASS01") (carriedBy scheme wire.Api.Head))

                  add "records" 2
                  add "basic" 1)

          case "a set with no scheme to place a refreshed token refreshes none" (fun () ->
              match
                  sets
                  |> List.tryFind (fun set ->
                      not (schemesOf set).IsEmpty && List.forall (kindIn [ "hmac" ]) (schemesOf set))
              with
              | None -> skip "no set of this SDK signs alone"
              | Some set when not (itemsIn (held "credential" set)).IsEmpty ->
                  skip "no set of this SDK signs alone without requiring the hmac feature"
              | Some set ->
                  let values =
                      schemesOf set
                      |> List.collect (fun scheme -> List.zip (slotIds scheme) [ "SIGNID01"; "SIGNSECRET01" ])

                  // Not even once the API refuses a request.
                  let wire = Wire(statuses = [ 401 ])
                  let given = holding (("refresh", refresh) :: values)
                  let client = setClient wire set given [ "providers", Items(); exchangeOn ]
                  fails client "/thing" |> ignore
                  equal (1, 0) (wire.Api.Length, wire.Refreshes.Length)

                  printfn
                      "%s"
                      ($"secrets: a set with no scheme to place a refreshed token sent {wire.Api.Length} request(s) "
                       + $"with the exchange on and refreshed {wire.Refreshes.Length} token(s)"))

          test "the signer has its key by the ids of its scheme's records" (fun () ->
              match
                  sets
                  |> List.tryFind (fun set ->
                      match schemesOf set with
                      | [ one ] -> kindIn [ "hmac" ] one && carries "hmac"
                      | _ -> false)
              with
              | None -> skip "no set of this SDK signs alone with the hmac feature generated"
              | Some set ->
                  let scheme = (schemesOf set).Head
                  let header = textOr "authorization" (propAt [ "hmac"; "header" ] scheme)
                  let pair = List.zip (slotIds scheme) [ "SIGNID01"; "SIGNSECRET01" ]
                  let sent = List<Call>()

                  let signed (given: Props) (options: (string * obj) list) : string =
                      let wire = Wire()

                      let pinned =
                          mapOf
                              [ "test", mapOf [ "active", true ]
                                "base", at
                                nameOfSet set
                                "system", mapOf [ "fetch", box wire.Fetch; "now", 1664932648; "nonce", "n0" ]
                                withSecrets options ]

                      Runner.place pinned "feature.hmac" (mapOf [ "active", true ])

                      if carries "test" then
                          Runner.place pinned "feature.test" off

                      succeeds (client (pairs (over given pinned))) "/thing"
                      sent.AddRange wire.Calls
                      textOf (held header (List.exactlyOne wire.Api).Headers)

                  let given = signed (holding pair) [ "providers", Items() ]
                  check "nothing was signed" ("" <> given)

                  withEnv [ for id, value in pair -> envOf id, value ] (fun () ->
                      equal given (signed (Props()) [ envChain ]))

                  // The exchange has no scheme to refresh a token for, and refreshes none.
                  let refreshing = holding (("refresh", refresh) :: pair)
                  equal given (signed refreshing [ "providers", Items(); exchangeOn ])

                  let isBeside (name: string, value: obj) =
                      header <> lower name
                      && ("authorization" = lower name
                          || [ "SIGNID01"; "SIGNSECRET01"; "ACCESS" ] |> List.exists (textOf value).Contains)

                  let beside = [ for call in sent do yield! List.filter isBeside (pairs call.Headers) ]
                  equal (3, []) (sent.Count, beside)
                  add "records" 2
                  add "signing" 1

                  printfn
                      "%s"
                      ($"secrets: signed {sent.Count} request(s) in {header}, "
                       + $"{beside.Length} credential header(s) beside it"))

          // As the auth step has it for the options' own credentials: what the caller sets
          // stands in for the scheme that it names, and under the first set's name gives way
          // to another set.
          case "what the caller sets goes out beside a set that is found in part, and not beside another" (fun () ->
              let named (scheme: Props) =
                  let name = propAt [ "auth"; "name" ] scheme |> textOr "Authorization"
                  placed (place scheme) name

              let isRaw (set: Props) = List.forall (kindIn raw) (schemesOf set) && isApart set
              let several = sets |> List.filter (fun set -> 1 < (schemesOf set).Length && isRaw set)

              let first =
                  sets
                  |> List.truncate 1
                  |> List.collect schemesOf
                  |> List.filter (kindIn [ "hmac" ] >> not)

              let others =
                  [ for set in List.skip (min 1 sets.Length) sets do
                        let meets (scheme: Props) = List.contains (named scheme) (List.map named first)

                        if isRaw set && not first.IsEmpty && not (List.exists meets (schemesOf set)) then
                            set ]

              if several.IsEmpty && others.IsEmpty then
                  skip "no set of this SDK leaves a name for the caller to set"

              let sent (set: Props) (scheme: Props) (way: Props) (ids: string list) : Call =
                  withEnv [ for id in ids -> envOf id, "CHAINED01" ] (fun () ->
                      let wire = Wire()
                      requested (setClient wire set way [ envChain ]) scheme []
                      List.exactlyOne wire.Api)

              for set in several do
                  for scheme in schemesOf set do
                      let rest = schemesOf set |> List.filter (same scheme >> not)

                      for way in ways scheme "CALLER01" do
                          let call = sent set scheme way (List.collect slotIds rest)
                          equal (Some "CALLER01") (carriedBy scheme call)

                          for other in rest do
                              equal (formed other "CHAINED01" "") (carriedBy other call)

                          add "beside" 1

              for set in others do
                  for scheme in first do
                      for way in ways scheme "CALLER01" do
                          equal null (carriedBy scheme (sent set scheme way (setIds set)))
                          add "gave" 1
                          equal (Some "CALLER01") (carriedBy scheme (sent set scheme way []))
                          add "alone" 1)

          case "a client scheme sends the token given first, then refreshes by its own exchange" (fun () ->
              match
                  sets
                  |> List.tryFind (fun set ->
                      match schemesOf set with
                      | [ one ] -> kindIn [ "client" ] one && not (isNull (held "exchange" one))
                      | _ -> false)
              with
              | None -> skip "no set of this SDK sends a client credentials scheme with a declared exchange"
              | Some set ->
                  let scheme = (schemesOf set).Head
                  let wire = Wire(statuses = [ 401; 200 ], path = tokenPath scheme)

                  let given =
                      holding
                          [ slotOf scheme "token", "CALLER01"
                            slotOf scheme "id", "CLIENT01"
                            slotOf scheme "secret", "SECRET01" ]

                  succeeds (setClient wire set given [ "providers", Items(); exchangeOn ]) "/thing"

                  equal
                      [ formed scheme "CALLER01" ""; formed scheme "ACCESS01" "" ]
                      [ for call in wire.Api -> carriedBy scheme call ]

                  let call = List.exactlyOne wire.Refreshes

                  match propAt [ "exchange"; "url" ] scheme with
                  | Filled url -> equal url call.Url
                  | _ -> ()

                  check $"another grant: {call.Body}" ((textOf call.Body).StartsWith "grant_type=client_credentials")
                  equal (basicOf "CLIENT01:SECRET01") (held "authorization" call.Headers)
                  add "first" 1)

          case "a refresh scheme has its refresh token by that record's id, else by the credential's" (fun () ->
              match
                  sets
                  |> List.tryFind (fun set ->
                      match schemesOf set with
                      | [ one ] ->
                          kindIn [ "refresh" ] one
                          && not (isNull (held "exchange" one))
                          && "" <> slotOf one "refresh"
                      | _ -> false)
              with
              | None -> skip "no set of this SDK sends a refresh scheme with a declared exchange"
              | Some set ->
                  let scheme = (schemesOf set).Head
                  let field = propAt [ "exchange"; "request" ] scheme |> textOr "refresh_token"

                  let sent (values: (string * string) list) : obj =
                      withEnv [ for id, value in values -> envOf id, value ] (fun () ->
                          let wire = Wire(statuses = [ 401; 200 ], path = tokenPath scheme)
                          let given = holding [ slotOf scheme "token", "CALLER01" ]
                          succeeds (setClient wire set given [ envChain; exchangeOn ]) "/thing"

                          equal
                              [ formed scheme "CALLER01" ""; formed scheme "ACCESS01" "" ]
                              [ for call in wire.Api -> carriedBy scheme call ]

                          prop field (List.exactlyOne wire.Refreshes).Fields)

                  let token, refresh = slotOf scheme "token", slotOf scheme "refresh"
                  equal "CHAINREFRESH01" (sent [ refresh, "CHAINREFRESH01"; token, "WRONGREFRESH01" ])
                  add "refresh" 1
                  equal "OLDREFRESH01" (sent [ refresh, null; token, "OLDREFRESH01" ])
                  add "credname" 1)

          case "a value given in code reaches its own scheme where two meet in the environment" (fun () ->
              match
                  sets
                  |> List.tryFind (fun set ->
                      1 < (schemesOf set).Length && List.forall (kindIn raw) (schemesOf set) && not (isApart set))
              with
              | None -> skip "no set of this SDK sends two keys whose records meet as environment names"
              | Some set ->
                  let values = setIds set |> List.mapi (fun n id -> id, $"GIVEN0{n}")
                  let wire = Wire()
                  succeeds (setClient wire set (holding values) [ "providers", Items() ]) "/thing"

                  for scheme in schemesOf set do
                      let value = List.find (fst >> (=) (slotIds scheme).Head) values |> snd
                      equal (formed scheme value "") (carriedBy scheme wire.Api.Head)

                  add "given" values.Length)

          case "a client scheme asks for the scope that its own exchange declares" (fun () ->
              let scoped =
                  sets
                  |> List.filter (fun set ->
                      match schemesOf set with
                      | [ one ] -> kindIn [ "client" ] one && "" <> textOr "" (propAt [ "exchange"; "scope" ] one)
                      | _ -> false)

              if scoped.IsEmpty then
                  skip "no set of this SDK sends a client scheme whose exchange declares a scope"

              for set in scoped do
                  let scheme = (schemesOf set).Head
                  let wire = Wire(path = tokenPath scheme)

                  // Its pair is in the store by the ids of its own records.
                  let pair = [ "id", "CLIENT01"; "secret", "SECRET01" ]

                  withEnv [ for slot, value in pair -> envOf (slotOf scheme slot), value ] (fun () ->
                      succeeds (setClient wire set (Props()) [ envChain; exchangeOn ]) "/thing")

                  equal (basicOf "CLIENT01:SECRET01") (held "authorization" wire.Refreshes.Head.Headers)
                  let scope = textOf (propAt [ "exchange"; "scope" ] scheme)
                  let form = "grant_type=client_credentials&scope=" + Uri.EscapeDataString(scope).Replace("%20", "+")
                  equal form (List.exactlyOne wire.Refreshes).Body
                  add "scope" 1)

          case "a set that is found in part is asked for again by the next request" (fun () ->
              let refreshing = [ "client"; "refresh" ]

              let parted =
                  sets
                  |> List.filter (fun set ->
                      2 = (schemesOf set).Length
                      && List.exists
                          (fun one -> kindIn refreshing one && not (isNull (held "exchange" one)))
                          (schemesOf set)
                      && List.exists (kindIn raw) (schemesOf set))

              if parted.IsEmpty then
                  skip "no set of this SDK sends a key beside a scheme that refreshes its token"

              for set in parted do
                  let refresher = schemesOf set |> List.find (kindIn refreshing)
                  let key = schemesOf set |> List.find (kindIn raw)
                  let keyVar = envOf (slotIds key).Head

                  let given =
                      if kindIn [ "client" ] refresher then
                          [ slotOf refresher "id", "CLIENT01"; slotOf refresher "secret", "SECRET01" ]
                      else
                          [ slotOf refresher "refresh", refresh ]

                  let wire = Wire(path = tokenPath refresher)

                  withEnv [ keyVar, null ] (fun () ->
                      let client = setClient wire set (holding given) [ envChain; exchangeOn ]
                      succeeds client "/one"
                      Environment.SetEnvironmentVariable(keyVar, "LATEKEY01")
                      succeeds client "/two")

                  equal [ None; formed key "LATEKEY01" "" ] [ for call in wire.Api -> carriedBy key call ]
                  equal (formed refresher "ACCESS01" "") (carriedBy refresher wire.Api[1])
                  add "again" 1)

          test "what these found" (fun () ->
              printfn
                  "%s"
                  ($"""secrets: sets asked the chain for {seen["records"]} record(s) """
                   + $"""of {seen["several"]} set(s) of several schemes, """
                   + $"""{seen["basic"]} Basic set(s) and {seen["signing"]} signing set(s), """
                   + $"""and spent the caller's token first in {seen["first"]} client set(s)""")

              printfn
                  "%s"
                  ("secrets: refresh sets asked the chain for the refresh token by its own id "
                   + $"""in {seen["refresh"]} set(s), """
                   + $"""and by the credential's name where that held none in {seen["credname"]}""")

              printfn
                  "%s"
                  ($"""secrets: {seen["given"]} value(s) given in code reached their own scheme, """
                   + $"""{seen["scope"]} token request(s) carried their scheme's scope, """
                   + $"""and {seen["again"]} set(s) resolved in part were asked again""")

              printfn
                  "%s"
                  ($"""secrets: the caller's credential went out beside {seen["beside"]} set(s) resolved in part, """
                   + $"""gave way to {seen["gave"]} other set(s), """
                   + $"""and went out for {seen["alone"]} that resolved none""")) ]
