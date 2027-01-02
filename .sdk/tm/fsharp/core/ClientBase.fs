// ProjectName SDK client, without its entities.

namespace ProjectNameSdk

open System
open System.Text.Json.Serialization
open Voxgig.Struct
open ProjectNameSdk.Util

/// What a client does, but for its entities. A class that names itself while it is
/// built checks, on every call of every member, that it has been: so this one does
/// not, and the constructor of the client only calls Construct.
[<AbstractClass; AllowNullLiteral>]
type ProjectNameClientBase() =
    inherit SdkClient()

    let utility = makeUtility ()
    let mutable options: Props = null
    let mutable rootctx: Context = null

    let isSuccess (status: int) : bool = 200 <= status && status < 300

    /// A raw request gives its error back, and never passes it through makeError.
    let failed (ctx: Context) (err: exn) : Props =
        mapOf [ "ok", false; "err", utility.Clean ctx err ]

    /// The arguments of a raw request, or the error that names one it cannot read.
    let readArgs (given: (string * obj) list) : Props =
        try
            directArgs (mapOf given)
        with :? ArgumentException as err ->
            let ctx = utility.MakeContext (mapOf [ "opname", "prepare" ]) rootctx
            raise (ctx.MakeError("request_args_invalid", err.Message))

    let rawContext (opname: string) (args: Props) : Context =
        let ctx = utility.MakeContext (mapOf [ "opname", opname; "ctrl", directCtrl args ]) rootctx
        ctx.Out["direct"] <- args
        ctx

    let prepare (ctx: Context) (args: Props) : Props =
        let path = textOr "" (held "path" args)

        let verb =
            match held "method" args with
            | Filled verb -> upper verb
            | _ -> "GET"

        if not (SdkOption.allows ctx SdkOption.allowMethod verb) then
            let at = SdkOption.path "allow.method"
            let allowed = SdkOption.option ctx "allow.method" |> SdkOption.listText

            raise (
                ctx.MakeError(
                    "spec_method_allow",
                    $"Method \"{verb}\" not allowed by SDK option {at} value: \"{allowed}\""
                )
            )

        ctx.Spec <-
            Spec(
                mapOf
                    [ "base", SdkOption.text ctx "base"
                      "prefix", SdkOption.text ctx "path.prefix"
                      "suffix", SdkOption.text ctx "path.suffix"
                      "path", path
                      "method", verb
                      "params", directParams ctx path (asProps (held "params" args))
                      "query", shallow (held "query" args)
                      "headers", utility.PrepareHeaders ctx
                      "body",
                      (match held "body" args with
                       | body when isBytes body -> box (bytesOf body)
                       | body -> body)
                      "step", "start" ]
            )

        // A raw request has no point to declare its response type, so it asks for
        // the JSON it reads: an API that negotiates on Accept otherwise answers in
        // its own default format. A caller's own accept wins.
        if not (ctx.Spec.Headers.Keys |> Seq.exists (fun name -> "accept" = lower name)) then
            ctx.Spec.Headers["accept"] <- "application/json"

        if not (isNull ctx.Client.Credentials) then
            ctx.Client.Credentials.Resolve ctx

        utility.PrepareAuth ctx |> ignore
        utility.MakeFetchDef ctx

    let answered (ctx: Context) (fetchdef: Props) (answer: Props) : Props =
        let status = toInt (held "status" answer)
        let headers = held "headers" answer
        let body = held "body" answer

        // An answer without a body is not read as JSON: none is not an error.
        let empty =
            204 = status
            || 304 = status
            || "0" = Response.HeaderValue(headers, "content-length")

        let events = isEventStream status headers

        let data, thrown =
            match held "json" answer with
            | :? (unit -> obj) as json when not empty && Response.HasBody answer ->
                try
                    json (), None
                with err ->
                    null, Some err
            | _ -> null, None

        let unread =
            not empty
            && not (events && (body :? string))
            && (thrown.IsSome || isTrue (held "unreadable" answer))

        // Bytes are not text: decoding them would invent characters.
        let text =
            match (if empty then box "" else body) with
            | :? string as text when not (Response.IsBinary(null, Response.HeaderValue(headers, "content-type"))) ->
                Some text
            | _ -> None

        let direct =
            mapOf
                [ "ok", not unread && isSuccess status
                  "status", status
                  "headers", headers
                  "data",
                  (match text with
                   | Some text when events && isNull data -> box text
                   | _ -> data)
                  match text with
                  | Some text -> "text", text
                  | None -> () ]

        if unread then
            let failure =
                if isSuccess status then
                    null
                else
                    let reason = textOf (held "statusText" answer)
                    ctx.MakeError("request_status", $"request: {status}: {reason}")

            let sent = held "headers" fetchdef

            let err =
                match thrown with
                | None -> unreadableBody ctx status headers body sent failure
                | Some thrown -> bodyError ctx status headers sent failure thrown

            match err with
            | :? ProjectNameError as coded -> coded.Status <- status
            | _ -> ()

            direct["err"] <- utility.Clean ctx err

        // No reader is handed on: a body that was not read here is let go.
        release answer
        direct

    /// The way of Direct and Graphql, each of which checks its own token of the
    /// allow.op option first. No flag says so: a caller could give it as well.
    let request (given: (string * obj) list) : Props =
        let mutable ctx = rootctx

        try
            let args = readArgs given
            let made = rawContext "prepare" args
            let fetchdef = prepare made args
            ctx <- rawContext "direct" args
            // A refusal is about the token that the request was made with, and what it
            // waited for that counts to its deadline.
            for note in [ "secrets"; "timeout_waited" ] do
                ctx.Out[note] <- held note made.Out

            match fetched ctx (textOr "" (held "url" fetchdef)) fetchdef with
            | null -> raise (ctx.MakeError("direct_no_response", "response: undefined"))
            | :? Props as answer -> answered ctx fetchdef answer
            | _ -> raise (ctx.MakeError("direct_invalid", "invalid response type"))
        with err ->
            failed ctx err

    /// Raw access to an endpoint is the operator's to allow, as every operation is.
    /// Direct and Graphql reach the same one, so it takes both tokens to block it.
    let allowed (op: string) (send: unit -> Props) : Props =
        if SdkOption.allows rootctx SdkOption.allowOp op then
            send ()
        else
            let at = SdkOption.path "allow.op"
            let listed = SdkOption.option rootctx "allow.op" |> SdkOption.listText

            mapOf
                [ "ok", false
                  "err",
                  Exception $"ProjectNameSDK: {op}: operation not allowed by SDK option {at} value: \"{listed}\"" ]

    /// Adds the features in the order that makeOptions resolved: the test feature
    /// installs the base transport, and each that wraps one wraps what is there.
    let addFeatures () : unit =
        let isActive (name: string) =
            SdkOption.featureOption rootctx name "active"

        let extend = SdkOption.option rootctx "extend" |> instancesIn<BaseFeature>

        // An active name without a class of its own is legal where an instance
        // given by the extend option carries it (station's adopt path): the
        // instance takes the slot that the order gives its name.
        let placed =
            [ for name in textsIn (SdkOption.read rootctx SdkOption.featureOrder) do
                  if isTrue (isActive name) then
                      let own = SdkConfig.makeFeature name

                      if own.GetName() = name then
                          own
                      else
                          extend
                          |> List.tryFind (fun feature -> name = feature.GetName())
                          |> Option.defaultValue own ]

        // Any other instance is active by its option, else by its own flag.
        let others =
            extend
            |> List.filter (fun feature ->
                not (List.exists (same feature) placed)
                && (match isActive (feature.GetName()) with
                    | :? bool as active -> active
                    | _ -> feature.GetActive()))

        for feature in placed @ others do
            utility.FeatureAdd rootctx feature

    /// Base features start first, then the check of a bare request wraps their
    /// transport, then the signers, wherever they sit in the order, then the rest.
    let startFeatures (features: BaseFeature seq) : unit =
        let hasRole (role: string) (feature: BaseFeature) =
            propAt [ "feature"; feature.GetName(); "transport" ] rootctx.Config |> isText role

        let signers, rest = features |> List.ofSeq |> List.partition (hasRole "sign")

        let bases, rest =
            match List.tryFindIndexBack (hasRole "base") rest with
            | Some last -> List.splitAt (last + 1) rest
            | None -> [], rest

        for feature in bases do
            utility.FeatureInit rootctx feature

        utility.Fetcher <- bareGuard utility.Fetcher

        for feature in signers @ rest do
            utility.FeatureInit rootctx feature

    member internal this.Construct(given: (string * obj) list) : unit =
        rootctx <-
            utility.MakeContext
                (mapOf
                    [ "client", this
                      "utility", utility
                      // One for the process: nothing on a request's path writes to it.
                      "config", SdkConfig.sharedConfig ()
                      "options", mapOf given
                      "shared", Props() ])
                null

        options <- utility.MakeOptions rootctx

        if isTrue (SdkOption.featureOption rootctx "test" "active") then
            this.Mode <- "test"

        // The client reads the table that makeOptions built. The root context holds
        // a copy of the options, so a write into it reaches no request.
        rootctx.Options <- asProps (copied options)

        addFeatures ()
        startFeatures this.Features
        utility.FeatureHook rootctx "PostConstruct"

    override _.Options() = asProps (copied options)
    override _.GetUtility() = utility.Copy()
    override _.GetRootCtx() = rootctx

    override _.Prepare(fetchargs) =
        let args = readArgs fetchargs
        let ctx = rawContext "prepare" args

        try
            prepare ctx args
        with err ->
            // A store's own error can quote a secret, as it can where a call fails.
            match utility.Clean ctx err with
            | :? exn as err -> raise err
            | _ -> reraise ()

    override _.Direct(fetchargs) = allowed "direct" (fun () -> request fetchargs)

    /// Sends a GraphQL document. This passes the features by, as Direct does, and
    /// reads what Direct cannot: a query that failed answers 200, with its errors.
    override _.Graphql(query, ?variables, ?ctrl) =
        let send () =
            let answer =
                request
                    [ "method", "POST"
                      "headers", mapOf [ "content-type", "application/json" ]
                      "body", mapOf [ "query", query; "variables", mapOf (defaultArg variables []) ]
                      "ctrl", mapOf (defaultArg ctrl []) ]

            // The errors are read before any status: a document that the server
            // cannot parse answers 400, with its own diagnostics as the errors.
            match propAt [ "data"; "errors" ] answer with
            | :? Items as errors when 0 < errors.Count ->
                let said = prop "message" errors[0] |> textOr ""
                let text = if "" = said then "graphql error" else said
                let err = rootctx.MakeError(graphqlErrorCode errors[0], "ProjectNameSDK: graphql: " + text)

                err.Status <-
                    match held "status" answer with
                    | :? int as status -> status
                    | _ -> -1

                answer["ok"] <- false
                answer["err"] <- utility.Clean rootctx err
                answer["graphql"] <- errors
            | _ -> ()

            answer

        allowed "graphql" send

    override _.ToString() = "ProjectName"
