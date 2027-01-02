// ProjectName SDK utility: makeRequest - sends the request. The response carries
// a failure of the transport, which is raised once the operation ends.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeRequest

open ProjectNameSdk

let private failed (err: exn) : Response = Response(null, Err = err)

/// The transport's answer, of a call that is not cancelled already. A request that
/// failed once its signal was cancelled failed because of it, whatever was raised.
let internal fetched (ctx: Context) (url: string) (fetchdef: Props) : obj =
    let aborted () : exn = ctx.MakeError("request_aborted", "request aborted")

    if ctx.Ctrl.Cancelled then
        raise (aborted ())

    try
        ctx.Utility.Fetcher ctx url fetchdef
    with _ when ctx.Ctrl.Cancelled ->
        raise (aborted ())

let private sent (ctx: Context) (fetchdef: Props) : Response =
    // A transfer's record comes to hold the bytes of a download.
    if not (isNull ctx.Ctrl.Explain) then
        let shown = shallow fetchdef
        shown.Remove "transfer" |> ignore
        shown.Remove "reopen" |> ignore
        ctx.Ctrl.Explain["fetchdef"] <- shown

    // For the hooks after this step.
    ctx.Out["fetchdef"] <- fetchdef
    ctx.Spec.Step <- "prerequest"

    let url = textOr "" (held "url" fetchdef)

    let answer =
        try
            Ok(fetched ctx url fetchdef)
        with err ->
            Error err

    match answer with
    | Error err -> failed err
    | Ok null -> failed (ctx.MakeError("request_no_response", "response: undefined"))
    | Ok(:? Props as answer) ->
        registerLocation ctx url (held "headers" answer)
        Response answer
    | Ok _ -> failed (ctx.MakeError("request_invalid_response", "response: invalid type"))

let private request (ctx: Context) : Response =
    ctx.Result <- Result null

    if isNull ctx.Spec then
        raise (ctx.MakeError("request_no_spec", "Expected context spec property to be defined."))

    let spec = ctx.Spec

    let fetchdef =
        try
            Ok(ctx.Utility.MakeFetchDef ctx)
        with err ->
            Error err

    let response =
        match fetchdef with
        | Error err -> failed err
        | Ok fetchdef ->
            let response = sent ctx fetchdef

            match spec.Body with
            | :? BodyPlan as plan ->
                // A source that failed while the transport read it says why, and
                // the transport's own report names only itself.
                if not (isNull plan.Failure || isNull response.Err || ctx.Ctrl.Cancelled) then
                    response.Err <- plan.Failure

                plan.Release()
            | _ -> ()

            response

    spec.Step <- "postrequest"
    ctx.Response <- response
    response

let internal makeRequest (ctx: Context) : Response =
    match held "request" ctx.Out with
    // A PreRequest hook refuses the request by leaving its error here, and
    // answers it by leaving a response.
    | :? exn as refused -> raise refused
    | :? Response as response -> response
    | _ -> request ctx
