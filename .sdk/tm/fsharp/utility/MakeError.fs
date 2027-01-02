// ProjectName SDK utility: makeError - the one place where an operation fails.
// It raises the SDK's error, or gives the result's data where the call's control
// says `throw: false`.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeError

open ProjectNameSdk

/// The messages of the whole chain: .NET's transport may say no more than "see
/// inner exception", and the inner one names the reason.
let private wordsOf (err: exn) : string =
    let rec beneath (err: exn) : string =
        if isNull err then
            ""
        else
            " (" + err.Message + ")" + beneath err.InnerException

    match err with
    | :? ProjectNameError -> err.Message
    | _ -> err.Message + beneath err.InnerException

let internal makeError (ctx: Context) (err: exn) : obj =
    let ctx = ctx |> orElse (fun () -> Context(null, null))
    let result = ctx.Result |> orElse (fun () -> Result null)

    let opname =
        match (if isNull ctx.Op then "" else ctx.Op.Name) with
        | ""
        | "_" -> "unknown operation"
        | name -> name

    let err =
        err
        |> orElse (fun () -> result.Err)
        |> orElse (fun () -> ctx.MakeError("unknown", "unknown error"))

    result.Ok <- false
    result.Err <- null

    let code =
        match err with
        | :? ProjectNameError as err -> err.Code
        | _ -> ""

    let failure =
        ProjectNameError(code, "ProjectNameSDK: " + opname + ": " + wordsOf err, ctx, callerCause ctx err)

    clean ctx failure |> ignore

    match err with
    | :? ProjectNameError as err ->
        failure.Timeout <- err.Timeout
        failure.Cause <- err.Cause
        failure.Resume <- asProps (clean ctx err.Resume)
    | _ -> ()

    // So a caller branches on `err.Status`, not on the shape of `err.ResultVal`.
    failure.Status <- result.Status

    // A step that raises never reaches done, which cleans the record.
    if not (isNull ctx.Ctrl.Explain) then
        cleanExplain ctx

        ctx.Ctrl.Explain["err"] <-
            mapOf [ "code", failure.Code; "message", failure.Message; "status", failure.Status ]

    failure.ResultVal <- clean ctx result
    failure.SpecVal <- clean ctx ctx.Spec
    ctx.Ctrl.Err <- failure

    // Closes the error paths that never reach PreDone, such as a PrePoint hook
    // that refuses the operation.
    if not (isNull ctx.Client || isNull ctx.Utility) then
        ctx.UnexpectedFired <- true
        ctx.Utility.FeatureHook ctx "PreUnexpected"

    if Some false = ctx.Ctrl.Throw then
        result.Resdata
    else
        raise failure
