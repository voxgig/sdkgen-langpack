// ProjectName SDK utility: makeResponse - the answer, read into the result.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeResponse

open ProjectNameSdk

let internal makeResponse (ctx: Context) : Response =
    match held "response" ctx.Out with
    | :? Response as response -> response
    | _ ->
        let expect (name: string) (value: obj) =
            if isNull value then
                raise (ctx.MakeError("response_no_" + name, $"Expected context {name} property to be defined."))

        expect "spec" ctx.Spec
        expect "response" ctx.Response
        expect "result" ctx.Result

        let utility = ctx.Utility
        let result = ctx.Result
        ctx.Spec.Step <- "response"

        // A body that is not JSON, or another failure here, is the operation's
        // result, so that the pipeline still reaches done, which cleans the
        // explain record.
        try
            utility.ResultBasic ctx |> ignore
            utility.ResultHeaders ctx |> ignore
            utility.ResultBody ctx |> ignore
            // Before the transform, which would look for data that is not there.
            utility.GraphqlErrors ctx |> ignore
            utility.TransformResponse ctx |> ignore

            if isNull result.Err then
                result.Ok <- true
        with err ->
            // What fails once the call was cancelled failed because of that.
            result.Err <- if ctx.Ctrl.Cancelled then abortError ctx :> exn else err

        if not (isNull ctx.Ctrl.Explain) then
            ctx.Ctrl.Explain["result"] <- result

        ctx.Response
