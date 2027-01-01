// ProjectName SDK codec: raw - a response body that is not JSON.

[<AutoOpen>]
module ProjectNameSdk.Util.RawCodec

open ProjectNameSdk

/// Only a 200, or a 206 to a range, carries a file: any other status is an error
/// of its own, before a byte is taken.
let internal fileStatus (ctx: Context) (response: Response) (ranged: bool) : unit =
    let status = response.Status

    if 200 <> status && not (206 = status && ranged) then
        release response
        raise (ctx.MakeError("request_status", $"request: {status}: {response.StatusText}"))

/// Text goes into the record under `$body`, and stands as the result's text.
/// Bytes go to the read of a binary handle alone, and never into the record.
let internal readRaw (ctx: Context) : unit =
    let response = ctx.Response
    let result = ctx.Result
    let transfer = ctx.Ctrl.Transfer

    if isBinaryPoint ctx then
        result.Body <- null

        match held "receive" transfer with
        | :? (Context -> Response -> unit) as receive when not (isNull response) -> receive ctx response
        | _ when not (isNull response) && isText "read" (held "direction" transfer) ->
            fileStatus ctx response false

            try
                answeredFile ctx response.Headers true |> ignore
            with _ ->
                release response
                reraise ()

            transfer["bytes"] <- readBounded ctx response (maxBuffer ctx) "binary_too_large" true
        | _ -> release response
    else
        result.Text <- readText ctx response
        result.Body <- mapOf [ RawBody, result.Text ]
