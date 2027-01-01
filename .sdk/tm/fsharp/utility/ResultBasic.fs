// ProjectName SDK utility: resultBasic - the status of an answer, and the error
// of one from 400 up.

[<AutoOpen>]
module ProjectNameSdk.Util.ResultBasic

open ProjectNameSdk

/// A 401 or a 403 to a request that the auth step marked as sent without a
/// credential names the options that the client has not set and the feature that
/// it has off, or says that its auth is off. Without the mark it says nothing.
let private credentialHint (ctx: Context) (status: int) : string =
    let mark = asProps (held "credential" ctx.Out)
    let needs = textsIn (held "needs" mark)

    if (401 <> status && 403 <> status) || not (isFalse (held "sent" mark)) || needs.IsEmpty then
        ""
    elif isTrue (held "off" mark) then
        ": auth is switched off for this client"
    else
        let unset = textsIn (held "unset" mark)

        let options =
            match unset with
            | [] -> []
            | [ one ] -> [ $"the {one} option is not set" ]
            | _ ->
                let most = unset |> List.take (unset.Length - 1) |> String.concat ", "
                [ $"the {most} and {List.last unset} options are not set" ]

        let feature =
            match held "feature" mark with
            | :? string as name -> [ $"the {name} feature is not active" ]
            | _ -> []

        match options @ feature with
        | [] -> ""
        | missing -> ": " + String.concat (if 1 < unset.Length then ", and " else " and ") missing

let internal resultBasic (ctx: Context) : Result =
    let response = ctx.Response
    let result = ctx.Result

    if not (isNull result || isNull response) then
        result.Status <- response.Status
        result.StatusText <- response.StatusText

        if 400 <= result.Status then
            let before = if isNull result.Err then "" else result.Err.Message + ": "

            result.Err <-
                ctx.MakeError(
                    "request_status",
                    before
                    + $"request: {result.Status}: {result.StatusText}"
                    + credentialHint ctx result.Status
                )
        elif not (isNull response.Err) then
            result.Err <- response.Err

    result
