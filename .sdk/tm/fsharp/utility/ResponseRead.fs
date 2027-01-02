// ProjectName SDK utility: responseRead - how a call reports a response whose
// body could not be read.

[<AutoOpen>]
module ProjectNameSdk.Util.ResponseRead

open System
open System.Text.RegularExpressions
open ProjectNameSdk

let private previewLength = 160

let private spaces = Regex(@"\s+", RegexOptions.CultureInvariant)

let private cleanText (ctx: Context) (text: string) : string =
    if isNull ctx.Utility then text else textOf (ctx.Utility.Clean ctx text)

/// Cleaned whole: a secret that the bound would split could leave its start.
let private preview (ctx: Context) (text: obj) : string =
    let flat = spaces.Replace(textOf text, " ").Trim() |> cleanText ctx
    let runes = flat.EnumerateRunes() |> Seq.truncate (previewLength + 1) |> List.ofSeq

    if runes.Length <= previewLength then
        flat
    else
        (runes |> List.truncate previewLength |> List.map string |> String.concat "") + "..."

let private named (alt: string) (text: string) : string = if "" = text then alt else text

/// A body that is not JSON. An HTTP failure keeps its own error, with the
/// response described; otherwise the code tells a wrong content type from
/// malformed JSON.
let internal unreadableBody
    (ctx: Context)
    (status: int)
    (headers: obj)
    (text: obj)
    (sent: obj)
    (failed: exn)
    : exn =
    let mediatype = Response.HeaderValue(headers, "content-type")
    let agent = cleanText ctx (Response.HeaderValue(sent, "user-agent"))

    // Only text is quoted: bytes are a file's, by the model or by their type.
    let quoted =
        if isNull text || Response.IsBinary(ctx.Point, mediatype) then
            ""
        else
            ", body: " + preview ctx text

    let detail =
        $"""(HTTP {status}, content-type {named "none" mediatype}, """
        + $"""user-agent {named "transport default" agent}{quoted})"""

    match failed with
    | :? ProjectNameError as failed ->
        failed.SetMessage(failed.Message + " " + detail)
        failed
    | null when "" = mediatype || mediatype.Contains("json", StringComparison.OrdinalIgnoreCase) ->
        ctx.MakeError("response_json_invalid", "response: body is not valid JSON " + detail)
    | null -> ctx.MakeError("response_content_type", $"response: expected JSON, got {mediatype} {detail}")
    | _ -> Exception(failed.Message + " " + detail, failed)

/// Each JSON library's failure is of a type named for JSON.
let rec internal isJsonFailure (err: exn) : bool =
    match err with
    | null
    | :? ProjectNameError -> false
    | _ ->
        err.GetType().ToString().Contains("json", StringComparison.OrdinalIgnoreCase)
        || isJsonFailure err.InnerException

/// A body that stopped before its end, named by the failure's kind alone: its
/// message can carry a value.
let internal readError (ctx: Context) (status: int) (headers: obj) (err: exn) : exn =
    match err with
    | :? ProjectNameError -> err
    | _ when ctx.Ctrl.Cancelled -> ctx.MakeError("request_aborted", "request aborted")
    | _ ->
        let mediatype = named "none" (Response.HeaderValue(headers, "content-type"))

        let failed =
            ctx.MakeError(
                "response_body_read",
                $"response: body could not be read ({err.GetType().Name}) (HTTP {status}, content-type {mediatype})"
            )

        failed.Cause <- err
        failed

/// What a transport's json raised, as a call reports it: a cancel before the status.
let internal bodyError (ctx: Context) (status: int) (headers: obj) (sent: obj) (failed: exn) (err: exn) : exn =
    if isJsonFailure err then
        unreadableBody ctx status headers null sent failed
    elif isNull failed || ctx.Ctrl.Cancelled then
        readError ctx status headers err
    else
        failed
