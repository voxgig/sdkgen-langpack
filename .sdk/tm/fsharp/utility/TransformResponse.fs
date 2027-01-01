// ProjectName SDK utility: transformResponse - the data of an answer, by the
// transform of its point.

[<AutoOpen>]
module ProjectNameSdk.Util.TransformResponse

open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk

let private pathRef =
    Regex(@"^`([^`$.]+(?:\.[^`$.]+)*)`\z", RegexOptions.CultureInvariant)

/// The path of a transform that is one plain path, and None for any other. It
/// reads a value and shapes none, so its reader takes the value as it stands.
let internal formPath (form: obj) : string option =
    match pathRef.Match(textOr "" form) with
    | found when found.Success -> Some found.Groups[1].Value
    | _ -> None

let internal transformResponse (ctx: Context) : obj =
    let result = ctx.Result

    if not (isNull ctx.Spec) then
        ctx.Spec.Step <- "resform"

    if isNull result || not result.Ok then
        null
    elif isEventRecord ctx then
        result.Resdata <- result.Body
        result.Resdata
    else
        match prop "res" (prop "transform" ctx.Point) with
        | null -> null
        | form ->
            let store =
                mapOf
                    [ "ok", result.Ok
                      "status", result.Status
                      "statusText", result.StatusText
                      "headers", result.Headers
                      "body", result.Body
                      "err", result.Err
                      "resdata", result.Resdata
                      "resmatch", result.Resmatch ]

            result.Resdata <-
                match formPath form with
                | Some path -> StructUtils.getpath (store, path)
                | None -> StructUtils.transform (store, form)

            result.Resdata
