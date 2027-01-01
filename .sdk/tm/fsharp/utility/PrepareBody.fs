// ProjectName SDK utility: prepareBody - what a request sends as its body.

[<AutoOpen>]
module ProjectNameSdk.Util.PrepareBody

open System
open Voxgig.Struct
open ProjectNameSdk

/// A form or a multipart body. Its content type replaces any that the headers
/// carry: a multipart boundary is the encoder's alone to choose.
let private encodedBody (ctx: Context) (kind: string) (data: obj) : obj =
    match held kind ctx.Utility.Codec with
    | :? BodyEncoder as encode ->
        let fields, files =
            try
                formFields data false, formFields ctx.Sources true
            with :? ArgumentException as err ->
                raise (ctx.MakeError("request_body_encode", err.Message))

        let encoded = encode ctx fields files

        if not (isNull ctx.Spec) then
            dropHeaders ctx.Spec.Headers [ "content-type" ]
            ctx.Spec.Headers["content-type"] <- encoded.Type

        encoded.Body
    | _ -> raise (ctx.MakeError("body_codec_missing", $"This SDK was generated without a {kind} encoder."))

/// A list, a load or a remove that goes by a method with a body sends the fields
/// of the match that the body declares. One that travels in the path, the
/// headers or the query is none of them, unless the point marks it as a field
/// as well.
let private matchBody (ctx: Context) (fields: obj list) : Props =
    let routed =
        pathNames ctx.Point
        @ ([ "header"; "cookie"; "query" ]
           |> List.collect (declaredArgs ctx.Point)
           |> List.filter (prop "field" >> isTrue >> not)
           |> List.map (argText "name"))

    mapOf
        [ for field in fields do
              match field with
              | :? string as name when "$action" <> name && not (List.contains name routed) ->
                  match prop name ctx.Reqmatch with
                  | null -> ()
                  | value -> name, value
              | _ -> () ]

let internal prepareBody (ctx: Context) : obj =
    let kind = bodyKind ctx.Point

    let body: obj =
        if "data" = ctx.Op.Input then
            liftSources ctx

            match kind with
            | "raw" -> rawBodyOf ctx ctx.Sources
            | "form"
            | "multipart" -> encodedBody ctx kind (ctx.Utility.TransformRequest ctx)
            | _ -> ctx.Utility.TransformRequest ctx
        else
            match itemsIn (prop "fields" ctx.Point) with
            | [] -> null
            | fields -> matchBody ctx fields

    // The definition declares no body, so one goes out only where the call gives
    // more than the operation's arguments.
    if "none" = kind && StructUtils.isempty body then null else body
