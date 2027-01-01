// ProjectName SDK - transport response wrapper.

namespace ProjectNameSdk

open System
open System.Collections.Generic
open System.IO
open System.Text.Json.Serialization
open System.Text.RegularExpressions

[<AllowNullLiteral; JsonConverter(typeof<RawJson<Response>>)>]
type Response(resmap: Props) =
    static let textMedia =
        Regex("json|xml|html|javascript|ecmascript|yaml|urlencoded|graphql", RegexOptions.CultureInvariant)

    let status = toInt (prop "status" resmap)
    let body = prop "body" resmap

    member val Status = status with get, set
    member val StatusText = textOr "" (prop "statusText" resmap) with get, set
    member val Headers: obj = prop "headers" resmap with get, set

    /// An HTTP failure stays the error where its json fails.
    member val JsonFunc: (unit -> obj) option =
        (match prop "json" resmap with
         | :? (unit -> obj) as json when 400 <= status ->
             Some(fun () ->
                 try
                     json ()
                 with _ ->
                     null)
         | :? (unit -> obj) as json -> Some json
         | _ -> None) with get, set

    member val Body: obj = body with get, set

    /// An answer that names no body is read by its json alone.
    member val JsonOnly = isNull body && not (isNull resmap) && Response.HasBody resmap with get, set

    /// A reader of the body, its headers readable before the first byte.
    member val Stream: Stream =
        (match prop "stream" resmap, body with
         | (:? Stream as stream), _ -> stream
         | _, (:? Stream as stream) -> stream
         | _ -> null) with get, set

    member val Err: exn =
        (match prop "err" resmap with
         | :? exn as err -> err
         | _ -> null) with get, set

    /// Set by a transport that could not read a body that is not blank as JSON.
    member val Unreadable = isTrue (prop "unreadable" resmap) with get, set

    /// Whether an answer has a body to read. A null one is no content; one left
    /// out is read by the answer's json, unless its status or its length says none.
    static member internal HasBody(res: Props) : bool =
        match res.TryGetValue "body" with
        | true, body -> not (isNull body)
        | _ ->
            let status = toInt (prop "status" res)

            status <> 204
            && status <> 304
            && Response.HeaderValue(prop "headers" res, "content-length") <> "0"

    static member internal HeaderValue(headers: obj, name: string) : string =
        match headers with
        | :? IDictionary<string, obj> as map ->
            map
            |> Seq.tryFind (fun kv -> String.Equals(kv.Key, name, StringComparison.OrdinalIgnoreCase))
            |> Option.map (fun kv -> textOf kv.Value)
            |> Option.defaultValue ""
        | _ -> ""

    /// A response whose body is bytes: by the model, or by the type it declares.
    /// Text is no declared type, text/*, or a structured text format.
    static member internal IsBinary(point: Props, mediatype: string) : bool =
        isTrue (prop "binary" (prop "response" point))
        || (let media = mediatype.Split(';', 2)[0] |> _.Trim() |> lower

            media <> ""
            && not (media.StartsWith("text/", StringComparison.Ordinal))
            && not (textMedia.IsMatch media))
