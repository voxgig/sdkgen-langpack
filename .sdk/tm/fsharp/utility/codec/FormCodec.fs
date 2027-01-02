// ProjectName SDK codec: form - an application/x-www-form-urlencoded body.

[<AutoOpen>]
module ProjectNameSdk.Util.FormCodec

open ProjectNameSdk

let private FormMedia = "application/x-www-form-urlencoded"

let private fieldBytes (ctx: Context) (name: string) (value: obj) : byte[] =
    match value with
    | :? BinarySource as source -> source.Data
    | _ when isRead value || (value :? BinarySourceBase) ->
        raise (
            ctx.MakeError(
                "binary_source_refused",
                $"The form field \"{name}\" holds a file or a stream, which a form body cannot carry: pass its bytes."
            )
        )
    | _ -> toBytes value

let internal encodeForm (ctx: Context) (data: obj) (lifted: Props) : BodyEncoded =
    let body = prop "body" ctx.Point

    let text =
        bodyItems body data lifted
        |> List.map (fun item ->
            formEscape (toBytes item.Name) + "=" + formEscape (fieldBytes ctx item.Name item.Value))
        |> String.concat "&"

    { Type =
        (match prop "media" body with
         | Filled media -> media
         | _ -> FormMedia)
      Body = text }
