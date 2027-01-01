// ProjectName SDK codec: multipart - a multipart/form-data body.

[<AutoOpen>]
module ProjectNameSdk.Util.MultipartCodec

open System
open System.Security.Cryptography
open System.Text
open ProjectNameSdk

let private MultipartMedia = "multipart/form-data"
let private OctetMedia = "application/octet-stream"
let private crlf = "\r\n"

let internal multipartBoundary (_: Context) : string =
    RandomNumberGenerator.GetBytes 16 |> Convert.ToHexString |> lower

/// Nothing in a quoted header parameter may end the quote or the line.
let internal quoted (text: string) : string =
    text.Replace("\\", "%5C").Replace("\"", "%22").Replace("\r", "%0D").Replace("\n", "%0A")

/// A local path never leaves: only its last segment, and nothing for an empty one.
let internal baseName (name: string) : string option =
    match (if isNull name then "" else name.Split('/', '\\') |> Array.last) with
    | "" -> None
    | last -> Some last

[<NoEquality; NoComparison>]
type private Part =
    { Filename: string option
      Type: string option
      Content: BodyPart }

let private mediaOf (item: BodyItem) : string option =
    textOr null (held "media" item.Field) |> Option.ofObj

let private filePart (ctx: Context) (item: BodyItem) : Part =
    let declared = mediaOf item |> Option.defaultValue OctetMedia

    match item.Value with
    | :? BinarySourceBase as source ->
        { Filename = baseName source.Name
          Type = Some(if isNull source.Type then declared else source.Type)
          Content =
            (match source with
             | :? BinarySource as source -> Plain source.Data
             | _ -> Read source) }
    | value when isRead value ->
        raise (
            ctx.MakeError(
                "binary_feature_inactive",
                $"The multipart field \"{item.Name}\" holds a stream, which needs the binary feature: "
                + "pass bytes or a source."
            )
        )
    | value ->
        { Filename = None
          Type = Some declared
          Content = Plain(toBytes value) }

let private textPart (item: BodyItem) : Part =
    { Filename = None
      Type = mediaOf item
      Content = Plain(toBytes item.Value) }

/// The same pieces, each run of bytes as one.
let private joined (pieces: BodyPart list) : BodyPart list =
    let close (run: byte[] list) (parts: BodyPart list) =
        Plain(run |> List.rev |> Array.concat) :: parts

    let run, parts =
        (([], []), pieces)
        ||> List.fold (fun (run, parts) piece ->
            match piece with
            | Plain data -> data :: run, parts
            | Read _ -> [], piece :: close run parts)

    close run parts |> List.rev

let internal encodeMultipart (ctx: Context) (data: obj) (lifted: Props) : BodyEncoded =
    let body = prop "body" ctx.Point
    let boundary = ctx.Utility.MultipartBoundary ctx
    let text (text: string) = Plain(Encoding.UTF8.GetBytes text)

    let pieces =
        [ for item in bodyItems body data lifted do
              let part = if item.Binary then filePart ctx item else textPart item

              match part.Type with
              | Some mediatype when mediatype.Contains '\r' || mediatype.Contains '\n' ->
                  raise (
                      ctx.MakeError(
                          "binary_source_refused",
                          $"The media type of the multipart field \"{item.Name}\" contains a line break."
                      )
                  )
              | _ -> ()

              let filename =
                  part.Filename
                  |> Option.map (fun name -> "; filename=\"" + quoted name + "\"")
                  |> Option.defaultValue ""

              let mediatype =
                  part.Type
                  |> Option.map (fun mediatype -> "Content-Type: " + mediatype + crlf)
                  |> Option.defaultValue ""

              text (
                  "--"
                  + boundary
                  + crlf
                  + "Content-Disposition: form-data; name=\""
                  + quoted item.Name
                  + "\""
                  + filename
                  + crlf
                  + mediatype
                  + crlf
              )

              part.Content
              text crlf

          text ("--" + boundary + "--" + crlf) ]

    let media =
        match essence (textOr "" (prop "media" body)) with
        | "" -> MultipartMedia
        | declared -> declared

    let mediatype = media + "; boundary=" + boundary

    { Type = mediatype
      Body =
        (match joined pieces with
         | [ Plain data ] -> box data
         | pieces -> BodyPlan(pieces, mediatype)) }
