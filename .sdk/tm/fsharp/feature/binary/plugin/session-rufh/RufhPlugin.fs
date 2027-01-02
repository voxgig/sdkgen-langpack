// ProjectName SDK feature: binary, plugin session-rufh - "Resumable Uploads for
// HTTP", pinned to draft-ietf-httpbis-resumable-upload-16 (interop version 11).

namespace ProjectNameSdk.Feature

open System.Text.RegularExpressions
open ProjectNameSdk
open ProjectNameSdk.Util

[<RequireQualifiedAccess>]
module internal BinarySessionRufh =
    let private version = "upload-draft-interop-version", "11"

    let private mostForm =
        Regex(@"^\s*max-append-size\s*=\s*([0-9]+)\s*(?:;.*)?\z", RegexOptions.CultureInvariant)

    /// A header's value without the parameters that a structured field may carry.
    let private bare (headers: Props) (name: string) : string =
        Response.HeaderValue(headers, name).Split(';')[0] |> _.Trim()

    let private number (name: string) (headers: Props) : HeaderNumber =
        headerNumber (mapOf [ name, bare headers name ]) name

    /// Upload-Limit is a structured dictionary, where only max-append-size bounds an
    /// append.
    let private limit (headers: Props) : int64 option =
        Response.HeaderValue(headers, "upload-limit").Split ','
        |> Seq.tryPick (fun item ->
            let found = mostForm.Match item

            match headerNumber (mapOf [ "most", found.Groups[1].Value ]) "most" with
            | Number most when 0L < most -> Some most
            | _ -> None)

    /// Upload-Complete is a structured boolean. Anything else says nothing.
    let private complete (headers: Props) : bool option =
        match bare headers "upload-complete" with
        | "?1" -> Some true
        | "?0" -> Some false
        | _ -> None

    let plugin =
        Sessions
            { Plugin = "session-rufh"
              Dialect = "ietf"
              OffsetHeaders = [ version ]
              AppendHeaders =
                fun offset _ isLast ->
                    [ version
                      "upload-offset", string offset
                      "upload-complete", (if isLast then "?1" else "?0")
                      "content-type", "application/partial-upload" ]
              Offset = number "upload-offset"
              Size = number "upload-length"
              Limit = limit
              Complete = Some complete }
