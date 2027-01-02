namespace Voxgig.Sekreto.Plugins

open System
open System.Security.Cryptography
open System.Text
open Voxgig.Sekreto

/// A request to sign for AWS. `Session` is "" where there is none.
[<StructuredFormatDisplay("{Display}")>]
type Sigv4Input =
    {
        Method: string
        Url: string
        /// Signed beside the host, the date, and the session.
        Headers: (string * string) list
        Body: string
        Service: string
        Region: string
        KeyId: string
        Secret: string
        Session: string
        /// As AWS writes it: `20150830T123600Z`.
        DateTime: string
    }

    /// Without what is secret in it.
    member internal this.Display = "Sigv4Input " + this.Method + " " + this.Url

    override this.ToString() = this.Display

/// AWS Signature Version 4.
module Sigv4 =

    let private utf8 (text: string) : byte[] = Encoding.UTF8.GetBytes text

    let private hex (bytes: byte[]) : string =
        (Convert.ToHexString bytes).ToLowerInvariant()

    let private digest (text: string) : string = hex (SHA256.HashData(utf8 text))

    let private hmac (key: byte[]) (text: string) : byte[] = HMACSHA256.HashData(key, utf8 text)

    let private reescape (text: string) : string =
        Uri.EscapeDataString(Uri.UnescapeDataString text)

    let private canonicalquery (query: string) : string =
        if "" = query then
            ""
        else
            query.Split '&'
            |> Array.map (fun pair ->
                match pair.IndexOf '=' with
                | -1 -> reescape pair, ""
                | cut -> reescape (pair.Substring(0, cut)), reescape (pair.Substring(cut + 1)))
            |> Array.sort
            |> Array.map (fun (key, value) -> key + "=" + value)
            |> String.concat "&"

    /// The headers that sign the request, to be sent with its own.
    let sigv4 (input: Sigv4Input) : (string * string) list =
        // What is signed is what the client sends.
        let url = Uri input.Url

        let stamp =
            [ "x-amz-date", input.DateTime
              if not (String.IsNullOrEmpty input.Session) then
                  "x-amz-security-token", input.Session ]

        let headers =
            Map(
                [ for name, value in input.Headers -> name.ToLowerInvariant(), respace (trim value) " " ]
                @ [ "host", url.Authority ]
                @ stamp
            )

        let signed = String.Join(";", headers.Keys)

        let request =
            [ input.Method.ToUpperInvariant()
              url.AbsolutePath
              canonicalquery (if url.Query.StartsWith '?' then url.Query.Substring 1 else url.Query)
              String.concat "" [ for KeyValue(name, value) in headers -> name + ":" + value + "\n" ]
              signed
              digest input.Body ]

        let date = input.DateTime.Substring(0, 8)
        let scope = [ date; input.Region; input.Service; "aws4_request" ]
        let lines (parts: string list) = String.Join("\n", parts)

        let credential = String.Join("/", scope)

        let text =
            lines [ "AWS4-HMAC-SHA256"; input.DateTime; credential; digest (lines request) ]

        let key = List.fold hmac (utf8 ("AWS4" + input.Secret)) scope

        ("authorization",
         "AWS4-HMAC-SHA256 Credential="
         + input.KeyId
         + "/"
         + credential
         + ", SignedHeaders="
         + signed
         + ", Signature="
         + hex (hmac key text))
        :: stamp
