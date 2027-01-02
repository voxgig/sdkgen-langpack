// ProjectName SDK feature: hmac - each attempt that reaches the transport is signed as
// the API's scheme says, with a nonce and a time of its own, so that no retry is a
// replay.

namespace ProjectNameSdk.Feature

open System
open System.Globalization
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

module internal Signing =

    let private hexPairs = Regex(@"\A(?:[0-9a-fA-F]{2})+\z", RegexOptions.CultureInvariant)
    let private letters = Regex(@"\A[A-Za-z0-9+/]+\z", RegexOptions.CultureInvariant)

    /// Base64 with its padding or without it, and with white space anywhere.
    let private unbase64 (text: string) : byte[] option =
        let text = Regex.Replace(text, "[\t\n\f\r ]", "")
        let bare = if 0 = text.Length % 4 then Regex.Replace(text, @"={1,2}\z", "") else text

        if letters.IsMatch bare && 1 <> bare.Length % 4 then
            Some(Convert.FromBase64String(bare.PadRight((bare.Length + 3) / 4 * 4, '=')))
        else
            None

    /// A secret as the key that it spells. None where it does not.
    let keyOf (decode: string) (secret: string) : byte[] option =
        match decode with
        | "hex" when hexPairs.IsMatch secret -> Some(Convert.FromHexString secret)
        | "hex" -> None
        | "base64" -> unbase64 secret
        | _ -> Some(Encoding.UTF8.GetBytes secret)

    let encode (output: string) (bytes: byte[]) : string =
        match output with
        | "hex" -> lower (Convert.ToHexString bytes)
        | "base64url" -> (Convert.ToBase64String bytes).TrimEnd('=').Replace('+', '-').Replace('/', '_')
        | _ -> Convert.ToBase64String bytes

    /// A time in milliseconds as the scheme writes it.
    let stamp (time: string) (ms: float) : string =
        let whole (number: float) =
            (int64 (floor number)).ToString CultureInfo.InvariantCulture

        match time with
        | "unixms" -> whole ms
        | "iso" ->
            DateTimeOffset
                .FromUnixTimeMilliseconds(int64 ms)
                .ToString("yyyy-MM-dd'T'HH:mm:ss.fff'Z'", CultureInfo.InvariantCulture)
        | _ -> whole (ms / 1000.0)

    let hash (digest: string) (data: byte[]) : byte[] =
        if "sha512" = digest then SHA512.HashData data else SHA256.HashData data

    let mac (digest: string) (key: byte[]) (data: byte[]) : byte[] =
        if "sha512" = digest then
            HMACSHA512.HashData(key, data)
        else
            HMACSHA256.HashData(key, data)

    /// A template is a text and a token by turns.
    let fill (template: string list) (values: Map<string, string>) : string =
        template
        |> List.mapi (fun at part -> if 0 = at % 2 then part else values[part])
        |> String.concat ""

    /// The bytes that the transport sends, or the kind of a body that it would have to
    /// read first.
    let bodyOf (ctx: Context) (fetchdef: Props) : Result<byte[], string> =
        let media = Response.HeaderValue(held "headers" fetchdef, "content-type")
        let whole = if isNull ctx.Spec then null else ctx.Spec.Body

        match held "body" fetchdef with
        | body when isRead body || isRead whole -> Error "stream"
        | _ when
            isText "multipart" (propAt [ "body"; "kind" ] ctx.Point)
            || media.StartsWith("multipart/", StringComparison.OrdinalIgnoreCase)
            ->
            Error "multipart"
        | null -> Ok [||]
        | body -> Ok(toBytes body)

    /// A copy, so that no signature is in what a later attempt starts from.
    let withHeader (name: string) (value: string) (fetchdef: Props) : Props =
        let made = shallow fetchdef

        made["headers"] <-
            mapOf
                [ for other, value in pairs (asProps (held "headers" fetchdef)) do
                      if name <> lower other then
                          other, value

                  name, value ]

        made

    /// The type that the transport gives a text that is sent without one.
    let withBodyType (fetchdef: Props) : Props =
        match held "body" fetchdef, Response.HeaderValue(held "headers" fetchdef, "content-type") with
        | Filled _, "" -> withHeader "content-type" "application/json; charset=utf-8" fetchdef
        | _ -> fetchdef

    /// Stands for the base that a client in test mode may lack: its URL is a path alone.
    let private nowhere = Uri "http://base.invalid/"

    /// The path, the query, and the host as the transport names it.
    let placeOf (url: string) : Uri * string =
        let at = Uri(nowhere, url)

        at,
        (if nowhere.Host = at.Host then
             ""
         else
             let name = if UriHostNameType.IPv6 = at.HostNameType then at.Host else at.IdnHost
             if at.IsDefaultPort then name else $"{name}:{at.Port}")

    /// The scheme of the client's set that signs.
    let signerOf (ctx: Context) : Props =
        SdkOption.setSchemes (SdkOption.authSet ctx)
        |> List.tryFind (held "kind" >> isText "hmac")
        |> Option.toObj

open Signing

type HmacFeature() =
    inherit BaseFeature(Name = "hmac")

    let mutable signed = 0
    let mutable refused = 0
    let mutable format: Props = null

    let refusal (ctx: Context) (code: string) (why: string) : exn =
        Interlocked.Increment &refused |> ignore
        ctx.MakeError(code, why)

    let signature (ctx: Context) (url: string) (fetchdef: Props) (id: string) (key: byte[]) : string =
        let text (path: string list) = textOr "" (propAt path format)
        let sign, value = textsIn (held "sign" format), textsIn (held "value" format)

        let body =
            if not (List.contains "bodyhash" (sign @ value)) then
                ""
            else
                match bodyOf ctx fetchdef with
                | Ok body -> hash (text [ "body"; "digest" ]) body |> encode (text [ "body"; "output" ])
                | Error kind ->
                    raise (
                        refusal
                            ctx
                            "hmac_body"
                            ($"the hmac scheme hashes the body it signs, and a {kind} body cannot be hashed "
                             + "without buffering it")
                    )

        // A test may say what each is.
        let pinned (id: string) : obj =
            if isTrue (SdkOption.read ctx SdkOption.testMode) then
                SdkOption.option ctx id
            else
                null

        let nonce =
            match pinned "system.nonce" with
            | :? string as nonce -> nonce
            | _ ->
                RandomNumberGenerator.GetBytes(toInt (propAt [ "nonce"; "bytes" ] format))
                |> encode (text [ "nonce"; "output" ])

        let now =
            match fnumber (pinned "system.now") with
            | Some seconds -> seconds * 1000.0
            | None -> float (DateTimeOffset.UtcNow.ToUnixTimeMilliseconds())

        let at, host = placeOf url

        let values =
            Map
                [ "method", methodOf fetchdef
                  "path", at.AbsolutePath + (if "path+query" = text [ "path" ] then at.Query else "")
                  "query", (if "" = at.Query then "" else at.Query.Substring 1)
                  "host", host
                  "contenttype", Response.HeaderValue(held "headers" fetchdef, "content-type")
                  "nonce", nonce
                  "timestamp", stamp (text [ "time" ]) now
                  "bodyhash", body
                  "id", id ]

        let made =
            mac (text [ "digest" ]) key (Encoding.UTF8.GetBytes(fill sign values))
            |> encode (text [ "output" ])

        fill value (values.Add("signature", made))

    let sign (ctx: Context) (url: string) (fetchdef: Props) : Props =
        let scheme = signerOf ctx
        let named (slot: string) = SdkOption.slotId slot scheme
        let given (slot: string) = SdkOption.heldOption ctx (named slot)
        let pathOf (slot: string) = SdkOption.path (named slot)

        match given "id", given "secret" with
        | _ when (bareOf ctx url fetchdef).IsSome -> fetchdef
        | Filled id, Filled secret ->
            let decode = textOr "" (held "decode" format)

            match keyOf decode secret with
            | None ->
                let at = pathOf "secret"
                raise (refusal ctx "hmac_secret" $"the {at} option is not {decode}")
            | Some key ->
                let isTyped =
                    textsIn (held "sign" format) @ textsIn (held "value" format)
                    |> List.contains "contenttype"

                let fetchdef = if isTyped then withBodyType fetchdef else fetchdef
                let value = signature ctx url fetchdef id key
                Interlocked.Increment &signed |> ignore
                withHeader (lower (textOr "" (held "header" format))) value fetchdef
        | _ when isTrue (SdkOption.read ctx SdkOption.testMode) -> fetchdef
        | id, _ ->
            let idAt, secretAt = pathOf "id", pathOf "secret"

            let unset =
                match id with
                | Filled _ -> secretAt
                | _ -> idAt

            raise (
                refusal
                    ctx
                    "hmac_credential"
                    $"the hmac scheme signs with the {idAt} and {secretAt} options, and {unset} is not set"
            )

    member _.Signed = Volatile.Read &signed
    member _.Refused = Volatile.Read &refused

    /// The scheme's format, as the generator compiled it.
    member internal _.Format
        with get () = format
        and set (given: Props) = format <- given

    override _.Init(ctx, _) =
        format <- asProps (held "hmac" (signerOf ctx))

        // Without a scheme that signs, the client authenticates some other way.
        if not (isNull format) then
            cleanAddKey ctx (textOr "" (held "header" format))
            let inner = ctx.Utility.Fetcher
            ctx.Utility.Fetcher <- fun ctx url fetchdef -> inner ctx url (sign ctx url fetchdef)

            // The transport follows a redirect itself, and asks for each hop's own.
            ctx.Client.Signer <- Some sign
