// ProjectName SDK utility: prepareHeaders - a request's headers and cookies, and
// which of them give way to the client's own credential.

[<AutoOpen>]
module ProjectNameSdk.Util.PrepareHeaders

open System
open System.Collections
open Voxgig.Struct
open ProjectNameSdk

/// Removes every header of these names, whatever its case.
let internal dropHeaders (headers: Props) (names: string seq) : unit =
    let drop = names |> Seq.map lower |> Set.ofSeq

    for key in List.ofSeq headers.Keys do
        if drop.Contains(lower key) then
            headers.Remove key |> ignore

/// A name after the place it is sent in. A header's has no case; a cookie's and
/// a query parameter's have one.
let internal placed (place: string) (name: string) : string =
    place + ":" + (if "header" = place then lower name else name)

let private parted (pair: string) : string * string =
    match pair.Split('=', 2) with
    | [| name; value |] -> name.Trim(), value.Trim()
    | _ -> pair.Trim(), ""

// ---- cookies

/// The cookies that these headers send, however the header is spelled, less the
/// named ones. A cookie is one ;-delimited piece, whatever its value holds.
let internal sentCookies (headers: Props) (names: string list) : string list =
    [ for name, value in pairs headers do
          match value with
          | :? string as header when "cookie" = lower name ->
              for piece in header.Split ';' do
                  let cookie = piece.Trim()

                  if "" <> cookie && not (List.contains (fst (parted cookie)) names) then
                      cookie
          | _ -> () ]

let internal setCookies (headers: Props) (cookies: string list) : unit =
    dropHeaders headers [ "cookie" ]

    if not cookies.IsEmpty then
        headers["cookie"] <- String.concat "; " cookies

/// The form style of a cookie argument: a list repeats the name, a map sends its
/// own keys, in order, and every value is percent-encoded.
let private cookiesOf (arg: CallArg) : (string * string) list =
    let esc (value: obj) = StructUtils.escurl (wireText value)

    match arg.Value with
    | :? IList as list -> [ for item in list -> arg.Wire, esc item ]
    | :? IDictionary as map ->
        entriesOf map
        |> List.sortWith (fun (one, _) (other, _) -> String.CompareOrdinal(one, other))
        |> List.map (fun (name, item) -> StructUtils.escurl name, esc item)
    | value -> [ arg.Wire, esc value ]

// ---- a request's headers

let private callHeaders (ctx: Context) : Props =
    (if isNull ctx.Ctrl then null else headerMap ctx.Ctrl.Headers) |> orElse Props

/// The arguments that a call gives in its headers or its cookies. One that the
/// entity's match holds gives way to the call's own headers.
let internal carriedArgs (ctx: Context) (place: string) : CallArg list =
    let headers = callHeaders ctx

    let own =
        [ for name in headers.Keys do
              placed "header" name

          for cookie in sentCookies headers [] do
              placed "cookie" (fst (parted cookie)) ]

    callArgs ctx place
    |> List.filter (fun arg -> not (isNull arg.Value || (arg.Held && List.contains (placed place arg.Wire) own)))

let internal prepareHeaders (ctx: Context) : Props =
    let own = copied (SdkOption.option ctx "headers") |> asProps |> orElse Props
    let call = callHeaders ctx

    // A call's own headers replace the client's of the same name, whatever its case.
    if 0 < call.Count then
        cleanAddSensitive ctx (mapOf [ "headers", call ]) false

    for name, value in pairs call do
        dropHeaders own [ name ]

        if not (isNull value) then
            own[name] <- value

    let headers = mediaHeaders ctx.Point own

    for arg in carriedArgs ctx "header" do
        dropHeaders headers [ arg.Wire ]
        headers[lower arg.Wire] <- headerText arg.Wire arg.Value

    // A cookie argument replaces a cookie of its name that the caller's headers
    // send. One cookie header goes out, however often the caller spells it.
    let args = carriedArgs ctx "cookie"

    let names =
        args
        |> List.collect (fun arg ->
            match arg.Value with
            | :? IDictionary -> cookiesOf arg |> List.map fst
            | _ -> [ arg.Wire ])

    let spelled =
        headers.Keys |> Seq.filter (fun key -> "cookie" = lower key) |> Seq.length

    if not names.IsEmpty || 1 < spelled then
        let given =
            args |> List.collect cookiesOf |> List.map (fun (name, value) -> name + "=" + value)

        setCookies headers (sentCookies headers names @ given)

    headers

/// The control of a direct call, with the headers it passes beside it over the
/// control's own.
let internal directCtrl (fetchargs: Props) : Props =
    let ctrl = shallow (namesOf (held "ctrl" fetchargs))

    match prop "headers" fetchargs with
    | :? Props as own ->
        let headers = headerMap (prop "headers" ctrl) |> orElse Props
        dropHeaders headers own.Keys

        for name, value in pairs own do
            headers[name] <- value

        ctrl["headers"] <- headers
    | _ -> ()

    ctrl

// ---- where a credential goes

type internal Placement =
    { Where: string
      Name: string
      Prefix: string }

    /// What a header holds of a credential: one without a prefix, as an apiKey scheme
    /// has it, goes in as it is, and a prefix (Bearer, Basic) is joined by a space.
    member this.Text(value: string) : string =
        if "header" = this.Where && "" <> this.Prefix then
            this.Prefix + " " + value
        else
            value

/// Where a scheme sends its credential, and under what name. A set of one scheme
/// takes the client's auth.name and auth.prefix options, beneath which makeOptions
/// sets the scheme's own.
let internal placement (ctx: Context) (scheme: Props) (lone: bool) : Placement =
    let auth = held "auth" scheme
    let where = prop "in" auth |> textOr "header"
    let asked = if lone then SdkOption.text ctx "auth.name" else ""
    let name = if "" = asked then prop "name" auth |> textOr "" else asked

    { Where = where
      Name = if "header" = where then lower name else name
      Prefix =
        if lone then
            SdkOption.text ctx "auth.prefix"
        else
            prop "prefix" auth |> textOr "" }

/// Writes a credential in its header, or as its pair of the cookie header, in place
/// of what stands there.
let internal placeHeader (headers: Props) (at: Placement) (value: string) : unit =
    if "cookie" = at.Where then
        setCookies headers (sentCookies headers [ at.Name ] @ [ at.Name + "=" + value ])
    else
        dropHeaders headers [ at.Name ]
        headers[at.Name] <- at.Text value

/// HTTP Basic joins the user and the password, base64-encoded. The pair is a form
/// that neither one's own registration covers.
let internal basicPair (ctx: Context) (user: string) (pass: string) : string =
    let pair = Convert.ToBase64String(toBytes (user + ":" + pass))
    ctx.Utility.CleanAdd ctx pair
    pair

// ---- what gives way to the client's credential

/// The names, decoded, and the values of the query that a path holds.
let private pathQuery (path: obj) : (string * string) list =
    let _, query, _ = partUrl (textOr "" path)

    [ for piece in (if "" = query then "" else query.Substring 1).Split '&' do
          if "" <> piece then
              let name, value = parted piece
              Uri.UnescapeDataString name, value ]

let private namesIn (headers: Props) (query: Props) (path: obj) : string list =
    let sent (place: string) (map: Props) =
        pairs map
        |> List.filter (snd >> isNull >> not)
        |> List.map (fst >> placed place)

    sent "header" headers
    @ sent "query" query
    @ (sentCookies headers [] |> List.map (parted >> fst >> placed "cookie"))
    @ (pathQuery path |> List.map (fst >> placed "query"))

/// The names that a call passes itself: in its headers, in the header and cookie
/// arguments its operation declares, and in the query of a direct call or of the
/// path. A query argument gives way to the client's credential: the types name
/// it, so a call may pass a placeholder there.
let internal ownNames (ctx: Context) : string list =
    let direct = held "direct" ctx.Out

    let path =
        prop "path" direct |> orElse (fun () -> prop "orig" ctx.Point)

    namesIn (callHeaders ctx) (shallow (prop "query" direct)) path
    @ (carriedArgs ctx "header" |> List.map (fun arg -> placed "header" arg.Wire))
    @ (carriedArgs ctx "cookie"
       |> List.collect cookiesOf
       |> List.map (fun (name, _) -> placed "cookie" (name.Trim())))

/// The names that what the request carries is sent under.
let internal sentNames (ctx: Context) : string list =
    namesIn ctx.Spec.Headers ctx.Spec.Query ctx.Spec.Path

let internal schemeNames (ctx: Context) (schemes: Props list) (lone: bool) : string list =
    let asked = if lone then SdkOption.option ctx "auth.name" else null

    [ for scheme in schemes do
          let auth = prop "auth" scheme

          let place, names =
              if isText "hmac" (prop "kind" scheme) then
                  "header", [ propAt [ "hmac"; "header" ] scheme ]
              else
                  textOr "header" (prop "in" auth), [ prop "name" auth; asked ]

          for name in names do
              match name with
              | Filled name -> placed place name
              | _ -> () ]

let internal configSets (ctx: Context) : Props list =
    if isNull ctx then [] else mapsIn (held "sets" ctx.Config)

let private isLone (ctx: Context) : bool =
    1 = (SdkOption.declaredSet ctx |> SdkOption.setSchemes).Length

/// The names that these sets and the client's own send a credential under.
let internal credentialNames (ctx: Context) (sets: Props list) : string list =
    schemeNames ctx (SdkOption.declaredSet ctx |> SdkOption.setSchemes) (isLone ctx)
    @ (sets |> List.collect (fun set -> schemeNames ctx (SdkOption.setSchemes set) false))

/// Beside a credential of the client's, what the caller set under a scheme's name
/// stays only where the call passes it or its scheme lacks a credential. Takes
/// the rest out of the headers, and gives the query parameters that go.
let internal dropCaller (ctx: Context) (headers: Props) (own: string list) (lacking: Props list) : string list =
    let kept = own @ schemeNames ctx lacking (isLone ctx)

    let gone =
        credentialNames ctx (List.truncate 1 (configSets ctx))
        |> List.filter (fun name -> not (List.contains name kept))

    let goneFrom (place: string) =
        gone
        |> List.filter _.StartsWith(place + ":", StringComparison.Ordinal)
        |> List.map _.Substring(place.Length + 1)

    dropHeaders headers (goneFrom "header")
    let cookies = sentCookies headers (goneFrom "cookie")

    if cookies.Length < (sentCookies headers []).Length then
        setCookies headers cookies

    goneFrom "query"

let private registerNamed (ctx: Context) (names: string list) (name: string) (values: obj list) : unit =
    if List.contains name names then
        for value in values do
            if not (isNull value) then
                ctx.Utility.CleanAdd ctx (wireText value)

/// Registers what the query of a URL or a path carries under a scheme's name. A
/// placeholder there stands for the argument of its name.
let internal registerQuery (ctx: Context) (url: string) (args: Props) : unit =
    let names = credentialNames ctx (configSets ctx)

    for name, value in pathQuery url do
        registerNamed
            ctx
            names
            (placed "query" name)
            (if value.StartsWith '{' && value.EndsWith '}' && 1 < value.Length then
                 [ prop (value.Substring(1, value.Length - 2)) args ]
             else
                 [ value; Uri.UnescapeDataString value ])

/// A value that the caller sends under a scheme's name is a credential: a
/// redirect to another origin and a cleaned copy drop only what the registry
/// knows.
let internal registerCaller (ctx: Context) : unit =
    let spec = ctx.Spec
    let names = credentialNames ctx (configSets ctx)

    for name, value in pairs spec.Headers do
        registerNamed ctx names (placed "header" name) [ value ]

    for cookie in sentCookies spec.Headers [] do
        let name, value = parted cookie
        registerNamed ctx names (placed "cookie" name) [ value; Uri.UnescapeDataString value ]

    for name, value in pairs spec.Query do
        registerNamed ctx names (placed "query" name) [ value ]

    registerQuery ctx spec.Path spec.Params
