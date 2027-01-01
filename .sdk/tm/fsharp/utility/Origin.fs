// ProjectName SDK utility: origin - the API's origins, and the bare request that
// is sent to any other.

[<AutoOpen>]
module ProjectNameSdk.Util.Origin

open System
open System.Collections
open System.Collections.Generic
open System.Text.RegularExpressions
open ProjectNameSdk

let private defaultPorts =
    Map [ "http", 80; "https", 443; "ws", 80; "wss", 443; "ftp", 21 ]

/// As a URL's origin is written: the scheme and the host in lower case, and the
/// port where it is not the scheme's own. A URL that does not parse, and one of
/// a scheme that has no origin, name none.
let internal originOf (url: string) : string =
    match Option.ofObj url |> Option.bind (_.Trim() >> absolute) with
    | Some url when "" <> url.Host ->
        let scheme = lower url.Scheme

        match Map.tryFind scheme defaultPorts with
        | Some own ->
            let port = if url.Port < 0 || own = url.Port then "" else ":" + string url.Port
            scheme + "://" + lower url.Host + port
        | None -> ""
    | _ -> ""

/// The origins that a link declares for itself.
let internal linkOrigins (link: obj) : obj list = itemsIn (prop "origins" link)

// ---- servers

let private serverVariable =
    Regex(@"\{([^{}]+)\}", RegexOptions.CultureInvariant)

/// A variable that opens the URL stands for its origin.
let private originVariable =
    Regex(@"^\{[^{}]+\}(\z|[/?#])", RegexOptions.CultureInvariant)

let private networkPath =
    Regex(@"^([a-z][a-z0-9+.-]*:)?//", RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant)

let private schemePrefix =
    Regex(@"^[a-z][a-z0-9+.-]*:", RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant)

let private ownText (map: obj) (name: string) : string =
    match map with
    | :? IDictionary as map when map.Contains name -> textOr "" map[name]
    | _ -> ""

/// A point's server as the client reaches it: each variable at the caller's value
/// by its name, else its default, else, in test mode, a stand-in. With the names
/// of the variables left.
let internal serverUrl (ctx: Context) (server: obj) : string * string list =
    let given = prop "variable" (SdkOption.read ctx SdkOption.server)
    let testmode = isTrue (SdkOption.read ctx SdkOption.testMode)

    let declared =
        match prop "template" server with
        | Filled template -> template
        | _ -> textOr "" (prop "url" server)

    let valueOf (found: Match) =
        let name = found.Groups[1].Value

        match ownText given name, ownText (prop "variables" server) name with
        | "", "" when testmode -> "test-" + name
        | "", alt -> alt
        | own, _ -> own

    let url =
        serverVariable.Replace(
            declared,
            (fun (found: Match) ->
                match valueOf found with
                | "" -> found.Value
                | value -> value)
        )

    let left =
        [ for found in serverVariable.Matches declared do
              if "" = valueOf found then
                  found.Groups[1].Value ]

    if not left.IsEmpty then
        url, left
    else
        let url =
            if
                originVariable.IsMatch declared
                && not (networkPath.IsMatch url)
                && not (url.StartsWith '/')
            then
                "https://" + url
            else
                url

        let resolved =
            if "" = url || schemePrefix.IsMatch url then
                None
            else
                absolute (SdkOption.text ctx "base") |> Option.bind (fun start -> relativeTo start url)

        resolved |> Option.map _.AbsoluteUri |> Option.defaultValue url, []

/// The API's origins: the client's base, a server that the point declares, an
/// origin that the link declares, and, without a base, a direct call's URL. A
/// server with a variable left names none.
let internal isApiOrigin (ctx: Context) (url: obj) (link: obj) : bool =
    let named () : obj list =
        if isNull ctx then
            linkOrigins link
        else
            let start = SdkOption.option ctx "base"

            [ start

              for server in itemsIn (prop "servers" ctx.Point) do
                  match serverUrl ctx server with
                  | url, [] -> url
                  | _ -> ()

              yield! linkOrigins link

              match start with
              | Filled _ -> ()
              | _ -> prop "path" (held "direct" ctx.Out) ]

    match originOf (textOr null url) with
    | "" -> false
    | origin ->
        named ()
        |> List.exists (function
            | :? string as named -> named.IndexOfAny [| '{'; '}' |] < 0 && origin = originOf named
            | _ -> false)

// ---- bare requests

/// A request to another origin as it was built. Its fetch definition holds one
/// under `bare`, and its call the same, so a wrapper that rebuilds the definition
/// does not lose it. No wrapper signs such a request or adds to it: it is refused
/// unless its URL, its method and its headers still read as built.
type internal Bare =
    { Url: string
      Method: string
      Headers: Map<string, string> }

/// A request's method in upper case, as a redirect and a bare request read it.
let internal methodOf (fetchdef: Props) : string =
    match held "method" fetchdef with
    | Filled method -> upper method
    | _ -> "GET"

/// As the transport reads headers: each name in lower case with the values of its
/// spellings joined, a null left unsent, and any other value as the text that goes
/// out. None for headers in any other container, which cannot be read.
let internal headerRecord (headers: obj) : Map<string, string> option =
    match headers with
    | null -> Some Map.empty
    | :? Props as headers ->
        (Map.empty, pairs headers |> List.filter (snd >> isNull >> not))
        ||> List.fold (fun record (name, value) ->
            let name = lower name
            let text = headerText name value

            let joined =
                match Map.tryFind name record with
                | Some first -> first + ", " + text
                | None -> text

            Map.add name joined record)
        |> Some
    | _ -> None

let internal markBare (url: string) (fetchdef: Props) : Props =
    fetchdef["bare"] <-
        { Url = url
          Method = methodOf fetchdef
          Headers = headerRecord (held "headers" fetchdef) |> Option.defaultValue Map.empty }

    fetchdef

let private bareIn (fetchdef: Props) : Bare option =
    match held "bare" fetchdef with
    | :? Bare as bare -> Some bare
    | _ -> None

let internal isBare (fetchdef: Props) : bool = (bareIn fetchdef).IsSome

/// The record of a bare request: its definition's, else its call's for the URL.
/// While a call has one on its way, a request to neither its URL nor one of the
/// API's origins is that request with its URL changed.
let internal bareOf (ctx: Context) (url: string) (fetchdef: Props) : Bare option =
    bareIn fetchdef
    |> Option.orElseWith (fun () ->
        match (if isNull ctx then null else held "bare" ctx.Out) with
        | :? List<Bare> as own ->
            let calls = lock own (fun () -> List.ofSeq own)

            calls
            |> List.tryFind (fun bare -> url = bare.Url)
            |> Option.orElseWith (fun () -> if isApiOrigin ctx url null then None else List.tryLast calls)
        | _ -> None)

/// The client's own TLS trust judges the API's origins, and where a request that
/// is not bare began, as its credentials went there.
let internal trustHolds (ctx: Context) (url: string) (first: string) (fetchdef: Props) : bool =
    (not (isBare fetchdef) && originOf first = originOf url)
    || isApiOrigin ctx url null

let private bareRefusal (ctx: Context) (url: string) (fetchdef: Props) (built: Bare) : ProjectNameError option =
    let refused (text: string) =
        Some(ctx.MakeError("binary_link_refused", "a request to another origin " + text))

    match headerRecord (held "headers" fetchdef) with
    | _ when url <> built.Url -> refused "had its URL changed after it was built"
    | _ when methodOf fetchdef <> built.Method -> refused "had its method changed after it was built"
    | None -> refused "carries headers that cannot be read"
    | Some now when now = built.Headers -> None
    | Some now ->
        let names = Set.ofSeq now.Keys + Set.ofSeq built.Headers.Keys

        names
        |> Set.filter (fun name -> Map.tryFind name now <> Map.tryFind name built.Headers)
        |> String.concat ", "
        |> (+) "had its headers changed after it was built: "
        |> refused

/// A bare request as it is sent, with its own headers, else refused; any other
/// request as it is. No handler keeps a cookie or a credential of its own, so
/// there is nothing further to leave out.
let internal bareChecked (ctx: Context) (url: string) (fetchdef: Props) : Props =
    match bareOf ctx url fetchdef with
    | None -> fetchdef
    | Some bare ->
        bareRefusal ctx url fetchdef bare |> Option.iter raise
        let checkedDef = shallow fetchdef
        checkedDef["headers"] <- mapOf [ for kv in bare.Headers -> kv.Key, box kv.Value ]
        checkedDef["bare"] <- bare
        checkedDef

/// The check in front of the transport that the client installed: its own, the
/// test feature's mock or a caller's fetcher.
let internal bareGuard (inner: Context -> string -> Props -> obj) : Context -> string -> Props -> obj =
    fun ctx url fetchdef -> inner ctx url (bareChecked ctx url fetchdef)
