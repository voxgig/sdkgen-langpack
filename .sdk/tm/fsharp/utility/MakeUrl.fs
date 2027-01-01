// ProjectName SDK utility: makeUrl - the URL of a request, its parameters
// placed and its query appended.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeUrl

open System
open Voxgig.Struct
open ProjectNameSdk

let private escText (value: obj) : string =
    if isNull value then "" else StructUtils.escurl (wireText value)

/// What a name of a deepObject's map holds: a list of plain values is one text,
/// with commas, and a null an empty one.
let private deepHeld (value: obj) : obj =
    if not (isFlat value) then
        value |> orElse (fun () -> "")
    else
        match simpleItems value with
        | [] -> null
        | sent -> sent |> List.map wireText |> String.concat "," |> box

let private between (style: string) : string =
    match style with
    | "spaceDelimited" -> "%20"
    | "pipeDelimited" -> "%7C"
    | "tabDelimited" -> "%09"
    | _ -> ","

/// A query value as its parameter's style and explode send it, where OpenAPI's
/// default is form and exploded. An empty list or map sends nothing.
let private queryPairs (ctx: Context) (key: string) (value: obj) : string list =
    let pair (name: string, value: obj) = escText name + "=" + escText value
    let isList = StructUtils.islist value

    if not isList && not (StructUtils.ismap value) then
        [ pair (key, value) ]
    else
        // A name that a followed link repeats goes out as the link has it.
        let arg = if ctx.Spec.Followed then null else queryArg ctx.Point key
        let style = textOr "form" (prop "style" arg)
        let entries = StructUtils.items value |> List.ofArray

        let explode =
            match prop "explode" arg with
            | :? bool as flag -> flag
            | _ -> "form" = style

        if "deepObject" = style && isList then
            deepPairs key value |> List.map pair
        elif "deepObject" = style then
            entries
            |> List.collect (fun (name, item) -> deepPairs (key + "[" + name + "]") (deepHeld item))
            |> List.map pair
        elif explode then
            entries
            |> List.map (fun (name, item) -> pair ((if isList then key else name), item))
        elif entries.IsEmpty then
            []
        else
            let parts =
                [ for name, item in entries do
                      if not isList then
                          escText name

                      escText item ]

            [ escText key + "=" + String.concat (between style) parts ]

/// The URL as far as its path, each placeholder still to be filled.
let private unfilled (ctx: Context) (spec: Spec) (route: string) : string =
    // join merges the // in a path's own query or a followed link; with no
    // origin before it, a leading // names a host.
    let url =
        if spec.Followed then
            let rest = if route.StartsWith '/' then route.Substring 1 else route
            spec.Base + "/" + (if "" = spec.Base then rest.TrimStart '/' else rest)
        else
            StructUtils.join (listOf [ spec.Base; spec.Prefix; route; spec.Suffix ], "/", true)

    // A route that ends in a slash keeps it, as defined or as a direct call gives
    // it, for a server such as Django. A followed link keeps its own ending.
    let isSlashed (path: string) =
        let route, _, _ = partUrl path
        route.EndsWith '/'

    let slashed =
        route.EndsWith '/'
        || (not spec.Followed && isSlashed (textOr "" (prop "orig" ctx.Point)))

    let url =
        if slashed && String.IsNullOrEmpty spec.Suffix && not (url.EndsWith '/') then
            url + "/"
        else
            url

    // A host with no path takes /.
    let authority = url.IndexOf("://", StringComparison.Ordinal)

    if 0 < authority && url.IndexOfAny([| '/'; '?'; '#' |], authority + 3) < 0 then
        url + "/"
    else
        url

let internal makeUrl (ctx: Context) : string =
    let spec = ctx.Spec

    if isNull spec then
        raise (ctx.MakeError("url_no_spec", "Expected context spec property to be defined."))

    if isNull ctx.Result then
        raise (ctx.MakeError("url_no_result", "Expected context result property to be defined."))

    let path = textOr "" spec.Path
    let route, _, _ = partUrl path
    let handled = isThroughHandle ctx
    let resmatch = if handled then shallow ctx.Match else Props()

    let url, tail =
        ((unfilled ctx spec route, path.Substring route.Length), StructUtils.items spec.Params)
        ||> Array.fold (fun (url, tail) (name, value) ->
            match simpleItems value with
            | [] -> url, tail
            | sent ->
                let place = "{" + name + "}"
                let text = sent |> List.map escText |> String.concat ","

                // A whole . or .. in the route is a dot segment, which moves the
                // request to another one.
                if url.Contains place && ("." = text || ".." = text) then
                    raise (ctx.MakeError("url_param_invalid", $"URL path parameter {name} cannot be \"{text}\"."))

                resmatch[name] <- sentForm value
                url.Replace(place, text), tail.Replace(place, text))

    // A placeholder left in the route would send the request to the wrong route.
    // The base's own are server variables, resolved with the options.
    let start = (textOr "" spec.Base).TrimEnd '/'

    let own =
        if url.StartsWith(start, StringComparison.Ordinal) then
            url.Substring start.Length
        else
            url

    match [ for found in placeholder.Matches(own + tail) -> found.Value ] with
    | [] -> ()
    | missing ->
        let names = String.concat ", " missing
        raise (ctx.MakeError("url_param_missing", $"URL path has no value for {names}."))

    let _, query, fragment = partUrl tail
    let sent = StructUtils.items spec.Query |> List.ofArray |> List.filter (snd >> isNull >> not)

    // A credential is sent with the request, and never recorded as the entity's
    // match.
    if not handled then
        for name, value in sent do
            if not (List.contains name spec.AuthQuery) then
                resmatch[name] <- value

    ctx.Result.Resmatch <- resmatch

    match sent |> List.collect (fun (name, value) -> queryPairs ctx name value) with
    | [] -> url + query + fragment
    | pairs ->
        let opening =
            if "" = query then "?"
            elif query.EndsWith '?' || query.EndsWith '&' then ""
            else "&"

        url + query + opening + String.concat "&" pairs + fragment
