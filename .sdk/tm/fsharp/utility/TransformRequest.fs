// ProjectName SDK utility: transformRequest - the body of a request, from its
// data by the transform of its point.

[<AutoOpen>]
module ProjectNameSdk.Util.TransformRequest

open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk

let private fieldRef =
    Regex(@"^`reqdata\.([A-Za-z_][A-Za-z0-9_]*)`\z", RegexOptions.CultureInvariant)

/// For a transform that maps each field of the body to one of the data: each
/// field's name as the API and as the model has it. None for any other.
let private bodyFields (form: obj) : (string * string) list option =
    match form with
    | :? Props as form when 0 < form.Count ->
        let fields = [ for kv in form -> kv.Key, fieldRef.Match(textOr "" kv.Value) ]

        if fields |> List.forall (snd >> _.Success) then
            Some(fields |> List.map (fun (orig, found) -> orig, found.Groups[1].Value))
        else
            None
    | _ -> None

/// The data, where each field that it gives by the API's name alone stands under
/// the model's as well, which the transform reads.
let private canonical (data: Props) (fields: (string * string) list) : Props =
    let renamed =
        fields
        |> List.filter (fun (orig, canon) ->
            orig <> canon && isNull (held canon data) && not (isNull (held orig data)))

    if renamed.IsEmpty then
        data
    else
        let all = shallow data

        for orig, canon in renamed do
            all[canon] <- data[orig]

        all

/// The data as the transform reads it, each field under the model's name alone.
let internal canonicalRequest (point: Props) (data: Props) : Props =
    match bodyFields (prop "req" (prop "transform" point)) with
    | None -> data
    | Some fields ->
        let all = shallow (canonical data fields)
        let canons = List.map snd fields

        for orig, _ in fields do
            if not (List.contains orig canons) then
                all.Remove orig |> ignore

        all

/// Every name, in either spelling, of a point's arguments.
let private pointNames (point: Props) : string list =
    [ for kind in [ "params"; "header"; "cookie"; "query" ] do
          for arg in declaredArgs point kind do
              argText "name" arg
              argText "orig" arg

      for name, value in pairs (asProps (prop "alias" point)) do
          name
          textOr null value ]

/// A field that the point neither sends nor routes keeps the name that the
/// caller gave it.
let private passThrough (ctx: Context) (data: Props) (fields: (string * string) list) (body: obj) : obj =
    match body, bodyKind ctx.Point with
    | _, ("form" | "multipart") -> body
    | (:? Props as shaped), _ ->
        let known =
            pointNames ctx.Point @ List.collect (fun (orig, canon) -> [ orig; canon ]) fields

        for name, value in pairs data do
            if not (shaped.ContainsKey name || List.contains name known || name.StartsWith '$') then
                shaped[name] <- value

        shaped
    | _ -> body

/// The arguments that travel in the headers, the query or the path, but those
/// that the point marks as fields that its body keeps.
let private routedNames (ctx: Context) : string list =
    let isField (name: string) =
        [ "header"; "cookie"; "query" ]
        |> List.collect (declaredArgs ctx.Point)
        |> List.exists (fun arg -> name = argText "name" arg && isTrue (prop "field" arg))

    [ "header"; "cookie"; "query"; "path" ]
    |> List.collect (callArgs ctx)
    |> List.map _.Name
    |> List.filter (isField >> not)

/// A map without these names: the same one where it has none of them.
let private omit (names: string list) (map: Props) : Props =
    if names |> List.exists map.ContainsKey then
        mapOf (pairs map |> List.filter (fun (name, _) -> not (List.contains name names)))
    else
        map

let internal transformRequest (ctx: Context) : obj =
    if not (isNull ctx.Spec) then
        ctx.Spec.Step <- "reqform"

    // A hook may have set it.
    ctx.Reqdata <- asProps (plainRecord ctx.Reqdata) |> orElse Props
    let data = omit (routedNames ctx) ctx.Reqdata

    let shaped (form: obj) (data: Props) =
        StructUtils.transform (mapOf [ "reqdata", data ], form)

    let body: obj =
        match prop "req" (prop "transform" ctx.Point) with
        | null -> data
        | form ->
            match formPath form, bodyFields form with
            // A copy, since a step or a hook may write into the body.
            | Some path, _ -> copied (StructUtils.getpath (mapOf [ "reqdata", data ], path))
            | _, Some fields -> shaped form (canonical data fields) |> passThrough ctx data fields
            | _ -> shaped form data

    // `$action` chooses the point, and no API has a field of that name.
    match body with
    | :? Props as body -> omit [ "$action" ] body
    | _ -> body
