// ProjectName SDK utility: param - a parameter's value, from the call or from
// its entity's state, honouring a point's aliases.

[<AutoOpen>]
module ProjectNameSdk.Util.Param

open System
open System.Runtime.CompilerServices
open System.Text.RegularExpressions
open ProjectNameSdk

/// A name in braces, which a value replaces.
let internal placeholder = Regex(@"\{[^{}/]+\}", RegexOptions.CultureInvariant)

/// The name that a point gives a parameter in the call, where it renames it.
let internal aliasOf (point: Props) (name: string) : string =
    textOr "" (prop name (prop "alias" point))

/// The client's params option for a parameter, under the model's name for it,
/// else the API's.
let internal paramDefault (ctx: Context) (name: string) (orig: string) : obj =
    let defaults = SdkOption.option ctx "params"

    prop name defaults
    |> orElse (fun () -> if String.IsNullOrEmpty orig then null else prop orig defaults)

/// The value that the call or its entity gives a point's parameter, under its
/// name or the point's alias for it, else the client's default for a declared one.
let internal paramValue (ctx: Context) (point: Props) (name: string) : obj =
    let alias = aliasOf point name

    let aliased (map: Props) =
        if "" = alias then null else prop alias map

    prop name ctx.Reqmatch
    |> orElse (fun () -> plain (prop name ctx.Match))
    |> orElse (fun () -> aliased ctx.Reqmatch)
    |> orElse (fun () -> prop name ctx.Reqdata)
    |> orElse (fun () -> plain (prop name ctx.Data))
    |> orElse (fun () -> aliased ctx.Reqdata)
    |> orElse (fun () -> plain (aliased ctx.Data))
    |> orElse (fun () ->
        match paramDefs point |> List.tryFind (fun def -> name = def.Name) with
        | Some def -> paramDefault ctx name def.Orig
        | None -> null)

let internal param (ctx: Context) (def: ParamDef) : obj =
    let name = textOr "" def.Name
    let alias = aliasOf ctx.Point name

    if
        not (isNull ctx.Spec)
        && "" <> alias
        && isNull (prop name ctx.Reqmatch)
        && isNull (prop name ctx.Match)
    then
        ctx.Spec.Alias[alias] <- name

    paramValue ctx ctx.Point name

/// The name that a call gives an argument: the model's, unless only the other
/// is given.
let internal givenName (ctx: Context) (name: string) (other: string) : string =
    let gives (name: string) =
        [ ctx.Reqmatch; ctx.Reqdata; ctx.Match; ctx.Data ]
        |> List.exists (prop name >> isNull >> not)

    if "" <> other && not (gives name) && gives other then other else name

// ---- a direct call's

/// The model's names for each name that the API gives a path parameter, in
/// order, from every point that a config declares.
let private namesIn (config: Props) : Map<string, string list> =
    let valuesIn (node: obj) =
        match node with
        | :? Props as map -> List.ofSeq map.Values
        | _ -> []

    [ for entity in valuesIn (held "entity" config) do
          for op in valuesIn (prop "op" entity) do
              for point in itemsIn (prop "points" op) do
                  for def in paramDefs (asProps point) do
                      if not (String.IsNullOrEmpty def.Name || String.IsNullOrEmpty def.Orig) then
                          def.Orig, def.Name ]
    |> List.groupBy fst
    |> List.map (fun (orig, named) ->
        orig,
        named
        |> List.map snd
        |> List.distinct
        |> List.sortWith (fun one other -> String.CompareOrdinal(one, other)))
    |> Map.ofList

let private modelNames = ConditionalWeakTable<Props, Map<string, string list>>()

/// The client's params option for a placeholder of a direct call's path, which
/// has no point to name its parameter: under the first of the model's names for
/// it that the option holds, else the API's.
let private directDefault (ctx: Context) (name: string) : obj =
    let named =
        if isNull ctx.Config then
            []
        else
            modelNames.GetValue(ctx.Config, namesIn)
            |> Map.tryFind name
            |> Option.defaultValue []

    named @ [ name ]
    |> Seq.map (fun name -> paramDefault ctx name null)
    |> Seq.tryFind (isNull >> not)
    |> Option.toObj

/// A direct call's path parameters: the call's own, and the client's params
/// option for each other placeholder that its path names.
let internal directParams (ctx: Context) (path: string) (given: Props) : Props =
    let result = shallow given

    for found in placeholder.Matches path do
        let name = found.Value.Substring(1, found.Length - 2)

        if isNull (held name result) then
            match directDefault ctx name with
            | null -> ()
            | value -> result[name] <- value

    result

// ---- arguments beside the path

/// An argument of a call: its name, the name it travels under, its value, and
/// whether the entity's match holds that.
[<NoEquality; NoComparison>]
type internal CallArg =
    { Name: string
      Wire: string
      Value: obj
      Held: bool }

/// Whether a binary handle, or an upload session, makes the call.
let internal isThroughHandle (ctx: Context) : bool =
    not (isNull ctx.Ctrl || isNull ctx.Ctrl.Transfer)

/// What the entity's match holds for an argument of a call through a handle, by
/// its name or the name it is sent by, unless that is another argument's name.
let private matchArg (ctx: Context) (point: Props) (arg: obj) : obj =
    let orig = argText "orig" arg

    let isName () =
        [ "params"; "query"; "header"; "cookie" ]
        |> List.collect (declaredArgs point)
        |> List.exists (fun one -> orig = argText "name" one)

    if not (isThroughHandle ctx) then
        null
    else
        plain (prop (argText "name" arg) ctx.Match)
        |> orElse (fun () ->
            if isNull orig || isName () then
                null
            else
                plain (prop orig ctx.Match))

/// That or, for a query argument, what the client's params option gives.
let internal handleArg (ctx: Context) (point: Props) (kind: string) (arg: obj) : obj =
    matchArg ctx point arg
    |> orElse (fun () ->
        if "query" = kind && isThroughHandle ctx then
            paramDefault ctx (textOr "" (argText "name" arg)) (argText "orig" arg)
        else
            null)

/// The arguments that a point declares in one location, each with what this call
/// passes in its match or else its data. The entity's match gives one only to a
/// call through a binary handle, which takes none of its own; no stored data
/// gives one.
let internal callArgs (ctx: Context) (kind: string) : CallArg list =
    [ for arg in declaredArgs ctx.Point kind do
          match argText "name" arg with
          | null -> ()
          | name ->
              let own = prop name ctx.Reqmatch |> orElse (fun () -> prop name ctx.Reqdata)
              let value = plain (own |> orElse (fun () -> matchArg ctx ctx.Point arg))

              { Name = name
                Wire = argText "orig" arg |> orElse (fun () -> name)
                Value = value
                Held = isNull own && not (isNull value) } ]
