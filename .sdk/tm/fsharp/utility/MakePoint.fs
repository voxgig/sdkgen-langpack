// ProjectName SDK utility: makePoint - the endpoint that an operation goes to.

[<AutoOpen>]
module ProjectNameSdk.Util.MakePoint

open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk

let private pathParam =
    Regex(@"^\{([^{}/]+)\}\z", RegexOptions.CultureInvariant)

let private partsOf (point: Props) : obj list = itemsIn (prop "parts" point)

/// Whether a point's path ends in a parameter. A record's own route ends in its
/// identifier (/boards/{id}), and that of a relation which gives the entity as
/// well in the relation's name (/posts/{id}/author).
let private endsInParam (point: Props) : bool =
    match List.tryLast (partsOf point) with
    | Some(:? string as last) -> last.StartsWith '{'
    | _ -> false

/// The entity's own route: one that ends in a parameter, then the one of the
/// fewest parts, then the first. The generator has the same rule for its
/// documents.
let private ownPoint (points: Props list) : Props =
    points
    |> List.minBy (fun point -> not (endsInParam point), (partsOf point).Length)

/// The parameters of a point's path that neither the call nor its entity gives,
/// those inside a segment (`{id}.json`) and in a query of the path's own among them.
let private unfilledParams (ctx: Context) (point: Props) : string list =
    [ for part in partsOf point do
          for found in placeholder.Matches(textOr "" part) do
              let name = found.Value.Trim('{', '}')

              if isNull (paramValue ctx point name) then
                  name ]

/// Whether the call, or the entity's state, holds what a point asks for: a
/// parameter of its path wherever one is looked up, and any other name in the
/// call's argument, in the state, or in what a handle's call takes.
let private pointHas (ctx: Context) (asked: Props) (state: Props) (point: Props) (name: string) : bool =
    let isGiven (value: obj) = not (isNull value)

    if paramDefs point |> List.exists (fun def -> name = def.Name) then
        isGiven (paramValue ctx point name)
    else
        isGiven (prop name asked)
        || isGiven (prop name state)
        || [ "query"; "header"; "cookie" ]
           |> List.exists (fun kind ->
               declaredArgs point kind
               |> List.exists (fun arg -> name = argText "name" arg && isGiven (handleArg ctx point kind arg)))

/// Whether the call gives what another point asks for beyond all that this one
/// does.
let private isOutdone (ctx: Context) (asked: Props) (point: Props) : bool =
    itemsIn (propAt [ "select"; "unless" ] point)
    |> List.choose (asItems >> Option.ofObj)
    |> List.exists (Seq.forall (textOr "" >> pointHas ctx asked null point))

/// How many parameters of a point's path the call itself names, by their own
/// names or the point's aliases.
let private namedParams (asked: Props) (point: Props) : int =
    let isNamed (name: string) = not (isNull (prop name asked))

    paramDefs point
    |> List.choose (fun def -> Option.ofObj def.Name)
    |> List.filter (fun name -> isNamed name || ("" <> aliasOf point name && isNamed (aliasOf point name)))
    |> List.length

let private actionOf (point: Props) : obj = prop "$action" (prop "select" point)

/// The points that a call chooses among. A binary handle's are those that move its
/// slot's file: the record's own, which the call may fill as well, answers no file.
let private candidates (ctx: Context) : Props list =
    let points = List.ofSeq ctx.Op.Points

    match (if isNull ctx.Ctrl then null else ctx.Ctrl.Transfer) with
    | null -> points
    | transfer when not (isNull (held "session" transfer)) -> points
    | transfer ->
        let part = prop (if isText "read" (held "direction" transfer) then "response" else "body")

        points
        |> List.filter (fun point -> isText "raw" (prop "kind" (part point)) && isTrue (prop "binary" (part point)))

let private selectPoint (ctx: Context) : Props =
    let op = ctx.Op

    let refusal (code: string) (why: string) : exn =
        ctx.MakeError(code, "Operation \"" + op.Name + why)

    if not (opKeys ctx |> List.exists (SdkOption.allows ctx SdkOption.allowOp)) then
        let action = opAction ctx |> Option.map (fun action -> ":" + action) |> Option.defaultValue ""
        let allowed = SdkOption.listText (SdkOption.option ctx "allow.op")

        raise (
            refusal
                "point_op_allow"
                (action + "\" not allowed by SDK option " + SdkOption.path "allow.op" + " value: \"" + allowed + "\"")
        )

    let asked, state =
        if "data" = op.Input then
            ctx.Reqdata, ctx.Data
        else
            ctx.Reqmatch, ctx.Match

    let action = prop "$action" asked
    let isActing (point: Props) = action = actionOf point

    let lacking (point: Props) : string list =
        itemsIn (propAt [ "select"; "exist" ] point)
        |> List.map (textOr "")
        |> List.filter (pointHas ctx asked state point >> not)

    let isSatisfied (point: Props) =
        isActing point && (lacking point).IsEmpty && not (isOutdone ctx asked point)

    match candidates ctx with
    | [] -> raise (refusal "point_no_points" "\" has no endpoint definitions.")
    // What a point asks for may be more than its path needs, so a lone one is
    // refused for another action alone.
    | [ only ] when 1 = op.Points.Count && isActing only -> only
    | points when List.exists isSatisfied points ->
        // The one whose path the call names most closely, and the first of equals.
        points |> List.filter isSatisfied |> List.maxBy (namedParams asked)
    | points when not (isNull action) ->
        let called = "\" action \"" + StructUtils.stringify action + "\""

        match List.filter isActing points with
        | [] -> raise (refusal "point_action_invalid" (called + " is not valid."))
        | acting ->
            let missing = acting |> List.collect lacking |> List.distinct |> String.concat ", "

            raise (
                refusal
                    "point_no_match"
                    (called + " has no endpoint whose required fields are all given (missing: " + missing + ").")
            )
    | points ->
        // A call without an action falls back to a point without one, as the
        // generator does, and only to a route that the call can fill.
        let plain = points |> List.filter (actionOf >> isNull)

        match plain |> List.filter (unfilledParams ctx >> List.isEmpty) with
        | [] when plain.IsEmpty ->
            raise (refusal "point_action_required" "\" has only action endpoints; pass $action to choose one.")
        | [] ->
            let missing = unfilledParams ctx (ownPoint plain) |> String.concat ", "

            raise (
                refusal
                    "point_no_match"
                    ("\" has no endpoint whose path parameters are all given (missing: " + missing + ").")
            )
        | fillable -> ownPoint fillable

let internal makePoint (ctx: Context) : Props =
    ctx.Point <-
        match held "point" ctx.Out with
        // A PrePoint hook refuses the operation by leaving its error here.
        | :? exn as refused -> raise refused
        | :? Props as point -> point
        | _ -> selectPoint ctx

    bytesRefused ctx
    liftSources ctx
    ctx.Point
