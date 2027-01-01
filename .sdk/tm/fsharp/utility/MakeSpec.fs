// ProjectName SDK utility: makeSpec - what an operation asks of its point.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeSpec

open ProjectNameSdk

/// An operation that declares servers goes to the first of them, unless the
/// caller gave a base. Any other goes to the client's base.
let private specBase (ctx: Context) : string =
    match itemsIn (prop "servers" ctx.Point) with
    | server :: _ when not (isNull server) && isFalse (prop "base" (SdkOption.read ctx SdkOption.server)) ->
        match serverUrl ctx server with
        | url, [] -> url
        | _, name :: _ ->
            let declared =
                match prop "template" server with
                | Filled template -> template
                | _ -> textOr "" (prop "url" server)

            let opname = if isNull ctx.Op then "_" else ctx.Op.Name

            raise (
                ctx.MakeError(
                    "server_var_required",
                    $"The server variable '{name}' is required: operation \"{opname}\" is sent to {declared}, "
                    + "which has no default for it. Pass it in the SDK option "
                    + SdkOption.path "server.variable"
                    + "."
                )
            )
    | _ -> SdkOption.text ctx "base"

/// A call's own accept names one of the declared response types, and wins over
/// the client's.
let private setAccept (ctx: Context) (spec: Spec) : unit =
    let wanted = ctx.Ctrl.Accept

    if not (isNull wanted) then
        match chosenMedia ctx.Point wanted with
        | Some accept ->
            dropHeaders spec.Headers [ "accept" ]
            spec.Headers["accept"] <- accept
        | None ->
            let declared =
                match declaredMedia ctx.Point with
                | [] -> "none"
                | types -> String.concat ", " types

            raise (
                ctx.MakeError(
                    "spec_accept_undeclared",
                    $"Accept \"{wanted}\" is not a response type operation \"{ctx.Op.Name}\" declares "
                    + $"(declared: {declared})."
                )
            )

let private newSpec (ctx: Context) : Spec =
    let point = ctx.Point
    let utility = ctx.Utility

    let spec =
        Spec(
            mapOf
                [ "base", specBase ctx
                  "prefix", SdkOption.text ctx "path.prefix"
                  "parts", prop "parts" point
                  "suffix", SdkOption.text ctx "path.suffix"
                  "step", "start" ]
        )

    ctx.Spec <- spec
    spec.Method <- utility.PrepareMethod ctx

    if not (SdkOption.allows ctx SdkOption.allowMethod spec.Method) then
        let allowed = SdkOption.listText (SdkOption.option ctx "allow.method")

        raise (
            ctx.MakeError(
                "spec_method_allow",
                $"Method \"{spec.Method}\" not allowed by SDK option "
                + SdkOption.path "allow.method"
                + $" value: \"{allowed}\""
            )
        )

    spec.Params <- utility.PrepareParams ctx
    spec.Query <- utility.PrepareQuery ctx
    spec.Headers <- utility.PrepareHeaders ctx
    setAccept ctx spec

    if isText "graphql" (prop "kind" point) then
        // One endpoint takes every operation, by a body even for a load, without
        // a route, and without a query: its values are variables of the document.
        spec.Body <- utility.GraphqlBody ctx
        spec.Path <- ""
        spec.Query <- Props()
        spec.Headers["content-type"] <- GraphqlContentType
    else
        spec.Body <- utility.PrepareBody ctx
        spec.Path <- utility.PreparePath ctx

    if not (isNull ctx.Ctrl.Explain) then
        ctx.Ctrl.Explain["spec"] <- spec

    // What the auth step puts in the query is a credential, under any name, and
    // so is what the caller sends there under a scheme's name.
    let before = shallow spec.Query
    let spec = utility.PrepareAuth ctx
    let names = credentialNames ctx (configSets ctx)

    let isPlaced (name: string) (value: obj) =
        match before.TryGetValue name with
        | true, was -> not (same was value)
        | _ -> true

    spec.AuthQuery <-
        [ for name, value in pairs spec.Query do
              if isPlaced name value || List.contains (placed "query" name) names then
                  name ]

    spec

let internal makeSpec (ctx: Context) : Spec =
    ctx.Spec <-
        match held "spec" ctx.Out with
        // A PreSpec hook refuses the operation by leaving its error here.
        | :? exn as refused -> raise refused
        | :? Spec as spec -> spec
        | _ -> newSpec ctx

    ctx.Spec
