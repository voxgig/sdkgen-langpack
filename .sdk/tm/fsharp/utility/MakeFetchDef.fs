// ProjectName SDK utility: makeFetchDef - the request as the transport takes it.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeFetchDef

open System
open ProjectNameSdk

/// A value that the URL or a header has no text for is refused, by the name that
/// its call gives it. A GraphQL operation's parameters travel in its body.
let private refuseTextless (ctx: Context) (spec: Spec) : unit =
    let refuse (name: string) (value: obj) : unit =
        match textless value name with
        | Some refusal ->
            // The error holds a copy of the headers, and one that holds itself
            // has no end.
            spec.Headers <- asProps (plain spec.Headers) |> orElse Props
            raise (ctx.MakeError("request_param_encode", refusal))
        | None -> ()

    if not (isText "graphql" (prop "kind" ctx.Point)) then
        for name, value in pairs spec.Params do
            refuse (givenName ctx name (aliasOf ctx.Point name)) value

    for wire, value in pairs spec.Query do
        let name = argText "name" (queryArg ctx.Point wire) |> orElse (fun () -> wire)
        refuse (givenName ctx name wire) value

    for arg in carriedArgs ctx "header" @ carriedArgs ctx "cookie" do
        refuse arg.Name arg.Value

    for name, value in pairs (headerMap ctx.Ctrl.Headers) @ pairs spec.Headers do
        refuse name value

/// A server may refuse a content type without a body. None does for a GET or a
/// HEAD, which keep the client's, and a call that passes a type itself keeps it.
let private dropUnusedType (ctx: Context) (spec: Spec) : unit =
    if
        isNull spec.Body
        && "GET" <> spec.Method
        && "HEAD" <> spec.Method
        && not (List.contains (placed "header" "content-type") (ownNames ctx))
    then
        dropHeaders spec.Headers [ "content-type" ]

/// A body streamed from its sources: sized where every part is, and opened again
/// for another attempt only where every source can be read again.
let private planBody (ctx: Context) (plan: BodyPlan) (fetchdef: Props) : unit =
    let headers = shallow (held "headers" fetchdef)
    dropHeaders headers [ "content-length" ]

    match plan.Size with
    | Some size -> headers["content-length"] <- textOf size
    | None -> ()

    fetchdef["body"] <- plan.Open ctx
    fetchdef["headers"] <- headers

    if plan.Replayable then
        fetchdef["reopen"] <- box (fun () -> plan.Open ctx)

let internal makeFetchDef (ctx: Context) : Props =
    let spec = ctx.Spec

    if isNull spec then
        raise (ctx.MakeError("fetchdef_no_spec", "Expected context spec property to be defined."))

    if isNull ctx.Result then
        ctx.Result <- Result null

    spec.Step <- "prepare"

    // A hook may have set these.
    spec.Params <- asProps (plain spec.Params) |> orElse Props
    spec.Query <- queryForm spec.Query ctx.Point
    refuseTextless ctx spec

    for name, value in pairs (asProps (plain spec.Headers)) do
        if not (isNull value || spec.Headers[name] :? string) then
            spec.Headers[name] <- headerText name value

    spec.Url <- ctx.Utility.MakeUrl ctx
    dropUnusedType ctx spec

    let fetchdef =
        mapOf
            [ "url", spec.Url
              "method", spec.Method
              "headers", spec.Headers
              match ctx.Ctrl.Signal with
              | Some signal -> "signal", signal
              | None -> ()
              if not (isNull ctx.Transfer) then
                  "transfer", ctx.Transfer ]

    // The core's read of a file asks for its bytes as they are stored.
    let transfer = transferOf ctx fetchdef

    if isText "read" (held "direction" transfer) && isNull (held "receive" transfer) then
        dropHeaders spec.Headers [ "accept-encoding" ]
        spec.Headers["accept-encoding"] <- "identity"

    match spec.Body with
    | null -> ()
    | :? BodyPlan as plan when plan.Spent ->
        raise (
            ctx.MakeError(
                "binary_source_spent",
                "A stream source is read once, and this one has been: build a new one to send it again."
            )
        )
    | :? BodyPlan as plan -> planBody ctx plan fetchdef
    | body ->
        try
            fetchdef["body"] <- requestBody ctx.Point body
        with :? ArgumentException as err ->
            // The error holds a copy of the body, and one that holds itself has
            // no end.
            spec.Body <- bodyForm body
            raise (ctx.MakeError("request_body_encode", err.Message))

    fetchdef
