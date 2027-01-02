// ProjectName SDK feature: validate - what a call sends, and where asked what it
// answers, checked against the types of the model.

namespace ProjectNameSdk.Feature

open System.Collections
open System.Text
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

module private Payloads =

    /// A spec without the marks that let a record hold more than it names.
    let rec closed (node: obj) : obj =
        match node with
        | :? Props as map ->
            mapOf
                [ for kv in map do
                      if "`$OPEN`" <> kv.Key then
                          kv.Key, closed kv.Value ]
        | :? Items as list -> Items(Seq.map closed list)
        | _ -> node

    /// A file's content by its kind, size and type. None for a value that is none.
    let rec described (value: obj) : Props option =
        let sized (size: int64) =
            Some(mapOf [ "binary$", "bytes"; "size", size ])

        match value with
        | null -> None
        | :? BinarySourceBase as source -> Some(source.Describe())
        | :? string as text -> sized (int64 (Encoding.UTF8.GetByteCount text))
        | _ when isBytes value -> sized (bytesOf value).LongLength
        | _ when isRead value -> Some(mapOf [ "binary$", "stream" ])
        | _ -> None

    /// That of each item, for a list.
    let describedIn (value: obj) : obj option =
        match value with
        | :? IList as many when not (isBytes value) ->
            let items =
                many |> Seq.cast<obj> |> Seq.filter (isNull >> not) |> Seq.map described |> List.ofSeq

            if List.forall Option.isSome items then
                Some(Items(items |> Seq.choose id |> Seq.cast<obj>))
            else
                None
        | _ -> described value |> Option.map box

    /// A call through a handle takes its arguments from the entity's match, which may
    /// hold one by the name that it is sent by. One that the spec does not name is the
    /// slot's own, and is left out.
    let addHandleArgs (ctx: Context) (spec: Props) (sent: Props) : unit =
        for kind in [ "query"; "header"; "cookie" ] do
            for arg in declaredArgs ctx.Point kind do
                match argText "name" arg, handleArg ctx ctx.Point kind arg with
                | null, _
                | _, null -> ()
                | name, value ->
                    for name in name :: Option.toList (Option.ofObj (argText "orig" arg)) do
                        sent.Remove name |> ignore

                    if spec.ContainsKey name then
                        sent[name] <- value

        for def in paramDefs ctx.Point do
            match paramValue ctx ctx.Point def.Name with
            | null -> ()
            | value -> sent[def.Name] <- value

    /// What a call sends, by the model's names: its own arguments over what its entity
    /// holds.
    let payload (ctx: Context) (spec: Props) : Props =
        let hasBody = List.contains ctx.Op.Name [ "create"; "update"; "patch" ]

        let held, given =
            if hasBody then ctx.Data, ctx.Reqdata else ctx.Match, ctx.Reqmatch

        let sent = mapOf (pairs held @ pairs given)

        if isThroughHandle ctx then
            addHandleArgs ctx spec sent

        for name in [ "$action"; RawBody ] do
            sent.Remove name |> ignore

        if hasBody then
            canonicalRequest ctx.Point (asProps (callForm ctx.Point sent))
        else
            // An object with a text of its own is that text, but in a query what it holds.
            let query = queryForm sent ctx.Point

            for kind in [ "params"; "header"; "cookie" ] do
                for name in declaredArgs ctx.Point kind |> List.choose (argText "name" >> Option.ofObj) do
                    if sent.ContainsKey name then
                        query[name] <- sentForm sent[name]

            query

    /// A record of an answer as data: one of a list is an entity already.
    let recordOf (record: obj) : obj =
        match record with
        | :? IHeld as holder -> holder.HeldData()
        | :? IEntity as entity -> entity.Data() |> orElse (fun () -> record)
        | _ -> record

open Payloads

type ValidateFeature internal (entityspec: Props) =
    inherit BaseFeature(Name = "validate")

    let mutable specs = entityspec
    let mutable isRequest = true
    let mutable isResponse = false
    let mutable isReport = false
    let mutable sink: (Props -> unit) option = None

    let specOf (ctx: Context) : Props = asProps (held (fst (fcalled ctx)) specs)

    /// What an operation takes. A call that selects an action is held to what the
    /// action's own route takes, where the model says so.
    let operationSpec (ctx: Context) : Props =
        let own = specOf ctx
        let op = snd (fcalled ctx)
        let action = textOf (propAt [ "select"; "$action" ] ctx.Point)

        match asProps (propAt [ "op"; op ] own) with
        | null -> null
        | plain -> mapOf (pairs plain @ pairs (asProps (propAt [ "action"; op; action ] own)))

    /// Every error of one payload or record, after those already known. The sink is
    /// told of them together.
    let check (ctx: Context) (direction: string) (spec: Props) (known: string list) (data: obj) : string list =
        let found = Items()

        try
            StructUtils.validate (data, spec, Injection(Errs = found)) |> ignore
        with err ->
            // A spec that cannot be run is an error like any other.
            found.Add err.Message

        let errs = known @ [ for err in found -> textOf err ]

        match sink with
        | Some tell when not errs.IsEmpty ->
            let entity, op = fcalled ctx

            tell (
                fclean
                    ctx
                    (mapOf
                        [ "entity", entity
                          "op", op
                          "direction", direction
                          "errs", Items(Seq.cast<obj> errs)
                          "data", data ])
            )
        | _ -> ()

        errs

    let failed (ctx: Context) (what: string) (errs: string list) : ProjectNameError =
        let errs = String.concat "; " errs
        ctx.MakeError("validate_failed", $"Invalid {what} for entity \"{fst (fcalled ctx)}\": {errs}")

    new() = ValidateFeature SdkSchema.entityspec

    override _.Init(_, given) =
        isRequest <- foptBool given "request" true
        isResponse <- foptBool given "response" false
        // This text alone: any other still refuses.
        isReport <- "report" = foptStr given "mode" "throw"
        sink <- foptSink "validate" "onInvalid" given

        if foptBool given "strict" false then
            specs <- asProps (closed entityspec)

    override _.PreSpec(ctx) =
        match (if isRequest then operationSpec ctx else null) with
        | null -> ()
        | spec ->
            let sent = payload ctx spec

            // The value of a binary field was lifted out of the data. It is checked as a
            // file's content, and described: its type is no text's.
            let unfit =
                [ for name, value in pairs ctx.Sources do
                      if RawBody <> name then
                          spec[name] <- "`$ANY`"
                          sent[name] <- describedIn value |> Option.toObj

                          if isNull sent[name] then
                              let found = if isNull value then "null" else string (value.GetType())

                              $"Expected field {name} to be file content (a binary source, bytes or a string), "
                              + $"but found {found}." ]

            match check ctx "request" spec unfit sent with
            | [] -> ()
            | _ when isReport -> ()
            // The pipeline raises it in place of the operation's request.
            | errs -> ctx.Out["spec"] <- failed ctx (ctx.Op.Name + " request") errs

    override _.PreDone(ctx) =
        let result = ctx.Result
        let spec = if isResponse then asProps (held "data" (specOf ctx)) else null

        if not (isNull spec || isNull result) then
            let records =
                match result.Resdata with
                | :? Items as list -> List.ofSeq list
                | record -> [ record ]

            let errs =
                records
                |> List.filter (isNull >> not)
                |> List.collect (recordOf >> check ctx "response" spec [])

            if not (errs.IsEmpty || isReport) then
                result.Ok <- false
                result.Err <- failed ctx "response" errs
                // An entity takes what a failed result holds too.
                result.Resdata <- null
