// ProjectNameEntityBase - what every entity does: its record and its match, with
// their hooks, and the pipeline of an operation.

namespace ProjectNameSdk

open System
open System.Collections.Generic
open System.Text.Json.Serialization
open System.Threading
open ProjectNameSdk.Util

/// An entity of this SDK, which its own class adds the operations to. As with the
/// client, its constructor only calls Begin.
[<AbstractClass; AllowNullLiteral; JsonConverter(typeof<EntityJson>)>]
type ProjectNameEntityBase(client: SdkClient, entarg: (string * obj) list, name: string, typename: string) =
    // `active` is the one option of an entity: any other name starts the match, so
    // `client.Moon [ "planet_id", "p01" ]` says whose moon it is.
    let entopts =
        mapOf [ "active", not (List.exists (fun (key, value) -> "active" = key && isFalse value) entarg) ]

    // The client's own, as every context of the client holds it.
    let utility = client.GetRootCtx().Utility

    let matchOf (given: obj) : Props =
        formed given |> matchForm |> copied |> asProps |> orElse Props

    let mutable matching =
        entarg |> List.filter (fun (key, _) -> "active" <> key) |> mapOf |> matchOf

    let mutable data: obj = Props()
    let mutable entctx: Context = null
    let mutable deleted = false

    let cleaned (ctx: Context) (err: exn) : exn =
        match utility.Clean ctx err with
        | :? exn as clean -> clean
        | _ -> err

    /// What a hook raises once the operation has failed. It can quote the request, so
    /// it leaves cleaned, in place of the error on its way out, or stays on the control
    /// where the call does not raise.
    let replaced (ctx: Context) (err: exn) : unit =
        let err = cleaned ctx err
        ctx.Ctrl.Err <- err

        if not (isNull ctx.Ctrl.Explain) then
            ctx.Ctrl.Explain["unexpected"] <- mapOf [ "message", err.Message ]

        if ctx.Ctrl.Throw <> Some false then
            raise err

    /// The way out of an error that no step gave to makeError, such as a hook's.
    /// makeError fires PreUnexpected, which an operation does once.
    let unexpected (ctx: Context) (err: exn) : obj =
        if ctx.UnexpectedFired then
            replaced ctx err
            null
        else
            try
                utility.MakeError ctx err
            with raised when not (same raised ctx.Ctrl.Err) ->
                replaced ctx raised
                null

    /// PreDone, where a refusal, a failed step or a raise left before it.
    let lateDone (ctx: Context) : unit =
        try
            utility.FeatureHook ctx "PreDone"
        with err ->
            replaced ctx err

    /// The steps before PreDone, each after its hook. One that fails leaves through
    /// makeError, and what that hands back stands for the result.
    let failedStep (ctx: Context) : obj option =
        [ "PrePoint", "point", (fun () -> box (utility.MakePoint ctx))
          "PreSpec", "spec", (fun () -> box (utility.MakeSpec ctx))
          "PreRequest", "request", (fun () -> box (utility.MakeRequest ctx))
          "PreResponse", "response", (fun () -> box (utility.MakeResponse ctx))
          "PreResult", "result", (fun () -> box (utility.MakeResult ctx)) ]
        |> List.tryPick (fun (hook, name, step) ->
            utility.FeatureHook ctx hook

            try
                ctx.Out[name] <- step ()
                None
            with err ->
                Some(utility.MakeError ctx err))

    /// Runs an operation, absorbs its result into this entity where it is one of this
    /// entity's own (the match, the record, or both), and gives what `finish` does.
    let run (ctx: Context) (absorb: Result -> unit) (finish: unit -> obj) : obj =
        let mutable predone = false

        try
            try
                match failedStep ctx with
                | Some handed -> handed
                | None ->
                    predone <- true
                    utility.FeatureHook ctx "PreDone"

                    if not (isNull ctx.Result) then
                        absorb ctx.Result

                    finish ()
            with err when not (same err ctx.Ctrl.Err) ->
                unexpected ctx err
        finally
            if not predone then
                lateDone ctx

    let contextOf (opname: string) (ctrl: Props) (given: (string * obj) list) : Context =
        let ctxmap =
            mapOf [ "opname", opname; "ctrl", ctrl; "match", matching; "data", data ]

        for name, value in given do
            ctxmap[name] <- value

        utility.MakeContext ctxmap entctx

    let absorbMatch (result: Result) : unit =
        if not (isNull result.Resmatch) then
            matching <- result.Resmatch

    let absorbData (result: Result) : unit =
        if not (isNull result.Resdata) then
            data <- asProps result.Resdata |> orElse Props

    let takeMatch (given: obj) : unit =
        if not (isNull given) then
            matching <- matchOf given
            utility.FeatureHook entctx "SetMatch"

        utility.FeatureHook entctx "GetMatch"

    let takeData (given: obj) : unit =
        if not (isNull given) then
            // A record never holds bytes or a source: they move with an operation.
            sourceIn given
            |> Option.iter (fun at ->
                raise (
                    entctx.MakeError(
                        "binary_source_refused",
                        $"A binary source was passed to Data() in \"{at}\": a record never holds one. "
                        + "Send it with the operation that declares the field, or with entity.Binary(slot).Put()."
                    )
                ))

            data <-
                try
                    formed given |> keptCopy
                with :? ArgumentException as err ->
                    raise (entctx.MakeError("request_body_encode", $"Data(): {err.Message}"))

            utility.FeatureHook entctx "SetData"

        utility.FeatureHook entctx "GetData"

    member internal this.Begin() : unit =
        entctx <- utility.MakeContext (mapOf [ "entity", this; "entopts", entopts ]) (client.GetRootCtx())
        utility.FeatureHook entctx "PostConstructEntity"

    member internal _.Client = client
    member internal _.Ctx = entctx
    member internal _.Options = pairs entopts

    /// The name of the entity in the API's model.
    member _.GetName() : string = name

    /// The record: a copy of it, and where one is given, that one from now on. A
    /// record that is no map stands under `$body`.
    member _.Data(?newdata: (string * obj) list) : Props =
        newdata |> Option.map (mapOf >> box) |> Option.toObj |> takeData

        match copied data with
        | :? Props as map -> map
        | other -> mapOf [ RawBody, other ]

    /// The match, which an operation fills in what it is not given from: a copy of
    /// it, and where one is given, that one from now on.
    member _.Match(?newmatch: (string * obj) list) : Props =
        newmatch |> Option.map (mapOf >> box) |> Option.toObj |> takeMatch
        asProps (copied matching)

    /// Whether a remove took this record. The entity keeps what it held, which a
    /// caller can still read, but it is no longer a live record.
    member _.Deleted() : bool = deleted

    member _.MarkDeleted() : unit = deleted <- true

    /// Runs one of the six operations. What it gives is a list's entities, or what
    /// makeError hands back where the call does not raise, else this entity.
    member internal this.Operate(opname: string, given: Props, ctrl: Props) : obj =
        let sends =
            match opname with
            | "create"
            | "update"
            | "patch" -> "reqdata"
            | _ -> "reqmatch"

        let ctx = contextOf opname ctrl [ sends, given ]

        let absorb (result: Result) : unit =
            if "create" <> opname then
                absorbMatch result

            if "list" <> opname then
                absorbData result

        let handed = run ctx absorb (fun () -> utility.Done ctx)

        if "list" <> opname && not (isNull ctx.Result) && ctx.Result.Ok then
            if "remove" = opname then
                deleted <- true

            this
        else
            handed

    member internal this.Operate
        (opname: string, given: (string * obj) list option, ctrl: (string * obj) list option)
        : obj =
        this.Operate(opname, mapOf (defaultArg given []), mapOf (defaultArg ctrl []))

    /// Runs an operation as its items are asked for: those that the streaming
    /// feature yields as they arrive, where it is active, else those of the whole
    /// result. `args` takes the operation's own `reqmatch` or `reqdata`, and
    /// `callopts` a `ctrl`, and a `signal`, a CancellationToken that cancels the
    /// request, and ends the items without an error whenever it is cancelled.
    member _.Stream(action: string, ?args: (string * obj) list, ?callopts: (string * obj) list) : obj seq =
        let callopts = mapOf (defaultArg callopts [])

        seq {
            // A copy: the caller's own gains no key, and explain stays its own map.
            let ctrl = held "ctrl" callopts |> namesOf |> shallow
            ctrl["stream"] <- callopts

            match held "signal" callopts with
            | null -> ()
            | signal -> ctrl["signal"] <- signal

            let ctx = contextOf action ctrl (defaultArg args [])

            // What a feature streams stands for the result, a failed one too.
            let finish () : obj =
                match (if isNull ctx.Result then None else ctx.Result.Stream) with
                | Some stream ->
                    cleanExplain ctx
                    stream
                | None -> utility.Done ctx

            // The caller iterates once the operation is over, so a source that fails
            // leaves here, as an error of the operation does.
            let guarded (step: unit -> 'T option) : 'T option =
                try
                    try
                        step ()
                    with err when not (same err ctx.Ctrl.Err) ->
                        unexpected ctx err |> ignore
                        None
                with _ when ctx.Ctrl.Cancelled ->
                    None

            let source: IEnumerator<obj> option =
                guarded (fun () ->
                    let items: obj seq =
                        match run ctx absorbMatch finish with
                        | :? (unit -> obj seq) as stream -> stream ()
                        | :? Items as items -> items
                        | null -> []
                        | item -> [ item ]

                    Some(items.GetEnumerator()))

            try
                let mutable going = source.IsSome

                while going do
                    let source = source.Value

                    match guarded (fun () -> if source.MoveNext() then Some source.Current else None) with
                    | Some item when not ctx.Ctrl.Cancelled -> yield item
                    | _ -> going <- false
            finally
                guarded (fun () -> source |> Option.map _.Dispose()) |> ignore
        }

    override _.ToString() = typename + " " + Voxgig.Struct.StructUtils.jsonify (data, 0)

    abstract Make: unit -> IEntity

    interface IEntity with
        member this.GetName() = name
        member this.Make() = this.Make()

        member _.Data(?newdata) =
            takeData (Option.toObj newdata)
            copied data

        member _.Match(?newmatch) =
            takeMatch (Option.toObj newmatch)
            copied matching

        member this.MarkDeleted() = this.MarkDeleted()
        member this.Deleted() = deleted

    interface IHeld with
        member _.TypeName = typename
        member _.HeldData() = data
        member _.Absorb given = takeData given
