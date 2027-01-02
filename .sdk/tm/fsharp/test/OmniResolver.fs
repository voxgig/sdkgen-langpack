// ProjectName SDK test: the shared corpus, run through the vendored omni runner.
//
// A case's context stays a map, which the runner can compare. The subject reads it
// as a Context, and what the SDK did to that is written back.

[<AutoOpen>]
module ProjectNameSdk.Test.OmniResolver

open System.IO
open System.Runtime.CompilerServices
open Voxgig.Omni
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

/// A named entity that holds a record, for a case that names one.
type HeldEntity(name: string, record: obj) =
    interface IEntity with
        member _.GetName() = name
        member _.Make() = HeldEntity(name, null)
        member _.Data _ = null
        member _.Match _ = null
        member _.MarkDeleted() = ()
        member _.Deleted() = false

    interface IHeld with
        member _.TypeName = name
        member _.HeldData() = record
        member _.Absorb _ = ()

// The client behind each provider that a spec's DEF.client entry made.
let private defined = ConditionalWeakTable<Provider, ProjectNameSDK>()

let rec private provider () : Provider =
    { Provider.Empty with
        Client =
            Some(fun options ->
                let made = provider ()
                defined.Add(made, ProjectNameSDK.TestSDK([], pairs (atPath (asProps options))))
                made)
        Inject = Some(fun options store -> StructUtils.inject (options, store) |> ignore)
        Errify =
            Some(fun err ->
                match err with
                | :? ProjectNameError as err when "" <> err.Code ->
                    mapOf [ "name", "ProjectNameError"; "message", err.Message; "code", err.Code ]
                | _ -> Voxgig.Omni.Runner.errify err) }

/// The groups of one section of a spec: a path, or a spec already read.
let corpus (spec: obj) (section: string) : Voxgig.Omni.Runner.RunPack =
    let spec =
        match spec with
        | :? string as path -> readJson (File.ReadAllText path)
        | _ -> spec

    (Voxgig.Omni.Runner.makeRunner spec (provider ())).Run section

/// The struct port's mark of an absent value as omni's, wherever it sits.
let rec private marked (value: obj) : obj =
    match value with
    | _ when same value StructUtils.NONE -> Absent.Mark
    | :? Props as map -> mapOf [ for kv in map -> kv.Key, marked kv.Value ]
    | :? Items as list -> Items(list |> Seq.map marked)
    | _ -> value

/// A subject that gives and takes the struct port's mark.
let subject (call: obj list -> obj) : Subject =
    fun args ->
        args
        |> List.ofArray
        |> List.map (fun arg -> if Util.isabsent arg then box StructUtils.NONE else arg)
        |> call
        |> marked

/// The context that a case's map stands for: of this client, or of one that the
/// case names.
let contextOf (client: ProjectNameSDK) (given: Props) : Context =
    let client =
        match held "client" given with
        | :? Provider as named ->
            match defined.TryGetValue named with
            | true, own -> own
            | _ -> client
        | _ -> client

    let map = shallow given

    match held "entity" given with
    | :? Props as entity -> map["entity"] <- HeldEntity(textOf (held "name" entity), held "data" entity)
    | _ -> ()

    let ctx = Context(map, null)
    ctx.Client <- client
    ctx.Utility <- client.GetUtility()

    if isNull ctx.Options then
        ctx.Options <- client.Options()

    match held "spec" given with
    | :? Props as spec -> ctx.Spec <- Spec spec
    | _ -> ()

    match held "result" given with
    | :? Props as result ->
        ctx.Result <- Result result

        match propAt [ "err"; "message" ] result with
        | :? string as text -> ctx.Result.Err <- ProjectNameError("", text, null)
        | _ -> ()
    | _ -> ()

    match held "response" given with
    | :? Props as answer ->
        ctx.Response <- Response answer

        match held "body" answer with
        | null -> ()
        | body -> ctx.Response.JsonFunc <- Some(fun () -> body)

        match held "headers" answer with
        | :? Props as headers -> ctx.Response.Headers <- mapOf [ for kv in headers -> lower kv.Key, kv.Value ]
        | _ -> ()
    | _ -> ()

    // A context starts with no step output: a case may set some, such as the auth
    // step's mark.
    match held "out" given with
    | :? Props as out ->
        for kv in out do
            ctx.Out[kv.Key] <- kv.Value
    | _ -> ()

    ctx

let private filledOf (pairs: (string * obj) list) : Props =
    pairs
    |> List.filter (fun (_, value) -> not (isNull value) && not (isText "" value))
    |> mapOf

let specForm (spec: Spec) : Props =
    over
        (mapOf
            [ "base", spec.Base
              "prefix", spec.Prefix
              "suffix", spec.Suffix
              "path", spec.Path
              "method", spec.Method
              "params", spec.Params
              "query", spec.Query
              "headers", spec.Headers
              "step", spec.Step
              "alias", spec.Alias ])
        (filledOf [ "body", spec.Body; "url", spec.Url ])

let resultForm (result: Result) : Props =
    over
        (mapOf
            [ "ok", result.Ok
              "status", result.Status
              "statusText", result.StatusText
              "headers", result.Headers ])
        (filledOf
            [ "body", result.Body
              "err", (if isNull result.Err then null else mapOf [ "message", result.Err.Message ])
              "resdata", result.Resdata
              "resmatch", result.Resmatch ])

/// Writes what can be seen of a context into the map that a case's `match` reads.
let writeBack (ctx: Context) (given: Props) : unit =
    if not (isNull ctx.Spec) then
        given["spec"] <- specForm ctx.Spec

    if not (isNull ctx.Result) then
        given["result"] <- resultForm ctx.Result

    if not (isNull ctx.Response) then
        given["response"] <- "exists"
