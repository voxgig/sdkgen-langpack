// ProjectName SDK test: single steps of the pipeline, on a context that no client
// made, and whole calls of a client whose server is the test's own function.

[<AutoOpen>]
module ProjectNameSdk.Test.Steps

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Text
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

let off = mapOf [ "active", false ]

let writes = [ "create"; "update"; "patch" ]

/// A context that no client made, with options written at the generator's paths.
let context (opname: string) (options: (string * obj) list) : Context =
    let ctx = Context(mapOf [ "utility", makeUtility (); "options", atPath (props options) ], null)
    let input = if List.contains opname writes then "data" else "match"
    ctx.Op <- Operation(mapOf [ "name", opname; "entity", "x"; "input", input ])
    ctx.Spec <- Spec(mapOf [ "step", "s" ])
    ctx.Result <- Result null
    ctx

let posting (body: obj) : Spec =
    Spec(
        mapOf
            [ "base", "http://h"
              "path", "a"
              "method", "POST"
              "headers", mapOf [ "content-type", "application/json" ]
              "body", body ]
    )

/// A live client that asks once and keeps no answer: a project may start retry or
/// the cache for every client.
let once (given: (string * obj) list) : ProjectNameSDK =
    let given = props given
    let options = over (mapOf [ "base", "http://h"; "auth", off ]) given
    options["feature"] <- over (mapOf [ "retry", off; "cache", off ]) (shallow (held "feature" given))
    client (pairs options)

/// The option that sends every request of a client here.
let transport (fetch: string -> Props -> obj) : string * obj =
    "system", mapOf [ "fetch", box fetch ]

let answer (status: int) (headers: (string * obj) list) (data: obj) : Props =
    mapOf
        [ "status", status
          "statusText", (if status < 400 then "OK" else "ERR")
          "headers", mapOf headers
          "body", "body"
          "json", box (fun () -> data) ]

let codeOf (err: obj) : string =
    match err with
    | null -> null
    | :? ProjectNameError as err -> err.Code
    | err -> string err

let streamOf (text: string) : Stream = new MemoryStream(Encoding.UTF8.GetBytes text)

/// The whole of a body, whatever carries it.
let contentIn (body: obj) : byte[] =
    match body with
    | :? Stream as stream ->
        use held = new MemoryStream()
        stream.CopyTo held
        held.ToArray()
    | :? string as text -> Encoding.UTF8.GetBytes text
    | :? (byte[]) as data -> data
    | _ -> [||]

/// A body that counts the times it is let go.
type Counted() =
    inherit MemoryStream([| 1uy |])
    member val Released = 0 with get, set

    override this.Dispose(disposing: bool) =
        if disposing then
            this.Released <- this.Released + 1

        base.Dispose disposing

/// A body that gives its text and then ends, fails, or stalls until it is let go. It
/// says when it comes to its end, and hears no signal.
type Source(text: string, ?fails: exn, ?stalls: bool, ?ends: Source -> unit) =
    inherit MemoryStream(Encoding.UTF8.GetBytes text)
    let shut = new ManualResetEventSlim()
    let mutable released = 0
    member _.Released = Volatile.Read &released
    member val Taken = 0 with get, set

    override this.Read(buffer: byte[], offset: int, count: int) : int =
        let n = base.Read(buffer, offset, count)
        this.Taken <- this.Taken + n

        if 0 = n then
            Option.iter (fun ends -> ends this) ends

            if defaultArg stalls false then
                shut.Wait 20000 |> ignore

            Option.iter raise fails

        n

    override _.Dispose(disposing: bool) =
        if disposing then
            Interlocked.Increment &released |> ignore
            shut.Set()

        base.Dispose disposing

/// Runs this on so many threads released together, and gives what it raised.
let crowd (width: int) (body: int -> unit) : exn list =
    use start = new Barrier(width)
    let raised = ConcurrentQueue<exn>()

    let threads =
        [ for n in 1..width ->
              Thread(fun () ->
                  try
                      start.SignalAndWait()
                      body n
                  with err ->
                      raised.Enqueue err) ]

    threads |> List.iter _.Start()
    threads |> List.iter _.Join()
    List.ofSeq raised

/// Waits for what another thread is about to do.
let soon (holds: unit -> bool) : unit =
    check "it did not happen within 5 s" (SpinWait.SpinUntil(holds, 5000))

let verbs =
    [ "load", "GET"; "create", "POST"; "update", "PUT"; "patch", "PATCH"; "remove", "DELETE" ]

let texted (media: string) (text: string) : Props =
    mapOf
        [ "status", 200
          "statusText", "OK"
          "headers", mapOf [ "content-type", media ]
          "body", text
          "json", box (fun () -> readJson text) ]

/// An entity of the test's own, by any name.
type Thing(client: SdkClient, name: string) =
    inherit ProjectNameEntityBase(client, [], name, name)
    do base.Begin()
    override _.Make() : IEntity = Thing(client, name)

/// A client whose every operation takes the test's point and answer. Its hooks are
/// the test's alone, so that no feature of the project takes a part.
type Driven(point: (string * obj) list, given: (string * obj) list, respond: unit -> obj) =
    let sent = List<Props>()
    let hooks = Dictionary<string, Context -> unit>()
    let mutable last: Context = null

    let client =
        once (
            transport (fun _ fetchdef ->
                sent.Add fetchdef
                respond ())
            :: given
        )

    do
        client.GetRootCtx().Utility.FeatureHook <-
            fun ctx name ->
                if "PrePoint" = name then
                    last <- ctx

                    ctx.Out["point"] <-
                        over
                            (mapOf
                                [ "method", box (Map.find ctx.Op.Name (Map.ofList verbs))
                                  "parts", items [ "a" ]
                                  "params", Items()
                                  "args", Props() ])
                            (mapOf point)

                match hooks.TryGetValue name with
                | true, hook -> hook ctx
                | _ -> ()

    member _.Client = client
    /// The fetch definition of each request.
    member _.Sent = sent
    member _.Hooks = hooks

    /// Those that an entity of this SDK has.
    member _.Ops =
        match verbs |> List.map fst |> List.filter (fun op -> (entityWith client op).IsSome) with
        | [] -> skip "no entity of this SDK has such an operation"
        | ops -> ops

    /// The entity that the operation ran on, and its context.
    member _.Run(op: string, ?args: (string * obj) list, ?ctrl: (string * obj) list) : ProjectNameEntityBase * Context =
        let entity = (entityWith client op).Value
        operateWith (defaultArg ctrl []) entity op (defaultArg args []) |> ignore
        entity, last

let isWrite (op: string) : bool = List.contains op writes

let writesOf (sdk: Driven) : string list =
    match List.filter isWrite sdk.Ops with
    | [] -> skip "no entity of this SDK has such an operation"
    | ops -> ops

/// The load step by step under this control, of a client whose server or transport
/// answers it.
let loadedWith (ctrl: (string * obj) list) (client: ProjectNameSDK) (response: Props) : Result =
    let given = mapOf [ "opname", "load"; "ctrl", mapOf ctrl ]
    let ctx = client.GetUtility().MakeContext given (client.GetRootCtx())
    ctx.Point <- mapOf [ "response", response ]
    ctx.Spec <- Spec(mapOf [ "step", "s"; "base", textOf (SdkOption.option ctx "base"); "path", "a" ])
    ctx.Utility.MakeRequest ctx |> ignore

    try
        ctx.Utility.MakeResponse ctx |> ignore
    with err ->
        ctx.Result.Err <- err

    ctx.Result

let loaded: ProjectNameSDK -> Props -> Result = loadedWith []

let kindOf (kind: string) : Props = mapOf [ "kind", kind ]

/// An entity's binary slot, the unnamed one by an empty name, whatever the entity's
/// class and whichever slots its Binary takes.
let handleOf (entity: ProjectNameEntityBase) (slot: string) : IBinaryHandle =
    match entity.GetType().GetMethod "Binary" with
    | null -> failwith $"the {entity.GetName()} entity has no Binary"
    | call ->
        let given: obj[] =
            match call.GetParameters() with
            | [||] -> [||]
            | [| one |] when typeof<string> = one.ParameterType -> [| slot |]
            | _ -> [| (if "" = slot then None else Some slot) |]

        call.Invoke(entity, BindingFlags.DoNotWrapExceptions, null, given, null) :?> IBinaryHandle
