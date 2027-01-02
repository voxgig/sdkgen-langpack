// ProjectName SDK test: features, one by one or a few together, in the pipeline of a
// client whose transport is the test's own function. Each is given the options of its
// source, so that a project may move or retire any.

[<AutoOpen>]
module ProjectNameSdk.Test.Harness

open System
open System.Collections.Generic
open System.Diagnostics
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

type Server = Context -> string -> Props -> obj

/// Skips the test where this SDK was generated without one of these features.
let needs (names: string list) : unit =
    match names |> List.filter (carries >> not) with
    | [] -> ()
    | lacking ->
        let lacking = String.concat ", " lacking
        skip $"feature not present in this SDK: {lacking}"

/// A member of a record by the name that every target has for it: a map's key, or the
/// property of that name.
let memberOf (value: obj) (name: string) : obj option =
    match namesOf value, value with
    | null, null -> None
    | null, _ ->
        match value.GetType().GetProperty(upper (name.Substring(0, 1)) + name.Substring 1) with
        | null -> None
        | property -> Some(property.GetValue value)
    | map, _ ->
        match map.TryGetValue name with
        | true, value -> Some value
        | _ -> None

/// What a client's feature of this name shows by this one.
let shown (client: ProjectNameSDK) (feature: string) (name: string) : obj =
    let own = client.Features |> Seq.find (fun own -> feature = own.GetName())
    memberOf own name |> Option.defaultWith (fun () -> failwith $"{feature} shows no {name}")

/// A clock that only a sleep moves, as the two options of the features that wait.
type Clock() =
    let mutable time = 0L
    member _.Time = time
    member _.Advance(ms: int) : unit = time <- time + int64 ms
    member _.Now: string * obj = "now", box (fun () -> time)
    member this.Sleep: string * obj = "sleep", box (fun (ms: int) -> this.Advance ms)

/// What a feature that lists its records keeps of so many, by its options: the
/// default keeps a thousand.
let maxCases: (int * int * (string * obj) list) list =
    [ 3, 2, [ "max", 2 ]
      3, 0, [ "max", 0 ]
      3, 0, [ "max", -1 ]
      1001, 1000, [] ]

/// A live client with none of this SDK's features, whatever the project starts.
let idleClient (given: (string * obj) list) : ProjectNameSDK =
    let all = asProps (held "feature" config) |> orElse Props
    let idle = mapOf [ for name in all.Keys -> name, off ]

    mapOf given
    |> over (mapOf [ "base", "http://api.test"; "auth", off; "feature", idle ])
    |> pairs
    |> client

/// Adds a feature to a client, as its constructor would.
let install (client: ProjectNameSDK) (name: string) (options: (string * obj) list) : unit =
    let feature = SdkConfig.makeFeature name
    feature.Init(client.GetRootCtx(), over (mapOf [ "active", true ]) (mapOf options))
    client.Features.Add feature

/// A server that always answers so.
let always (status: int) (headers: (string * obj) list) (data: obj) : Server =
    fun _ _ _ -> answer status headers data

let fine: Server = always 200 [] (mapOf [ "ok", true ])

/// A server that answers by the number of the request, from 1.
let numbered (reply: int -> obj) : Server =
    let count = ref 0
    fun _ _ _ -> reply (Interlocked.Increment count)

/// A server that answers after so many milliseconds, unless the request's signal is
/// cancelled first.
let slow (ms: int) : Server =
    fun _ _ fetchdef ->
        let signal = signalOf fetchdef

        if signal.WaitHandle.WaitOne ms then
            raise (OperationCanceledException signal)

        answer 200 [] (mapOf [ "ok", true ])

/// An answer that holds this body, and its json too unless it has none.
let holding (status: int) (body: Counted) : Props =
    let held = answer status [] (mapOf [ "ok", status < 400 ])
    held["body"] <- body
    held

/// A control whose signal is cancelled after so many milliseconds.
let cancelling (ms: int) : (string * obj) list =
    [ "signal", box (new CancellationTokenSource(ms)).Token ]

/// A callback of the options that raises.
let failing: Props -> unit = fun _ -> failwith "down"

/// The control of an operation that moves a file, and what it says of the transfer.
let moving (slot: string) (fields: (string * obj) list) : (string * obj) list =
    [ "transfer", mapOf [ "slot", slot; yield! fields ] ]

/// What one operation came to, and its context.
[<NoEquality; NoComparison>]
type Ran =
    { Value: obj
      Error: exn
      Ctx: Context }

    member this.Ok: bool = isNull this.Error
    member this.Code: string = codeOf this.Error
    member this.Result: Result = this.Ctx.Result
    member this.Body: obj = this.Ctx.Result.Body

/// A client with these features in this order, the first next to the server.
type Harness
    (
        features: (string * (string * obj) list) list,
        server: Server,
        ?given: (string * obj) list,
        ?before: Context -> unit
    ) =
    let before = defaultArg before ignore
    let sent = List<string * Props>()
    let client = idleClient (defaultArg given [])
    let root = client.GetRootCtx()

    // A call runs on its caller's thread, and some tests have many.
    let current = new ThreadLocal<Props>()
    let last = new ThreadLocal<Context>()

    do
        let hooks = root.Utility.FeatureHook

        root.Utility.FeatureHook <-
            fun ctx name ->
                if "PrePoint" = name then
                    last.Value <- ctx
                    ctx.Out["point"] <- current.Value
                    before ctx

                hooks ctx name

        root.Utility.Fetcher <-
            fun ctx url fetchdef ->
                lock sent (fun () -> sent.Add(url, fetchdef))
                server ctx url fetchdef

        needs (List.map fst features)

        for name, options in features do
            install client name options

        root.Utility.FeatureHook root "PostConstruct"

    member _.Client = client
    member _.Root = root

    /// The requests that reached the server, each by its URL and its definition.
    member _.Sent: (string * Props) list = lock sent (fun () -> List.ofSeq sent)
    member this.Urls: string list = List.map fst this.Sent

    /// This header of each request.
    member this.Headers(name: string) : obj list =
        [ for _, fetchdef in this.Sent -> held name (asProps (held "headers" fetchdef)) ]

    /// This header of the last request.
    member this.Header(name: string) : obj = List.last (this.Headers name)

    member _.Feature<'F when 'F :> BaseFeature>() : 'F =
        client.Features |> Seq.pick (fun feature -> match feature with :? 'F as own -> Some own | _ -> None)

    /// One request, apart from any operation.
    member _.Fetch(method: string, ?more: (string * obj) list) : obj =
        root.Utility.Fetcher
            root
            "http://api.test/widget"
            (mapOf [ "method", method; "headers", Props(); yield! defaultArg more [] ])

    /// Runs an operation, at `/<entity>` unless `at` or the point says where.
    member _.Run
        (
            op: string,
            ?entity: string,
            ?at: string,
            ?point: (string * obj) list,
            ?args: (string * obj) list,
            ?ctrl: (string * obj) list
        ) : Ran =
        let entity = defaultArg entity "widget"
        let parts = (defaultArg at entity).Trim('/').Split '/'

        let method =
            List.tryPick (fun (name, method) -> if op = name then Some method else None) verbs
            |> Option.defaultValue "GET"

        current.Value <-
            mapOf (defaultArg point [])
            |> over (
                mapOf
                    [ "method", method
                      "parts", items [ for part in parts -> box part ]
                      "params", Items()
                      "args", Props()
                      "transform", mapOf [ "req", "`reqdata`"; "res", "`body`" ] ]
            )

        let value, err =
            try
                Thing(client, entity).Operate(op, args, ctrl), null
            with err ->
                null, err

        { Value = value
          Error = err
          Ctx = last.Value }

    /// Runs an operation 200 times on threads at once, and gives how many succeeded.
    member this.Crowd(op: string) : int =
        let ran = ref 0

        crowd 8 (fun _ ->
            for _ in 1..25 do
                if (this.Run op).Ok then
                    Interlocked.Increment ran |> ignore)
        |> equal []

        ran.Value

/// A clock that stands still for a timeout that is set on this thread. Its caller looks
/// a second time once it has started the attempt, and counts its wait from there: it
/// goes on only once the attempt has come so far.
let heldClock (reached: unit -> unit) : string * obj =
    let caller = Environment.CurrentManagedThreadId
    let looks = ref 0

    let now () : int64 =
        if caller = Environment.CurrentManagedThreadId then
            looks.Value <- looks.Value + 1

            if 2 = looks.Value then
                reached ()

        0L

    "now", box now

/// An operation whose attempt outlives its deadline. It is held until Land: before it
/// is sent where it is early, and else once it is. As a wrapper does, it writes on its
/// call last.
type Abandoned
    (
        early: bool,
        ms: int,
        features: (string * (string * obj) list) list,
        ?before: Context -> unit,
        ?late: Context -> unit
    ) =
    let sent = new ManualResetEventSlim()
    let released = new ManualResetEventSlim()
    let ended = new ManualResetEventSlim()

    let server: Server =
        fun _ _ _ ->
            sent.Set()
            released.Wait()
            answer 200 [] (mapOf [ "ok", true ])

    let harness = Harness(features, server, [], ?before = before)

    let written (ctx: Context) (headers: obj) : Props list =
        [ ctx.Out; ctx.Ctrl.Explain; asProps headers ]

    let clock = heldClock (if early then ignore else sent.Wait)

    do
        let inner = harness.Root.Utility.Fetcher

        harness.Root.Utility.Fetcher <-
            fun ctx url fetchdef ->
                if early then
                    released.Wait()

                try
                    inner ctx url fetchdef
                finally
                    for map in written ctx (held "headers" fetchdef) do
                        map["x-held"] <- "1"

                    defaultArg late ignore ctx
                    ended.Set()

        install harness.Client "timeout" [ "ms", ms; clock ]

    member _.Harness = harness

    /// Lets go of the attempt, now or as soon as there is one.
    member _.Release() : unit = released.Set()

    member _.Run() : Ran =
        harness.Run("load", ctrl = [ "explain", Props() ])

    /// Lets the attempt finish, and gives how much of what it wrote the call shows.
    member this.Land(ran: Ran) : int =
        this.Release()
        ended.Wait()

        written ran.Ctx ran.Ctx.Spec.Headers
        |> List.filter _.ContainsKey("x-held")
        |> List.length

/// Checks that a call ends at the cancel of its signal, and does not wait on.
let endsAtCancel (call: unit -> Ran) : unit =
    let took = Stopwatch.StartNew()
    equal "request_aborted" (call ()).Code
    check $"it ended after {took.ElapsedMilliseconds} ms" (took.ElapsedMilliseconds < 5000L)
