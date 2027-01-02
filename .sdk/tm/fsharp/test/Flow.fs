// ProjectName SDK test: what the generated tests of every entity share. Each gives the
// facts of its entity and its own typed calls.

[<AutoOpen>]
module ProjectNameSdk.Test.Flow

open System
open System.Collections
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

/// An entity of a client, by its accessor.
type Accessor = ProjectNameSDK -> ProjectNameEntityBase

/// What the tests of an entity know of it: the file of its fixture, the variable of
/// the environment that gives a live run its ids, the field of a record's identity,
/// and the ids that its flows name.
type EntityFacts =
    { Name: string
      File: string
      Entid: string
      Field: string
      Ids: string list }

/// What a flow runs on: its client, the fixture, and the ids that its calls name, the
/// fixture's own or those that the environment gives a live run.
type Setup =
    { Client: ProjectNameSDK
      Data: Props
      Ids: Props
      Now: int64 }

let private on = mapOf [ "active", true ]

/// A caller that holds every permission and whose new record may leave its id out, where
/// the project starts rbac or validate.
let private allowed =
    mapOf [ "feature", mapOf [ "rbac", mapOf [ "permissions", listOf [ "*" ] ]; "validate", off ] ]

/// A client in test mode with these options, written at the generator's paths.
let private offline (given: Props) : ProjectNameSDK =
    ProjectNameSDK.TestSDK(sdkopts = pairs (atPath given))

/// The client of a live run: what the control file adds, beneath the credential and the
/// server's variables that the environment gives.
let liveClient (given: Props) : ProjectNameSDK =
    let env =
        envOverride
            [ for name in LiveFacts.credential do
                  name, ""
              for _, name, value in LiveFacts.server do
                  name, value ]

    let options =
        over (liveOptions ()) (credential [ for name in LiveFacts.credential -> held name env ])

    if not LiveFacts.server.IsEmpty then
        mapOf [ for variable, name, _ in LiveFacts.server -> variable, held name env ]
        |> place options (settingPath "server.variable")

    client (pairs (over options given))

/// The ids that the environment gives a live run, and those given here where it gives
/// none.
let private idsOf (variable: string) (own: Props) : Props =
    match held variable (envOverride [ variable, own ]) with
    | :? Props as ids -> ids
    | null -> Props()
    | _ -> failwith $"{variable} is no JSON object"

let private fixtureOf (facts: EntityFacts) : Props =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "..", "SDKREL", ".sdk", "test", "entity")
    let data = asProps (readJson (File.ReadAllText(Path.Combine(folder, facts.Name, facts.File))))

    // The fixture keeps each record's key in `id`, and an entity may hold its identity
    // in another field.
    for _, record in pairs (asProps (propAt [ "existing"; facts.Name ] data)) do
        match record with
        | :? Props as record when not (isNull (held "id" record)) -> record[facts.Field] <- record["id"]
        | _ -> ()

    data

/// A client in test mode that holds the records of this fixture.
let private mockOf (fixture: Props) (given: Props) : ProjectNameSDK =
    ProjectNameSDK.TestSDK([ "entity", held "existing" fixture ], pairs (atPath given))

let entitySetup (facts: EntityFacts) : Setup =
    let data = fixtureOf facts

    { Client = if isLive () then liveClient allowed else mockOf data allowed
      Data = data
      Ids =
        idsOf
            facts.Entid
            (if isLive () then
                 null
             else
                 mapOf [ for id in facts.Ids -> id, upper id ])
      Now = DateTimeOffset.UtcNow.ToUnixTimeMilliseconds() }

let private leaveOut (facts: EntityFacts) (ops: string list) : unit =
    for op in ops do
        skipControlled "entityOp" $"{facts.Name}.{op}"

/// A flow of the entity, which the control file leaves out where it lists one of its
/// operations.
let flowTest (name: string) (facts: EntityFacts) (ops: string list) (flow: Setup -> unit) : Test =
    test name (fun () ->
        leaveOut facts ops
        let setup = entitySetup facts
        liveObserved (fun () -> flow setup))

/// Names the steps that a live run leaves out.
let excluded (lines: string list) : unit =
    for line in lines do
        printfn "%s" line

/// Gives a live run the model's example of each id that the environment does not give.
let exampleIds (ids: Props) (examples: (string * obj) list) : unit =
    for name, value in examples do
        if isLive () && isNull (held name ids) then
            ids[name] <- value

/// A flow that no live run can make, as the model has it.
let liveBlocked (reason: string) : unit =
    if isLive () then
        liveMiss ("Live entity test blocked: " + reason)

let private firstIn (part: string) (facts: EntityFacts) (fixture: Props) : Props =
    match pairs (asProps (propAt [ part; facts.Name ] fixture)) with
    | (_, record) :: _ -> asProps record
    | [] -> failwith $"the fixture holds no {part} {facts.Name} record"

/// The fixture's first record.
let fixtureRecord (facts: EntityFacts) (setup: Setup) : Props = firstIn "existing" facts setup.Data

/// The record that a flow without a create reads: the fixture's first, and in a live
/// run the first that the API lists. One with no identity takes this one.
let firstRecord (facts: EntityFacts) (setup: Setup) (identity: obj) (list: unit -> #IEntity list) : Props =
    if isLive () then
        livePace ()
        liveExisting facts.Name facts.Field identity list
    else
        fixtureRecord facts setup

/// The same where a live run knows no more of the record than its identity.
let namedRecord (facts: EntityFacts) (setup: Setup) (identity: obj) : Props =
    if isLive () then
        mapOf [ "id", identity; facts.Field, identity ]
    else
        fixtureRecord facts setup

/// The data of a new record: the fixture's, with what the flow's step binds over it.
let newRecord (facts: EntityFacts) (setup: Setup) (ref: string) (bound: (string * obj) list) : (string * obj) list =
    let data = shallow (propAt [ "new"; facts.Name; ref ] setup.Data)

    for name, value in bound do
        data[name] <- value

    pairs data

/// The first of these that is there.
let firstOf (values: obj list) : obj =
    values |> List.tryFind (isNull >> not) |> Option.toObj

/// What a record holds in this field, where a route can take it.
let routed (field: string) (record: Props) : obj =
    match held field record with
    | :? Props
    | :? Items -> null
    | value -> value

/// The same of a record of the fixture, which a live run does not hold.
let seededIn (field: string) (record: Props) : obj =
    if isLive () then null else routed field record

let recordsOf (list: #IEntity list) : Props list =
    list |> List.map (fun entity -> asProps (entity.Data()))

/// Whether one of these records has this identity.
let holdsId (field: string) (identity: obj) (records: Props list) : bool =
    records |> List.exists (fun record -> sameId identity (held field record))

/// The load of a record that is no longer there.
let notFound (load: unit -> 'T) : unit =
    match raised load with
    | :? ProjectNameError as err when err.NotFound -> ()
    | err -> failwith $"expected the record not to be found, got {err}"

/// Counts the ways out of an operation, which it may refuse at a stage.
type private Watch(refuse: string -> Context -> unit) as this =
    inherit BaseFeature()

    do
        this.Version <- "0.0.1"
        this.Name <- "watch"
        this.Active <- true

    member val Done = 0 with get, set
    member val Unexpected = 0 with get, set
    override _.PrePoint ctx = refuse "PrePoint" ctx
    override _.PreSpec ctx = refuse "PreSpec" ctx
    override this.PreDone _ = this.Done <- this.Done + 1
    override this.PreUnexpected _ = this.Unexpected <- this.Unexpected + 1

let private watched (watch: Watch) : ProjectNameSDK =
    extendedClient (mapOf [ "feature", mapOf [ "test", on ] ]) [ watch ]

/// The tests of every entity: PreDone is called once on every way out of an operation,
/// and PreUnexpected once where it failed.
let entityTests (ops: string list) (entity: Accessor) : Test list =
    [ test "instance" (fun () ->
          let made = entity (ProjectNameSDK.TestSDK())
          equal 0 (made.Data().Count)
          check "another of the same class" (made.Make().GetType() = made.GetType()))

      for op in List.truncate 1 ops do
          test "hooks" (fun () ->
              for stage in [ "PrePoint"; "PreSpec"; "" ] do
                  let watch =
                      Watch(fun at ctx ->
                          if stage = at then
                              raise (ctx.MakeError("watch_refused", "refused")))

                  let failed =
                      try
                          operate (entity (watched watch)) op [] |> ignore
                          None
                      with err ->
                          Some err

                  equal 1 watch.Done
                  equal (Option.count failed) watch.Unexpected

                  if "PrePoint" = stage then
                      equal "watch_refused" (failed |> Option.map codeOf |> Option.toObj)) ]

/// The tests of an entity whose list needs no argument. An operation that fails raises
/// out of a stream as out of its own call, and the caller's control stays its own.
let listTests (facts: EntityFacts) (entity: Accessor) : Test list =
    let stream (client: ProjectNameSDK) (callopts: (string * obj) list) : obj list =
        (entity client).Stream("list", callopts = callopts) |> List.ofSeq

    [ test "stream-error" (fun () ->
          let cut () = ProjectNameSDK.TestSDK [ "net", mapOf [ "offline", true ] ]
          contains "offline" (raised (fun () -> stream (cut ()) [])).Message
          equal [] (stream (cut ()) [ "ctrl", mapOf [ "throw", false ] ])

          if carries "rbac" then
              let rules = mapOf [ facts.Name + ".list", "nobody" ]
              let denied = offline (mapOf [ "feature", mapOf [ "rbac", mapOf [ "active", true; "rules", rules ] ] ])
              refused "rbac_denied" (fun () -> stream denied []) |> ignore)

      test "stream-ctrl" (fun () ->
          let explain = Props()
          let ctrl = mapOf [ "explain", explain ]
          stream (ProjectNameSDK.TestSDK()) [ "ctrl", ctrl ] |> ignore
          equal [ "explain" ] (List.ofSeq ctrl.Keys)
          check "the caller's own record of the call is filled" (same explain ctrl["explain"] && 0 < explain.Count))

      test "unexpected" (fun () ->
          let watch =
              Watch(fun at _ ->
                  if "PreSpec" = at then
                      failwith "a hook failed")

          let client = watched watch
          let list ctrl = operateWith ctrl (entity client) "list" []
          contains "a hook failed" (raised (fun () -> list [])).Message
          equal 1 watch.Unexpected
          list [ "throw", false ] |> ignore
          equal 2 watch.Unexpected) ]

/// A patch of a new record changes the field that it gives, and no other record. Each
/// operation takes these parameters of its route from the record.
let patchTest (facts: EntityFacts) (create: string list) (patch: string list) (field: string) (entity: Accessor) =
    test "patch" (fun () ->
        let fixture = fixtureOf facts
        let client = mockOf fixture allowed
        let parents (names: string list) (record: Props) = mapOf [ for name in names -> name, held name record ]
        let made = over (firstIn "new" facts fixture) (parents create (firstIn "existing" facts fixture))

        let made =
            (operate (entity client) "create" (pairs made) :?> ProjectNameEntityBase).Data()

        let id = held facts.Field made
        let change = over (parents patch made) (mapOf [ "id", id; field, "PatchedMark" ])
        let patched = operate (entity client) "patch" (pairs change) :?> ProjectNameEntityBase
        equal "PatchedMark" (held field (patched.Data()))
        equal id (held facts.Field (patched.Data()))
        equal id (held "id" (patched.Match())))

/// A stream gives the records that the list gives, with the streaming feature and
/// without it.
let streamTest (facts: EntityFacts) (entity: Accessor) : Test =
    test "stream" (fun () ->
        let recordOf (item: obj) =
            match item with
            | :? IEntity as held -> held.Data()
            | item -> item

        for given in
            [ allowed
              if carries "streaming" then
                  over allowed (mapOf [ "feature", mapOf [ "streaming", on ] ]) ] do
            let client = mockOf (fixtureOf facts) given

            let listed =
                operate (entity client) "list" [] :?> IEnumerable |> Seq.cast<obj> |> List.ofSeq

            check "the fixture's records are listed" (not listed.IsEmpty)
            let streamed = (entity client).Stream "list" |> List.ofSeq
            equal (List.map recordOf listed) (List.map recordOf streamed))

/// A call whose argument is of another type than the model declares is refused before
/// it is sent.
let validateTest (call: ProjectNameSDK -> 'T) : Test =
    test "validate" (fun () ->
        if not (carries "validate") then
            skip "feature not present in this SDK: validate"

        let client = offline (mapOf [ "feature", mapOf [ "validate", on ] ])
        refused "validate_failed" (fun () -> call client) |> ignore)

/// A create takes its route's parameters from its data, from the entity, and from the
/// client's own, but from the data alone where the rest of the call names a parameter
/// of another route: a rival.
let createRouteTest
    (facts: EntityFacts)
    (given: (string * obj) list)
    (rest: (string * obj) list)
    (rivals: string list)
    (create: ProjectNameSDK -> (string * obj) list -> (string * obj) list -> (string * obj) list -> unit)
    : Test =
    test "create-route" (fun () ->
        // A parameter may have a secret's name, so nothing is masked.
        let made (options: (string * obj) list) = offline (mapOf (("clean", box off) :: options))

        if not rivals.IsEmpty then
            let names = String.concat " and " rivals

            printfn
                "%s"
                ($"create-route: {facts.Name}.create takes its route parameters from the data alone, "
                 + $"as another route takes {names}")

        for client, own, data in
            [ made [], [], given @ rest
              if rivals.IsEmpty then
                  made [], given, rest
                  made [ "params", mapOf given ], [], rest ] do
            let explain = Props()
            create client own data [ "explain", explain ]
            let url = textOf (propAt [ "fetchdef"; "url" ] explain)

            for _, value in given do
                contains (textOf value) url)

/// A direct call of that route, whose path names each parameter as the API does, takes
/// them from the client's own by the model's names.
let directRouteTest (path: string) (given: (string * obj) list) : Test =
    test "direct-route" (fun () ->
        let client = offline (mapOf [ "params", mapOf given ])
        let url = textOf (held "url" (client.Prepare [ "path", path; "method", "GET" ]))

        for _, value in given do
            contains (textOf value) url)

/// What the steps of a file flow share: the record that it created, and what it moved.
type FileRun(name: string, facts: EntityFacts, setup: Setup) =
    let mutable record = Props()
    let own = List<obj>()
    let mutable moved = 0
    let mutable left = 0

    /// The identity of the record that the flow created.
    member _.Id = held facts.Field record

    /// A new entity that holds the flow's record, with this over it: a read of text
    /// takes the place of what an entity holds.
    member _.At(entity: #ProjectNameEntityBase, matching: (string * obj) list) =
        entity.Data(pairs (over record (mapOf matching))) |> ignore
        entity.Match matching |> ignore
        entity

    member _.Created(entity: ProjectNameEntityBase) : unit =
        record <- entity.Data()
        check "the created record has its identity" (not (isNull (held facts.Field record)))
        own.Add(held "id" record)

    member _.Moved() : unit = moved <- moved + 1

    /// The mock keeps no text body, so a step that moves one is a live run's alone.
    member _.Live(step: unit -> unit) : unit =
        if isLive () then
            step ()
            moved <- moved + 1
        else
            left <- left + 1

    /// Gives the mock what a read finds that the flow did not write: under the record
    /// that it names, or where it names none under each that there is.
    member _.Seed(slot: string, matching: (string * obj) list) : unit =
        let ids =
            match held "id" (mapOf matching) with
            | null ->
                [ for id, _ in pairs (asProps (propAt [ "existing"; facts.Name ] setup.Data)) do
                      box id
                  yield! own ]
            | id -> [ id ]

        let content = mapOf [ (if "" = slot then RawBody else slot), fileBytes 64 0 ]

        if not (isLive ()) then
            for feature in setup.Client.Features do
                match feature with
                | :? TestFeature as mock ->
                    mock.SeedSlots(mapOf [ facts.Name, mapOf [ for id in ids -> textOf id, content ] ])
                | _ -> ()

    /// Compares what a read gave with what the flow wrote, and with the model's own
    /// digest of it.
    member _.Same(want: byte[], digest: string, got: byte[]) : unit =
        check $"expected the {want.Length} bytes that were written, got {got.Length}" (want = got)
        equal digest (lower (Convert.ToHexString(SHA256.HashData got)))

    member this.SameText(want: string, digest: string, got: obj) : unit =
        equal want got
        this.Same(Encoding.Latin1.GetBytes want, digest, Encoding.Latin1.GetBytes(textOf got))

    /// Prints what the flow moved, after each write that the model leaves out of it.
    member _.Report(writes: string list) : unit =
        for text in writes do
            printfn $"file: {name} {text}"

        printfn $"file: {name} moved {moved} transfer(s), {left} left to a live run"

/// The entity's file flow: each step moves content by the model's rule.
let fileTest (name: string) (facts: EntityFacts) (ops: string list) (writes: bool) (flow: Setup -> FileRun -> unit) =
    test "file" (fun () ->
        leaveOut facts ops

        if writes && isGetOnly () then
            skip $"GET-only live run: the {name} flow writes"

        let setup = entitySetup facts
        flow setup (FileRun(name, facts, setup)))

/// What the direct tests of an entity know of it: the variable that gives a live run its
/// ids, and the model's example for an id that it does not give.
type DirectFacts =
    { Name: string
      Entid: string
      Examples: (string * obj) list }

/// A GET route as a direct call writes it: its path, each parameter with the id that
/// fills it, and the query that a live run sends.
type DirectRoute =
    { Path: string
      Params: (string * string) list
      Query: (string * obj) list }

/// Where a live load takes its path parameters from.
type LoadSource =
    /// The ids.
    | Ids
    /// The model's own examples.
    | Examples of (string * obj) list
    /// One from this field of the first record that the route lists, and the others from
    /// the ids.
    | Listed of route: DirectRoute * parameter: string * field: string

/// An id that only a write gives: a run that may send none leaves the test out.
type WriteOnly = { Id: string; Line: string; Reason: string }

let private direct01 = mapOf [ "id", "direct01" ]

let private keys (route: DirectRoute) = List.map snd route.Params

/// The values that a request of the test carries in place of ids.
let private placed (count: int) : string list = [ for i in 1..count -> $"direct0{i}" ]

/// The ids of a live direct call, which is left out or blocked without those that it
/// needs.
let private directIds (facts: DirectFacts) (writeOnly: WriteOnly list) (needed: string list) : Props =
    let ids = over (mapOf facts.Examples) (idsOf facts.Entid null)

    for only in writeOnly do
        if isGetOnly () && isNull (held only.Id ids) then
            excluded [ only.Line ]
            skip only.Reason

    needIds facts.Entid ids needed
    ids

let private ask (client: ProjectNameSDK) (route: DirectRoute) (values: (string * obj) list) : Props =
    livePace ()

    client.Direct
        [ "path", route.Path
          "method", "GET"
          "params", mapOf values
          "query", mapOf (if isLive () then route.Query else []) ]

/// A live answer's data, by this reading of it.
let private answered (what: string) (missing: string) (read: obj -> 'T option) (answer: Props) : 'T =
    if not (liveOk answer) then
        liveMiss $"Live {what} failed: {describeLive answer}"

    match read (held "data" answer) with
    | Some data -> data
    | None -> liveMiss $"Live {what} returned {missing}: {describeLive answer}"

/// A call of a client whose server is this test: what it answered, and the one request
/// that reached it.
let private scripted (data: obj) (call: ProjectNameSDK -> Props) : Props * string * Props =
    let sent = List<string * Props>()
    let text = jsonText data

    let client =
        client
            [ "auth", off
              "base", "http://localhost:8080"
              transport (fun url fetchdef ->
                  sent.Add(url, fetchdef)

                  mapOf
                      [ "status", 200
                        "statusText", "OK"
                        "headers", Props()
                        "body", text
                        "json", box (fun () -> readJson text) ]) ]

    let answer = call client
    check $"""expected the call to answer, got {show (held "err" answer)}""" (isTrue (held "ok" answer))
    equal 200 (held "status" answer)
    equal text (held "text" answer)
    equal 1 sent.Count
    let url, fetchdef = sent[0]
    answer, url, fetchdef

/// Calls a route offline, and compares the answer and the request.
let private asked (data: obj) (route: DirectRoute) : unit =
    let values = placed route.Params.Length
    let given = [ for (name, _), value in List.zip route.Params values -> name, box value ]
    let answer, url, fetchdef = scripted data (fun client -> ask client route given)
    equal data (held "data" answer)
    equal "GET" (held "method" fetchdef)

    for value in values do
        contains value url

let directList (facts: DirectFacts) (writeOnly: WriteOnly list) (route: DirectRoute) : Test =
    let name = "direct-list-" + facts.Name

    test name (fun () ->
        skipControlled "direct" name

        if isLive () then
            let ids = directIds facts writeOnly (keys route)

            ask (liveClient (Props())) route [ for name, key in route.Params -> name, held key ids ]
            |> answered "list" "no list" liveList
            |> ignore
        else
            asked (listOf [ direct01; mapOf [ "id", "direct02" ] ]) route)

let directLoad (facts: DirectFacts) (writeOnly: WriteOnly list) (route: DirectRoute) (source: LoadSource) : Test =
    let name = "direct-load-" + facts.Name

    let fromIds (ids: Props) (without: string) =
        [ for name, key in route.Params do
              if without <> name then
                  name, held key ids ]

    let live () =
        let client = liveClient (Props())

        let values =
            match source with
            | Ids -> fromIds (directIds facts writeOnly (keys route)) null
            | Examples values -> values
            | Listed(list, parameter, field) ->
                let others = route.Params |> List.filter (fun (name, _) -> parameter <> name)
                let needed = List.distinct (keys list @ List.map snd others)
                let ids = directIds facts writeOnly needed

                let records =
                    ask client list [ for name, key in list.Params -> name, held key ids ]
                    |> answered "list discovery" "no list" liveList

                if 0 = records.Count then
                    skip $"The account has no {facts.Name} record to load"

                match held field (shallow records[0]) with
                | null -> liveMiss "Live load blocked: discovery returned no usable identity"
                | identity -> (parameter, identity) :: fromIds ids parameter

        ask client route values |> answered "load" "no data" Option.ofObj |> ignore

    test name (fun () ->
        skipControlled "direct" name

        if isLive () then live () else asked direct01 route)

/// A GraphQL operation as a direct call writes it: its document, each variable with the
/// id that fills it, and those that the document cannot run without. A GET-only run sends
/// no POST.
let directGraphql
    (op: string)
    (facts: DirectFacts)
    (getOnly: string)
    (document: string)
    (variables: (string * string) list)
    (needed: string list)
    : Test =
    let name = $"direct-{op}-{facts.Name}"

    test name (fun () ->
        skipControlled "direct" name

        if isLive () then
            if isGetOnly () then
                skip getOnly

            let given = variables |> List.filter (fun (name, _) -> List.contains name needed)
            let ids = directIds facts [] (List.map snd given)
            livePace ()

            (liveClient (Props())).Graphql(document, [ for name, key in given -> name, held key ids ])
            |> answered op "no data" Option.ofObj
            |> ignore
        else
            let given = List.zip (List.map fst variables) (placed variables.Length)

            let answer, _, fetchdef =
                scripted direct01 (fun client -> client.Graphql(document, [ for name, value in given -> name, value ]))

            equal direct01 (held "data" answer)
            equal "POST" (held "method" fetchdef)
            let body = readJson (textOf (held "body" fetchdef))
            equal document (prop "query" body)
            equal (mapOf [ for name, value in given -> name, value ]) (prop "variables" body))
