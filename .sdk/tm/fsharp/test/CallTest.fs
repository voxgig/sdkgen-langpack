// ProjectName SDK test: whole calls of an entity of the test's own, by a config that
// it writes, so that every SDK runs each case.

module ProjectNameSdk.Test.CallTest

open System
open System.Collections.Generic
open System.Text.Json
open System.Text.RegularExpressions
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

/// An endpoint for one path, each of whose parameters the call gives.
let private route (path: string) (point: (string * obj) list) : Props =
    let parts = List.ofArray (path.Trim('/').Split '/')

    let names =
        [ for part in parts do
              if part.StartsWith '{' then
                  part.Trim('{', '}') ]

    let param (name: string) = mapOf [ "name", name; "orig", name; "reqd", true ]

    over
        (mapOf
            [ "method", "GET"
              "orig", path
              "parts", items [ for part in parts -> box part ]
              "params", items [ for name in names -> box name ]
              "args", mapOf [ "params", items [ for name in names -> box (param name) ] ]
              "select", mapOf [ "exist", items [ for name in names -> box name ] ]
              "transform", mapOf [ "req", "`reqdata`"; "res", "`body`" ] ])
        (mapOf point)

/// An entity of this client by that name, whose operations have these endpoints.
let private entityBy (name: string) (ops: (string * Props list) list) (client: ProjectNameSDK) : Thing =
    let ops =
        mapOf [ for op, points in ops -> op, mapOf [ "points", items [ for point in points -> box point ] ] ]

    let root = client.GetRootCtx()
    root.Config <- over root.Config (mapOf [ "entity", mapOf [ name, mapOf [ "op", ops ] ] ])
    Thing(client, name)

/// A live client with one operation, and what it sent: each request by its method, its
/// URL and its body.
type private Calls(op: string, point: Props, given: (string * obj) list) =
    let sent = List<string * obj>()

    let client =
        once (
            transport (fun url fetchdef ->
                let method = held "method" fetchdef

                let body =
                    match held "body" fetchdef with
                    | :? string as text -> readJson text
                    | body -> body

                sent.Add($"{method} {url}", body)
                texted "application/json" "[]")
            :: given
        )

    let entity = entityBy "zzmoon" [ op, [ point ] ] client

    member _.Client = client
    member _.Entity = entity
    member _.Sent = sent

    /// One call, and its request.
    member _.Ask(args: (string * obj) list) : string * obj =
        entity.Operate(op, Some args, None) |> ignore
        sent[sent.Count - 1]

    member this.Line(args: (string * obj) list) : string = fst (this.Ask args)

let private load = route "/moon/{id}" []

let paths =
    suite
        "call: a path"
        [ test "text outside ASCII goes out by the bytes of its UTF-8" (fun () ->
              equal
                  "GET http://h/moon/%C3%A9%E2%82%AC%F0%9F%98%80?near=%E6%97%A5%E6%9C%AC"
                  (Calls("load", load, []).Line [ "id", "\u00e9\u20ac\U0001F600"; "near", "\u65e5\u672c" ]))

          test "a parameter that is . or .. is refused before the transport" (fun () ->
              let calls = Calls("load", load, [])

              for id in [ "."; ".." ] do
                  let raised = refused "url_param_invalid" (fun () -> calls.Ask [ "id", id ])
                  let answer = calls.Client.Direct [ "path", "/moon/{id}"; "params", mapOf [ "id", id ] ]
                  equal false (held "ok" answer)
                  equal "url_param_invalid" (codeOf (held "err" answer))

                  for err in [ raised :> exn; held "err" answer :?> exn ] do
                      check err.Message (err.Message.EndsWith $"URL path parameter id cannot be \"{id}\".")

              equal 0 calls.Sent.Count)

          test "a value with more in it than such a segment goes out as it is" (fun () ->
              for id in [ "..."; "..a"; "a.b" ] do
                  equal $"GET http://h/moon/{id}" (Calls("load", load, []).Line [ "id", id ]))

          test "a boolean goes out as true or false, and a fraction in digits" (fun () ->
              for on in [ "true"; "false" ] do
                  let value = "true" = on

                  equal
                      $"GET http://h/moon/{on}?archived={on}&flags=true&flags=false&ratio=0.05"
                      (Calls("load", load, []).Line
                          [ "id", value; "archived", value; "flags", [ true; false ]; "ratio", 0.05 ]))

          test "a route that ends in a slash keeps it, and no other gets one" (fun () ->
              for ending in [ "/"; "" ] do
                  equal
                      $"GET http://h/planet/p1/moon{ending}?q=x%%20y"
                      (Calls("list", route ("/planet/{planet_id}/moon" + ending) [], []).Line
                          [ "planet_id", "p1"; "q", "x y" ]))

          test "a suffix ends the path in its place" (fun () ->
              equal
                  "GET http://h/planet/p1/moon/v1"
                  (Calls("list", route "/planet/{planet_id}/moon/" [], [ "path", mapOf [ "suffix", "v1" ] ]).Line
                      [ "planet_id", "p1" ]))

          test "a path given to Direct keeps its own ending" (fun () ->
              let calls = Calls("list", route "/moon/" [], [])

              for path in [ "/a/b/"; "/a/b" ] do
                  calls.Client.Direct [ "path", path ] |> ignore
                  equal ("GET http://h" + path) (fst calls.Sent[calls.Sent.Count - 1])) ]

let data =
    let record: (string * obj) list =
        [ "planet_id", "p1"; "id", "m1"; "moon_id", "m1"; "title", "T" ]

    /// The body of an update whose config names these as arguments of the path alone.
    let sent (path: string list) (req: obj) : obj =
        let point = route "/planet/{planet_id}/moon/{id}" [ "method", "PUT"; "transform", mapOf [ "req", req ] ]
        let args = asProps point["args"]

        if not path.IsEmpty then
            args["path"] <- items [ for name in path -> mapOf [ "name", name ] ]

        let line, body = Calls("update", point, []).Ask record
        equal "PUT http://h/planet/p1/moon/m1" line
        body

    let inPath = [ "planet_id"; "id"; "moon_id" ]

    suite
        "call: the data"
        [ test "what the config names as an argument of the path goes in the URL alone" (fun () ->
              equal (mapOf [ "title", "T" ]) (sent inPath "`reqdata`"))

          test "a transform that wraps the record wraps it without them" (fun () ->
              equal
                  (mapOf [ "moon", mapOf [ "title", "T" ] ])
                  (sent inPath (mapOf [ "moon", "`reqdata`" ])))

          test "a config that names none leaves the record whole" (fun () ->
              equal (mapOf record) (sent [] "`reqdata`"))

          test "a GraphQL input leaves out what another variable takes" (fun () ->
              let variable (name: string) (from: string) = box (mapOf [ "name", name; "from", from ])
              let variables = items [ variable "id" "id"; variable "input" "" ]

              let point =
                  over
                      (route "moonUpdate" [])
                      (mapOf
                          [ "kind", "graphql"
                            "method", "POST"
                            "parts", Items()
                            "graphql", mapOf [ "doc", "q"; "vars", variables ] ])

              equal
                  (mapOf [ "query", "q"; "variables", mapOf [ "id", "m1"; "input", mapOf [ "title", "T" ] ] ])
                  (snd (Calls("update", point, []).Ask [ "id", "m1"; "title", "T" ]))) ]

/// Each endpoint of this SDK that gives way to another where a call names these too.
let private yielding: (string * string * Props * string list) list =
    let entities = asProps (held "entity" config) |> orElse Props

    [ for entity in Seq.sort entities.Keys do
          for op, _ in ("list", "GET") :: verbs do
              for point in mapsIn (propAt [ entity; "op"; op; "points" ] entities) do
                  for names in itemsIn (propAt [ "select"; "unless" ] point) do
                      entity, op, point, [ for name in itemsIn names -> textOf name ] ]

let endpoints =
    suite
        "call: an endpoint"
        [ test "a call goes to the one that asks for more of what it gives" (fun () ->
              if yielding.IsEmpty then
                  skip "no endpoint of this SDK gives way to another"

              let reached (line: string) (point: Props) : bool =
                  let path =
                      Regex.Split(textOf (held "orig" point), @"\{[^}]*\}")
                      |> Array.map Regex.Escape
                      |> String.concat "[^/?]+"

                  Regex.IsMatch(line, "^" + textOf (held "method" point) + " http://h" + path + @"(\?|\z)")

              for entity, op, point, names in yielding do
                  let request (names: string list) : string =
                      let mutable line = ""

                      let client =
                          once
                              [ transport (fun url fetchdef ->
                                    line <- textOf (held "method" fetchdef) + " " + url
                                    texted "application/json" (if "list" = op then "[]" else "{}")) ]

                      let given = over (mapOf (neededArgs point)) (mapOf [ for name in names -> name, "x01" ])
                      operate (entityOf client entity).Value op (pairs given) |> ignore
                      line

                  let own = request []
                  let orig = held "orig" point
                  check $"the endpoint {orig} got no {own}" (reached own point)
                  let more = request names

                  let takes (other: Props) =
                      let exist = [ for name in itemsIn (propAt [ "select"; "exist" ] other) -> textOf name ]
                      List.forall (fun name -> List.contains name exist) names && reached more other

                  check
                      $"a call that gives {names} beside went to {more}"
                      (not (reached more point)
                       && mapsIn (propAt [ "entity"; entity; "op"; op; "points" ] config) |> List.exists takes)

              printfn
                  "%s"
                  ($"call: {yielding.Length} call(s) went to the endpoint that asks for more, "
                   + $"and {yielding.Length} to their own without it")) ]

/// A volume in test mode over these seeds. Each operation has a route that takes no
/// shelf and one that takes it, and the last volume names none.
let private volumeOver (testopts: (string * obj) list) : Thing =
    let shelf = route "/shelf/{shelf_id}/volume" []
    let plain = route "/volume" []

    let recent =
        route
            "/shelf/{shelf_id}/recent"
            [ "select", mapOf [ "exist", items [ "shelf_id" ]; "$action", "recent" ] ]

    ProjectNameSDK.TestSDK(testopts, pairs (atPath (Props())))
    |> entityBy
        "zzvolume"
        [ "list", [ plain; shelf; recent ]
          "create", [ plain ]
          for op in [ "load"; "update"; "remove" ] do
              op, [ route "/volume/{id}" []; shelf ] ]

let private volume () : Thing =
    let seeds =
        mapOf [ "v1", mapOf [ "shelf_id", "a" ]; "v2", mapOf [ "shelf_id", "b" ]; "v3", Props() ]

    volumeOver [ "entity", mapOf [ "zzvolume", seeds ] ]

/// The records that a call answers.
let private records (entity: Thing) (op: string) (args: (string * obj) list) : Props list =
    match entity.Operate(op, Some args, None) with
    | :? ProjectNameEntityBase as one -> [ one.Data() ]
    | list ->
        list :?> Collections.IEnumerable
        |> Seq.cast<ProjectNameEntityBase>
        |> Seq.map _.Data()
        |> List.ofSeq

let private idsOf (entity: Thing) (op: string) (args: (string * obj) list) : string list =
    records entity op args |> List.map (held "id" >> textOf)

/// Another entity of the same client, which holds nothing.
let private another (entity: Thing) : Thing = entity.Make() :?> Thing

let mocked =
    suite
        "call: test mode"
        [ test "a call is compared with the route that it takes" (fun () ->
              let held = volume ()
              let ids op args = idsOf (another held) op args
              equal [ "v2"; "v3" ] (ids "list" [ "shelf_id", "b" ])
              equal [ "v3" ] (ids "load" [ "shelf_id", "c" ])
              equal [ "v2" ] (ids "update" [ "shelf_id", "b"; "title", "new" ])
              ids "remove" [ "shelf_id", "b" ] |> ignore
              equal [ "v1"; "v3" ] (ids "list" []))

          test "a null that an update gives clears its field" (fun () ->
              let seeds = mapOf [ "zzvolume", mapOf [ "v1", mapOf [ "title", "one"; "size", 2 ] ] ]
              let volume = volumeOver [ "entity", seeds ]
              let cleared = [ mapOf [ "id", "v1"; "title", null; "size", 2 ] ]
              equal cleared (records volume "update" [ "id", "v1"; "title", null ])
              equal cleared (records (another volume) "load" [ "id", "v1" ]))

          test "a parameter that the entity holds counts as one that the call gives" (fun () ->
              let volume = volume ()
              volume.Match [ "shelf_id", "b" ] |> ignore
              equal [ "v2" ] (idsOf volume "load" []))

          test "the route of an action rules no record out" (fun () ->
              equal [ "v1"; "v2"; "v3" ] (idsOf (volume ()) "list" [ "$action", "recent"; "shelf_id", "b" ]))

          test "two numbers that a double takes for one are two ids" (fun () ->
              let ids = [ 9007199254740992L; 9007199254740993L ]
              let volume = volumeOver [ "entity", mapOf [ "zzvolume", mapOf [ for id in ids -> string id, Props() ] ] ]

              for id in ids do
                  equal [ string id ] (idsOf (another volume) "load" [ "id", id ])
                  equal [ string id ] (idsOf (another volume) "update" [ "id", id; "title", "new" ])

              equal (List.map string ids) (idsOf (another volume) "list" []))

          test "a record created for an entity that nothing seeded is found again" (fun () ->
              let other = mapOf [ "zzshelf", mapOf [ "s1", mapOf [ "title", "one" ] ] ]

              for seeds in [ Props(); mapOf [ "entity", Props() ]; mapOf [ "entity", other ] ] do
                  let volume = volumeOver (pairs seeds)
                  let made = idsOf volume "create" [ "title", "new" ]
                  equal made (idsOf (another volume) "load" [ "id", made[0] ])
                  equal made (idsOf (another volume) "list" [])
                  idsOf (another volume) "remove" [ "id", made[0] ] |> ignore
                  equal [] (idsOf (another volume) "list" [])) ]

/// Raises at the hooks named, and keeps the last context that it was given.
type private Boom(at: string list) as this =
    inherit BaseFeature()

    do
        this.Name <- "boom"
        this.Active <- true

    let fired = List<string>()

    let pass (hook: string) (ctx: Context) : unit =
        this.Last <- ctx
        fired.Add hook

        if List.contains hook at then
            failwith $"boom at {hook}"

    member val Last: Context = null with get, set
    member _.Fired = fired
    override _.PreSpec ctx = pass "PreSpec" ctx
    override _.PreDone ctx = pass "PreDone" ctx
    override _.PreUnexpected ctx = pass "PreUnexpected" ctx

/// Streams its own items, whatever the answer was.
type private Streams(given: obj list) as this =
    inherit BaseFeature()

    do
        this.Name <- "streams"
        this.Active <- true

    override _.PreResult ctx =
        ctx.Result.Stream <- Some(fun () -> List.toSeq given)

let hooks =
    let withFeature (feature: BaseFeature) (calls: Calls) : Thing =
        let root = calls.Client.GetRootCtx()
        root.Utility.FeatureAdd root feature
        calls.Entity

    suite
        "call: a hook"
        [ test "what one raises leaves the call, and stays on its control where the call does not raise" (fun () ->
              let last = "ProjectNameSDK: list: "

              for at, text in
                  [ [ "PreSpec" ], last + "boom at PreSpec"
                    [ "PreDone" ], last + "boom at PreDone"
                    [ "PreSpec"; "PreUnexpected" ], "boom at PreUnexpected"
                    [ "PreSpec"; "PreUnexpected"; "PreDone" ], "boom at PreDone" ] do
                  let boom = Boom at
                  let entity = Calls("list", route "/moon" [], []) |> withFeature boom

                  /// The list and its stream under this control, each of which fails once.
                  let each (ctrl: (string * obj) list) (see: (unit -> obj) -> unit) : unit =
                      for call in
                          [ (fun () -> entity.Operate("list", None, Some ctrl))
                            (fun () -> box (List.ofSeq (entity.Stream("list", callopts = [ "ctrl", mapOf ctrl ])))) ] do
                          boom.Fired.Clear()
                          see call
                          equal text boom.Last.Ctrl.Err.Message
                          equal 1 (boom.Fired.FindAll(fun hook -> "PreUnexpected" = hook)).Count

                  each [] (fun call -> equal text (raised call).Message)

                  each [ "throw", false ] (fun call ->
                      let given = call ()
                      check $"the call gave {show given}" (isNull given || alike [] given)))

          test "the items of one that streams a failed result are read" (fun () ->
              let calls = Calls("list", route "/moon" [], [ transport (fun _ _ -> answer 500 [] null) ])
              let entity = calls |> withFeature (Streams [ "a"; "b" ])
              equal [ "a"; "b" ] (entity.Stream "list" |> List.ofSeq)) ]

let streams =
    let moon (fetch: string -> Props -> obj) : Thing =
        Calls("list", route "/moon" [], [ transport fetch ]).Entity

    suite
        "call: a stream that is cancelled"
        [ test "sends nothing where that comes first" (fun () ->
              let mutable sent = 0

              let entity =
                  moon (fun _ _ ->
                      sent <- sent + 1
                      answer 200 [] (items [ Props() ]))

              equal [] (entity.Stream("list", callopts = [ "signal", CancellationToken true ]) |> List.ofSeq)
              equal 0 sent)

          test "ends with the request, and raises nothing" (fun () ->
              use source = new CancellationTokenSource()
              let signal: (string * obj) list = [ "signal", source.Token ]

              let entity =
                  moon (fun _ fetchdef ->
                      source.Cancel()
                      (held "signal" fetchdef :?> CancellationToken).ThrowIfCancellationRequested()
                      answer 200 [] (items [ Props() ]))

              equal [] (entity.Stream("list", callopts = signal) |> List.ofSeq)
              refused "request_aborted" (fun () -> entity.Operate("list", None, Some signal)) |> ignore)

          test "ends between two items" (fun () ->
              use source = new CancellationTokenSource()
              let entity = moon (fun _ _ -> answer 200 [] (items [ Props(); Props(); Props() ]))

              let count =
                  entity.Stream("list", callopts = [ "signal", source.Token ])
                  |> Seq.map (fun _ -> source.Cancel())
                  |> Seq.length

              equal 1 count) ]

let written =
    suite
        "call: an entity that is written"
        [ test "is its record, by any type that holds it, and names the entity" (fun () ->
              for entity in entitiesOf (tester []) do
                  let letters (text: string) =
                      String.filter Char.IsLetterOrDigit (text.ToLowerInvariant())

                  entity.Data [ "id", "e1"; "size", 2 ] |> ignore
                  let typename = (entity :> IHeld).TypeName
                  equal (letters (entity.GetName())) (letters typename)
                  let record = mapOf [ "id", "e1"; "size", box 2; "voxgig$entity", typename ]

                  for text in
                      [ JsonSerializer.Serialize entity
                        JsonSerializer.Serialize(entity :> IEntity)
                        JsonSerializer.Serialize(box entity) ] do
                      equal record (readJson text)

                  equal (items [ record ]) (readJson (JsonSerializer.Serialize [ entity ]))
                  equal (typename + " {\"id\":\"e1\",\"size\":2}") (string entity))

          test "is the value itself, where its record is no map" (fun () ->
              let entity = entityBy "zzmoon" [] (tester [])
              (entity :> IHeld).Absorb "text"
              equal "\"text\"" (JsonSerializer.Serialize(entity :> IEntity))) ]
