// ProjectName SDK test: the steps of the pipeline, with what each refuses and
// where it ends early, and what the values of a call go out as.

module ProjectNameSdk.Test.PipelineTest

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Net.Sockets
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

/// An entity of a name, which keeps each record given to it.
let rec private keeper (name: string) (kept: List<obj>) : IEntity =
    { new IEntity with
        member _.GetName() = name
        member _.Make() = keeper name kept

        member _.Data(?newdata) =
            Option.iter kept.Add newdata
            null

        member _.Match(?newmatch) = Option.toObj newmatch
        member _.MarkDeleted() = ()
        member _.Deleted() = false }

// ---- a point and its spec

let private moved
    (transfer: Props)
    (op: string)
    (allow: obj list)
    (points: Props list)
    (reqmatch: (string * obj) list)
    : Props =
    let ctx = context op [ "allow", mapOf [ "op", listOf allow ] ]
    ctx.Ctrl.Transfer <- transfer

    ctx.Op <-
        Operation(
            mapOf [ "name", op; "entity", "episode"; "input", "match"; "points", listOf (List.map box points) ]
        )

    ctx.Reqmatch <- mapOf reqmatch
    makePoint ctx

let private chosen op allow points reqmatch : Props = moved null op allow points reqmatch

let private only = mapOf [ "method", "GET"; "parts", items [ "a" ] ]

let points =
    suite
        "pipeline: makePoint and makeSpec"
        [ test "a disallowed operation is refused" (fun () ->
              refused "point_op_allow" (fun () -> chosen "nope" [ "load" ] [] []) |> ignore)
          test "an operation without an endpoint is refused" (fun () ->
              refused "point_no_points" (fun () -> chosen "load" [ "load" ] [] []) |> ignore)
          test "the single point is the one" (fun () ->
              check "another point" (same only (chosen "load" [ "load" ] [ only ] [])))
          test "a point that a feature supplies is taken" (fun () ->
              let ctx = context "load" []
              ctx.Out["point"] <- only
              check "another point" (same only (makePoint ctx)))
          test "an allow list names whole operations, in any case" (fun () ->
              refused "point_op_allow" (fun () -> chosen "load" [ "reload"; "unload" ] [ only ] []) |> ignore
              check "another point" (same only (chosen "load" [ "list"; " LOAD" ] [ only ] [])))
          test "an entry of an allow list may name an action: <entity>.<op>:<action>" (fun () ->
              let routed (action: (string * obj) list) (parts: obj list) =
                  mapOf
                      [ "method", "GET"
                        "parts", listOf parts
                        "select", mapOf ([ "exist", box (items [ "id" ]) ] @ action) ]

              let plain = routed [] [ "episode"; "{id}" ]
              let audio = routed [ "$action", "audio" ] [ "episode"; "{id}"; "audio" ]
              let point (allow: string) reqmatch = chosen "load" [ allow ] [ plain; audio ] reqmatch
              let acting: (string * obj) list = [ "$action", "audio"; "id", "e1" ]
              check "the action itself" (same audio (point "episode.load:audio" acting))
              refused "point_op_allow" (fun () -> point "episode.load:audio" [ "id", "e1" ]) |> ignore
              refused "point_op_allow" (fun () -> point "episode.load:video" acting) |> ignore
              check "the operation of its entity" (same audio (point "episode.load" acting))
              check "the operation" (same plain (point "load" [ "id", "e1" ])))
          test "a call goes to the endpoint whose path it fills, wherever a parameter stands in it" (fun () ->
              let asking (parts: obj list) (exist: obj list) =
                  mapOf [ "method", "GET"; "parts", listOf parts; "select", mapOf [ "exist", listOf exist ] ]

              // Each needs a key, which no call gives.
              let city = asking [ "air?city={city}&country={country}" ] [ "city"; "country"; "key" ]
              let code = asking [ "air?code={code}" ] [ "code"; "key" ]
              let file = asking [ "air"; "v{version}"; "{id}.json" ] [ "version"; "id"; "key" ]
              let point reqmatch = chosen "load" [ "load" ] [ city; code; file ] reqmatch
              check "the city's" (same city (point [ "city", "a"; "country", "b" ]))
              check "the code's" (same code (point [ "code", "c" ]))
              check "the file's" (same file (point [ "version", 2; "id", "d" ]))
              let err = refused "point_no_match" (fun () -> point [ "country", "b" ])
              contains "(missing: version, id)" err.Message)
          test "a binary handle's call takes only an endpoint that moves its file" (fun () ->
              let routed (part: string) (exist: obj list) =
                  mapOf
                      [ "method", "GET"
                        "parts", listOf (box "user" :: [ for name in exist -> box ("{" + textOf name + "}") ])
                        "select", mapOf [ "exist", listOf exist ]
                        part, mapOf [ "kind", "raw"; "binary", true ] ]

              let given: (string * obj) list = [ "id", "u1"; "kind", "k1" ]

              for direction, part in [ "read", "response"; "write", "body" ] do
                  let file, record = routed part [ "id"; "kind" ], routed "other" [ "id" ]
                  let moving = mapOf [ "slot", ""; "direction", direction ]
                  let point transfer points reqmatch = moved transfer "load" [ "load" ] points reqmatch
                  check "the file's, in any order" (same file (point moving [ record; file ] given))
                  let err = refused "point_no_match" (fun () -> point moving [ file; record ] [ "id", "u1" ])
                  contains "(missing: kind)" err.Message

                  // An upload session's own requests are no file's.
                  let session = mapOf [ "slot", ""; "direction", direction; "session", Props() ]
                  check "the record's" (same record (point session [ file; record ] [ "id", "u1" ])))
          test "an allow list names whole methods" (fun () ->
              let ctx = context "update" [ "allow", mapOf [ "method", items [ "GET"; "PUT" ] ]; "base", "http://x" ]
              ctx.Point <- mapOf [ "method", "pu"; "parts", items [ "a" ] ]
              refused "spec_method_allow" (fun () -> makeSpec ctx) |> ignore)
          test "a spec that a feature supplies is taken" (fun () ->
              let ctx = context "load" []
              let preset = Spec null
              ctx.Out["spec"] <- preset
              check "another spec" (same preset (makeSpec ctx))) ]

// ---- a raw request

let directs =
    suite
        "pipeline: direct"
        [ test "a method that allow.method refuses is a result map" (fun () ->
              let sdk = tester [ "allow", mapOf [ "method", items [ "GET" ] ] ]

              for res in [ sdk.Direct [ "path", "/a"; "method", "POST" ]; sdk.Graphql "{ a }" ] do
                  equal false (held "ok" res)
                  equal "spec_method_allow" (codeOf (held "err" res)))
          test "an answer whose body it does not read is let go once" (fun () ->
              let counts =
                  [ for shape in [ "no content"; "no reader"; "a null body"; "held as both" ] do
                        let body = new Counted()

                        let fetch _ _ : obj =
                            mapOf
                                [ "status", (if "no content" = shape then 204 else 200)
                                  "headers", mapOf [ "content-type", "application/octet-stream" ]
                                  "body", (if "a null body" = shape then null else box body)
                                  if "a null body" = shape || "held as both" = shape then
                                      "stream", body
                                  if "no content" = shape || "a null body" = shape then
                                      "json", box (fun () -> box (Props())) ]

                        let res = (once [ transport fetch ]).Direct [ "path", "/thing" ]
                        check $"""{shape}: {held "err" res}""" (isTrue (held "ok" res))
                        shape, body.Released ]

              equal [ "no content", 1; "no reader", 1; "a null body", 1; "held as both", 1 ] counts) ]

// ---- an answer

let private answered (response: Response) : Context =
    let ctx = context "load" []
    ctx.Response <- response
    makeResponse ctx |> ignore
    ctx

let responses =
    suite
        "pipeline: makeResponse"
        [ test "a context without a spec, a response or a result is refused" (fun () ->
              let refusal (code: string) (clear: Context -> unit) =
                  let ctx = context "load" []
                  ctx.Response <- Response null
                  clear ctx
                  refused code (fun () -> makeResponse ctx) |> ignore

              refusal "response_no_spec" (fun ctx -> ctx.Spec <- null)
              refusal "response_no_response" (fun ctx -> ctx.Response <- null)
              refusal "response_no_result" (fun ctx -> ctx.Result <- null))
          test "a 4xx sets the result's error, and copies the headers" (fun () ->
              let result = (answered (Response(answer 404 [ "x-a", "1" ] null))).Result
              check "no error" (not (isNull result.Err))
              equal [ box 404; "1" ] [ box result.Status; result.Headers["x-a"] ])
          test "a 2xx parses the body, and is ok" (fun () ->
              let result = (answered (Response(answer 200 [] (mapOf [ "v", 1 ])))).Result
              equal [ box true; mapOf [ "v", 1 ] ] [ box result.Ok; result.Body ])
          test "explain records the result" (fun () ->
              let ctx = context "load" []
              ctx.Ctrl.Explain <- Props()
              ctx.Response <- Response(answer 200 [] (mapOf [ "v", 2 ]))
              makeResponse ctx |> ignore
              check "no record" (ctx.Ctrl.Explain.ContainsKey "result"))
          test "a body that does not parse is the result's error" (fun () ->
              let throwing = answer 200 [] null
              throwing["json"] <- box (fun () -> (failwith "bad json": obj))
              check "no error" (not (isNull (answered (Response throwing)).Result.Err)))
          test "a response that a feature supplies is taken" (fun () ->
              let ctx = context "load" []
              let preset = Response(answer 299 [] null)
              ctx.Out["response"] <- preset
              check "another response" (same preset (makeResponse ctx)))
          test "an answer to a failed call that no step reads is let go once" (fun () ->
              let counts =
                  [ for shape in [ "its own error"; "a failed status"; "read by its json" ] do
                        let body = new Counted()
                        let ctx = context "load" []
                        let owned = "its own error" = shape

                        ctx.Utility.Fetcher <-
                            fun ctx _ _ ->
                                mapOf
                                    [ "status", (if owned then 200 else 503)
                                      "headers", Props()
                                      "body", body
                                      if owned then
                                          "err", ctx.MakeError("own", "own")
                                      if "read by its json" = shape then
                                          "json", box (fun () -> box (Props())) ]

                        ctx.Point <- mapOf [ "response", mapOf [ "kind", (if owned then "raw" else "json") ] ]
                        makeRequest ctx |> ignore
                        makeResponse ctx |> ignore
                        check $"{shape}: the call did not fail" (not (isNull ctx.Result.Err))
                        shape, body.Released ]

              equal [ "its own error", 1; "a failed status", 1; "read by its json", 0 ] counts) ]

// ---- a result

/// These records as the result of an entity's list.
let private listed (client: ProjectNameSDK) (entity: ProjectNameEntityBase) (records: obj list) : IEntity list =
    let utility = client.GetRootCtx().Utility
    let ctx = utility.MakeContext (mapOf [ "opname", "list" ]) entity.Ctx
    ctx.Spec <- Spec null
    ctx.Result <- Result(mapOf [ "resdata", listOf records ])
    utility.MakeResult(ctx).Resdata |> instancesIn<IEntity>

/// A client in test mode with the first of its entities, and what its hooks were
/// called with from here on.
let private hooked () : ProjectNameSDK * ProjectNameEntityBase * List<string> =
    let client = tester []

    match entitiesOf client with
    | [] -> skip "this SDK has no entity"
    | entity :: _ ->
        let fired = List<string>()
        let utility = client.GetRootCtx().Utility
        let hook = utility.FeatureHook

        utility.FeatureHook <-
            fun ctx name ->
                fired.Add name
                hook ctx name

        client, entity, fired

let results =
    suite
        "pipeline: makeResult"
        [ test "a context without a spec or a result is refused" (fun () ->
              let ctx = context "load" []
              ctx.Spec <- null
              refused "result_no_spec" (fun () -> makeResult ctx) |> ignore
              let ctx = context "load" []
              ctx.Result <- null
              refused "result_no_result" (fun () -> makeResult ctx) |> ignore)
          test "a list gives an entity for each record, and none for none" (fun () ->
              for records in [ [ box (mapOf [ "a", 1 ]); mapOf [ "a", 2 ] ]; [] ] do
                  let kept = List<obj>()
                  let ctx = context "list" []
                  ctx.Entity <- keeper "x" kept
                  ctx.Result <- Result(mapOf [ "resdata", listOf records ])
                  let given = asItems (makeResult(ctx).Resdata)
                  equal records kept
                  equal records.Length (instancesIn<IEntity> given).Length)
          test "a result that a feature supplies is taken" (fun () ->
              let ctx = context "load" []
              let preset = Result null
              ctx.Out["result"] <- preset
              check "another result" (same preset (makeResult ctx)))
          test "each listed record is one entity on the client's utility, with each hook once" (fun () ->
              let client, entity, fired = hooked ()
              let records = [ for at in 0..2 -> mapOf [ "id", $"item{at}" ] ]
              let given = listed client entity (List.map box records)
              let count (name: string) = fired |> Seq.filter ((=) name) |> Seq.length
              equal [ 3; 3; 3 ] (List.map count [ "PostConstructEntity"; "SetData"; "GetData" ])
              equal (List.map (held "id") records) (given |> List.map (fun one -> prop "id" (one.Data())))
              fired.Clear()
              given.Head.Data(mapOf [ "id", "changed" ]) |> ignore
              equal [ "SetData"; "GetData" ] fired
              equal "item0" records.Head["id"])
          test "an entity sees a member of the utility that is set after it was made" (fun () ->
              let _, entity, fired = hooked ()
              entity.Data [ "id", "item0" ] |> ignore
              equal [ "SetData"; "GetData" ] fired) ]

// ---- a context

let contexts =
    suite
        "pipeline: makeContext"
        [ test "contexts that share an op map keep each entity's operation" (fun () ->
              let root = (tester []).GetRootCtx()
              let opmap = ConcurrentDictionary<string, Operation>()

              let resolve (name: string) =
                  (makeContext (mapOf [ "opname", "list"; "entity", keeper name null; "opmap", opmap ]) root).Op

              let alpha = resolve "alpha"
              equal [ "alpha"; "beta" ] [ alpha.Entity; (resolve "beta").Entity ]
              check "another operation" (same alpha (resolve "alpha")))
          test "a context takes its control, its meta map and its op map from its base" (fun () ->
              let root = (tester []).GetRootCtx()
              let ctx = makeContext (mapOf [ "entity", keeper "alpha" null ]) root
              check "its control" (same root.Ctrl ctx.Ctrl)
              check "its meta map" (same root.Meta ctx.Meta)
              check "its op map" (same root.Opmap ctx.Opmap)) ]

// ---- a request

let private asking (fetcher: Context -> string -> Props -> obj) : Context =
    let ctx = context "load" []
    ctx.Utility.Fetcher <- fetcher
    ctx.Spec <- Spec(mapOf [ "step", "s"; "method", "GET"; "base", "http://h"; "path", "a" ])
    ctx

let private canary = "CANARY-PW-j4k8m2n6p0"

let requests =
    suite
        "pipeline: makeRequest"
        [ test "a context without a spec is refused" (fun () ->
              let ctx = context "load" []
              ctx.Spec <- null
              refused "request_no_spec" (fun () -> makeRequest ctx) |> ignore)
          test "what the transport gives or raises is the response" (fun () ->
              let boom = InvalidOperationException "boom"
              equal "request_no_response" (codeOf (makeRequest(asking (fun _ _ _ -> null)).Err))
              equal "request_invalid_response" (codeOf (makeRequest(asking (fun _ _ _ -> "text")).Err))
              check "another error" (same boom (makeRequest(asking (fun _ _ _ -> raise boom)).Err))
              equal 200 (makeRequest(asking (fun _ _ _ -> answer 200 [] (mapOf [ "a", 1 ]))).Status))
          test "explain records the fetch definition" (fun () ->
              let ctx = asking (fun _ _ _ -> answer 200 [] (Props()))
              ctx.Ctrl.Explain <- Props()
              makeRequest ctx |> ignore
              check "no record" (ctx.Ctrl.Explain.ContainsKey "fetchdef"))
          test "a cleaned explain record keeps the size of the body, and never a sensitive field" (fun () ->
              let sent = ref ""

              let ctx =
                  asking (fun _ _ fetchdef ->
                      sent.Value <- textOf (held "body" fetchdef)
                      answer 200 [] (Props()))

              ctx.Ctrl.Explain <- Props()
              ctx.Spec <- posting (mapOf [ "password", canary; "title", "t" ])
              makeRequest ctx |> ignore
              ctx.Ctrl.Explain["spec"] <- ctx.Spec
              ctx.Result.Ok <- true
              ``done`` ctx |> ignore
              let fetchdef = asProps ctx.Ctrl.Explain["fetchdef"]
              contains canary sent.Value
              lacks canary (StructUtils.jsonify (ctx.Ctrl.Explain, 0))
              equal sent.Value.Length fetchdef["bodySize"]
              check "the record keeps the body" (not (fetchdef.ContainsKey "body"))
              equal "POST" fetchdef["method"])
          test "a failed fetch definition is the response's error" (fun () ->
              let ctx = asking (fun _ _ _ -> null)
              ctx.Utility.MakeFetchDef <- fun ctx -> raise (ctx.MakeError("fetchdef_boom", "boom"))
              equal "fetchdef_boom" (codeOf (makeRequest ctx).Err))
          test "a response that a feature supplies is taken" (fun () ->
              let ctx = context "load" []
              let preset = Response(answer 201 [] null)
              ctx.Out["request"] <- preset
              check "another response" (same preset (makeRequest ctx))) ]

let fetchdefs =
    /// The headers a request goes out with: the call's own, or else the client's.
    let sent (verb: string) (body: obj) (own: (string * obj) list) : Props =
        let ctx = context "update" []
        let spec = posting body
        spec.Method <- verb

        if not own.IsEmpty then
            ctx.Ctrl.Headers <- mapOf own
            spec.Headers <- mapOf own

        ctx.Spec <- spec
        asProps (makeFetchDef(ctx)["headers"])

    let clients = mapOf [ "content-type", "application/json" ]

    suite
        "pipeline: makeFetchDef"
        [ test "a context without a spec is refused" (fun () ->
              let ctx = context "load" []
              ctx.Spec <- null
              refused "fetchdef_no_spec" (fun () -> makeFetchDef ctx) |> ignore)
          test "a map goes out as JSON, and a missing result is made" (fun () ->
              let ctx = context "create" []
              ctx.Result <- null
              ctx.Spec <- posting (mapOf [ "x", 1 ])
              let fetchdef = makeFetchDef ctx
              equal [ "{\"x\":1}"; "http://h/a" ] [ fetchdef["body"]; fetchdef["url"] ]
              check "no result" (not (isNull ctx.Result)))
          test "a write or a DELETE without a body states no content type" (fun () ->
              for verb in [ "POST"; "PUT"; "PATCH"; "DELETE" ] do
                  equal (Props()) (sent verb null []))
          test "a DELETE without a body keeps the content type that its call passes" (fun () ->
              equal (mapOf [ "Content-Type", "text/plain" ]) (sent "DELETE" null [ "Content-Type", "text/plain" ]))
          test "one with a body keeps the client's, as a GET or a HEAD does without one" (fun () ->
              equal clients (sent "DELETE" (mapOf [ "x", 1 ]) [])
              equal clients (sent "GET" null [])
              equal clients (sent "HEAD" null [])) ]

let urls =
    let asked (path: string) (query: (string * obj) list) : string =
        let ctx = context "load" []
        let given = mapOf [ "id", "u1" ]
        ctx.Spec <- Spec(mapOf [ "base", "http://h"; "path", path; "params", given; "query", mapOf query ])
        ctx.Spec.AuthQuery <- [ "api_key" ]
        let url = makeUrl ctx
        check "the match holds the credential" (not ((shallow ctx.Result.Resmatch).ContainsKey "api_key"))
        url

    suite
        "pipeline: makeUrl"
        [ // With no origin in the base, a path that starts with // names a host.
          test "a followed link is sent as written, and names no host" (fun () ->
              for at, path, url in
                  [ "http://h", "/v1//a", "http://h/v1//a"
                    "http://h", "//other.test/a", "http://h//other.test/a"
                    "", "//other.test/a", "/other.test/a" ] do
                  let ctx = context "load" []
                  ctx.Spec <- Spec(mapOf [ "base", at; "path", path ], Followed = true)
                  equal url (makeUrl ctx))
          test "the parameters follow the query that a path holds, and its fragment ends the URL" (fun () ->
              equal "http://h/x?page=2" (asked "/x?page=2" [])
              equal "http://h/x?page=2&size=5" (asked "/x?page=2" [ "size", 5 ])
              equal "http://h/x?page=2&api_key=KEY01" (asked "/x?page=2" [ "api_key", "KEY01" ])
              equal "http://h/x?page=2&size=5#top" (asked "/x?page=2#top" [ "size", 5 ])
              equal "http://h/x?size=5" (asked "/x?" [ "size", 5 ])
              equal "http://h/x/?next=https://a/b" (asked "/x/?next=https://a/b" [])
              equal "http://h/x/u1?user=u1" (asked "/x/{id}?user={id}" [])
              refused "url_param_missing" (fun () -> asked "/x?user={name}" []) |> ignore) ]

// ---- the end of a call

let ends =
    let ended (throws: bool option) (result: (string * obj) list) : Context =
        let ctx = context "load" []
        ctx.Result <- Result(mapOf result)
        ctx.Ctrl.Throw <- throws
        ctx

    suite
        "pipeline: makeError and done"
        [ test "done gives the data of a result that is ok, and cleans the explain record" (fun () ->
              let ctx = ended None [ "ok", true; "resdata", 7 ]
              ctx.Ctrl.Explain <- mapOf [ "result", mapOf [ "err", "x" ] ]
              equal 7 (``done`` ctx)
              equal (mapOf [ "result", Props() ]) ctx.Ctrl.Explain)
          test "done raises where the result is not" (fun () ->
              raised (fun () -> ``done`` (ended None [])) |> ignore)
          test "makeError gives the data instead where throw is false, and explain records the error" (fun () ->
              let ctx = ended (Some false) [ "resdata", "fallback" ]
              ctx.Ctrl.Explain <- Props()
              equal "fallback" (makeError ctx null)
              check "no record" (ctx.Ctrl.Explain.ContainsKey "err")) ]

// ---- the features of a client, and its options

let features =
    let names (place: (string * obj) list) : string list =
        let client = tester []
        client.Features.Clear()
        let named (name: string) (place: (string * obj) list) = BaseFeature(Name = name, AddOpts = mapOf place)

        for feature in [ named "a" []; named "b" []; named "z" place ] do
            featureAdd (client.GetRootCtx()) feature

        [ for feature in client.Features -> feature.Name ]

    // The config declares each feature named here, and the server that the options
    // name: makeOptions refuses any other. The order is of the active ones, as the
    // constructor reads it: an option filled in names its feature too.
    let resolve (feature: obj) : Props * string list =
        let options = atPath (mapOf [ "feature", feature ])
        let name = SdkOption.walk (pathOf "server.name") options

        let config =
            mapOf
                [ "options", Props()
                  "servers", items [ mapOf [ "name", name; "url", "https://order.example.test" ] ]
                  "feature", mapOf [ for name in [ "cache"; "metrics"; "retry"; "test" ] -> name, Props() ] ]

        let ctx = Context(mapOf [ "utility", makeUtility (); "options", options; "config", config ], null)
        let made = makeOptions ctx

        atHome made,
        [ for name in textsIn (SdkOption.read ctx SdkOption.featureOrder) do
              if isTrue (SdkOption.featureOption ctx name "active") then
                  name ]

    let on = mapOf [ "active", true ]

    suite
        "pipeline: the features of a client"
        [ test "one is added last, or before, after or in the place of the one it names" (fun () ->
              equal [ "a"; "b"; "z" ] (names [])
              equal [ "a"; "z"; "b" ] (names [ "__before__", "b" ])
              equal [ "a"; "z"; "b" ] (names [ "__after__", "a" ])
              equal [ "z"; "b" ] (names [ "__replace__", "a" ])
              equal [ "a"; "b"; "z" ] (names [ "__before__", "missing" ]))
          test "a map is ordered with the test feature first, which is the base transport" (fun () ->
              equal [ "test"; "metrics" ] (snd (resolve (mapOf [ "metrics", on; "test", on ]))))
          test "a list keeps its own order, and becomes the map" (fun () ->
              let made, order =
                  let on (name: string) = mapOf [ "name", name; "active", true ]
                  resolve (items [ on "metrics"; on "test" ])

              equal [ "metrics"; "test" ] order

              for name in order do
                  equal true (propAt [ "feature"; name; "active" ] made))
          test "a map without it is ordered by name" (fun () ->
              equal [ "cache"; "retry" ] (snd (resolve (mapOf [ "retry", on; "cache", on ])))) ]

let options =
    suite
        "pipeline: makeOptions"
        [ test "clients of one map of options leave it as it is, and see its changes" (fun () ->
              let probe = mapOf [ "x", 1 ]
              let given = mapOf [ "entity", mapOf [ "probe", probe ] ]
              let at = pathOf "feature.test"
              let options = Props()
              place options at given
              place options (pathOf "feature.test.active") true
              let seen (client: ProjectNameSDK) =
                  propAt [ "entity"; "probe"; "x" ] (SdkOption.walk at (client.Options()))

              let first = ProjectNameSDK(pairs options)
              let kept = SdkOption.walk at options
              probe["x"] <- 2
              let second = ProjectNameSDK(pairs options)
              check "another map" (same probe (propAt [ "entity"; "probe" ] kept))
              equal [ 1; 2 ] [ seen first; seen second ])
          test "an option of the config does not reach the caller's maps" (fun () ->
              let given () =
                  atPath (mapOf [ "headers", mapOf [ "a", "1" ]; "test", mapOf [ "active", true ] ])

              let options = given ()
              let config = mapOf [ "options", atPath (mapOf [ "headers", mapOf [ "b", "5" ] ]) ]
              let ctx = Context(mapOf [ "utility", makeUtility (); "options", options; "config", config ], null)
              let headers = asProps (held "headers" (atHome (makeOptions ctx)))
              equal [ "1"; "5" ] [ headers["a"]; headers["b"] ]
              equal (given ()) options) ]

// ---- whole calls of an entity

let transforms =
    // Spaced, so that no copy of the body is this text again.
    let text = """{ "items": { "id": "item0", "b": [1, { "x": null }], "a": 2.5 } }"""
    let record () = prop "items" (readJson text)
    let respond () : obj = texted "application/json" text
    let paths: (string * obj) list = [ "transform", mapOf [ "req", "`reqdata`"; "res", "`body.items`" ] ]

    /// The record of the body and the data that an explain record holds: where clean is
    /// off its result is the call's own, else a map.
    let explained (explain: Props) : obj list =
        match held "result" explain with
        | :? Result as live -> [ prop "items" live.Body; live.Resdata ]
        | result -> [ propAt [ "body"; "items" ] result; prop "resdata" result ]

    /// Changes a record that a test was given, at its top and inside it.
    let change (given: obj) : unit =
        (given :?> Props)["id"] <- "changed"
        let inner = List.head (mapsIn (prop "b" given))
        inner["x"] <- "changed"

    suite
        "pipeline: a transform that is one path"
        [ test "an entity holds the value itself, and hands out copies" (fun () ->
              let sdk = Driven(paths, [], respond)

              for op in sdk.Ops do
                  let entity, ctx = sdk.Run op
                  equal (record ()) ctx.Result.Resdata
                  check $"{op} copied the record" (same (prop "items" ctx.Result.Body) ((entity :> IHeld).HeldData()))
                  change (entity.Data())
                  equal (record ()) (entity.Data()))
          test "a path that leads nowhere gives nothing, and a map is shaped" (fun () ->
              let cases: (obj * obj) list =
                  [ "`body.nope`", null
                    "`body.items.b.1.x`", null
                    "`body.items.id`", "item0"
                    mapOf [ "id", "`body.items.id`"; "none", "`body.nope`" ], mapOf [ "id", "item0" ] ]

              for res, want in cases do
                  let sdk = Driven([ "transform", mapOf [ "req", "`reqdata`"; "res", res ] ], [], respond)
                  equal want (snd (sdk.Run sdk.Ops.Head)).Result.Resdata)
          test "a body is a copy of the caller's data, which a hook may write into" (fun () ->
              let sdk = Driven(paths, [], respond)
              let make () = mapOf [ "name", "n"; "list", items [ mapOf [ "n", 1.5 ] ]; "none", null ]
              let data = make ()

              for op in writesOf sdk do
                  let sends (want: string) =
                      sdk.Run(op, pairs data) |> ignore
                      equal (readJson want) (readJson (textOf (held "body" sdk.Sent[sdk.Sent.Count - 1])))

                  sdk.Hooks.Clear()
                  sends """{"name":"n","list":[{"n":1.5}],"none":null}"""

                  sdk.Hooks["PreRequest"] <-
                      fun ctx ->
                          let body = asProps ctx.Spec.Body
                          let inner = List.head (mapsIn body["list"])
                          body["name"] <- "hook"
                          inner["n"] <- "hook"

                  sends """{"name":"hook","list":[{"n":"hook"}],"none":null}"""
                  equal (make ()) data)
          test "an explain record holds data of its own, with clean off too" (fun () ->
              for active in [ true; false ] do
                  let sdk = Driven(paths, [ "clean", mapOf [ "active", active ] ], respond)
                  let explain = Props()
                  let entity, _ = sdk.Run(sdk.Ops.Head, [], [ "explain", explain ])
                  let both = explained explain
                  equal [ record (); record () ] both
                  List.iter change both
                  equal (record ()) (entity.Data()))
          test "an explain record holds the entities that a list gave, with clean off" (fun () ->
              let listed () : obj = texted "application/json" """{ "items": [{ "id": "item0" }] }"""
              let client = once [ transport (fun _ _ -> listed ()); "clean", off ]

              client.GetRootCtx().Utility.FeatureHook <-
                  fun ctx name ->
                      if "PrePoint" = name then
                          ctx.Out["point"] <- mapOf (("method", "GET") :: ("parts", items [ "a" ]) :: paths)

              match entityWith client "list" with
              | None -> skip "no entity of this SDK has such an operation"
              | Some entity ->
                  let explain = Props()
                  let given = operateWith [ "explain", explain ] entity "list" [] :?> Collections.IEnumerable
                  let given = List.ofSeq (Seq.cast<obj> given)
                  let kept = explained explain |> List.last |> itemsIn
                  equal [ 1; 1 ] [ given.Length; kept.Length ]
                  check "another entity" (same given.Head kept.Head))
          test "an answer's json is asked once for each read" (fun () ->
              let asked = ref 0

              let counted () : obj =
                  let answer = texted "application/json" text

                  answer["json"] <-
                      box (fun () ->
                          asked.Value <- asked.Value + 1
                          readJson text)

                  answer

              let sdk = Driven(paths, [], counted)

              let reads: (unit -> obj) list =
                  [ fun () -> prop "items" (held "data" (sdk.Client.Direct [ "path", "b" ]))
                    fun () -> ((fst (sdk.Run sdk.Ops.Head)) :> IHeld).HeldData() ]

              for read in reads do
                  for _ in 1..3 do
                      asked.Value <- 0
                      let given = read ()
                      equal (record ()) given
                      change given
                      equal 1 asked.Value) ]

// ---- where the credential goes

let auths =
    /// The options of a client whose scheme has these values, and whether it is HTTP
    /// Basic. A first set of several schemes places each where the API declares it,
    /// and takes no auth.prefix.
    let pinned (values: obj list) (auth: (string * obj) list) : Props * bool =
        if not sets.IsEmpty && 1 < (mapsIn (held "scheme" sets.Head)).Length then
            skip "the first set of this SDK sends several schemes, each placed where the API declares it"

        match over (credential values) (mapOf [ "auth", mapOf auth ]) |> asGiven |> keyed placing with
        | None -> skip unkeyed
        | Some options -> options, schemeOf options |> Option.exists (held "kind" >> isText "basic")

    let coded (user: string) (password: string) : string =
        Convert.ToBase64String(Encoding.UTF8.GetBytes(user + ":" + password))

    let sent (basic: bool) : string = if basic then coded "K" "" else "K"

    let placed (values: obj list) (auth: (string * obj) list) : Placed option =
        let options, basic = pinned values auth
        placedBy (tester (pairs options)) (sent basic)

    let bag (place: Placed) (spec: Spec) : Props =
        if "query" = place.Bag then spec.Query else spec.Headers

    /// The spec after the auth step.
    let authed (options: Props) (fill: Context -> unit) : Spec =
        let client = tester (pairs options)
        let ctx = client.GetUtility().MakeContext (Props()) (client.GetRootCtx())
        ctx.Spec <- Spec null
        fill ctx
        client.GetUtility().PrepareAuth ctx

    /// Where this SDK places its credential. A public API places none, and then the
    /// auth step adds nothing to a request.
    let found () : Placed =
        match placed [ "K" ] [ "prefix", "Bearer" ] with
        | Some place -> place
        | None ->
            let spec = authed (fst (pinned [ "K" ] [ "prefix", "Bearer" ])) ignore
            equal [ Props(); Props() ] [ spec.Headers; spec.Query ]
            skip "this SDK places no credential"

    /// What stands there after the auth step of these options, over the caller's own.
    let standing (values: obj list) (auth: (string * obj) list) : obj =
        let place = found ()

        authed (fst (pinned values auth)) (fun ctx -> (bag place ctx.Spec)[place.Name] <- place.Pair + "stale")
        |> bag place
        |> held place.Name

    suite
        "pipeline: prepareAuth"
        [ test "a context without a spec is refused" (fun () ->
              let options, _ = pinned [ "K" ] []
              refused "auth_no_spec" (fun () -> authed options (fun ctx -> ctx.Spec <- null)) |> ignore)
          test "a scheme that takes a credential places it" (fun () ->
              let options, _ = pinned [ "K" ] [ "prefix", "Bearer" ]
              let takes = schemeOf options |> Option.exists (fun one -> 0 < (itemsIn (held "needs" one)).Length)
              let isPlaced (values: obj list) = (placed values [ "prefix", "Bearer" ]).IsSome
              equal (isPlaced [ "K" ]) (isPlaced [ "K"; "S" ])
              check "the scheme of this SDK takes a credential and places none" (isPlaced [ "K" ] || not takes))
          test "it goes where the API puts it: in a header after the prefix" (fun () ->
              let place = found ()
              let _, basic = pinned [ "K" ] []
              let joined = if "headers" = place.Bag && "" = place.Pair then "Bearer " else place.Pair
              equal (joined + sent basic) (standing [ "K" ] [ "prefix", "Bearer" ])
              equal (place.Pair + sent basic) (standing [ "K" ] [ "prefix", "" ]))
          test "where none is placed, the caller's own stays" (fun () ->
              let stale = found().Pair + "stale"
              equal stale (standing [ "" ] [ "prefix", "Bearer" ])
              equal stale (standing [] [ "prefix", "Bearer" ])
              equal stale (standing [ "K" ] [ "active", false ]))
          // A header's name has no case, the header that holds the cookies included; a
          // cookie's and a query parameter's name has one. A query argument gives way.
          test "it replaces the caller's of its name, and what a call passes stays" (fun () ->
              let place = found ()
              let options, basic = pinned [ "K" ] [ "prefix", "" ]
              let name = if "" = place.Pair then place.Name else place.Pair.TrimEnd '='
              let other = if upper name = name then lower name else upper name

              let kind, seed, want =
                  match place with
                  | { Bag = "query" } ->
                      "query",
                      mapOf [ "other", "1"; other, "2"; name, "stale" ],
                      mapOf [ "other", "1"; other, "2"; name, "K" ]
                  | { Pair = "" } ->
                      "header", mapOf [ "x-other", "1"; other, "stale" ], mapOf [ "x-other", "1"; name, sent basic ]
                  | _ ->
                      "cookie",
                      mapOf [ "Cookie", $"other=1; {other}=2; {name}=stale" ],
                      mapOf [ "cookie", $"other=1; {other}=2; {name}=K" ]

              for passed in [ false; true ] do
                  let spec =
                      authed options (fun ctx ->
                          ctx.Point <- mapOf [ "args", mapOf [ kind, items [ mapOf [ "name", "own"; "orig", name ] ] ] ]
                          ctx.Reqmatch <- mapOf [ if passed then "own", "stale" ]

                          for key, value in pairs seed do
                              (bag place ctx.Spec)[key] <- value)

                  equal (if passed && "query" <> kind then seed else want) (bag place spec))
          // Its password may be empty (RFC 7617): an API may take its key as the user.
          test "HTTP Basic sends the user with a blank password" (fun () ->
              if not (snd (pinned [ "K" ] [])) then
                  skip "this SDK's scheme is not HTTP Basic"

              let prefix: (string * obj) list = [ "prefix", "Basic" ]
              equal ("Basic " + coded "K" "S") (standing [ "K"; "S" ] prefix)
              equal ("Basic " + coded "K" "") (standing [ "K" ] prefix)
              equal ("Basic " + coded "K" "") (standing [ "K"; "" ] prefix)
              equal "stale" (standing [ ""; "S" ] prefix)) ]

// ---- what an operation takes from its arguments

let arguments =
    let queried (args: (string * obj) list) (reqmatch: (string * obj) list) : Props =
        let ctx = context "load" []
        ctx.Point <- mapOf [ "args", mapOf args ]
        ctx.Reqmatch <- mapOf reqmatch
        prepareQuery ctx

    // What the generated config holds for an update whose definition declares no body.
    let bodiless =
        let arg name orig kind = mapOf [ "name", name; "orig", orig; "kind", kind ]

        mapOf
            [ "method", "PUT"
              "parts", items [ "thing"; "{id}"; "seen" ]
              "params", items [ "id" ]
              "args",
              mapOf
                  [ "params", items [ arg "id" "id" "param" ]
                    "header", items [ arg "trace" "X-Trace" "header" ]
                    "query", items [ arg "full" "full" "query" ]
                    "path", items [ mapOf [ "name", "id" ] ] ]
              "transform", mapOf [ "req", "`reqdata`"; "res", "`body`" ]
              "body", mapOf [ "kind", "none" ] ]

    /// The parameters, the body and the headers of an update.
    let updated (data: (string * obj) list) (own: (string * obj) list) : obj list =
        let ctx = context "update" []
        ctx.Point <- bodiless
        ctx.Reqdata <- mapOf data
        ctx.Spec <- posting null

        if not own.IsEmpty then
            ctx.Ctrl.Headers <- mapOf own
            ctx.Spec.Headers <- mapOf own

        let values = prepareParams ctx
        ctx.Spec.Body <- prepareBody ctx
        [ values; ctx.Spec.Body; makeFetchDef(ctx)["headers"] ]

    let id = mapOf [ "id", "t1" ]

    suite
        "pipeline: prepareQuery and prepareBody"
        [ test "a path parameter and an action stay out of the query" (fun () ->
              let params' = [ "params", box (items [ mapOf [ "name", "id"; "kind", "param" ] ]) ]
              equal (mapOf [ "q", "x" ]) (queried params' [ "id", "i1"; "q", "x" ])
              equal (mapOf [ "q", "x" ]) (queried [ "params", Items() ] [ "$action", "go"; "q", "x" ]))
          test "a query argument goes out under its orig" (fun () ->
              let query = [ "query", box (items [ mapOf [ "name", "item_id"; "orig", "itemIds"; "kind", "query" ] ]) ]
              let sent = queried query [ "item_id", items [ "i1" ]; "q", "x" ]
              equal (mapOf [ "itemIds", items [ "i1" ]; "q", "x" ]) sent)
          test "an operation that declares no body sends its arguments without one" (fun () ->
              equal [ box id; null; Props() ] (updated [ "id", "t1"; "trace", "a1"; "full", true ] []))
          test "without a body, the content type that a call passes stays" (fun () ->
              let own = [ "Content-Type", box "text/plain" ]
              equal [ box id; null; mapOf own ] (updated [ "id", "t1" ] own))
          test "a name beyond the arguments is sent as the body" (fun () ->
              equal
                  [ box id; mapOf [ "note", "n" ]; mapOf [ "content-type", "application/json" ] ]
                  (updated [ "id", "t1"; "trace", "a1"; "note", "n" ] [])) ]

// ---- an answer and its body

let readers =
    let read (response: (string * obj) list) (result: (string * obj) list) (fill: Context -> unit) : Result =
        let ctx = context "load" []
        ctx.Response <- Response(mapOf response)
        ctx.Result <- Result(mapOf result)
        fill ctx
        resultBody ctx

    let cut () : obj = raise (IOException "cut off")
    let unread () : obj = readJson "no json"

    /// How an answer is read: what the load and the direct request make of it, and how
    /// often two of each ask for its json, without the cache and with it.
    let shapes: (string * (string * obj) list * (unit -> obj) * obj * int * int) list =
        let item () : obj = mapOf [ "id", "mock01" ]
        let done' (data: obj) : obj = items [ true; data; null ]
        let failed (code: string) : obj = items [ false; null; code ]

        [ "one that names no body", [], item, done' (item ()), 4, 2
          "a null body", [ "body", null ], item, done' null, 0, 0
          "a 204", [ "status", 204 ], item, done' null, 0, 0
          "no length", [ "headers", mapOf [ "Content-Length", "0" ] ], item, done' null, 0, 0
          "a json that fails", [], unread, failed "response_json_invalid", 4, 4
          "a body that is cut off", [], cut, failed "response_body_read", 4, 4
          "an HTTP failure", [ "status", 500 ], unread, failed "request_status", 4, 4
          "an HTTP failure that is cut off", [ "status", 500 ], cut, failed "request_status", 4, 4
          "an HTTP failure that names a body", [ "status", 500; "body", "x" ], unread, failed "request_status", 4, 4 ]

    let asked (cached: bool) () : unit =
        if cached && not (carries "cache") then
            skip "this SDK has no cache"

        for name, more, json, want, calls, stored in shapes do
            let count = ref 0

            let fetch _ _ : obj =
                let counted () =
                    count.Value <- count.Value + 1
                    json ()

                over (mapOf [ "status", 200; "statusText", "OK"; "headers", Props(); "json", box counted ]) (mapOf more)

            let client =
                once [ transport fetch; "feature", mapOf [ "cache", mapOf [ "active", cached; "ttl", 10000 ] ] ]

            for _ in 1..2 do
                let result = loaded client (kindOf "json")
                equal [ box name; want ] [ box name; items [ result.Ok; result.Body; codeOf result.Err ] ]
                let direct = client.Direct [ "path", "b" ]

                equal
                    [ box name; want ]
                    [ box name; items [ held "ok" direct; held "data" direct; codeOf (held "err" direct) ] ]

            equal [ box name; if cached then stored else calls ] [ box name; count.Value ]

    suite
        "pipeline: an answer and its body"
        [ test "headers left out are none" (fun () ->
              let ctx = context "load" []
              ctx.Response <- Response(mapOf [ "headers", null ])
              equal (Props()) (resultHeaders ctx).Headers)
          test "a null body is no content" (fun () ->
              let json () : obj = mapOf [ "a", 1 ]
              equal null (read [ "json", box json; "body", null ] [] ignore).Body)
          test "the JSON error of an operation that answers a file is read past a byte-order mark" (fun () ->
              let file (ctx: Context) =
                  ctx.Point <- mapOf [ "response", mapOf [ "kind", "raw"; "binary", true ] ]

              equal
                  (mapOf [ "id", "e1" ])
                  (read [ "status", 422; "stream", streamOf "\uFEFF{\"id\":\"e1\"}" ] [ "status", 422 ] file).Body)
          // The body is cleaned before the bound, so a value that it splits leaves no part.
          test "a registered value is masked in the agent, and across the bound of the preview" (fun () ->
              let secret = "PIPELINE-SECRET-a1b2c3d4e5f6"

              let masked (ctx: Context) =
                  ctx.CleanCfg <- makeCleanConfig (over (cleanDefaults ()) (mapOf [ "mask", "[redacted]"; "min", 4 ]))
                  cleanAdd ctx secret
                  ctx.Spec.Headers["user-agent"] <- "Probe " + secret

              let text = String('x', 150) + secret + String('y', 100)
              let html = mapOf [ "content-type", "text/html" ]

              let err =
                  (read
                      [ "status", 200; "headers", html; "body", text; "unreadable", true; "json", box (fun () -> null) ]
                      [ "status", 200; "headers", html ]
                      masked)
                      .Err

              equal "response_content_type" (codeOf err)
              contains "user-agent Probe [redacted]" err.Message
              contains ("body: " + String('x', 150) + "[redacted]") err.Message
              lacks (secret.Substring(0, 8)) err.Message)
          test "an answer is read by its json, unless it says that it has no body" (asked false)
          test "it is read the same through the cache" (asked true) ]

// ---- a real connection

let private zip (data: byte[]) : byte[] =
    use held = new MemoryStream()
    let gzip = new GZipStream(held, CompressionLevel.Optimal)
    gzip.Write(data, 0, data.Length)
    gzip.Dispose()
    held.ToArray()

/// An answer of 200 with these headers, and the bytes that its connection ends with.
let private ending (headers: (string * string) list) (sent: byte[]) : Answer =
    fun stream ->
        send stream (head 200 headers)
        stream.Write sent

let private deflated (data: byte[]) : byte[] =
    use held = new MemoryStream()
    let deflate = new ZLibStream(held, CompressionMode.Compress)
    deflate.Write(data, 0, data.Length)
    deflate.Dispose()
    held.ToArray()

/// Each way that an answer with this text ends: what its headers say of its length,
/// what is sent of its body, and whether that is all.
let private endings (text: string) : (string * (string * string) list * byte[] * bool) list =
    let data = Encoding.UTF8.GetBytes text
    let half (data: byte[]) = Array.truncate (data.Length / 2) data
    let latin (text: string) = Encoding.Latin1.GetBytes text
    let chunk (data: byte[]) = Array.concat [ latin (data.Length.ToString "x" + "\r\n"); data; latin "\r\n" ]
    let gzip = zip data
    let less (count: int) = Array.truncate (gzip.Length - count) gzip
    let members = Array.append (zip (half data)) (zip (Array.skip (data.Length / 2) data))
    let length (data: byte[]) = "Content-Length", string data.Length
    let chunked = "Transfer-Encoding", "chunked"
    let coded = "Content-Encoding", "gzip"

    [ "at its length", [ length data ], data, true
      "at its last chunk", [ chunked ], Array.append (chunk data) (latin "0\r\n\r\n"), true
      "at the end of its connection", [], data, true
      "at the end of its gzip data", [ coded; length gzip ], gzip, true
      "at the end of its second gzip member", [ coded; length members ], members, true
      "short of its length", [ length data ], half data, false
      "between two chunks", [ chunked ], chunk (half data), false
      "inside a chunk", [ chunked ], half (chunk data), false
      "short of its gzip data's length", [ coded; length gzip ], half gzip, false
      for count in [ 1; 4; 8; 9; gzip.Length / 2; gzip.Length - 12 ] do
          $"{count} bytes short of its gzip data", [ coded; length (less count) ], less count, false
      "inside its gzip data, at the end of its connection", [ coded ], half gzip, false ]

let connections =
    suite
        "pipeline: an answer over a connection"
        [ test "one that breaks off is a failed read, and never a whole answer" (fun () ->
              let record = mapOf [ "id", "mock01"; "title", String('x', 300) ]
              let lines = String.replicate 40 "data: one\n\n"

              let kinds: (string * string * obj) list =
                  [ "application/json", StructUtils.jsonify (record, 0), record
                    "text/event-stream", lines, mapOf [ RawBody, lines ] ]

              let read =
                  [ for media, text, want in kinds do
                        for form, headers, sent, whole in endings text do
                            use origin = new Origin(fun _ -> ending (("Content-Type", media) :: headers) sent)
                            let client = once [ "base", origin.Base ]
                            let result = loaded client (kindOf "json")
                            let direct = client.Direct [ "path", "a" ]
                            let codes = [ codeOf result.Err; codeOf (held "err" direct) ]

                            let isRight =
                                if whole then
                                    result.Ok && alike want result.Body && isTrue (held "ok" direct)
                                else
                                    not result.Ok
                                    && isFalse (held "ok" direct)
                                    && List.forall ((=) "response_body_read") codes

                            whole, (if isRight then None else Some $"{media} that ends {form}: {show codes}") ]

              let wrong = List.choose snd read
              let count = read |> List.filter fst |> List.length
              printfn $"answers: {count} whole and {read.Length - count} cut short, {wrong.Length} misread"
              equal [] wrong)
          // An answer to HEAD states a length, but has no body.
          test "a server hears the method that a direct request names" (fun () ->
              let methods = [ "HEAD"; "OPTIONS"; "PURGE" ]

              let answer (asked: Asked) =
                  ending
                      [ "Content-Type", "application/json"; "Content-Length", "11"; "X-Asked", asked.Method ]
                      (if "HEAD" = asked.Method then [||] else Encoding.UTF8.GetBytes """{"id":"e1"}""")

              use origin = new Origin(answer)
              let client = once [ "base", origin.Base; "allow", mapOf [ "method", Items(Seq.map box methods) ] ]
              let ask (method: string) = client.Direct [ "path", "a"; "method", method ]

              for method in methods do
                  let res = ask method
                  let asked = propAt [ "headers"; "x-asked" ] res
                  equal [ box true; 200; method ] [ held "ok" res; held "status" res; asked ]
                  equal (if "HEAD" = method then null else mapOf [ "id", "e1" ]) (held "data" res)

              let refusal = held "err" (ask "TRACE")
              equal "spec_method_allow" (codeOf refusal)
              contains "\"HEAD,OPTIONS,PURGE\"" (refusal :?> exn).Message
              equal methods [ for asked in origin.Asked -> asked.Method ]
              printfn $"""methods: {String.concat ", " methods} went out as given, and TRACE was refused""") ]

// ---- an event stream

let private events = "text/event-stream"
let private eventText = "event: ping\ndata: {\"id\": \"e1\"}\n\ndata: [DONE]\n\n"
let private thing = mapOf [ "id", "e1" ]

/// What the SDK's own transport makes of an answer with this text, and the JSON
/// that the text is, if it is one.
let private heard (status: int) (media: string) (text: string) (record: obj) : Props =
    mapOf
        [ "status", status
          "statusText", (if status < 400 then "OK" else "ERR")
          "headers", mapOf [ "content-type", media ]
          "json", box (fun () -> record)
          "body", text
          "unreadable", isNull record && "" <> text ]

let private answering (res: Props) (options: (string * obj) list) : ProjectNameSDK =
    let fetcher = fun (_: Context) (_: string) (_: Props) -> box res
    once (("utility", mapOf [ "fetcher", box fetcher ]) :: options)

/// An operation step by step, whose point names a path of the answer.
let private stepped (opname: string) (res: Props) (options: (string * obj) list) : Context =
    let sdk = answering res options
    let ctx = sdk.GetUtility().MakeContext (mapOf [ "opname", opname ]) (sdk.GetRootCtx())
    ctx.Op <- Operation(mapOf [ "name", opname ])

    ctx.Point <-
        mapOf
            [ "response", mapOf [ "kind", "json"; "media", "application/json" ]
              "transform", mapOf [ "res", "`body.item`" ] ]

    ctx.Spec <- posting null
    makeRequest ctx |> ignore
    makeResponse ctx |> ignore
    makeResult ctx |> ignore
    ctx

let private textRecord (text: string) : Props = mapOf [ RawBody, text ]

/// A body whose read fails.
type private Cut(raised: exn, read: unit -> unit) =
    inherit MemoryStream([| 1uy |])

    override _.Read(_: byte[], _: int, _: int) : int =
        read ()
        raise raised

    override _.Read(_: Span<byte>) : int =
        read ()
        raise raised

let streams =
    suite
        "pipeline: an event stream"
        [ test "its text is the record, which no transform of the answer reads" (fun () ->
              for op, media in
                  [ "load", events
                    "create", events + "; charset=utf-8"
                    "update", "TEXT/Event-Stream"
                    "patch", events + ";x=y"
                    "remove", events ] do
                  let result = (stepped op (heard 200 media eventText null) []).Result
                  check $"{op}: {result.Err}" result.Ok
                  equal eventText result.Text
                  equal (textRecord eventText) result.Resdata)
          test "an empty one is an empty text, and a 204 has none" (fun () ->
              for status, want in [ 200, textRecord ""; 204, null ] do
                  let result = (stepped "load" (heard status events "" null) []).Result
                  check $"{result.Err}" result.Ok
                  equal want result.Resdata)
          // A server may send plain JSON under this type.
          test "a body that is one JSON value is its record" (fun () ->
              let res = heard 200 events "{\"item\": {\"id\": \"e1\"}}" (mapOf [ "item", thing ])
              equal thing (stepped "load" res []).Result.Resdata)
          test "a stream that a transport hands over is read once" (fun () ->
              for text, want in [ eventText, box (textRecord eventText); "{\"item\": {\"id\": \"e1\"}}", thing ] do
                  let res = heard 200 events "" null
                  res["json"] <- box (fun () -> (raise (FormatException "read twice"): obj))
                  res["body"] <- streamOf text
                  let result = (stepped "load" res []).Result
                  check $"{result.Err}" result.Ok
                  equal text result.Text
                  equal want result.Resdata)
          test "a list, another type and a failed status keep their errors" (fun () ->
              for op, status, media, code in
                  [ "list", 200, events, "response_content_type"
                    "load", 200, "text/html", "response_content_type"
                    "load", 200, "text/plain", "response_content_type"
                    "load", 401, events, "request_status" ] do
                  let result = (stepped op (heard status media eventText null) []).Result
                  check $"{op} of {media} is ok" (not result.Ok)
                  equal code (codeOf result.Err)
                  contains "body: event: ping" result.Err.Message)
          test "only a transport's JSON failure falls back to the text" (fun () ->
              for failure, code in
                  [ JsonException "unexpected d" :> exn, null
                    IOException "reset", "response_body_read"
                    ProjectNameError("caller_refused", "refused", null), "caller_refused" ] do
                  let res = heard 200 events eventText null
                  res["json"] <- box (fun () -> (raise failure: obj))
                  let result = (stepped "load" res []).Result
                  equal code (codeOf result.Err)
                  equal (if isNull code then textRecord eventText else null) result.Resdata)
          test "a cleaned copy masks a secret in it, and calls it no file" (fun () ->
              let secret = "PIPELINE-STREAM-a1b2c3d4e5f6"
              let clean = mapOf [ "values", items [ secret ]; "mask", "[redacted]" ]
              let ctx = stepped "load" (heard 200 events $"data: {secret}\n\n" null) [ "clean", clean ]
              equal (textRecord "data: [redacted]\n\n") (ctx.Utility.Clean ctx ctx.Result.Body))
          test "a direct call answers its text as the data" (fun () ->
              let ask (res: Props) =
                  (answering res []).Direct [ "method", "POST"; "path", "thing"; "body", [ "stream", true ] ]

              for text in [ eventText; "" ] do
                  let res = ask (heard 200 (events + "; charset=utf-8") text null)

                  equal
                      [ box true; text; text; false ]
                      [ held "ok" res; held "data" res; held "text" res; res.ContainsKey "err" ]

              equal thing (held "data" (ask (heard 200 events "{\"id\": \"e1\"}" thing)))

              for status, media, code in
                  [ 200, "text/html", "response_content_type"; 401, events, "request_status" ] do
                  let res = ask (heard status media eventText null)
                  let err = held "err" res :?> ProjectNameError
                  equal [ box false; code; status ] [ held "ok" res; err.Code; err.Status ])
          test "a failed GraphQL request gives the code of the kind that its server names" (fun () ->
              for first, code, missing in
                  [ mapOf [ "type", "NOT_FOUND"; "message", "No such thing" ], "request_notfound", true
                    mapOf [ "extensions", mapOf [ "code", "THROTTLED" ]; "message", "Too fast" ],
                    "request_ratelimit",
                    false
                    mapOf [ "message", "No kind" ], "request_graphql", false ] do
                  let body = mapOf [ "data", null; "errors", listOf [ first ] ]
                  let res = (answering (heard 200 "application/json" "{}" body) []).Graphql "query { a }"
                  let err = held "err" res :?> ProjectNameError
                  equal [ box false; code; 200; missing ] [ held "ok" res; err.Code; err.Status; err.NotFound ]
                  equal $"""ProjectNameSDK: graphql: {held "message" first}""" err.Message) ]

// ---- a text, and the bound of it

let private most = 64

/// The media types that a call answers as text, and what its point declares: one of
/// its own only in an SDK that has such an operation's reader.
let private texts: (string * string) list =
    [ events, "json"
      if makeUtility().Codec.ContainsKey "raw" then
          "text/vtt", "raw" ]

/// Whether the client of a connection left within five seconds.
let private isLeft (stream: Stream) : bool =
    stream.ReadTimeout <- 5000

    try
        stream.ReadByte() < 0
    with :? IOException as err ->
        match err.InnerException with
        | :? SocketException as err -> SocketError.TimedOut <> err.SocketErrorCode
        | _ -> true

/// An answer that its server does not end, and whether its client left then.
let private stalling (status: int) (left: TaskCompletionSource<bool>) headers (sent: byte[]) : Answer =
    fun stream ->
        send stream (head status headers)
        stream.Write sent
        left.SetResult(isLeft stream)

let private holding = stalling 200

let private bound (origin: Origin) : ProjectNameSDK =
    once [ "base", origin.Base; "limit", mapOf [ "buffer", most ] ]

let bounds =
    suite
        "pipeline: a text and limit.buffer"
        [ test "a text that fits arrives whole, and one that is longer is refused" (fun () ->
              for size, code in [ most, null; most + 1, "response_too_large" ] do
                  let text = String('x', size)
                  let limit = [ "limit", box (mapOf [ "buffer", most ]) ]
                  let result = (stepped "load" (heard 200 events text null) limit).Result
                  equal code (codeOf result.Err)
                  equal (if isNull code then textRecord text else null) result.Resdata)
          test "one that fits arrives whole over a connection, plain or encoded" (fun () ->
              let text = String('y', most)
              let data = Encoding.UTF8.GetBytes text

              for media, kind in texts do
                  for coding, sent in [ "identity", data; "gzip", zip data; "deflate", deflated data ] do
                      let length = "Content-Length", string sent.Length
                      let headers = [ "Content-Type", media; "Content-Encoding", coding; length ]
                      use origin = new Origin(fun _ -> ending headers sent)
                      let result = loaded (bound origin) (kindOf kind)
                      equal null (codeOf result.Err)
                      equal (textRecord text) result.Body)
          test "a longer one is let go before its server ends it" (fun () ->
              let text = String('x', most + 1)
              let data = Encoding.UTF8.GetBytes text
              let packed = zip data

              [ for media, kind in texts do
                    for headers, sent in
                        [ [], data
                          [ "Transfer-Encoding", "chunked" ], Encoding.UTF8.GetBytes $"{most + 1:x}\r\n{text}\r\n"
                          [ "Content-Length", string (most + 1) ], [||]
                          [ "Content-Encoding", "gzip"; "Content-Length", string (packed.Length + 1) ], packed ] do
                        Task.Run(fun () ->
                            let left = TaskCompletionSource<bool>()
                            use origin = new Origin(fun _ -> holding left (("Content-Type", media) :: headers) sent)
                            equal "response_too_large" (codeOf (loaded (bound origin) (kindOf kind)).Err)
                            check $"{media} {headers}: the connection stayed open" left.Task.Result) ]
              |> Array.ofList
              |> Task.WaitAll)
          test "a server that goes on is heard to one byte past the bound" (fun () ->
              let last = 2000
              let line = "data: one\n\n"
              let sent = ref 0
              let left = TaskCompletionSource<unit>()

              let goingOn: Answer =
                  fun stream ->
                      try
                          send stream (head 200 [ "Content-Type", events; "Transfer-Encoding", "chunked" ])

                          while sent.Value < last do
                              sent.Value <- sent.Value + 1
                              send stream $"{line.Length:x}\r\n{line}\r\n"
                              Thread.Sleep 2
                      finally
                          left.SetResult()

              use origin = new Origin(fun _ -> goingOn)
              equal "response_too_large" (codeOf (loaded (bound origin) (kindOf "json")).Err)
              check "the connection stayed open" (left.Task.Wait 5000)
              check $"the server sent on to chunk {sent.Value}" (sent.Value < last / 4)
              printfn $"event stream: let go past {most} byte(s), at chunk {sent.Value} of {last}"

              // One that states a length past the bound is not waited for.
              let gone = TaskCompletionSource<bool>()
              let stated = [ "Content-Type", events; "Content-Length", "1000" ]
              use silent = new Origin(fun _ -> holding gone stated (Encoding.UTF8.GetBytes line))
              let refused = (loaded (bound silent) (kindOf "json")).Err
              equal "response_too_large" (codeOf refused)
              contains "of 1000 bytes exceeds" refused.Message
              check "the connection stayed open" gone.Task.Result)
          test "a direct call reads an event stream whole" (fun () ->
              let text = String.replicate 40 "data: one\n\n"
              let sent = Encoding.UTF8.GetBytes("\uFEFF" + text)
              use origin = new Origin(fun _ -> bytes 200 [ "Content-Type", events ] sent)
              let res = (bound origin).Direct [ "path", "a" ]
              equal [ null; box true; text; text ] [ held "err" res; held "ok" res; held "data" res; held "text" res ])
          test "a read that fails is a failed read, or a cancelled call" (fun () ->
              let cut = IOException "the connection is gone"

              for cancel, code in [ false, "response_body_read"; true, "request_aborted" ] do
                  use signal = new CancellationTokenSource()
                  let sdk = once []
                  let ctrl = mapOf [ "signal", signal.Token ]
                  let ctx = sdk.GetUtility().MakeContext (mapOf [ "ctrl", ctrl ]) (sdk.GetRootCtx())
                  let body = new Cut(cut, (if cancel then signal.Cancel else ignore))
                  let res = Response(mapOf [ "status", 200; "headers", Props(); "body", body ])
                  let err = refused code (fun () -> readText ctx res)
                  check "another cause" (same (if cancel then null else cut) err.Cause))
          // The cache then needs no reading of its own for a miss.
          test "an answer of the SDK's own transport holds what it read of its text" (fun () ->
              for text in [ "{\"id\":\"item0\"}"; "" ] do
                  use origin = new Origin(fun _ -> json 200 text)
                  let sdk = once [ "base", origin.Base ]
                  let ctx = sdk.GetUtility().MakeContext (Props()) (sdk.GetRootCtx())
                  let res = fetcher ctx origin.Base (mapOf [ "method", "GET"; "headers", Props() ]) |> asProps
                  check "the text is to be read again" (TextJson.IsUnread res)
                  equal (readJson text) ((held "json" res :?> (unit -> obj)) ())
                  check "a value that was taken may have changed" (not (TextJson.IsUnread res))) ]

// ---- a cancel

/// How a call fails whose signal is cancelled after so long.
let private cancelledAt (ms: int) (call: (string * obj) list -> obj) : string =
    use source = new CancellationTokenSource(ms)
    let took = Stopwatch.StartNew()
    let err = call [ "signal", source.Token ]
    check $"it took {took.ElapsedMilliseconds} ms" (took.ElapsedMilliseconds < 2000L)
    codeOf err

let private loading (response: Props) (client: ProjectNameSDK) (ctrl: (string * obj) list) : obj =
    (loadedWith ctrl client response).Err

let private fetching (client: ProjectNameSDK) (ctrl: (string * obj) list) : obj =
    held "err" (client.Direct [ "path", "a"; "ctrl", mapOf ctrl ])

let private streaming (media: string) (body: Stream) : ProjectNameSDK =
    answering (mapOf [ "status", 200; "headers", mapOf [ "content-type", media ]; "body", body ]) []

let cancels =
    suite
        "pipeline: an answer whose call is cancelled"
        [ test "is not asked for where it was cancelled before" (fun () ->
              let sent = ref 0

              let fetch (_: string) (_: Props) : obj =
                  Interlocked.Increment sent |> ignore
                  answer 200 [] null

              let client = once [ transport fetch ]

              for call in [ loading (kindOf "json") client; fetching client ] do
                  equal "request_aborted" (codeOf (call [ "signal", CancellationToken true ]))

              equal 0 sent.Value)
          test "is given up while its server stalls, and its connection with it" (fun () ->
              let data = Encoding.UTF8.GetBytes(StructUtils.jsonify (mapOf [ "id", String('y', 400) ], 0))
              let file = mapOf [ "kind", "raw"; "binary", true ]

              let calls =
                  [ for status in [ 200; 500 ] do
                        status, "application/json", loading (kindOf "json")
                        status, "application/json", fetching

                    500, "text/plain", loading file

                    for media, kind in texts do
                        200, media, loading (kindOf kind) ]

              let cases =
                  List.allPairs calls [ "identity", data; "gzip", zip data; "deflate", deflated data ]

              let stalls ((status, media, call), (coding, sent: byte[])) =
                  let left = TaskCompletionSource<bool>()

                  let headers =
                      [ "Content-Type", media; "Content-Encoding", coding; "Content-Length", string sent.Length ]

                  let half = Array.truncate (sent.Length / 2) sent
                  use origin = new Origin(fun _ -> stalling status left headers half)
                  equal "request_aborted" (cancelledAt 200 (call (once [ "base", origin.Base ])))
                  check $"{status} {media} {coding}: the connection stayed open" left.Task.Result

              equal [] (crowd cases.Length (fun n -> stalls cases[n - 1])))
          test "is given up though its body hears no signal, and let go once" (fun () ->
              for media, kind in texts do
                  let body = new Source("x", stalls = true)
                  equal "request_aborted" (cancelledAt 50 (loading (kindOf kind) (streaming media body)))
                  soon (fun () -> 0 < body.Released)
                  Thread.Sleep 10
                  equal 1 body.Released)
          test "is not whole where its body ends because of it" (fun () ->
              for media, kind in texts do
                  use source = new CancellationTokenSource()
                  let client = streaming media (new Source("x", ends = (fun _ -> source.Cancel())))
                  equal "request_aborted" (codeOf (loading (kindOf kind) client [ "signal", source.Token ])))
          // A decoder that is freed in use ends the program.
          test "is let go only once no read is inside it" (fun () ->
              for media, kind in texts do
                  use source = new CancellationTokenSource()
                  let released = TaskCompletionSource<int>()

                  let busy (body: Source) =
                      source.Cancel()
                      Thread.Sleep 50
                      released.SetResult body.Released

                  let body = new Source("x", ends = busy)
                  let client = streaming media body
                  equal "request_aborted" (codeOf (loading (kindOf kind) client [ "signal", source.Token ]))
                  equal 0 released.Task.Result
                  soon (fun () -> 1 = body.Released))
          test "ends at any moment of its decoding" (fun () ->
              let data = Encoding.UTF8.GetBytes("\"" + String('x', 20000000) + "\"")
              let packed = [ "gzip", zip data; "deflate", deflated data ]
              let aborted = ref 0

              let decode (n: int) =
                  let coding, sent = packed[n % 2]
                  let headers = [ "Content-Type", "application/json"; "Content-Encoding", coding ]
                  use origin = new Origin(fun _ -> bytes 200 headers sent)
                  let client = once [ "base", origin.Base ]

                  for round in 1..12 do
                      match cancelledAt (1 + (round * 7 + n) % 30) (fetching client) with
                      | null -> ()
                      | code ->
                          equal "request_aborted" code
                          Interlocked.Increment aborted |> ignore

              equal [] (crowd 4 decode)
              printfn $"decoding: {aborted.Value} of 48 answer(s) cancelled"
              check "none was cancelled" (0 < aborted.Value)) ]
