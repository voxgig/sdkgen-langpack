// ProjectName SDK test: every utility against the corpus that all targets share.

module ProjectNameSdk.Test.PrimaryUtilityTest

open System
open System.IO
open System.Text
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

// Sections that the corpus leaves empty on purpose.
let private pending =
    [ "fetcher"; "makeFetchDef"; "makeResult"; "featureAdd"; "featureHook"; "featureInit" ]

let private sdk = lazy ProjectNameSDK.TestSDK()

// What a case that gives no option expects: this SDK's own defaults, which its
// project may set.
let rec private ownDefaults (expected: Props) (spec: obj) : Props =
    mapOf
        [ for kv in expected ->
              let own = prop kv.Key spec

              kv.Key,
              match kv.Value with
              | :? Props as below -> box (ownDefaults below own)
              | _ -> own ]

/// The options that a case gives, where this SDK sets them, with what makeOptions
/// returns, and an error that names an option by a former name.
let private translate (name: string) (section: Props) : unit =
    match propAt [ "DEF"; "setup" ] section with
    | :? Props as setup ->
        for key in List.ofSeq setup.Keys do
            setup[key] <- translated (asProps setup[key])
    | _ -> ()

    for group in List.ofSeq section.Values do
        for case in mapsIn (prop "set" group) do
            for path in [ [ "ctx" ]; [ "in" ]; [ "in"; "config" ] ] do
                match asProps (propAt (path @ [ "options" ]) case) with
                | null -> ()
                | options -> (propAt path case :?> Props)["options"] <- translated options

            match propAt [ "match"; "out" ] case with
            | :? Props as out when "makeOptions" = name ->
                let given =
                    [ [ "in"; "options" ]; [ "in"; "config"; "options" ] ]
                    |> List.exists (fun path -> 0 < (shallow (propAt path case)).Count)

                let out = translated out
                (case["match"] :?> Props)["out"] <- if given then out else ownDefaults out SdkSchema.optspec
            | _ -> ()

            match held "err" case with
            | :? string as text -> case["err"] <- renamedText text
            | _ -> ()

let private primary =
    lazy
        (let pack = corpus testJson "primary"

         for kv in pack.Spec :?> Props do
             match kv.Value with
             | :? Props as section -> translate kv.Key section
             | _ -> ()

         pack)

let private sectionOf (name: string) : Props =
    match prop name primary.Value.Spec with
    | :? Props as section -> section
    | _ -> failwith $"the corpus has no section {name}: check the name against .sdk/test/primary/"

/// Runs one set, and says how many of its cases ran.
let private runset (label: string) (set: obj) (call: obj list -> obj) : unit =
    let ran = ref 0

    primary.Value.RunSet(
        set,
        subject (fun args ->
            ran.Value <- ran.Value + 1
            call args)
    )

    let cases = itemsIn (prop "set" set)
    printfn $"primary.{label}: ran {ran.Value} of {cases.Length} case(s)"

/// Runs a section, which must have cases but where the corpus says that it has none.
let private section (name: string) (call: obj list -> obj) : unit =
    let set = prop "basic" (sectionOf name)
    check $"the corpus section {name} has no basic.set list" ((prop "set" set) :? Items)
    check $"the corpus section {name} is empty" (List.contains name pending || 0 < (itemsIn (prop "set" set)).Length)
    runset name set call

/// A call on a case's context, which the case's match reads after it.
let private onContext (client: ProjectNameSDK) (call: Context -> obj list -> obj) (args: obj list) : obj =
    let given = asProps args.Head |> orElse Props
    let ctx = contextOf client given

    try
        call ctx args.Tail
    finally
        writeBack ctx given

let private contexts (name: string) (call: Context -> obj) : unit =
    section name (onContext sdk.Value (fun ctx _ -> call ctx))

// --- where the credential goes

/// The bag that prepareAuth puts a client's credential in, its name there, and
/// the lead-in of a cookie.
type private Placed = { Bag: string; Name: string; Pair: string }

let private placed (client: ProjectNameSDK) (key: string) : Placed option =
    let ctx = client.GetUtility().MakeContext (Props()) (client.GetRootCtx())
    ctx.Spec <- Spec null
    client.GetUtility().PrepareAuth ctx |> ignore

    [ for bag, values in [ "headers", ctx.Spec.Headers; "query", ctx.Spec.Query ] do
          for kv in values do
              let text = textOf kv.Value

              { Bag = bag
                Name = kv.Key
                Pair = if "cookie" = kv.Key && text.EndsWith key then text.Substring(0, text.Length - key.Length) else "" } ]
    |> List.tryHead

/// The corpus states the credential as the authorization header. That entry alone
/// moves to where this SDK puts it.
let rec private retarget (placed: Placed) (node: obj) : obj =
    match node with
    | :? Items as list -> Items(list |> Seq.map (retarget placed))
    | :? Props as map ->
        let out =
            mapOf
                [ for kv in map ->
                      kv.Key,
                      match kv.Value with
                      | :? Props as headers when "headers" = kv.Key -> box (SdkOption.without [ "authorization" ] headers)
                      | value -> retarget placed value ]

        match propAt [ "headers"; "authorization" ] map with
        | null -> ()
        | value ->
            let bag = shallow (held placed.Bag out)
            bag[placed.Name] <- if "" = placed.Pair then value else box (placed.Pair + textOf value)
            out[placed.Bag] <- bag

        out
    | _ -> node

let private auth () : unit =
    if isNull (held "auth" (atHome (asProps (held "options" config)))) then
        skip "this SDK's config declares no auth, so it places no credential"

    // The case sends its key as given: a scheme that encodes or signs it cannot.
    let setup = asProps (propAt [ "DEF"; "setup"; "a" ] (sectionOf "prepareAuth")) |> orElse Props

    let options =
        match keyed raw setup with
        | Some options -> options
        | None -> skip (if (keyed placing setup).IsNone then unkeyed else unraw)

    let client = ProjectNameSDK.TestSDK([], pairs (atPath options))

    let key =
        options
        |> schemeOf
        |> Option.map slotIds
        |> Option.defaultValue []
        |> List.tryHead
        |> Option.map (fun id -> textOf (SdkOption.walk (pathOf id) options))

    match placed client (Option.defaultValue "" key) with
    | None -> failwith "prepareAuth placed no credential in headers or query"
    | Some placed ->
        runset
            "prepareAuth"
            (retarget placed (prop "basic" (sectionOf "prepareAuth")))
            (onContext client (fun ctx _ ->
                // The client's own option table, scheme and all.
                ctx.Optable <- client.GetRootCtx().Optable
                client.GetUtility().PrepareAuth ctx |> ignore
                null))

// --- the codecs

/// A set of a codec. One that this project's corpus has not pulled yet is
/// skipped, and so is one of a codec that this SDK was generated without.
let private codec (name: string) (kind: string) (needed: string) (call: obj list -> obj) () : unit =
    if "" <> needed && isNull (held needed (sdk.Value.GetUtility().Codec)) then
        skip $"this SDK was generated without a {needed} codec"

    match prop kind (sectionOf name) with
    | :? Props as set ->
        check $"the corpus section {name}.{kind} is empty" (not (List.isEmpty (itemsIn (held "set" set))))
        runset (name + "." + kind) set call
    | _ -> skip $"this project's test.json has no {name}.{kind} section"

/// `source$` is a source of bytes, and `bytes$` bytes: both Latin-1.
let rec private sourced (value: obj) : obj =
    match value with
    | :? Items as list -> Items(list |> Seq.map sourced)
    | :? Props as map ->
        match held "source$" map, held "bytes$" map with
        | (:? string as text), _ ->
            BinarySource.Bytes(
                Encoding.Latin1.GetBytes text,
                ?name = Option.ofObj (textOr null (held "name" map)),
                ?mediatype = Option.ofObj (textOr null (held "type" map))
            )
        | _, (:? string as text) -> Encoding.Latin1.GetBytes text
        | _ -> mapOf [ for kv in map -> kv.Key, sourced kv.Value ]
    | _ -> value

let private latin1 (ctx: Context) (body: obj) : obj =
    let read (stream: Stream) =
        use held = new MemoryStream()
        stream.CopyTo held
        Encoding.Latin1.GetString(held.ToArray())

    match body with
    | :? (byte[]) as data -> Encoding.Latin1.GetString data
    | :? BinarySource as source -> Encoding.Latin1.GetString source.Data
    | :? BodyPlan as plan -> read (plan.Open ctx)
    | :? Stream as stream -> read stream
    | _ -> body

let private body =
    onContext sdk.Value (fun ctx _ ->
        ctx.Utility <- sdk.Value.GetUtility()
        ctx.Utility.MultipartBoundary <- fun _ -> "BOUNDARY"
        ctx.Reqdata <- sourced ctx.Reqdata :?> Props
        ctx.Reqmatch <- sourced ctx.Reqmatch :?> Props
        ctx.Spec <- Spec null
        let sent = latin1 ctx (ctx.Utility.PrepareBody ctx)

        mapOf
            [ match held "content-type" ctx.Spec.Headers with
              | null -> ()
              | mediatype -> "type", mediatype
              "body", sent ])

// --- clean

// The settings that a case is written for, whatever this project sets.
let private cleaning =
    mapOf
        [ "active", true
          "hint", 0
          "keys",
          listOf
              [ "key"; "secret"; "token"; "refresh"; "password"; "passwd"; "authorization"; "cookie"; "credential"; "signature" ]
          "mask", "[redacted]"
          "min", 4 ]

/// A call that holds what a case says: its client's clean settings, the places of
/// its entity's links, the entity's data, and the answer.
let private holding (given: Props) : Context =
    let clean = over cleaning (shallow (held "clean" given))
    let client = ProjectNameSDK.TestSDK([], pairs (translated (mapOf [ "clean", clean ])))

    let case =
        over
            given
            (mapOf
                [ "config", mapOf [ "entity", mapOf [ "file", mapOf [ "links", held "links" given ] ] ]
                  "entity", mapOf [ "name", "file"; "data", held "data" given ] ])

    let ctx = contextOf sdk.Value case
    ctx.CleanCfg <- client.GetRootCtx().CleanCfg
    ctx

let private cleanHeld (args: obj list) : obj =
    let given = args.Head :?> Props
    sdk.Value.GetUtility().Clean (holding given) (held "value" given)

// --- direct checks

/// A context of a call, with an endpoint and a match.
let private call () : Context =
    let client = sdk.Value
    let ctx = client.GetUtility().MakeContext (mapOf [ "opname", "load" ]) (client.GetRootCtx())

    ctx.Point <-
        props
            [ "parts", [ "items"; "{id}" ]
              "args", props [ "params", items [ props [ "name", "id"; "reqd", true ] ] ]
              "params", [ "id" ]
              "alias", Props()
              "select", Props()
              "active", true
              "transform", Props() ]

    ctx.Match <- mapOf [ "id", "item01" ]
    ctx.Reqmatch <- mapOf [ "id", "item01" ]
    ctx

let private sent (body: obj) : Props =
    let ctx = call ()

    ctx.Spec <-
        Spec(
            mapOf
                [ "base", "http://localhost:8080"
                  "path", "items"
                  "method", "POST"
                  "step", "start"
                  "body", body ]
        )

    ctx.Utility.MakeFetchDef ctx

/// A feature that runs a function where it is initialised.
type private Started(name: string, active: bool, run: unit -> unit) as this =
    inherit BaseFeature()

    do
        this.Name <- name
        this.Active <- active

    override _.Init(_, _) = run ()

type Hooked(run: unit -> unit) =
    inherit BaseFeature()
    member _.TestHook(_: Context) : unit = run ()

let private initialised (active: bool) : bool =
    let client = ProjectNameSDK.TestSDK()
    let ctx = client.GetUtility().MakeContext (Props()) (client.GetRootCtx())

    // Options of its own, read as given: a context with no table.
    ctx.Optable <- null
    ctx.Options <- atPath (props [ "feature", props [ "startfeat", [ "active", active ] ] ])
    let ran = ref false
    ctx.Utility.FeatureInit ctx (Started("startfeat", active, (fun () -> ran.Value <- true)))
    ran.Value

let private getonly () : unit =
    let client = client [ "base", "http://127.0.0.1:9"; "auth", [ "active", false ] ]
    let utility = client.GetUtility()
    let ctx = utility.MakeContext (mapOf [ "opname", "create" ]) (client.GetRootCtx())
    let prior = Environment.GetEnvironmentVariable GetOnlyEnv

    // Nothing listens on port 9: a request that the guard let through fails there.
    let fetch (method: string) () =
        utility.Fetcher ctx "http://127.0.0.1:9/planet/p1?apikey=GUARDKEY01" (mapOf [ "method", method; "headers", Props() ])

    Environment.SetEnvironmentVariable(GetOnlyEnv, "TRUE")

    try
        let err = refused "fetch_getonly_block" (fetch "POST")
        contains "[GET-ONLY GUARD] blocked POST /planet/p1" err.Message
        lacks "GUARDKEY01" err.Message

        match raised (fetch "GET") with
        | :? ProjectNameError as err -> failwith $"the guard refused a GET: {err.Message}"
        | _ -> ()
    finally
        Environment.SetEnvironmentVariable(GetOnlyEnv, prior)

let private scripted (given: (string * obj) list) (answer: (string * obj) list) : ProjectNameSDK * ResizeArray<string> =
    let asked = ResizeArray<string>()

    let fetch (url: string) (_: Props) : obj =
        asked.Add url
        mapOf answer

    let client =
        client ([ "auth", box [ "active", false ]; "base", "http://localhost:8080"; "system", mapOf [ "fetch", fetch ] ] @ given)

    client, asked

let tests =
    suite
        "primary utility"
        [ test "makeContext" (fun () ->
              section "makeContext" (fun args ->
                  let ctx = sdk.Value.GetUtility().MakeContext (args.Head :?> Props) null
                  mapOf [ "id", ctx.Id; "op", mapOf [ "name", ctx.Op.Name; "input", ctx.Op.Input ] ]))

          test "prepareMethod" (fun () ->
              contexts "prepareMethod" (fun ctx ->
                  match ctx.Utility.PrepareMethod ctx with
                  | "" -> null
                  | method -> method))

          test "prepareHeaders" (fun () -> contexts "prepareHeaders" (fun ctx -> ctx.Utility.PrepareHeaders ctx))
          test "prepareAuth" auth
          test "prepareParams" (fun () -> contexts "prepareParams" (fun ctx -> ctx.Utility.PrepareParams ctx))
          test "prepareQuery" (fun () -> contexts "prepareQuery" (fun ctx -> ctx.Utility.PrepareQuery ctx))
          test "prepareBody" (fun () -> contexts "prepareBody" (fun ctx -> ctx.Utility.PrepareBody ctx))
          test "preparePath" (fun () -> contexts "preparePath" (fun ctx -> ctx.Utility.PreparePath ctx))

          // The corpus names the parameter, and param takes its record.
          test "param" (fun () ->
              section
                  "param"
                  (onContext sdk.Value (fun ctx rest ->
                      match rest with
                      | [ :? string as name ] -> ctx.Utility.Param ctx (ParamDef.Named name)
                      | _ ->
                          let point = mapOf [ "args", mapOf [ "params", Items rest ] ]
                          ctx.Utility.Param ctx (paramDefs point).Head)))

          test "makeUrl" (fun () ->
              contexts "makeUrl" (fun ctx ->
                  ctx.Result <- ctx.Result |> orElse (fun () -> Result null)
                  ctx.Utility.MakeUrl ctx))

          test "operator" (fun () ->
              section "operator" (fun args ->
                  let op = Operation(args.Head :?> Props)

                  mapOf
                      [ "entity", op.Entity
                        "name", op.Name
                        "input", op.Input
                        "points", Items(op.Points |> Seq.map box) ]))

          test "makeOptions" (fun () ->
              section "makeOptions" (fun args ->
                  // Test mode, so a case may leave out an option that this SDK requires.
                  let options = shallow (prop "options" args.Head)
                  place options (pathOf "test.active") true
                  let given = mapOf [ "options", options; "config", prop "config" args.Head ]
                  let ctx = sdk.Value.GetUtility().MakeContext given null
                  ctx.Client <- sdk.Value
                  ctx.Utility <- sdk.Value.GetUtility()
                  ctx.Utility.MakeOptions ctx))

          test "makeSpec" (fun () ->
              let setup = asProps (propAt [ "DEF"; "setup"; "a" ] (sectionOf "makeSpec"))
              let client = ProjectNameSDK.TestSDK([], pairs (atPath setup))

              section
                  "makeSpec"
                  (onContext client (fun ctx _ ->
                      ctx.Options <- client.Options()
                      ctx.Utility.MakeSpec ctx |> ignore
                      null)))

          test "transformRequest" (fun () -> contexts "transformRequest" (fun ctx -> ctx.Utility.TransformRequest ctx))
          test "transformResponse" (fun () -> contexts "transformResponse" (fun ctx -> ctx.Utility.TransformResponse ctx))
          test "resultBasic" (fun () -> contexts "resultBasic" (fun ctx -> resultForm (ctx.Utility.ResultBasic ctx)))
          test "resultHeaders" (fun () -> contexts "resultHeaders" (fun ctx -> resultForm (ctx.Utility.ResultHeaders ctx)))
          test "resultBody" (fun () -> contexts "resultBody" (fun ctx -> resultForm (ctx.Utility.ResultBody ctx)))

          test "prepareBody, a form" (codec "prepareBody" "form" "form" body)
          test "prepareBody, multipart" (codec "prepareBody" "multipart" "multipart" body)
          test "prepareBody, raw" (codec "prepareBody" "raw" "" body)

          test
              "resultBody, raw"
              (codec
                  "resultBody"
                  "raw"
                  "raw"
                  (onContext sdk.Value (fun ctx _ ->
                      ctx.Response.Body <- sourced ctx.Response.Body
                      ctx.Utility.ResultBody ctx |> ignore

                      if not (isNull ctx.Ctrl.Transfer) then
                          ctx.Ctrl.Transfer["bytes"] <- latin1 ctx (held "bytes" ctx.Ctrl.Transfer)

                      resultForm ctx.Result)))

          test
              "makeFetchDef, encoded"
              (codec
                  "makeFetchDef"
                  "encoded"
                  ""
                  (onContext sdk.Value (fun ctx _ ->
                      ctx.Spec.Body <- sourced ctx.Spec.Body
                      let url = ctx.Spec.Url
                      ctx.Utility.MakeUrl <- fun _ -> url
                      let fetchdef = ctx.Utility.MakeFetchDef ctx
                      fetchdef["body"] <- latin1 ctx (held "body" fetchdef)
                      fetchdef)))

          test "makeRequest" (fun () ->
              let fetch (_: string) (_: Props) : obj =
                  mapOf
                      [ "status", 200
                        "statusText", "OK"
                        "headers", mapOf [ "content-type", "application/json" ]
                        "json", box (fun () -> box (mapOf [ "id", "res01" ]))
                        "body", "present" ]

              let client =
                  client
                      [ "auth", [ "active", false ]
                        "base", "http://localhost:8080"
                        "system", mapOf [ "fetch", fetch ] ]

              section
                  "makeRequest"
                  (onContext client (fun ctx _ ->
                      ctx.Options <- client.Options()
                      ctx.Utility.MakeRequest ctx |> ignore
                      null)))

          test "makeResponse" (fun () ->
              contexts "makeResponse" (fun ctx ->
                  ctx.Utility.MakeResponse ctx |> ignore
                  null))

          test "done" (fun () -> contexts "done" (fun ctx -> ctx.Utility.Done ctx))

          test "makeError" (fun () ->
              section
                  "makeError"
                  (onContext sdk.Value (fun ctx rest ->
                      match rest with
                      | (:? Props as err) :: _ when not (isNull (held "message" err)) ->
                          let code = textOr "" (held "code" err)
                          ctx.Utility.MakeError ctx (ProjectNameError(code, textOf (held "message" err), null))
                      | _ -> ctx.Utility.MakeError ctx null)))

          test "makePoint" (fun () ->
              contexts "makePoint" (fun ctx ->
                  ctx.Options <- atPath ctx.Options

                  try
                      ctx.Utility.MakePoint ctx
                  with :? ProjectNameError as err ->
                      mapOf [ "code", err.Code ]))

          test "clean" (fun () ->
              section "clean" (onContext sdk.Value (fun ctx rest -> ctx.Utility.Clean ctx rest.Head)))

          test
              "clean, binary"
              (codec "clean" "binary" "" (fun args ->
                  let given = sourced args.Head :?> Props
                  let ctx = contextOf sdk.Value given

                  match args.Tail with
                  | [ :? string as text ] when "spec$" = text ->
                      let sent = asProps (ctx.Utility.Clean ctx ctx.Spec)
                      let named = shallow (held "spec" given)
                      mapOf [ for kv in sent do if named.ContainsKey kv.Key then kv.Key, kv.Value ]
                  | rest -> ctx.Utility.Clean ctx (sourced rest.Head)))

          test "clean, text" (codec "clean" "text" "" cleanHeld)
          test "clean, link" (codec "clean" "link" "" cleanHeld)

          // As the SDK writes a link into a URL's query: what encodeURIComponent
          // keeps stands there as it is.
          test "clean masks a link that a URL carries" (fun () ->
              let link = "https://files.example.test/talk(1).mp3?sig=q8Zt4LmW2xYb"
              let ctx = holding (mapOf [ "links", listOf [ "url" ]; "data", mapOf [ "url", link ] ])
              equal "?next=[redacted]" (ctx.Utility.Clean ctx $"?next={StructUtils.escurl link}"))

          test "makeError gives the data where a call does not throw" (fun () ->
              let ctx = call ()
              ctx.Ctrl.Throw <- Some false
              ctx.Result <- Result(mapOf [ "ok", false; "resdata", mapOf [ "id", "safe01" ] ])
              equal (mapOf [ "id", "safe01" ]) (ctx.Utility.MakeError ctx (ctx.MakeError("test_code", "test message"))))

          test "makeFetchDef" (fun () ->
              let ctx = call ()

              ctx.Spec <-
                  Spec(
                      props
                          [ "base", "http://localhost:8080"
                            "prefix", "/api"
                            "path", "items/{id}"
                            "params", [ "id", "item01" ]
                            "headers", [ "content-type", "application/json" ]
                            "method", "GET"
                            "step", "start" ]
                  )

              let fetchdef = ctx.Utility.MakeFetchDef ctx
              equal "GET" fetchdef["method"]
              equal "http://localhost:8080/api/items/item01" fetchdef["url"]
              equal "application/json" (propAt [ "headers"; "content-type" ] fetchdef)
              equal null (held "body" fetchdef))

          test "makeFetchDef writes a compact body" (fun () ->
              let body = props [ "thing", props [ "items", items [ 1; true; [ "box", "a  b" ] ] ] ]
              equal """{"thing":{"items":[1,true,{"box":"a  b"}]}}""" (held "body" (sent body))

              // A text or bytes on an endpoint that declares no JSON body go as given.
              for given in [ box "{\n  \"box\": 1\n}"; box [| 123uy; 10uy; 32uy; 32uy; 125uy |] ] do
                  check "the body was written again" (same given (held "body" (sent given))))

          test "makeFetchDef keeps a number's digits" (fun () ->
              let body = props [ "n", items [ 1234567.89; 0.1234567890123456; 9007199254740993L ] ]
              equal """{"n":[1234567.89,0.1234567890123456,9007199254740993]}""" (held "body" (sent body)))

          test "makeResult" (fun () ->
              let ctx = call ()
              ctx.Spec <- Spec(mapOf [ "base", "http://localhost:8080"; "path", "items/{id}"; "step", "start" ])
              ctx.Result <- Result(mapOf [ "ok", true; "status", 200; "resdata", mapOf [ "id", "item01" ] ])
              equal 200 (ctx.Utility.MakeResult ctx).Status)

          test "makeResult needs a spec and a result" (fun () ->
              let ctx = call ()
              ctx.Result <- Result(mapOf [ "ok", true; "status", 200 ])
              raised (fun () -> ctx.Utility.MakeResult ctx) |> ignore

              let ctx = call ()
              ctx.Spec <- Spec(mapOf [ "step", "start" ])
              ctx.Result <- null
              raised (fun () -> ctx.Utility.MakeResult ctx) |> ignore)

          test "featureAdd" (fun () ->
              let client = ProjectNameSDK.TestSDK()
              let before = client.Features.Count
              client.GetUtility().FeatureAdd (client.GetRootCtx()) (BaseFeature())
              equal (before + 1) client.Features.Count)

          test "featureHook" (fun () ->
              let client = ProjectNameSDK.TestSDK()
              let ran = ref false
              client.Features <- Collections.Generic.List [ Hooked(fun () -> ran.Value <- true) :> BaseFeature ]
              client.GetUtility().FeatureHook (client.GetRootCtx()) "TestHook"
              check "the hook was not called" ran.Value)

          test "featureInit" (fun () ->
              check "the feature was not initialised" (initialised true)
              check "a feature that is off was initialised" (not (initialised false)))

          test "fetcher" (fun () ->
              let client, asked = scripted [] [ "status", 200; "statusText", "OK" ]
              let utility = client.GetUtility()
              let ctx = utility.MakeContext (mapOf [ "opname", "load" ]) (client.GetRootCtx())
              utility.Fetcher ctx "http://example.com/test" (mapOf [ "method", "GET"; "headers", Props() ]) |> ignore
              equal [ "http://example.com/test" ] asked)

          // Not TestSDK, whose test feature replaces the transport.
          test "fetcher sends nothing in test mode" (fun () ->
              let client, asked = scripted [] []
              client.Mode <- "test"
              let utility = client.GetUtility()
              let ctx = utility.MakeContext (mapOf [ "opname", "load" ]) (client.GetRootCtx())
              let fetch () = utility.Fetcher ctx "http://example.com/test" (mapOf [ "method", "GET"; "headers", Props() ])
              contains "blocked" (raised fetch).Message
              equal [] asked)

          test "fetcher sends reads alone where the guard is set" getonly

          // A Django route answers its form without a slash by a relative Location.
          test "fetcher follows each redirect, and gives one that a request asks for as it is" (fun () ->
              use origin =
                  new Origin(fun asked ->
                      match asked.Target with
                      | "/redirect/r1" -> moved 301 "/redirect/r1/"
                      | "/redirect/r1/" -> moved 308 "done"
                      | "/redirect/r1/done" -> json 200 """{"id":"r1"}"""
                      | _ -> json 404 "")

              // A project may start cache for every client, which would answer the
              // second request.
              let client =
                  client
                      [ "base", origin.Base
                        "auth", [ "active", false ]
                        "feature", props [ "cache", [ "active", false ] ] ]

              let utility = client.GetUtility()
              let ctx = utility.MakeContext (mapOf [ "opname", "load" ]) (client.GetRootCtx())

              let fetch (more: (string * obj) list) =
                  utility.Fetcher ctx (origin.Base + "/redirect/r1") (mapOf ([ "method", box "GET"; "headers", Props() ] @ more))
                  |> asProps
                  |> Response

              let answer = fetch []
              equal 200 answer.Status
              equal (mapOf [ "id", "r1" ]) (answer.JsonFunc.Value())
              equal [ "/redirect/r1"; "/redirect/r1/"; "/redirect/r1/done" ] [ for asked in origin.Asked -> asked.Target ]
              equal 301 (fetch [ "redirect", "manual" ]).Status) ]
