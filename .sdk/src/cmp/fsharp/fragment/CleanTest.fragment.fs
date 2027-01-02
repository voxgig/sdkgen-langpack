// ProjectName SDK test: clean - what leaves the SDK holds no secret of the client, and
// no file. Each credential is a text that nothing else holds, an operation runs to each
// of its ends, and every form of what comes out is searched for these texts. With clean
// off they have to show, or the search is blind.

module ProjectNameSdk.Test.CleanTest

open System
open System.Collections
open System.Collections.Generic
open System.IO
open System.Net.Http
open System.Text
open System.Text.Json
open System.Text.Json.Serialization
open System.Text.RegularExpressions
open System.Threading.Tasks
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

// ---- this SDK, as the generator knows it

// #Facts

/// The options that the client's set binds, its credential's first.
let private keys: string list =
    setOf (Props()) |> Option.map setIds |> Option.defaultValue []

// ---- the texts to search for

let private mask = "[redacted]"

let private apikey = "CANARY-APIKEY-k9x2m7q4p1"
let private secret = "CANARY-SECRET-w3e8r5t2y6"
let private header = "CANARY-HEADER-z1x4c7v0b3"
let private listed = "CANARY-VALUE-n5m8b2v9c4"
let private own = "CANARY-CONFIG-h6j3k8l2m5"

/// Every other credential of the client, each with a text of its own.
let private records: (string * string) list =
    let given = credential [ apikey; secret ]

    [ for kv in SdkSchema.option do
          if kv.Value.Active && kv.Value.Secret && isNull (SdkOption.walk (settingPath kv.Key) given) then
              kv.Key ]
    |> List.mapi (fun at id -> id, $"""CANARY-RECORD{at}-{Regex.Replace(id, "[^A-Za-z0-9]", "")}-q7w3e1""")

/// What a client is told to mask. The key is among it where no option takes it.
let private values: Items =
    items [ listed; if keys.IsEmpty then apikey ]

let private base64 (text: string) : string =
    Convert.ToBase64String(Encoding.UTF8.GetBytes text)

let private encodings (text: string) : string list =
    [ text; base64 text; Uri.EscapeDataString text ]

let private secrets: string list =
    base64 (apikey + ":" + secret)
    :: List.collect encodings ([ apikey; secret; header; listed; own ] @ List.map snd records)

let private secretsIn (text: string) : string list = secrets |> List.filter text.Contains

let private content = "CANARY-CONTENT-b7n3v9x1c5"
let private contentBytes = Encoding.ASCII.GetBytes content
let private response = "CANARY-RESPONSE-k2m8q4w6z0"

/// A secret that only the name of its field gives away.
let private field = "CANARY-FIELD-h4g7j2k9l1"

/// The forms in which a text holds these bytes: as text, as numbers however these are
/// divided, as hex, and as base64.
let private bytesIn (marker: string) (text: string) : string list =
    let data = Encoding.ASCII.GetBytes marker
    let flat = Regex.Replace(text, @"\s+", "")
    let joined (numbers: string seq) = "," + String.concat "," numbers + ","
    let numbers = Regex.Matches(Regex.Replace(text, "uy|y", ""), "[0-9]+") |> Seq.map _.Value |> joined

    [ if text.Contains marker then
          "text"
      if numbers.Contains(data |> Seq.map string |> joined) then
          "numbers"
      if flat.Replace("-", "").Contains(Convert.ToHexString data, StringComparison.OrdinalIgnoreCase) then
          "hex"
      if flat.Contains(Convert.ToBase64String data) then
          "base64" ]

/// A presigned address of another origin: a secret in its path, and one in its query,
/// beside words that no mask may hide.
let private farHost = "files.example.net"
let private farPath = "CANARY-CAPPATH-r6t1y8u3i5"
let private farSig = "CANARY-CAPSIG-o2p7a4s9d3"
let private plain = [ "host"; "3600"; "application/x-canary-plain"; "attachment; filename=plain.bin" ]

let private capability =
    $"https://{farHost}/{farPath}/object.bin?sig={farSig}"
    + (plain |> List.mapi (fun at word -> $"&x{at}={Uri.EscapeDataString word}") |> String.concat "")

let private capabilityIn (text: string) : string list =
    List.collect encodings [ farPath; farSig ] |> List.filter text.Contains

// ---- what leaves the SDK

/// A text that came out, and where.
type private Surface = { At: string; Text: string }

let private fieldsJson =
    JsonSerializerOptions(IncludeFields = true, ReferenceHandler = ReferenceHandler.IgnoreCycles, MaxDepth = 16)

/// As a program would write it that knows the SDK's types: with clean off, the raw spec
/// and the raw answer show here.
let rec private written (value: obj) : string =
    let all (values: obj seq) = values |> Seq.map written |> String.concat ","

    match value with
    | null -> "null"
    | :? string as text -> text
    | :? exn as err -> err.ToString()
    | :? IEntity as entity -> written (entity.Data())
    | :? Context as ctx -> written (ctx.ToRecord())
    | :? Spec
    | :? Result
    | :? Response ->
        [ for one in value.GetType().GetProperties() -> $"{one.Name}:{written (one.GetValue value)}" ]
        |> String.concat ","
    | :? IDictionary as map ->
        [ for name, item in entriesOf map -> $"{name}:{written item}" ] |> String.concat ","
    | :? IEnumerable as list -> Seq.cast<obj> list |> all
    | _ ->
        try
            JsonSerializer.Serialize(value, fieldsJson)
        with _ ->
            string value

/// Each text that a program could make of a value. A form that the value does not have
/// is left out.
let private formsOf (at: string) (value: obj) : Surface list =
    let forms: (string * (unit -> string)) list =
        [ "json", (fun () -> StructUtils.jsonify (value, 0))
          "fields", (fun () -> JsonSerializer.Serialize(value, fieldsJson))
          "string", (fun () -> string value)
          "structure", (fun () -> sprintf "%A" value)
          "written", (fun () -> written value)

          match value with
          | :? exn as err ->
              "message", (fun () -> err.Message)
              "stack", (fun () -> textOr "" err.StackTrace)
          | _ -> ()

          match value with
          | :? ProjectNameError as err -> "record", (fun () -> StructUtils.jsonify (err.ToRecord(), 0))
          | :? Context as ctx -> "record", (fun () -> StructUtils.jsonify (ctx.ToRecord(), 0))
          | _ -> () ]

    [ for form, text in forms do
          match
              (try
                  Some(text ())
               with _ ->
                   None)
          with
          | Some text -> { At = at + ":" + form; Text = text }
          | None -> () ]

let private leaksOf (found: string -> string list) (surfaces: Surface seq) : string list =
    [ for surface in surfaces do
          match found surface.Text with
          | [] -> ()
          | forms -> $"""{surface.At} [{String.concat ", " forms}]""" ]

/// Tells how much was searched, and fails with each place where something was found.
let private search (part: string) (found: string -> string list) (surfaces: Surface seq) : unit =
    let leaks = leaksOf found surfaces
    printfn $"clean: {part}swept {Seq.length surfaces} surface(s), {leaks.Length} leak(s)"
    equal List.empty<string> (List.distinct leaks)

/// For clean switched off, where a search that finds nothing is blind.
let private shows (what: string) (found: string -> string list) (surfaces: Surface seq) : unit =
    check $"something shows {what}" (not (leaksOf found surfaces).IsEmpty)

/// The record that a call resolves to is the caller's own data, and no diagnostic.
let private diagnostics (surfaces: Surface seq) : Surface list =
    surfaces |> Seq.filter (fun surface -> not (surface.At.StartsWith "result:")) |> List.ofSeq

// ---- hooks of the test's own

type private Hooked(name: string, hooks: (string * (Context -> unit)) list) =
    inherit BaseFeature()

    let fire (at: string) (ctx: Context) : unit =
        for name, hook in hooks do
            if at = name then
                hook ctx

    do
        base.Name <- name
        base.Version <- "0.0.1"
        base.Active <- true

    override _.PreRequest ctx = fire "PreRequest" ctx
    override _.PreResponse ctx = fire "PreResponse" ctx
    override _.PreDone ctx = fire "PreDone" ctx
    override _.PreUnexpected ctx = fire "PreUnexpected" ctx

/// What a hook could hand to a log: the context, and the SDK's own error.
let private capture (surfaces: List<Surface>) : BaseFeature =
    let keep (at: string) (ctx: Context) = surfaces.AddRange(formsOf ("ctx@" + at) ctx)

    Hooked(
        "capture",
        [ "PreRequest", keep "PreRequest"
          "PreResponse", keep "PreResponse"
          "PreUnexpected",
          (fun ctx ->
              keep "PreUnexpected" ctx

              if not (isNull ctx.Ctrl.Err) then
                  surfaces.AddRange(formsOf "ctrl.err@PreUnexpected" ctx.Ctrl.Err)) ]
    )

let private raising (hooks: string list) : BaseFeature =
    Hooked("raising", [ for name in hooks -> name, (fun ctx -> failwith $"hook saw {written ctx.Spec}") ])

/// Gives the items of `Stream`, as the streaming feature does.
let private streaming (stream: obj -> obj seq) : BaseFeature =
    Hooked("stream", [ "PreDone", (fun ctx -> ctx.Result.Stream <- Some(fun () -> stream ctx.Result.Resdata)) ])

/// Each feature of this SDK that tells of a call, on, with a function that keeps what
/// it is given.
let private observing (surfaces: List<Surface>) : Props =
    let keep (name: string) : obj =
        box (fun (record: Props) -> surfaces.AddRange(formsOf name record))

    let all: (string * (string * obj) list) list =
        [ "log", [ "logger", keep "log" ]
          "debug", [ "trace", true; "sink", keep "debug" ]
          "audit", [ "sink", keep "audit" ]
          "telemetry", [ "exporter", keep "telemetry" ]
          "cost", [ "sink", keep "cost" ]
          "metrics", [ "sink", keep "metrics" ]
          "clienttrack", []
          "retry", [ "count", 1; "delay", mapOf [ "min", 0 ] ] ]

    mapOf
        [ for name, options in all do
              if carries name then
                  name, mapOf (("active", box true) :: options) ]

/// A client as a program could write it, with what each of its features keeps.
let private clientForms (client: ProjectNameSDK) : Surface list =
    [ yield! formsOf "client" client

      for feature in client.Features do
          for property in feature.GetType().GetProperties() do
              if property.DeclaringType = feature.GetType() then
                  yield! formsOf $"{feature.GetName()}.{property.Name}" (property.GetValue feature) ]

// ---- a server

type private Scenario = Context -> string -> Props -> obj

let private answered (status: int) (headers: (string * obj) list) (data: obj) : obj =
    mapOf
        [ "status", status
          "statusText", (if status < 400 then "OK" else "ERR")
          "headers", mapOf (("content-type", box "application/json") :: headers)
          "body", StructUtils.jsonify (data, 0)
          "json", box (fun () -> data) ]

/// An answer of a declared type as the transport hands it on: read into text, and
/// marked where that is not JSON.
let private declared (status: int) (mediatype: string) (text: string) : obj =
    let data = jsonOrNull text

    mapOf
        [ "status", status
          "statusText", (if status < 400 then "OK" else "ERR")
          "headers", mapOf [ "content-type", mediatype ]
          "body", text
          "unreadable", isNull data
          "json", box (fun () -> data) ]

let private found: Scenario =
    fun _ _ _ ->
        props [ "id", "i1"; "name", "n1" ]
        |> answered 200 [ "x-session-token", "RESP-TOKEN-a1b2c3d4e5" ]

let private notFound: Scenario = fun _ _ _ -> props [ "error", "no such record" ] |> answered 404 []

/// What went wrong names the URL, as of a client whose key goes in the query.
let private broken: Scenario =
    fun _ url _ -> failwith $"socket hang up (URL was: {url}?key={apikey})"

let private timedOut: Scenario =
    fun _ url _ -> raise (TaskCanceledException $"timed out sending {apikey} (URL was: {url})")

let private scenarios: (string * Scenario) list =
    [ "found", found
      "notfound", notFound
      "broken", broken
      "server", (fun _ _ _ -> props [ "error", "boom" ] |> answered 500 [])
      "notjson",
      (fun _ _ _ ->
          mapOf
              [ "status", 200
                "statusText", "OK"
                "headers", Props()
                "body", "<html>"
                "json", box (fun () -> (failwith "'<' is an invalid start of a value.": obj)) ])
      "coded", (fun ctx _ _ -> raise (ctx.MakeError("denied_" + apikey, "coded failure")))
      "timedout", timedOut ]

// ---- clients

/// In test mode, where a required server variable has a value, and with the test
/// feature off, so that the scenario answers.
let private offline (given: Props) : Props =
    let map = shallow given
    map["feature"] <- over (mapOf [ "test", off ]) (shallow (held "feature" given))
    map["test"] <- mapOf [ "active", true ]
    map

/// Where no client can be built, nothing is searched: a fault of this test.
let private built (given: Props) (features: BaseFeature list) : ProjectNameSDK =
    try
        extendedClient (offline given) features
    with err ->
        raise (InvalidOperationException("no client could be built, so nothing was searched: " + err.Message, err))

/// What a test changes in the client of a sweep: its clean block, where it has one,
/// features of the test's own, and its auth block.
type private Change =
    { Clean: (string * obj) list option
      Features: BaseFeature list
      Auth: (string * obj) list }

let private unchanged =
    { Clean = Some []
      Features = []
      Auth = [] }

let private cleanOff =
    { unchanged with
        Clean = Some [ "active", false ] }

/// A client that holds every secret, whose server is the scenario.
let private swept (change: Change) (scenario: Scenario) (surfaces: List<Surface>) : ProjectNameSDK =
    let given = credential [ apikey; secret ]

    for id, value in records do
        place given (settingPath id) value

    given["headers"] <- mapOf [ "X-Custom-Token", header ]
    given["utility"] <- mapOf [ "fetcher", box scenario ]
    given["feature"] <- observing surfaces

    match change.Clean with
    | Some clean -> given["clean"] <- mapOf (("values", box values) :: clean)
    | None -> ()

    if not change.Auth.IsEmpty then
        given["auth"] <- mapOf change.Auth

    built given (capture surfaces :: change.Features)

/// A signature goes on the transport's own copy of the request, which nothing that
/// leaves the SDK reads.
let private isSigned = signs (asGiven (credential [ apikey; secret ]))

// ---- calls

/// An operation of an entity, by one of its points where a test needs that one.
type private Target =
    { Entity: string
      Op: string
      Given: (string * obj) list
      Point: Props }

let private opsOf (entity: string) : (string * Props list) list =
    [ for op, def in pairs (asProps (propAt [ "entity"; entity; "op" ] config)) -> op, mapsIn (prop "points" def) ]

/// The first operation that a plain 200 completes: without arguments, with each that its
/// paths take, or with what one of its endpoints needs, its action among them. Its
/// answer is a record where the test needs one.
let private target (isRecord: bool) : Target option =
    let given = credential [ apikey ]
    let plain: Scenario = fun _ _ _ -> props [ "id", "i1" ] |> answered 200 []
    given["utility"] <- mapOf [ "fetcher", box plain ]
    let client = built given []

    let rank (op: string, _) =
        match op with
        | "list" -> 0
        | "load" -> 1
        | _ -> 2

    let isCompleted (one: Target) : bool =
        try
            operate (entityOf client one.Entity).Value one.Op one.Given |> ignore
            true
        with _ ->
            false

    seq {
        for name in entitiesOf client |> List.map _.GetName() do
            for op, points in opsOf name |> List.sortBy rank do
                if not (isRecord && List.contains $"{name}.{op}" rawAnswers) then
                    let routed =
                        points
                        |> List.collect (propAt [ "args"; "params" ] >> mapsIn)
                        |> List.map (fun arg -> textOf (held "name" arg), box "p1")

                    for given in [] :: List.distinctBy fst routed :: List.map neededArgs points do
                        { Entity = name
                          Op = op
                          Given = given
                          Point = null }
    }
    |> Seq.tryFind isCompleted

/// The first point that is wanted, with what a call on it needs.
let private targetWith (isWanted: string -> Props -> bool) : Target option =
    [ for name in entitiesOf (built (credential [ apikey ]) []) |> List.map _.GetName() do
          for op, points in List.sortBy fst (opsOf name) do
              for point in points do
                  if isWanted op point then
                      { Entity = name
                        Op = op
                        Given = neededArgs point
                        Point = point } ]
    |> List.tryHead

let private recordTarget () : Target =
    target true |> Option.defaultWith (fun () -> skip noAnswer)

/// The ways to call. Each names a secret as its actor, which a feature may record.
let private variants: (string * (unit -> (string * obj) list)) list =
    [ "raise", (fun () -> [ "actor", listed ])
      "explain", (fun () -> [ "actor", listed; "explain", Props() ])
      "give", (fun () -> [ "actor", listed; "throw", false; "explain", Props() ]) ]

let private explainOf (ctrl: (string * obj) list) : Props =
    ctrl |> List.tryFind (fst >> (=) "explain") |> Option.map (snd >> asProps) |> Option.toObj

/// Runs a call, and keeps every form of what comes of it. Gives the error it raised.
let private drive
    (client: ProjectNameSDK)
    (target: Target)
    (ctrl: (string * obj) list)
    (surfaces: List<Surface>)
    : exn option =
    let entity = (entityOf client target.Entity).Value

    let came =
        try
            Ok(operateWith ctrl entity target.Op target.Given)
        with err ->
            Error err

    match came with
    | Ok given -> surfaces.AddRange(formsOf "result" given)
    | Error err -> surfaces.AddRange(formsOf "error" err)

    // As a caller reads it that copies the match into another query.
    surfaces.AddRange(formsOf "match" (entity.Match()))

    match explainOf ctrl with
    | null -> ()
    | explain -> surfaces.AddRange(formsOf "explain" explain)

    match came with
    | Ok _ -> None
    | Error err -> Some err

let private failure (what: string) (given: exn option) : ProjectNameError =
    match given with
    | Some(:? ProjectNameError as err) -> err
    | Some err -> failwith $"{what}: {err}"
    | None -> failwith $"{what}: nothing was raised"

/// Each of the scenarios by each way to call, as the error and the explain record of
/// `<scenario>/<variant>`.
let private outcomes
    (named: (string * Scenario) list)
    (target: Target)
    (surfaces: List<Surface>)
    : Map<string, exn option * Props> =
    Map
        [ for name, scenario in named do
              for variant, ctrl in variants do
                  let client = swept unchanged scenario surfaces
                  let ctrl = ctrl ()
                  let err = drive client target ctrl surfaces
                  surfaces.AddRange(clientForms client)
                  $"{name}/{variant}", (err, explainOf ctrl) ]

/// The words that the client masks in every call and that stand in the address.
let private keptOf (client: ProjectNameSDK) : string list =
    client.GetRootCtx().CleanCfg.Values
    |> List.filter (fun text -> capability :: plain |> List.exists _.Contains(text))

let private usable () : Target =
    target false
    |> Option.defaultWith (fun () -> skip "no operation of this SDK completes against a plain 200; nothing to sweep")

// ---- secrets

let private sweptSecrets () : unit =
    let target = usable ()
    let surfaces = List<Surface>()
    let outcomes = outcomes scenarios target surfaces

    // A name given at run time takes the place of the declared one: the match leaves out
    // whichever name prepareAuth placed. A set of several schemes takes no name.
    if (setOf (Props()) |> Option.map (held "scheme" >> mapsIn >> List.length) |> Option.defaultValue 0) < 2 then
        drive (swept { unchanged with Auth = [ "name", "zzcred" ] } found surfaces) target [] surfaces
        |> ignore

    // The refusal of a credential that is no text quotes what it was given.
    if not keys.IsEmpty then
        for clean in [ mapOf [ "clean", mapOf [ "values", values ] ]; Props() ] do
            let given = over (credential [ props [ "value", apikey ] ]) clean
            let err = raised (fun () -> ProjectNameSDK(pairs (atPath (offline given))) |> ignore)
            surfaces.AddRange(formsOf "refused" err)

    // What a hook raises passes by makeError, and can quote the request.
    for hooks in [ [ "PreResponse" ]; [ "PreResponse"; "PreUnexpected" ] ] do
        let client = swept { unchanged with Features = [ raising hooks ] } found surfaces
        check "a hook that raises fails the operation" (drive client target [ "explain", Props() ] surfaces).IsSome

    // A stream is read in the same guard as the operation, and the explain record is
    // cleaned however it ends.
    for name, feature in
        [ "stream", Some(streaming (fun _ -> seq { failwith $"stream saw {apikey}" }))
          "stream-read", Some(streaming (fun data -> itemsIn data))
          "stream-none", None ] do
        let client = swept { unchanged with Features = Option.toList feature } found surfaces
        let explain = Props()
        let args = [ (if isWrite target.Op then "reqdata" else "reqmatch"), box (mapOf target.Given) ]
        let entity = (entityOf client target.Entity).Value
        let stream = entity.Stream(target.Op, args, [ "ctrl", mapOf [ "explain", explain ] ])

        let err =
            try
                Seq.iter ignore stream
                None
            with err ->
                Some err

        equal (name, ("stream" = name)) (name, err.IsSome)
        err |> Option.iter (fun err -> surfaces.AddRange(formsOf name err))
        check $"{name}: the explain record is filled" (0 < explain.Count)
        surfaces.AddRange(formsOf $"{name}:explain" explain)

    // Most callers give no clean block: then the defaults alone have to mask, where the
    // client holds the key that the scenario quotes.
    for scenario in notFound :: (if keys.IsEmpty then [] else [ broken; timedOut ]) do
        let client = swept { unchanged with Clean = None } scenario surfaces
        drive client target [ "explain", Props() ] surfaces |> ignore
        surfaces.AddRange(clientForms client)

    // A direct call gives its failure, and does not raise it.
    for scenario in [ broken; timedOut ] do
        let answer = (swept unchanged scenario surfaces).Direct [ "path", "raw" ]
        equal false (held "ok" answer)
        check "a direct call gives its error" (not (isNull (held "err" answer)))
        surfaces.AddRange(formsOf "direct" (held "err" answer))
        surfaces.AddRange(formsOf "direct:answer" answer)

    let named = records |> List.map (fst >> pathOf) |> String.concat ", "
    let named = if "" = named then "" else ": " + named
    printfn $"clean: {records.Length} other credential record(s) carried a canary{named}"
    search "" secretsIn surfaces

    // Where the credential went, a mask stands, and one stands for a token of the
    // server's that only its name gives away.
    let err = failure "a 404" (fst outcomes["notfound/raise"])
    equal 404 err.Status
    let sent (name: string) = Response.HeaderValue(propAt [ "headers" ] err.SpecVal, name)

    if not (authSuppressed || isSigned) then
        match authWhere with
        | "query" -> equal mask (propAt [ "query"; authName ] err.SpecVal)
        | "cookie" -> contains mask (sent "cookie")
        | _ -> check $"{authName}: {sent authName}" ((sent authName).EndsWith mask)

    equal mask (sent "x-custom-token")
    let explain = snd outcomes["found/explain"]
    equal mask (Response.HeaderValue(propAt [ "result"; "headers" ] explain, "x-session-token"))
    equal $"denied_{mask}" (failure "a coded error" (fst outcomes["coded/raise"])).Code

    if carries "retry" then
        let client = swept unchanged broken (List())
        drive client target [] (List()) |> ignore
        let retries = shown client "retry" "retries" :?> Props list
        contains $"?key={mask}" (string retries.Head["error"])

    contains $"timed out sending {mask}" (failure "a deadline" (fst outcomes["timedout/raise"])).Message

let private cleaned (client: ProjectNameSDK) (value: obj) : obj =
    client.GetUtility().Clean (client.GetRootCtx()) value

/// A context whose options are made of a caller's and a config's, in test mode.
let private contextOf (config: (string * obj) list) (given: (string * obj) list) : Context =
    let utility = (built (Props()) []).GetUtility()

    let ctx =
        utility.MakeContext
            (mapOf
                [ "utility", utility
                  "config", mapOf [ "options", atPath (mapOf config) ]
                  "options", atPath (mapOf (("test", box (mapOf [ "active", true ])) :: given)) ])
            null

    ctx.Options <- utility.MakeOptions ctx
    ctx

type private Login = { User: string; Password: string }

type private Step =
    | Signed of Login
    | Told of string * int

let clean =
    suite
        "clean"
        [ test "no secret leaves the SDK in any form" sweptSecrets

          test "with clean off, the secrets show" (fun () ->
              let target = usable ()
              let surfaces = List<Surface>()
              let err = drive (swept cleanOff notFound surfaces) target [] surfaces |> failure "a 404"

              // Explaining a failure does not cost it its error.
              let explained = drive (swept cleanOff notFound (List())) target [ "explain", Props() ] (List())
              equal err.Message (failure "an explained 404" explained).Message
              shows "a secret" secretsIn surfaces

              // Of two schemes that share a name, the later one's credential alone goes out.
              if not (authSuppressed || isSigned) then
                  let credentials = [ apikey; secret; base64 (apikey + ":" + secret) ] @ List.map snd records
                  check "the raw spec shows the credential" (credentials |> List.exists (written err.SpecVal).Contains))

          test "the options hold the credential where the caller set it, and nowhere else" (fun () ->
              let options = (built (credential [ apikey ]) []).Options() |> atHome

              if not keys.IsEmpty then
                  equal apikey (SdkOption.walk (settingPath keys.Head) options)

              let text = StructUtils.jsonify (options, 0)
              let at = text.IndexOf(apikey, StringComparison.Ordinal)
              equal List.empty<string> (secretsIn (if at < 0 then text else text.Remove(at, apikey.Length))))

          test "the config's own clean block is read beside the caller's, and is not changed" (fun () ->
              let block = mapOf [ "keys", items [ "zzsens" ]; "values", items [ own ] ]
              let ctx = contextOf [ "clean", block ] [ "clean", mapOf [ "values", items [ listed ] ] ]
              equal $"config {mask} caller {mask}" (ctx.Utility.Clean ctx $"config {own} caller {listed}")

              equal
                  (props [ "my_zzsens", mask; "other", "y" ])
                  (ctx.Utility.Clean ctx (props [ "my_zzsens", "x"; "other", "y" ]))

              equal (props [ "keys", [ "zzsens" ]; "values", [ own ] ]) block)

          // Seeded records, by entity and id, and the rules of rbac, by entity and
          // operation, are not read either.
          test "a feature's name does not make its settings secret" (fun () ->
              let given = credential [ apikey ]

              given["feature"] <-
                  props
                      [ "zzsecrets", [ "active", box false; "kind", "PLAINSETTING-q8w2e4r6" ]
                        "zzfeat", [ "active", box false; "apitoken", "FEATTOKEN-z9y8x7w6" ]
                        "rbac", [ "active", box false; "rules", props [ "zztoken.load", "PLAINRULE-k7j5h3g1" ] ]
                        "test",
                        [ "active", box false
                          "entity", [ "zztoken", [ "ZZTOKEN01", [ "note", "PLAINRECORD-t5r3e1w9" ] ] ] ] ]

              let client = built given []
              equal "kind PLAINSETTING-q8w2e4r6" (cleaned client "kind PLAINSETTING-q8w2e4r6")
              equal $"token {mask}" (cleaned client "token FEATTOKEN-z9y8x7w6")
              equal "record PLAINRECORD-t5r3e1w9" (cleaned client "record PLAINRECORD-t5r3e1w9")
              equal "rule PLAINRULE-k7j5h3g1" (cleaned client "rule PLAINRULE-k7j5h3g1"))

          test "a clean setting is no secret, wherever the model places it" (fun () ->
              let ctx = contextOf [] [ "clean", mapOf [ "keys", items [ "key"; "pass" ] ] ]
              equal "a key pass b" (ctx.Utility.Clean ctx "a key pass b")
              equal (props [ "pass", mask ]) (ctx.Utility.Clean ctx (props [ "pass", "v" ])))

          test "without a clean block, the defaults apply" (fun () ->
              let ctx = contextOf [] (pairs (credential [ "NOBLOCK-APIKEY-k3j5h7" ]))

              equal
                  $"""failed with {if keys.IsEmpty then "NOBLOCK-APIKEY-k3j5h7" else mask}"""
                  (ctx.Utility.Clean ctx "failed with NOBLOCK-APIKEY-k3j5h7")

              let answer = props [ "x-session-token", "RESP-TOKEN-a1b2c3d4e5" ]
              equal (props [ "x-session-token", mask ]) (ctx.Utility.Clean ctx answer))

          test "names that are secrets are masked, and kept apart" (fun () ->
              let client = swept unchanged found (List())

              equal
                  (props [ mask, 1; mask + "#1", 2; "plain", 3 ])
                  (cleaned client (props [ listed, 1; header, 2; "plain", 3 ])))

          test "the values of F# are masked wherever they stand" (fun () ->
              let client = swept unchanged found (List())
              let password = "pw-t6r4e2w8"
              let login = { User = "u1"; Password = password }

              let given: (string * obj) list =
                  [ "record", login
                    "anonymous", {| Password = password; Note = listed |}
                    "option", Some login
                    "list", [ login ]
                    "array", [| listed |]
                    "set", Set [ listed ]
                    "map", Map [ "password", password; "note", listed ]
                    "pairs", [ "password", password; "note", listed ]
                    "union", Signed login
                    "case", Told(listed, 1)
                    "tuple", (listed, 1)
                    "nested", [ Some(Map [ "a", [ listed ] ]) ]
                    "lazy", box (lazy listed)
                    "reference", box (ref listed) ]

              for name, value in given do
                  for surface in formsOf name (cleaned client value) @ formsOf name (cleaned client [ value ]) do
                      equal (surface.At, List.empty<string>) (surface.At, secretsIn surface.Text)
                      lacks password surface.Text)

          test "an error's code is cleaned like its message" (fun () ->
              let err = ProjectNameError("code_" + listed, $"saw {listed}", null)
              check "the error stays the one it was" (same err (cleaned (swept unchanged found (List())) err))
              equal ($"code_{mask}", $"saw {mask}") (err.Code, err.Message)) ]

// ---- bytes

/// Each value that the SDK takes as a raw body.
let private carriers: (string * (unit -> obj)) list =
    [ "bytes", (fun () -> Array.copy contentBytes)
      "memory", (fun () -> ReadOnlyMemory<byte>(Array.copy contentBytes))
      "segment", (fun () -> ArraySegment<byte>(Array.copy contentBytes))
      "stream", (fun () -> new MemoryStream(Array.copy contentBytes))
      "pieces", (fun () -> box (Seq.chunkBySize 7 contentBytes))
      "source", (fun () -> BinarySource.Bytes(Array.copy contentBytes))
      "text", (fun () -> content) ]

let private uploading () : Target =
    targetWith (fun op point ->
        isWrite op
        && isText "raw" (propAt [ "body"; "kind" ] point)
        && isTrue (propAt [ "body"; "binary" ] point))
    |> Option.defaultWith (fun () ->
        check "an accessor reaches the write that sends a binary body" ("" <> noBody)
        skip noBody)

let private carrying (target: Target) (body: obj) : Target =
    { target with
        Given = target.Given @ [ "$body", body ] }

let private handedText (body: obj) : string =
    match body with
    | :? string as text -> text
    | :? (byte[]) as data -> Encoding.ASCII.GetString data
    | :? MemoryStream as stream -> Encoding.ASCII.GetString(stream.ToArray())
    | other -> failwith $"the transport was handed {other}"

/// What stands where bytes were.
let private described (kind: string) (mediatype: obj) : Props =
    mapOf
        [ "binary$", kind
          if "bytes" = kind then
              "size", contentBytes.Length
          if not (isNull mediatype) then
              "type", mediatype ]

/// A stream that fails whatever it is asked.
let private touched () : 'a =
    raise (InvalidOperationException "the stream was touched")

type private Untouched() =
    inherit Stream()
    override _.CanRead = touched ()
    override _.CanSeek = touched ()
    override _.CanWrite = touched ()
    override _.Length = touched ()

    override _.Position
        with get () = touched ()
        and set _ = touched ()

    override _.Flush() = touched ()
    override _.Read(_: byte[], _: int, _: int) : int = touched ()
    override _.Seek(_, _) = touched ()
    override _.SetLength _ = touched ()
    override _.Write(_: byte[], _: int, _: int) : unit = touched ()
    override _.ToString() = touched ()

/// What clean gives of a request that sends this body at a point that declares one, and
/// whose caller gave another value.
let private cleanedAt (declared: (string * obj) list) (sent: obj) (given: obj) : Props =
    let client = built (credential [ apikey ]) []

    let ctx =
        client.GetUtility().MakeContext
            (mapOf
                [ "point", mapOf [ "body", mapOf declared ]
                  "spec", Spec(mapOf [ "body", sent ])
                  "reqdata", mapOf [ "$body", given ] ])
            (client.GetRootCtx())

    ctx.Utility.Clean
        ctx
        (mapOf
            [ "spec", ctx.Spec
              "reqdata", ctx.Reqdata
              "copy", content
              "x-copy-token", content
              "other", "unrelated" ])
    |> asProps

let private audio: (string * obj) list = [ "kind", "raw"; "media", "audio/wav"; "binary", true ]

let bodies =
    suite
        "clean: a file that is sent"
        [ test "no body of bytes leaves the SDK in any form" (fun () ->
              let target = uploading ()
              let surfaces = List<Surface>()
              let handed = Dictionary<string, obj>()

              let outcomes =
                  [ for carrier, make in carriers do
                        // The transport is where the bytes have to arrive, whole.
                        let keeping (scenario: Scenario) : Scenario =
                            fun ctx url def ->
                                handed[carrier] <- held "body" def
                                scenario ctx url def

                        for name, scenario in List.truncate 4 scenarios do
                            for variant, ctrl in variants do
                                let client = swept unchanged (keeping scenario) surfaces
                                let ctrl = ctrl ()
                                let err = drive client (carrying target (make ())) ctrl surfaces
                                surfaces.AddRange(clientForms client)
                                $"{carrier}/{name}/{variant}", (err, explainOf ctrl) ]
                  |> Map

              search "content " (bytesIn content) surfaces

              let description = described "bytes" (propAt [ "body"; "media" ] target.Point)

              for carrier, _ in carriers do
                  equal (carrier, content) (carrier, handedText handed[carrier])
                  let err = failure carrier (fst outcomes[$"{carrier}/notfound/raise"])
                  equal (carrier, description) (carrier, propAt [ "body" ] err.SpecVal)
                  let explain = snd outcomes[$"{carrier}/found/explain"]
                  equal (carrier, description) (carrier, propAt [ "spec"; "body" ] explain)
                  let fetched = asProps (held "fetchdef" explain)
                  check $"{carrier}: the explained request keeps no body" (not (fetched.ContainsKey "body"))
                  equal (carrier, contentBytes.Length) (carrier, held "bodySize" fetched))

          test "with clean off, the bytes show" (fun () ->
              let target = uploading ()

              for carrier, make in carriers do
                  let surfaces = List<Surface>()
                  let client = swept cleanOff notFound surfaces
                  drive client (carrying target (make ())) [] surfaces |> failure carrier |> ignore
                  shows $"the bytes of a body given as {carrier}" (bytesIn content) surfaces)

          test "bytes are described wherever they stand, and a stream is never read" (fun () ->
              let client = built (credential [ apikey ]) []
              let bytes = described "bytes" null
              let live = Array.copy contentBytes

              let given =
                  mapOf
                      [ "held", items [ mapOf [ "deep", live ] ]
                        "list", box [ live ]
                        "option", box (Some live)
                        "record", box {| Data = live; Note = "n1" |}
                        "memory", box (ReadOnlyMemory<byte> live)
                        "segment", box (ArraySegment<byte> live)
                        "source", BinarySource.Bytes live
                        "upload", new Untouched()
                        "x-upload-token", live
                        "note", content ]

              let out = asProps (cleaned client given)
              equal bytes (propAt [ "held"; "0"; "deep" ] out)
              equal bytes (propAt [ "list"; "0" ] out)
              equal bytes (held "option" out)
              equal bytes (held "memory" out)
              equal bytes (held "segment" out)
              equal (described "stream" null) (held "upload" out)
              equal mask (held "x-upload-token" out)
              equal content (held "note" out)
              equal contentBytes live
              equal bytes (cleaned client live)
              equal content (cleaned client content)
              out.Remove "note" |> ignore
              equal List.empty<string> (leaksOf (bytesIn content) (formsOf "copy" out))
              let off = built (mapOf [ "clean", mapOf [ "active", false ] ]) []
              check "with clean off, a value is given as it is" (same live (cleaned off live)))

          test "a text is a file only at a point that says so" (fun () ->
              let bytes = described "bytes" "audio/wav"
              let out = cleanedAt audio content content
              equal bytes (propAt [ "spec"; "body" ] out)
              equal bytes (propAt [ "reqdata"; "$body" ] out)
              equal bytes (held "copy" out)
              equal mask (held "x-copy-token" out)
              equal "unrelated" (held "other" out)

              let streamed = cleanedAt audio (Array.copy contentBytes) (new Untouched())
              equal bytes (propAt [ "spec"; "body" ] streamed)
              equal (described "stream" "audio/wav") (propAt [ "reqdata"; "$body" ] streamed)
              equal content (held "copy" streamed)

              let text = cleanedAt [ "kind", "raw"; "media", "text/vtt" ] content content
              equal content (propAt [ "spec"; "body" ] text)
              equal content (propAt [ "reqdata"; "$body" ] text)

              let json = cleanedAt [ "kind", "json"; "media", "application/json" ] (mapOf [ "name", "n1" ]) null
              equal "n1" (propAt [ "spec"; "body"; "name" ] json)) ]

// ---- answers

let private quoted (text: string) : string = StructUtils.jsonify (text, 0)

/// Each holds the secret in a field that is masked by its name.
let private answers: (string * string * string) list =
    [ "json", "application/json", $"""{{ "id":"i1", "access_token" : "{field}", "size": 12345678901234567890 }}"""
      "nested", "application/json", $"""{{"id":"i1","note":{quoted $"{{\"password\":\"{field}\"}}"}}}"""
      "events", "text/event-stream", $"data: {{\"token\":\"{field}\"}}\n\ndata: {{\"id\":\"i1\"}}\n"
      "lines", "application/json", $"{{\"id\":\"i1\"}}\n{{\"apikey\":\"{field}\"}}\n"
      "cut", "application/json", $"{{\"id\":\"i1\",\"access_token\":\"{field}" ]

let responses =
    suite
        "clean: an answer"
        [ test "no answer of bytes leaves the SDK in any form" (fun () ->
              let target = recordTarget ()
              let surfaces = List<Surface>()

              let bytes (status: int) : Scenario = fun _ _ _ -> declared status "audio/wav" response
              let statuses = [ for status in [ 200; 404; 500 ] -> string status, bytes status ]
              let outcomes = outcomes statuses target surfaces
              search "response " (bytesIn response) surfaces

              let err = failure "an answer of bytes" (fst outcomes["200/raise"])
              equal "response_content_type" err.Code
              contains "audio/wav" err.Message)

          test "with clean off, the answer shows" (fun () ->
              let target = recordTarget ()
              let surfaces = List<Surface>()
              let client = swept cleanOff (fun _ _ _ -> declared 200 "audio/wav" response) surfaces
              drive client target [] surfaces |> failure "an answer of bytes" |> ignore
              shows "the answer" (bytesIn response) surfaces)

          test "no field of an answer leaves the SDK in its text" (fun () ->
              let target = recordTarget ()
              let surfaces = List<Surface>()

              let outcomes =
                  outcomes
                      [ for name, mediatype, text in answers do
                            for status in [ 200; 404 ] do
                                $"{name}/{status}", (fun _ _ _ -> declared status mediatype text) ]
                      target
                      surfaces

              search "answer " (bytesIn field) (diagnostics surfaces)

              // The rest of the text is kept as the server wrote it.
              let _, _, text = answers.Head

              for status in [ 200; 404 ] do
                  let explain = snd outcomes[$"json/{status}/explain"]
                  equal (text.Replace(field, mask)) (propAt [ "result"; "text" ] explain))

          test "with clean off, the field shows" (fun () ->
              let target = recordTarget ()

              for name, mediatype, text in answers do
                  let surfaces = List<Surface>()
                  let client = swept cleanOff (fun _ _ _ -> declared 404 mediatype text) surfaces
                  drive client target [ "explain", Props() ] surfaces |> ignore
                  shows $"the field of the {name} answer" (bytesIn field) surfaces) ]

// ---- addresses of files

/// An answer that hands out the address wherever the point says that one stands, in the
/// record that its transform takes.
let private handing (target: Target) (status: int) : Scenario =
    fun _ _ _ ->
        let record = props [ "id", "i1" ]

        // Another address than the record's, which its mask would hide.
        let headers =
            [ for link in mapsIn (held "links" target.Point) do
                  match textOf (held "url" link) with
                  | at when at.StartsWith "header:" ->
                      at.Substring 7, box (capability.Replace(farHost, "other.example.net"))
                  | at -> place record at capability ]

        let answer: obj = if "list" = target.Op then items [ record ] else record
        let part = Regex.Match(textOf (propAt [ "transform"; "res" ] target.Point), @"\A`body\.(.+)`\z")

        if part.Success then
            let body = Props()
            place body part.Groups[1].Value answer
            answered status headers body
        else
            answered status headers answer

let private linking () : Target option =
    targetWith (fun _ point -> not (isNull (held "links" point)))

let private unlinked = "no answer of this SDK hands out a link to a file"

/// One transfer that this SDK can make: a slot's read, or its write.
type private Move =
    { Of: Target
      Slot: string
      IsRead: bool
      Media: string }

/// A raw binary load reads a slot, by its action. A raw binary write fills one by its
/// action, by its first point, and without an action only beside such a read.
let private moves: Move list =
    let isRaw (node: obj) = isText "raw" (prop "kind" node) && isTrue (prop "binary" node)
    let client = built (credential [ apikey ]) []

    [ for entity in entitiesOf client do
          if not (isNull (entity.GetType().GetMethod "Binary")) then
              let name = entity.GetName()

              let all =
                  [ for op, points in opsOf name do
                        for point in points do
                            let isRead = "load" = op && isRaw (held "response" point)

                            let sent = if isRead then "response" else "body"

                            if isRead || (isWrite op && isRaw (held "body" point)) then
                                { Of =
                                    { Entity = name
                                      Op = op
                                      Given = neededArgs point |> List.filter (fst >> (<>) "$action")
                                      Point = point }
                                  Slot = textOr "" (propAt [ "select"; "$action" ] point)
                                  IsRead = isRead
                                  Media = textOr "" (propAt [ sent; "media" ] point) } ]

              let isUnnamedRead = all |> List.exists (fun move -> move.IsRead && "" = move.Slot)
              let rank (move: Move) = List.findIndex ((=) move.Of.Op) [ "load"; "update"; "patch"; "create" ]

              yield!
                  all
                  |> List.filter (fun move -> move.IsRead || "" <> move.Slot || isUnnamedRead)
                  |> List.sortBy rank
                  |> List.distinctBy (fun move -> move.IsRead, move.Slot) ]

/// What the other origin does with a request for the address.
let private fars: (string * (string -> Move -> obj)) list =
    let given (status: int) (mediatype: string) (url: string) (body: string) : obj =
        mapOf
            [ "status", status
              "statusText", (if status < 400 then "OK" else "ERR")
              "headers", mapOf [ "content-type", mediatype; "content-location", url ]
              "body", streamOf body
              "json", box (fun () -> jsonOrNull body) ]

    [ "found",
      (fun url move ->
          if move.IsRead then
              given 200 move.Media url content
          else
              given 200 "application/json" url "{\"id\":\"p1\"}")
      // The address stands in the answer as it is, without an escape.
      "denied", (fun url _ -> given 403 "application/json" url $"{{\"error\":\"signature expired\",\"url\":\"{url}\"}}")
      "broken", (fun url _ -> raise (HttpRequestException $"fetch failed (URL was: {url})")) ]

/// The API redirects every transfer to the address, whose origin answers as it does.
/// The client is live, since only a live one follows a redirect.
let private moving
    (clean: (string * obj) list)
    (isListed: bool)
    (move: Move)
    (far: string -> Move -> obj)
    (hops: List<string>)
    (seen: List<obj>)
    (surfaces: List<Surface>)
    : ProjectNameSDK =
    let fetch (url: string) (def: Props) : obj =
        hops.Add url

        if url.StartsWith $"https://{farHost}/" then
            far url move
        else
            mapOf
                [ "status", (if "GET" = methodOf def then 302 else 307)
                  "statusText", "Found"
                  "headers", mapOf [ "location", capability ]
                  "json", box (fun () -> (null: obj)) ]

    let given = credential [ apikey; secret ]
    given["base"] <- "https://api.example.test"
    given["clean"] <- mapOf (("values", box values) :: clean)
    given["system"] <- mapOf [ "fetch", box fetch ]
    let binary = mapOf [ "active", box false; "hosts", items [ if isListed then farHost ] ]
    given["feature"] <- observing surfaces |> over (mapOf [ "binary", binary ])

    let asking =
        Hooked(
            "asking",
            [ "PreResponse", (fun ctx -> seen.Add(ctx.Utility.Clean ctx (String.concat " " plain))) ]
        )

    keyedWith [ capture surfaces; asking ] given

let private moved
    (client: ProjectNameSDK)
    (move: Move)
    (ctrl: (string * obj) list)
    (surfaces: List<Surface>)
    : exn option =
    let entity = (entityOf client move.Of.Entity).Value
    entity.Data move.Of.Given |> ignore
    entity.Match move.Of.Given |> ignore
    let handle = handleOf entity move.Slot

    let came: Result<obj, exn> =
        try
            if move.IsRead then
                Ok(handle.Bytes(ctrl = ctrl))
            else
                Ok(handle.Put(Array.copy contentBytes, ctrl = ctrl))
        with err ->
            Error err

    match came with
    | Ok given -> surfaces.AddRange(formsOf "result" given)
    | Error err -> surfaces.AddRange(formsOf "error" err)

    surfaces.AddRange(formsOf "match" (entity.Match()))

    match explainOf ctrl with
    | null -> ()
    | explain -> surfaces.AddRange(formsOf "explain" explain)

    surfaces.AddRange(clientForms client)

    match came with
    | Ok _ -> None
    | Error err -> Some err

let addresses =
    suite
        "clean: an address of a file"
        [ test "no link to a file leaves the SDK in any form" (fun () ->
              match linking () with
              | None ->
                  printfn $"clean: link skipped, {unlinked}"
                  printfn "clean: link swept 0 surface(s), 0 leak(s)"
                  skip $"{unlinked}; nothing to sweep"
              | Some target ->
                  let surfaces = List<Surface>()

                  let kept =
                      [ for status in [ 200; 404 ] do
                            for _, ctrl in variants do
                                let client = swept unchanged (handing target status) surfaces
                                drive client target (ctrl ()) surfaces |> ignore
                                surfaces.AddRange(clientForms client)
                                yield! keptOf client ]

                  search "link " capabilityIn (diagnostics surfaces)
                  equal List.empty<string> kept)

          test "with clean off, the link shows" (fun () ->
              match linking () with
              | None -> skip $"{unlinked}; nothing to sweep"
              | Some target ->
                  let surfaces = List<Surface>()
                  drive (swept cleanOff (handing target 200) surfaces) target [ "explain", Props() ] surfaces |> ignore
                  shows "the link" capabilityIn (diagnostics surfaces))

          test "no address that a redirect names leaves the SDK in any form" (fun () ->
              if moves.IsEmpty then
                  printfn "clean: capability skipped, this SDK declares no binary slot"
                  printfn "clean: capability swept 0 surface(s), 0 leak(s)"
                  skip "no slot of this SDK moves bytes; nothing to sweep"

              let surfaces = List<Surface>()
              let hops = List<string>()
              let seen = List<obj>()

              let outcomes =
                  [ for move in moves do
                        // A write follows to another origin only where its host is listed.
                        for isListed in (if move.IsRead then [ false ] else [ true; false ]) do
                            for name, far in fars do
                                for variant, ctrl in variants do
                                    let client = moving [] isListed move far hops seen surfaces
                                    let err = moved client move (ctrl ()) surfaces
                                    (move, isListed, name, variant), err, keptOf client ]

              search "capability " capabilityIn surfaces

              // It is a secret of its call: the client keeps none of it, and the plain words
              // beside its signature stay readable.
              let kept = [ for _, _, kept in outcomes do yield! kept ]
              let hid = seen |> Seq.filter (fun text -> box (String.concat " " plain) <> text) |> List.ofSeq

              printfn
                  "clean: capability left %d value(s) with the client, hid plain words in %d call(s)"
                  kept.Length
                  hid.Length

              equal (List.empty<string>, List.empty<obj>) (kept, hid)
              check "a call was asked what it hides" (0 < seen.Count)
              check "a transfer reached the other origin" (hops.Contains capability)

              for (move, isListed, name, variant), err, _ in outcomes do
                  if not (move.IsRead || isListed) && "raise" = variant then
                      equal (name, "binary_redirect_refused") (name, (failure "a refused redirect" err).Code))

          test "with clean off, the address shows" (fun () ->
              match moves with
              | [] -> skip "no slot of this SDK moves bytes; nothing to sweep"
              | move :: _ ->
                  let surfaces = List<Surface>()
                  let far = fars |> List.find (fst >> (=) "broken") |> snd
                  let client = moving [ "active", false ] true move far (List()) (List()) surfaces

                  moved client move [ "explain", Props() ] surfaces |> failure "a broken transfer" |> ignore
                  shows "the address" capabilityIn surfaces) ]
