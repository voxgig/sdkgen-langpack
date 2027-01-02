// ProjectName SDK test: features together, and the requests that none of them counts. A
// project chooses its features, so each test names the ones that it needs.

module ProjectNameSdk.Test.FeaturesTest

open System
open ProjectNameSdk
open ProjectNameSdk.Util

let private recordsOf (harness: Harness) (feature: string) (name: string) : Props list =
    shown harness.Client feature name :?> Props list

/// Those of the features that this SDK has.
let private present (names: string list) : string list =
    match List.filter carries names with
    | [] -> needs names; []
    | present -> present

let together =
    suite
        "features"
        [ test "telemetry, debug and audit have one id for one call, and another for the next" (fun () ->
              let harness = Harness([ "telemetry", []; "debug", []; "audit", [] ], fine)
              harness.Run "load" |> ignore
              harness.Run "list" |> ignore

              let ids (feature: string) (name: string) =
                  [ for record in recordsOf harness feature name -> textOf (held "correlationId" record) ]

              let calls = ids "audit" "records"
              equal (2, false) ((List.distinct calls).Length, List.contains "" calls)
              equal calls (ids "telemetry" "spans")
              equal calls (ids "debug" "entries"))

          test "what the cache answers meets no failure of the network beneath it" (fun () ->
              let harness = Harness([ "netsim", [ "failEvery", 2 ]; "cache", [ "ttl", 10000 ] ], fine)
              equal [ true; true ] [ for _ in 1..2 -> (harness.Run "load").Ok ]
              equal 1 (shown harness.Client "netsim" "calls"))

          // A feature lives as long as its client, so what it kept of each call would pile
          // up.
          test "what a feature keeps of a call ends with the call" (fun () ->
              let names = present [ "audit"; "cost"; "debug"; "metrics"; "telemetry" ]
              let server = numbered (fun n -> answer (if 0 = n % 2 then 503 else 200) [] null)
              let harness = Harness([ for name in names -> name, [] ], server)
              let calls = [ for _ in 1..20 -> harness.Run "load" ]
              equal 10 (calls |> List.filter _.Ok |> List.length)

              for ran in calls do
                  for key in [ "debug_entry"; "metrics_start"; "telemetry_span" ] do
                      check $"{key} outlived its call" (not (ran.Ctx.Out.ContainsKey key))

              if carries "audit" then
                  equal 20 (recordsOf harness "audit" "records").Length)

          test "a function that cannot be called as its option says is refused by the option's name" (fun () ->
              let functions =
                  [ "audit", "sink"
                    "cache", "now"
                    "clienttrack", "idgen"
                    "cost", "sink"
                    "debug", "onEntry"
                    "idempotency", "keygen"
                    "log", "logger"
                    "metrics", "sink"
                    "netsim", "sleep"
                    "ratelimit", "now"
                    "retry", "sleep"
                    "streaming", "sleep"
                    "telemetry", "exporter"
                    "timeout", "now" ]

              let names = present (List.map fst functions)
              let wrong = box (fun (a: int) (b: string) -> string a + b)

              for name, key in functions do
                  if List.contains name names then
                      let err = refused "options_invalid" (fun () -> Harness([ name, [ key, wrong ] ], fine))
                      contains $"the {SdkOption.featurePath name key} option is not a function" err.Message) ]

let private elsewhere = "http://files.elsewhere.test/file"

/// A request to another origin than the API's, as for a file that has a link.
let private bare (harness: Harness) (spec: (string * obj) list) : obj =
    let ctx = harness.Root.Utility.MakeContext (mapOf [ "opname", "load" ]) harness.Root
    bareRequest ctx elsewhere (mapOf spec)

let bares =
    suite
        "features: a request to another origin"
        [ test "is not counted by cost, ratelimit or cache, and the API's are" (fun () ->
              let clock = Clock()

              let harness =
                  Harness(
                      [ "cost", [ "header", "x-cost" ]
                        "ratelimit", [ "rate", 1; "burst", 3; clock.Now; clock.Sleep ]
                        "cache", [ "ttl", 10000 ] ],
                      always 200 [ "x-cost", "5" ] (mapOf [ "ok", true ])
                  )

              let shown = shown harness.Client

              let counts () =
                  let attempts = (memberOf (shown "cost" "total") "attempts").Value
                  attempts, shown "ratelimit" "throttled", shown "cache" "hit", shown "cache" "miss"

              for _ in 1..4 do
                  equal 200 (prop "status" (bare harness []))

              equal (List.replicate 4 elsewhere) harness.Urls
              equal (0, 0, 0, 0) (counts ())
              equal null (shown "cost" "last")

              for _ in 1..4 do
                  harness.Fetch "GET" |> ignore

              equal [ "http://api.test/widget" ] (List.skip 4 harness.Urls)
              equal (1, 0, 3, 1) (counts ())
              equal "header" (prop "source" (shown "cost" "last")))

          test "takes no turn of the API's" (fun () ->
              let clock = Clock()
              let options = [ "rate", box 1; "burst", 3; clock.Now; clock.Sleep ]
              let harness = Harness([ "ratelimit", options ], fine)

              for wanted, send in [ 0, (fun () -> bare harness []); 1, (fun () -> harness.Fetch "GET") ] do
                  for _ in 1..4 do
                      send () |> ignore

                  equal wanted (shown harness.Client "ratelimit" "throttled"))

          test "goes out once, and as it was, whatever its answer" (fun () ->
              let wrappers: (string * (string * obj) list) list =
                  [ "cache", []
                    "cost", [ "header", "x-cost" ]
                    "netsim", []
                    "proxy", [ "url", "http://proxy.example.test:3128" ]
                    "ratelimit", [ "rate", 100 ]
                    "retry", []
                    "timeout", [ "ms", 5000 ] ]

              let names = present (List.map fst wrappers)
              let headers () = mapOf [ "content-type", "application/octet-stream"; "range", "bytes=0-9" ]

              for name, options in wrappers do
                  if List.contains name names then
                      let harness = Harness([ name, options ], always 403 [] null)
                      let got = bare harness [ "method", "GET"; "headers", headers () ]
                      let sent = [ for url, def in harness.Sent -> url, isBare def, held "headers" def ]
                      equal (name, 403, [ elsewhere, true, headers () ]) (name, prop "status" got, sent)) ]
