// ProjectName SDK test: the metrics feature.

module ProjectNameSdk.Test.MetricsFeatureTest

open System.Collections.Generic
open ProjectNameSdk
open ProjectNameSdk.Feature

let private measured (options: (string * obj) list) (server: Server) : Harness =
    Harness([ "metrics", options ], server)

let private metricsOf (harness: Harness) : MetricsFeature = harness.Feature<MetricsFeature>()

/// What the `sink` option is called with, and that option.
let private sunk () : List<Props> * (string * obj) =
    let seen = List<Props>()
    seen, ("sink", box seen.Add)

let private countsOf (bucket: MetricsBucket) = bucket.Count, bucket.Ok, bucket.Err

let counters =
    suite
        "feature: metrics"
        [ test "calls are counted in all and by operation, with those that failed" (fun () ->
              let harness = measured [] (numbered (fun n -> answer (if 1 = n then 500 else 200) [] null))

              for op in [ "load"; "load"; "list" ] do
                  harness.Run op |> ignore

              let metrics = metricsOf harness
              equal (3, 2, 1) (countsOf metrics.Total)
              equal [ "widget.list"; "widget.load" ] metrics.Ops.Keys
              equal (2, 1, 1) (countsOf metrics.Ops["widget.load"])
              equal (1, 1, 0) (countsOf metrics.Ops["widget.list"]))

          test "so is one that fails before its request" (fun () ->
              let harness = measured [] fine
              harness.Run("load", at = "{id}", point = [ "params", items [ "id" ] ]) |> ignore
              equal ((1, 0, 1), 0) (countsOf (metricsOf harness).Total, harness.Sent.Length))

          test "the time of each is added, and the longest kept" (fun () ->
              let clock = Clock()

              let server =
                  numbered (fun n ->
                      clock.Advance(10 * n)
                      answer 200 [] null)

              let harness = measured [ clock.Now ] server

              for _ in 1..3 do
                  harness.Run "load" |> ignore

              let total = (metricsOf harness).Total
              equal (60L, 30L) (total.TotalMs, total.MaxMs))

          test "the sink has the counters once for each operation" (fun () ->
              let seen, sink = sunk ()
              let harness = measured [ sink ] fine
              harness.Run "load" |> ignore
              harness.Run "list" |> ignore
              let count (at: int) (path: string list) = propAt path seen[at]
              equal [ 1; 2 ] [ for at in 0..1 -> count at [ "total"; "count" ] ]
              equal (1, 1) (count 1 [ "ops"; "widget.load"; "count" ], count 1 [ "ops"; "widget.list"; "ok" ])
              let names = pairs (asProps (held "total" seen[1])) |> List.map fst |> List.sort
              equal [ "count"; "err"; "maxMs"; "ok"; "totalMs" ] names)

          test "a sink that raises changes nothing" (fun () ->
              let harness = measured [ "sink", box failing ] fine
              check "the call failed" (harness.Run "load").Ok
              equal 1 (metricsOf harness).Total.Count)

          // Clean masks a value by the name of its field, and an operation is no field.
          test "the sink has the counters of an operation whose name is sensitive" (fun () ->
              let seen, sink = sunk ()
              let harness = measured [ sink ] fine
              harness.Run("list", entity = "api_key_scope") |> ignore
              harness.Run("load", entity = "token") |> ignore

              for key in [ "api_key_scope.list"; "token.load" ] do
                  equal (key, 1) (key, propAt [ "ops"; key; "count" ] seen[1]))

          test "calls at once are each counted" (fun () ->
              let harness = measured [] fine
              equal 200 (harness.Crowd "load")
              equal 200 (metricsOf harness).Ops["widget.load"].Ok) ]

let actions =
    let audio = [ "$action", box "audio"; "id", "e1" ]
    let keysOf (harness: Harness) = List.ofSeq (metricsOf harness).Ops.Keys

    suite
        "feature: metrics: an action"
        [ test "is counted apart from its operation" (fun () ->
              let harness = measured [] fine

              for args in [ [ "id", box "e1" ]; audio; audio ] do
                  harness.Run("load", entity = "episode", args = args) |> ignore

              let metrics = metricsOf harness
              equal 3 metrics.Total.Count
              equal (1, 2) (metrics.Ops["episode.load"].Count, metrics.Ops["episode.load:audio"].Count))

          test "that is a secret is masked in the key, unless clean is off" (fun () ->
              let secret = "act10n-s3cret-canary"

              for options, key in
                  [ [], "episode.load:[redacted]"
                    [ "clean", box off ], "episode.load:" + secret ] do
                  let harness = Harness([ "metrics", [] ], fine, options)
                  harness.Root.Utility.CleanAdd harness.Root secret
                  harness.Run("load", entity = "episode", args = [ "$action", secret ]) |> ignore
                  equal [ key ] (keysOf harness))

          test "is masked where `action` is a sensitive name" (fun () ->
              let harness = Harness([ "metrics", [] ], fine, [ "clean", mapOf [ "keys", items [ "action" ] ] ])
              harness.Run("load", entity = "episode", args = audio) |> ignore
              equal [ "episode.load:[redacted]" ] (keysOf harness)) ]

let private move (harness: Harness) (op: string) (fields: (string * obj) list) : unit =
    harness.Run(op, entity = "episode", args = [ "$action", "audio" ], ctrl = moving "audio" fields)
    |> ignore

let transfers =
    suite
        "feature: metrics: a file"
        [ test "is counted by its bytes, those read apart from those written" (fun () ->
              let harness = measured [] fine
              move harness "load" [ "direction", "read"; "count", 5L ]
              move harness "load" [ "direction", "read"; "bytes", Array.zeroCreate<byte> 3 ]
              move harness "update" [ "direction", "write"; "count", 4L ]
              harness.Run("list", entity = "episode") |> ignore
              let metrics = metricsOf harness
              equal (Some { Read = 8L; Written = 4L }) metrics.Total.Bytes
              equal (Some { Read = 8L; Written = 0L }) metrics.Ops["episode.load:audio"].Bytes
              equal None metrics.Ops["episode.list"].Bytes)

          test "that is handed over as a stream has no count" (fun () ->
              let harness = measured [] fine
              move harness "load" [ "direction", "read"; "count", 0L; "streamed", true ]
              equal (1, None) ((metricsOf harness).Total.Count, (metricsOf harness).Total.Bytes)) ]
