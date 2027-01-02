// ProjectName SDK test: the streaming feature.

module ProjectNameSdk.Test.StreamingFeatureTest

open System.Collections.Generic
open System.Diagnostics
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Feature

let private three = items [ for n in 1..3 -> box (mapOf [ "n", n ]) ]

let private streamed (options: (string * obj) list) : Harness =
    Harness([ "streaming", options ], always 200 [] three)

/// What a result streams: the number of each record, or those of each chunk.
let private numbersOf (ran: Ran) : obj list =
    let number (record: obj) : obj =
        match record with
        | :? IEntity as entity -> prop "n" (entity.Data())
        | record -> prop "n" record

    [ for item in (ran.Result.Stream.Value()) ->
          match item with
          | :? Items as chunk -> box [ for record in chunk -> number record ]
          | record -> number record ]

let streams =
    suite
        "feature: streaming"
        [ test "the records of a list come one by one" (fun () ->
              let harness = streamed []
              let ran = harness.Run "list"
              equal (true, [ 1; 2; 3 ]) (ran.Result.Streaming, numbersOf ran)
              equal 1 (harness.Feature<StreamingFeature>()).Opened)

          test "or in chunks" (fun () ->
              equal [ [ 1; 2 ]; [ 3 ] ] (numbersOf ((streamed [ "chunkSize", 2 ]).Run "list")))

          test "an empty list streams none" (fun () ->
              let ran = Harness([ "streaming", [] ], always 200 [] (Items())).Run "list"
              equal (true, []) (ran.Result.Streaming, numbersOf ran))

          test "with a wait before each" (fun () ->
              let waits = List<int>()
              let options = [ "chunkDelay", box 30; "sleep", box (fun (ms: int) -> waits.Add ms) ]
              equal [ 1; 2; 3 ] (numbersOf ((streamed options).Run "list"))
              equal [ 30; 30; 30 ] waits

              let took = Stopwatch.StartNew()
              numbersOf ((streamed [ "chunkDelay", 10 ]).Run "list") |> ignore
              check $"it took {took.ElapsedMilliseconds} ms" (20L <= took.ElapsedMilliseconds))

          test "only the operations of the options stream" (fun () ->
              let load = (streamed []).Run "load"
              equal (false, None) (load.Result.Streaming, Option.map ignore load.Result.Stream)
              let harness = streamed [ "ops", items [ "load" ] ]
              equal [ true; false ] [ for op in [ "load"; "list" ] -> (harness.Run op).Result.Streaming ])

          test "a result that failed does not, so that Stream raises its error" (fun () ->
              let harness = Harness([ "streaming", [] ], always 500 [] null)
              equal None (Option.map ignore (harness.Run "list").Result.Stream)
              equal 0 (harness.Feature<StreamingFeature>()).Opened)

          test "the signal ends a wait" (fun () ->
              let harness = streamed [ "chunkDelay", 20000 ]
              let source = new CancellationTokenSource()
              let ran = harness.Run("list", ctrl = [ "signal", source.Token ])
              source.CancelAfter 50
              let took = Stopwatch.StartNew()
              numbersOf ran |> ignore
              check $"it took {took.ElapsedMilliseconds} ms" (took.ElapsedMilliseconds < 5000L))

          test "calls at once are each counted" (fun () ->
              let harness = streamed []
              equal 200 (harness.Crowd "list")
              equal 200 (harness.Feature<StreamingFeature>()).Opened) ]
