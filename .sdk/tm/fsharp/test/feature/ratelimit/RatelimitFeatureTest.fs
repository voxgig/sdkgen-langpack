// ProjectName SDK test: the ratelimit feature.

module ProjectNameSdk.Test.RatelimitFeatureTest

open System.Collections.Generic
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Feature

let private limited (options: (string * obj) list) : Harness =
    Harness([ "ratelimit", options ], fine)

let private loads (harness: Harness) (count: int) : unit =
    for _ in 1..count do
        check "the call failed" (harness.Run "load").Ok

let tokens =
    suite
        "feature: ratelimit"
        [ test "a request waits once the burst is spent" (fun () ->
              let clock = Clock()
              let harness = limited [ "rate", 1; "burst", 2; clock.Now; clock.Sleep ]
              loads harness 3
              let feature = harness.Feature<RatelimitFeature>()
              equal (1, 1000L, 1000L) (feature.Throttled, feature.WaitMs, clock.Time))

          test "the burst is the rate where no option says, and fills again with time" (fun () ->
              let clock = Clock()
              let harness = limited [ "rate", 2; clock.Now; clock.Sleep ]
              loads harness 2
              clock.Advance 1000
              loads harness 2
              equal 0 (harness.Feature<RatelimitFeature>()).Throttled
              loads harness 1
              equal (1, 1500L) ((harness.Feature<RatelimitFeature>()).Throttled, clock.Time))

          test "it fills no further than the burst" (fun () ->
              let clock = Clock()
              let harness = limited [ "rate", 1; "burst", 1; clock.Now; clock.Sleep ]
              clock.Advance 60000
              loads harness 2
              equal 1 (harness.Feature<RatelimitFeature>()).Throttled)

          test "calls that wait at once take their tokens in turn" (fun () ->
              let waits = List<int>()
              let still = [ "now", box (fun () -> 0L); "sleep", box (fun (ms: int) -> waits.Add ms) ]
              let harness = limited ([ "rate", box 4; "burst", 1 ] @ still)
              loads harness 6
              equal [ 250; 500; 750; 1000; 1250 ] waits
              equal 5 (harness.Feature<RatelimitFeature>()).Throttled)

          test "a rate of 0 is the default's, which ends a wait" (fun () ->
              let clock = Clock()
              loads (limited [ "rate", 0; clock.Now; clock.Sleep ]) 6
              equal 200 clock.Time)

          test "without a clock of the test's own, a wait is waited for" (fun () ->
              let took = System.Diagnostics.Stopwatch.StartNew()
              loads (limited [ "rate", 50; "burst", 1 ]) 2
              check $"it took {took.ElapsedMilliseconds} ms" (10L <= took.ElapsedMilliseconds))

          test "a cancel ends a wait, and nothing more is sent" (fun () ->
              let harness = limited [ "rate", 0.05; "burst", 1 ]
              loads harness 1
              endsAtCancel (fun () -> harness.Run("load", ctrl = cancelling 50))
              equal 1 harness.Sent.Length)

          test "calls at once take no token twice" (fun () ->
              let waits = ref 0
              let wait (_: int) : unit = Interlocked.Increment waits |> ignore
              let harness = limited [ "rate", 1000; "burst", 50; "now", box (fun () -> 0L); "sleep", box wait ]
              equal 200 (harness.Crowd "load")
              equal (150, 150) ((harness.Feature<RatelimitFeature>()).Throttled, waits.Value)) ]
