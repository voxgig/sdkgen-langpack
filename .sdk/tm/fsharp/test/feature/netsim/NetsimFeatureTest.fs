// ProjectName SDK test: the netsim feature.

module ProjectNameSdk.Test.NetsimFeatureTest

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text
open ProjectNameSdk
open ProjectNameSdk.Feature

let private simulated (options: (string * obj) list) : Harness =
    Harness([ "netsim", options ], fine)

let private loads (harness: Harness) (count: int) : Ran list =
    [ for _ in 1..count -> harness.Run "load" ]

let conditions =
    suite
        "feature: netsim"
        [ test "a fixed latency, and then the transport" (fun () ->
              let clock = Clock()
              let harness = simulated [ "latency", 250; clock.Sleep ]
              check "the call failed" (harness.Run "load").Ok
              equal 250 clock.Time
              equal 1 (harness.Feature<NetsimFeature>()).Calls
              equal 1 harness.Sent.Length)

          test "a latency of a range is within it, and the same for the same seed" (fun () ->
              let waited (seed: int) : int64 =
                  let clock = Clock()
                  let range = mapOf [ "min", 100; "max", 300 ]
                  (simulated [ "latency", range; "seed", seed; clock.Sleep ]).Run "load" |> ignore
                  check $"waited {clock.Time} ms" (100L <= clock.Time && clock.Time < 300L)
                  clock.Time

              equal (waited 7) (waited 7)
              check "another seed waited as long" (waited 7 <> waited 8))

          test "a range of one length is exact" (fun () ->
              let clock = Clock()
              (simulated [ "latency", mapOf [ "min", 50; "max", 50 ]; clock.Sleep ]).Run "load" |> ignore
              equal 50 clock.Time)

          test "a latency without a clock of the test's own is waited for" (fun () ->
              let took = Stopwatch.StartNew()
              check "the call failed" ((simulated [ "latency", 15 ]).Run "load").Ok
              check $"it took {took.ElapsedMilliseconds} ms" (8L <= took.ElapsedMilliseconds))

          test "no option delays nothing and fails nothing" (fun () ->
              check "the call failed" ((simulated []).Run "load").Ok)

          test "the first calls fail with a status" (fun () ->
              let runs = loads (simulated [ "failTimes", 2; "failStatus", 500 ]) 3
              equal [ 500; 500; 200 ] [ for ran in runs -> ran.Result.Status ]
              equal [ false; false; true ] [ for ran in runs -> ran.Ok ])

          test "every so many calls fail" (fun () ->
              equal [ true; false; true; false ] [ for ran in loads (simulated [ "failEvery", 2 ]) 4 -> ran.Ok ])

          test "calls fail at a rate, the same ones for the same seed" (fun () ->
              let failed (seed: int) (rate: float) : bool list =
                  [ for ran in loads (simulated [ "failRate", rate; "seed", seed ]) 20 -> ran.Ok ]

              equal (List.replicate 20 false) (failed 5 1.0)
              equal (failed 5 0.5) (failed 5 0.5)
              equal [ false; true ] (failed 5 0.5 |> List.distinct |> List.sort))

          test "the first calls fail without an answer" (fun () ->
              let harness = simulated [ "errorTimes", 1 ]
              equal [ "netsim_conn"; null ] [ for ran in loads harness 2 -> ran.Code ]
              equal 1 harness.Sent.Length)

          test "offline, every call fails" (fun () ->
              let harness = simulated [ "offline", true ]
              equal [ "netsim_offline"; "netsim_offline" ] [ for ran in loads harness 2 -> ran.Code ]
              equal 0 harness.Sent.Length)

          test "the first calls are told to wait" (fun () ->
              let ran = (simulated [ "rateLimitTimes", 1; "retryAfter", 3 ]).Run "load"
              equal 429 ran.Result.Status
              equal "3" ran.Result.Headers["retry-after"])

          test "the explain record says what a call met" (fun () ->
              let explain = Props()
              let harness = simulated [ "failTimes", 1 ]
              harness.Run("load", ctrl = [ "explain", explain ]) |> ignore

              equal
                  (mapOf [ "calls", 1; "applied", items [ mapOf [ "failStatus", 503 ] ] ])
                  explain["netsim"])

          test "the newest records are kept, and every call is counted" (fun () ->
              for count, kept, options in maxCases do
                  let harness = simulated ([ "errorTimes", box 1; "failTimes", 2 ] @ options)
                  loads harness count |> ignore
                  let feature = harness.Feature<NetsimFeature>()
                  equal (count, kept) (feature.Calls, feature.Applied.Length)

                  // The error is the oldest of them.
                  if 0 < kept then
                      equal 503 (held "failStatus" feature.Applied.Head))

          test "a cancel ends a latency, before the transport" (fun () ->
              let harness = simulated [ "latency", 20000 ]
              endsAtCancel (fun () -> harness.Run("load", ctrl = cancelling 50))
              equal 0 harness.Sent.Length)

          test "calls at once are each counted" (fun () ->
              let harness = simulated [ "failEvery", 2 ]
              equal 100 (harness.Crowd "load")
              equal 200 (harness.Feature<NetsimFeature>()).Calls) ]

/// A body of ten bytes that comes five at a time.
type private Halves() =
    inherit MemoryStream(Encoding.ASCII.GetBytes "abcdefghij")
    override _.Read(buffer: byte[], offset: int, count: int) : int = base.Read(buffer, offset, min 5 count)
    override _.CanSeek = false

/// What a body gives, and the code that it fails with, if any.
let private drained (answer: obj) : string * string =
    let got = StringBuilder()
    let buffer = Array.zeroCreate<byte> 64

    match held "body" (asProps answer) with
    | :? Stream as body ->
        try
            let mutable count = body.Read(buffer, 0, buffer.Length)

            while 0 < count do
                got.Append(Encoding.Latin1.GetString(buffer, 0, count)) |> ignore
                count <- body.Read(buffer, 0, buffer.Length)

            string got, null
        with err ->
            string got, codeOf err
    | _ -> "", null

let bodies =
    /// A network with this fault in a body, whose server answers ten bytes, and what
    /// was waited.
    let faulted (fault: string) (fields: (string * obj) list) (answered: Props) =
        let waits = List<int>()

        let server: Server =
            fun _ _ _ ->
                let answer = shallow answered
                answer["body"] <- new Halves()
                answer

        let options = [ "body", box (mapOf [ fault, mapOf fields ]); "sleep", box (fun (ms: int) -> waits.Add ms) ]
        Harness([ "netsim", options ], server), waits

    let found = mapOf [ "status", 200; "statusText", "OK"; "headers", Props() ]
    let read = [ "transfer", box (mapOf [ "direction", "read"; "slot", "f" ]) ]
    let fetched (harness: Harness) = drained (harness.Fetch("GET", read))
    let whole = "abcdefghij", (null: string)

    suite
        "feature: netsim: a body"
        [ test "that is cut fails after its bytes, once" (fun () ->
              let harness, _ = faulted "cut" [ "after", 4; "times", 1 ] found
              equal ("abcd", "netsim_cut") (fetched harness)
              equal whole (fetched harness))

          test "that is corrupt has a byte flipped, so many times" (fun () ->
              let harness, _ = faulted "corrupt" [ "at", 6; "times", 2 ] found
              let flipped = "abcdef" + string (char (int 'g' ^^^ 0xff)) + "hij", (null: string)
              equal flipped (fetched harness)
              equal flipped (fetched harness)
              equal whole (fetched harness))

          test "that stalls waits by the sleep option" (fun () ->
              let harness, waits = faulted "stall" [ "after", 3; "ms", 250 ] found
              equal whole (fetched harness)
              equal [ 250 ] waits)

          test "meets no fault where it is an error's, or no file's" (fun () ->
              let failed, _ = faulted "cut" [ "after", 1; "times", -1 ] (over found (mapOf [ "status", 404 ]))
              equal whole (fetched failed)

              let harness, _ = faulted "cut" [ "after", 1; "times", -1 ] found
              equal whole (drained (harness.Fetch "GET"))
              equal ("a", "netsim_cut") (fetched harness)) ]
