// ProjectName SDK test: the network that test mode plays, through direct calls, which
// every SDK has.

module ProjectNameSdk.Test.NetsimTest

open System.Diagnostics
open ProjectNameSdk

/// A client in test mode on such a network. A project may start retry for every client,
/// whose next attempt would succeed.
let private on (net: (string * obj) list) : ProjectNameSDK =
    let options = atPath (mapOf [ "feature", mapOf [ "retry", off ] ])
    ProjectNameSDK.TestSDK((if net.IsEmpty then [] else [ "net", mapOf net ]), pairs options)

let private ping (client: ProjectNameSDK) : Props = client.Direct [ "path", "/ping" ]
let private statusOf (answer: Props) : int = toInt answer["status"]
let private failed = [ "fail", box (mapOf [ "times", 1; "status", 503 ]) ]

let network =
    suite
        "test mode: the network"
        [ test "offline, a request fails" (fun () ->
              let answer = ping (on [ "offline", true ])
              equal false answer["ok"]
              equal "netsim_offline" (codeOf (held "err" answer :?> exn)))

          test "a failure shows its status, and passes" (fun () ->
              let client = on failed
              let answer = ping client
              equal (false, 503) (answer["ok"], statusOf answer)
              check "the next one failed too" (503 <> statusOf (ping client)))

          test "an answer has no text" (fun () ->
              for net in [ []; failed ] do
                  equal null (held "text" (ping (on net))))

          test "a latency delays the answer" (fun () ->
              let client = on [ "latency", mapOf [ "min", 60; "max", 60 ] ]
              let took = Stopwatch.StartNew()
              ping client |> ignore
              check $"it took {took.ElapsedMilliseconds} ms" (55L <= took.ElapsedMilliseconds))

          test "a cancel ends a request in flight" (fun () ->
              let client = on [ "latency", mapOf [ "min", 20000; "max", 20000 ] ]
              let took = Stopwatch.StartNew()
              let answer = client.Direct [ "path", "/ping"; "ctrl", mapOf (cancelling 20) ]
              equal (false, "request_aborted") (answer["ok"], codeOf (held "err" answer :?> exn))
              check $"it ended after {took.ElapsedMilliseconds} ms" (took.ElapsedMilliseconds < 5000L))

          test "without one, a request is answered at once" (fun () ->
              let client = on []
              equal "test" client.Mode
              check "it has no status" (0 < statusOf (ping client))) ]
