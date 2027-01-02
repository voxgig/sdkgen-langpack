// ProjectName SDK test: the clienttrack feature.

module ProjectNameSdk.Test.ClienttrackFeatureTest

open ProjectNameSdk
open ProjectNameSdk.Feature

let private tracked (options: (string * obj) list) : Harness = Harness([ "clienttrack", options ], fine)
let private trackOf (harness: Harness) : ClienttrackFeature = harness.Feature<ClienttrackFeature>()

let tracks =
    suite
        "feature: clienttrack"
        [ test "each request names its client and itself" (fun () ->
              let harness = tracked [ "clientName", "acme"; "clientVersion", "1.2.3" ]
              harness.Run "load" |> ignore
              let first = harness.Header "X-Client-Id", harness.Header "X-Request-Id"
              equal "acme/1.2.3" (harness.Header "User-Agent")
              harness.Run "load" |> ignore
              let second = harness.Header "X-Client-Id", harness.Header "X-Request-Id"
              equal (fst first) (fst second)
              check "the requests have one name" (snd first <> snd second)
              let track = trackOf harness
              equal (fst second, snd second) (box track.Session, box track.LastRequestId)
              equal ("acme/1.2.3", 2) (track.ClientName, track.Requests))

          test "two clients have names of their own" (fun () ->
              let named () =
                  let harness = tracked []
                  harness.Run "load" |> ignore
                  harness.Header "X-Client-Id"

              check "they have one name" (named () <> named ()))

          test "a caller's agent and session stand, and its id of a request does not" (fun () ->
              let harness = tracked [ "idgen", box (fun (kind: string) -> kind + "-1") ]
              let given = mapOf [ "user-agent", "mine/1"; "x-client-id", "s1"; "x-request-id", "r1" ]
              harness.Run("load", ctrl = [ "headers", given ]) |> ignore

              for name, value in [ "user-agent", "mine/1"; "x-client-id", "s1"; "x-request-id", "request-1" ] do
                  let sent =
                      [ for key, value in pairs (asProps (held "headers" (snd harness.Sent.Head))) do
                            if name = lower key then
                                value ]

                  equal (name, [ value ]) (name, sent))

          test "the options name the headers, and a session" (fun () ->
              let names = mapOf [ "agent", "X-Agent"; "client", "X-Session"; "request", "X-Call" ]
              let harness = tracked [ "headers", names; "sessionId", "s1"; "clientName", "acme" ]
              harness.Run "load" |> ignore
              equal "s1" (harness.Header "X-Session")
              check "no name of the request" (not (isNull (harness.Header "X-Call")))
              contains "acme/" (string (harness.Header "X-Agent"))
              equal null (harness.Header "X-Request-Id"))

          test "the ids are the ones that the options' function gives" (fun () ->
              let harness = tracked [ "idgen", box (fun (kind: string) -> $"<{kind}>") ]
              harness.Run "load" |> ignore
              equal "<session>" (harness.Header "X-Client-Id")
              equal "<request>" (harness.Header "X-Request-Id"))

          test "calls at once each have a name of their own" (fun () ->
              let harness = tracked []
              equal 200 (harness.Crowd "load")
              let names = List.distinct (harness.Headers "X-Request-Id")
              equal (200, 200) (names.Length, (trackOf harness).Requests)) ]
