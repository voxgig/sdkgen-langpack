// ProjectName SDK test: the debug feature.

module ProjectNameSdk.Test.DebugFeatureTest

open System.Collections.Generic
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

let private debugged (options: (string * obj) list) (server: Server) : Harness =
    Harness([ "debug", options ], server)

let private entriesOf (harness: Harness) : Props list = (harness.Feature<DebugFeature>()).Entries

/// One entry, after one operation.
let private entryOf (harness: Harness) : Props = List.exactlyOne (entriesOf harness)

let private textAt (path: string) (entry: obj) : string =
    string (propAt (List.ofArray (path.Split '/')) entry)

let entries =
    suite
        "feature: debug"
        [ test "a call is an entry: its request, its status and how long it took" (fun () ->
              let clock = Clock()

              let server: Server =
                  fun _ _ _ ->
                      clock.Advance 40
                      answer 201 [] null

              let harness = debugged [ clock.Now ] server
              harness.Run "load" |> ignore
              let entry = entryOf harness

              for name, value in
                  [ "op", box "widget.load"
                    "method", "GET"
                    "url", "widget"
                    "status", 201
                    "ok", true
                    "durationMs", 40 ] do
                  equal (name, value) (name, entry[name])

              check "a trace without asking for one" (not (entry.ContainsKey "trace")))

          test "one that failed says so, and why where it had no result" (fun () ->
              let harness = debugged [] (always 500 [] null)
              harness.Run "load" |> ignore
              let entry = entryOf harness
              equal (false, 500) (entry["ok"], entry["status"])

              let harness = Harness([ "debug", [ "trace", true ]; "rbac", [ "deny", true ] ], fine)
              harness.Run "load" |> ignore
              let entry = entryOf harness
              equal false entry["ok"]
              contains "Permission" (textAt "error" entry))

          test "its headers are masked, by the names of the option too" (fun () ->
              let harness = debugged [ "redact", items [ "X-Secret" ] ] fine
              let given = mapOf [ "authorization", "Bearer secret"; "x-secret", "hide"; "x-ok", "show" ]
              harness.Run("load", ctrl = [ "headers", given ]) |> ignore

              for name, value in [ "authorization", "[redacted]"; "x-secret", "[redacted]"; "x-ok", "show" ] do
                  equal (name, value) (name, textAt $"headers/{name}" (entryOf harness))

              // The request goes out as it was.
              equal "hide" (harness.Header "x-secret"))

          test "the newest entries are kept, and the function of the options has every one" (fun () ->
              // It keeps fewer than the others where no option says how many.
              let cases =
                  [ for count, kept, options in maxCases do
                        if options.IsEmpty then 101, 100, options else count, kept, options ]

              for count, kept, most in cases do
                  let seen = List<Props>()
                  let harness = debugged (("onEntry", box seen.Add) :: most) fine

                  for n in 1..count do
                      harness.Run("load", entity = $"w{n}") |> ignore

                  let entries = entriesOf harness
                  equal (count, kept) (seen.Count, entries.Length)

                  if 0 < kept then
                      equal $"w{count - kept + 1}.load" (string entries.Head["op"]))

          test "a function that raises changes nothing" (fun () ->
              let harness = debugged [ "onEntry", box failing ] fine
              check "the call failed" (harness.Run "load").Ok
              equal 1 (entriesOf harness).Length)

          test "calls at once each have their own" (fun () ->
              let harness = debugged [ "max", 1000 ] fine
              equal 200 (harness.Crowd "load")
              let ids = List.distinct [ for entry in entriesOf harness -> entry["correlationId"] ]
              equal 200 ids.Length) ]

let traces =
    suite
        "feature: debug: a trace"
        [ test "holds what was asked, the request and what was sent" (fun () ->
              let query = mapOf [ "name", "q"; "orig", "q"; "kind", "query" ]
              let harness = debugged [ "trace", true ] fine

              harness.Run(
                  "create",
                  args = [ "name", "w1"; "q", "x" ],
                  point = [ "args", mapOf [ "query", items [ query ] ] ],
                  ctrl = [ "headers", mapOf [ "authorization", "Bearer secret"; "x-plain", "kept" ] ]
              )
              |> ignore

              let trace = held "trace" (entryOf harness)

              for path, value in
                  [ "context/op", "create"
                    "spec/method", "POST"
                    "spec/query/q", "x"
                    "spec/body/name", "w1"
                    "spec/headers/authorization", "[redacted]"
                    "fetchdef/method", "POST"
                    "fetchdef/headers/x-plain", "kept" ] do
                  equal (path, value) (path, textAt path trace)

              equal [ "name"; "q" ] (textsIn (propAt [ "context"; "reqdata" ] trace))
              contains "q=x" (textAt "fetchdef/url" trace))

          test "keeps the size of a body, and no field under a sensitive name" (fun () ->
              let field = "CANARY-PW-j4k8m2n6p0"
              let seen = List<Props>()
              let harness = debugged [ "trace", true; "onEntry", box seen.Add ] fine
              harness.Run("create", args = [ "name", "w1"; "password", field ]) |> ignore
              let sent = string (held "body" (snd harness.Sent.Head))
              contains field sent

              for entry in entriesOf harness @ List.ofSeq seen do
                  lacks field (jsonText entry)

              let fetchdef = asProps (propAt [ "trace"; "fetchdef" ] (entryOf harness))
              equal (sent.Length, false) (fetchdef["bodySize"], fetchdef.ContainsKey "body"))

          test "is there for a call that stops before its request" (fun () ->
              let harness = debugged [ "trace", true ] fine
              harness.Run("load", at = "{id}", point = [ "params", items [ "id" ] ]) |> ignore
              equal ("load", 0) (textAt "trace/context/op" (entryOf harness), harness.Sent.Length)) ]
