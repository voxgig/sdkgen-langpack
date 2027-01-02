// ProjectName SDK test: the audit feature.

module ProjectNameSdk.Test.AuditFeatureTest

open System.Collections.Generic
open ProjectNameSdk
open ProjectNameSdk.Feature

let private audited (options: (string * obj) list) (server: Server) : Harness =
    Harness([ "audit", options ], server)

let private recordsOf (harness: Harness) : Props list = (harness.Feature<AuditFeature>()).Records

let records =
    suite
        "feature: audit"
        [ test "an operation is one record: who asked, for what, when and how it ended" (fun () ->
              let clock = Clock()
              clock.Advance 1700000000
              let seen = List<Props>()
              let options = [ "actor", box "svc"; "sink", box seen.Add; clock.Now ]
              let harness = audited options (numbered (fun n -> answer (if 1 = n then 500 else 200) [] null))
              harness.Run "remove" |> ignore
              harness.Run("load", ctrl = [ "actor", "per-call" ]) |> ignore
              let records = recordsOf harness
              equal records seen

              for record, want in
                  List.zip
                      records
                      [ [ "seq", box 1; "actor", "svc"; "op", "remove"; "outcome", "error"; "status", 500 ]
                        [ "seq", 2; "actor", "per-call"; "op", "load"; "outcome", "ok"; "status", 200 ] ] do
                  for name, value in want @ [ "entity", "widget"; "ts", 1700000000 ] do
                      equal (name, value) (name, record[name]))

          test "one that fails before its request is a record too" (fun () ->
              let harness = audited [] fine
              harness.Run("load", at = "{id}", point = [ "params", items [ "id" ] ]) |> ignore
              equal [ "error" ] [ for record in recordsOf harness -> record["outcome"] ])

          test "the actor is anonymous where nothing names one" (fun () ->
              let harness = audited [] fine
              harness.Run "load" |> ignore
              equal "anonymous" (recordsOf harness).Head["actor"])

          test "the newest records are kept, and the sink has every one" (fun () ->
              for count, kept, options in maxCases do
                  let seen = List<Props>()
                  let harness = audited (("sink", box seen.Add) :: options) fine

                  for _ in 1..count do
                      harness.Run "load" |> ignore

                  let records = recordsOf harness
                  equal (count, kept) (seen.Count, records.Length)

                  if 0 < kept then
                      equal (count - kept + 1, count) (records.Head["seq"], (List.last records)["seq"]))

          test "a sink that raises changes nothing" (fun () ->
              let harness = audited [ "sink", box failing ] fine
              check "the call failed" (harness.Run "load").Ok
              equal 1 (recordsOf harness).Length)

          test "an action is named, and an operation without one has none" (fun () ->
              let harness = audited [] fine
              harness.Run("load", entity = "episode", args = [ "id", "e1" ]) |> ignore
              harness.Run("load", entity = "episode", args = [ "$action", "audio" ]) |> ignore
              equal [ false; true ] [ for record in recordsOf harness -> record.ContainsKey "action" ]
              let last = List.last (recordsOf harness)
              equal ("load", "audio") (string last["op"], string last["action"]))

          test "a file is named by its slot, with the bytes that moved or that it was streamed" (fun () ->
              let harness = audited [] fine


              for op, fields in
                  [ "load", [ "direction", box "read"; "count", 5L ]
                    "load", [ "direction", "read"; "bytes", Array.zeroCreate<byte> 3 ]
                    "update", [ "direction", "write"; "count", 4L ]
                    "load", [ "direction", "read"; "count", 0L; "streamed", true ] ] do
                  harness.Run(op, entity = "episode", ctrl = moving "audio" fields) |> ignore

              harness.Run("list", entity = "episode") |> ignore

              equal
                  [ "audio", box 5L, null
                    "audio", 3L, null
                    "audio", 4L, null
                    "audio", null, box true
                    null, null, null ]
                  [ for record in recordsOf harness do
                        held "slot" record, held "bytes" record, held "streamed" record ])

          test "calls at once each have their own number" (fun () ->
              let harness = audited [] fine
              equal 200 (harness.Crowd "load")
              equal [ 1..200 ] [ for record in recordsOf harness -> record["seq"] ]) ]
