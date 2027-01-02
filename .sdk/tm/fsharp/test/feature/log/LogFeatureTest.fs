// ProjectName SDK test: the log feature.

module ProjectNameSdk.Test.LogFeatureTest

open System
open System.Collections.Generic
open System.IO
open ProjectNameSdk
open ProjectNameSdk.Util

let private steps = [ "PrePoint"; "PreSpec"; "PreRequest"; "PreResponse"; "PreResult" ]

/// The lines that one operation writes, with these options.
let private linesOf (options: (string * obj) list) : Props list =
    let was = Console.Error
    use written = new StringWriter()

    try
        Console.SetError written
        let harness = Harness([ "log", options ], fine)
        written.GetStringBuilder().Clear() |> ignore
        harness.Run "load" |> ignore
    finally
        Console.SetError was

    [ for line in written.ToString().Split('\n', StringSplitOptions.RemoveEmptyEntries) -> asProps (readJson line) ]

let private stepsOf (records: Props seq) : string list =
    [ for record in records do
          let hook = string record["hook"]

          if List.contains hook steps then
              hook ]

let logs =
    suite
        "feature: log"
        [ test "a line of JSON for each step of a call" (fun () ->
              let lines = linesOf []
              equal steps (stepsOf lines)
              let line = lines |> List.find (fun line -> "PreRequest" = string line["hook"])
              equal (30, "log") (line["level"], string line["name"])
              equal "load" (propAt [ "op"; "name" ] line)
              equal "GET" (propAt [ "spec"; "method" ] line)
              check "it has no time" (1_600_000_000_000L < toLong line["time"]))

          test "the level of the options leaves it out, or not" (fun () ->
              for level in [ "trace"; "debug"; "info"; "other" ] do
                  equal (level, steps) (level, stepsOf (linesOf [ "level", level ]))

              for level in [ "warn"; "error"; "fatal"; "silent" ] do
                  equal (level, []) (level, linesOf [ "level", level ]))

          test "a logger of the caller's has every record, whatever the level, and no line is written" (fun () ->
              let seen = List<Props>()
              equal [] (linesOf [ "level", "silent"; "logger", box seen.Add ])
              equal steps (stepsOf seen))

          test "a record holds no credential" (fun () ->
              let seen = List<Props>()
              let harness = Harness([ "log", [ "logger", box seen.Add ] ], fine)
              let given = mapOf [ "authorization", "Bearer CANARY-LOG-0123456789"; "x-plain", "kept" ]
              harness.Run("load", ctrl = [ "headers", given ]) |> ignore
              let text = jsonText (Items(Seq.map box seen))
              lacks "CANARY-LOG" text
              contains "kept" text)

          test "a logger that raises changes nothing" (fun () ->
              let harness = Harness([ "log", [ "logger", box failing ] ], fine)
              check "the call failed" (harness.Run "load").Ok) ]
