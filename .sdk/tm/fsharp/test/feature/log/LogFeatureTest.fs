// ProjectName SDK test: the log feature.

module ProjectNameSdk.Test.LogFeatureTest

open System
open System.Collections.Generic
open System.IO
open ProjectNameSdk
open ProjectNameSdk.Util

let private steps = [ "PrePoint"; "PreSpec"; "PreRequest"; "PreResponse"; "PreResult" ]

let private logging (options: (string * obj) list) : Harness = Harness([ "log", options ], fine)

/// The lines that one operation writes, of a client that is made beside another.
let private linesBeside (other: (string * obj) list option) (options: (string * obj) list) : Props list =
    let was = Console.Error
    use written = new StringWriter()

    try
        Console.SetError written
        let harness = logging options
        other |> Option.iter (logging >> ignore)
        written.GetStringBuilder().Clear() |> ignore
        harness.Run "load" |> ignore
    finally
        Console.SetError was

    [ for line in written.ToString().Split('\n', StringSplitOptions.RemoveEmptyEntries) -> asProps (readJson line) ]

let private linesOf: (string * obj) list -> Props list = linesBeside None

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

          test "the level of one client is not another's" (fun () ->
              equal steps (stepsOf (linesBeside (Some [ "level", "silent" ]) []))
              equal [] (linesBeside (Some []) [ "level", "silent" ]))

          test "there is one record for each hook that fires, but for those that end a call" (fun () ->
              let seen = List<Props>()
              let fired = List<string>()
              let records = items [ mapOf [ "id", "a" ]; mapOf [ "id", "b" ] ]
              let harness = Harness([ "log", [ "logger", box seen.Add ] ], always 200 [] records)
              let hooks = harness.Root.Utility.FeatureHook

              harness.Root.Utility.FeatureHook <-
                  fun ctx name ->
                      if not (List.contains name [ "PreDone"; "PreUnexpected" ]) then
                          fired.Add name

                      hooks ctx name

              seen.Clear()
              harness.Run "list" |> ignore
              let entity = Thing(harness.Client, "widget")
              entity.Match [ "id", "a" ] |> ignore
              entity.Data() |> ignore
              equal fired [ for record in seen -> record["hook"] ]

              for hook in [ "PostConstructEntity"; "SetMatch"; "GetMatch"; "GetData" ] do
                  check $"{hook} did not fire" (fired.Contains hook))

          test "a record that the level leaves out is not made, nor cleaned" (fun () ->
              let cleans (options: (string * obj) list) : int =
                  let harness = logging options
                  let count = ref 0
                  let clean = harness.Root.Utility.Clean

                  harness.Root.Utility.Clean <-
                      fun ctx value ->
                          count.Value <- count.Value + 1
                          clean ctx value

                  harness.Run "load" |> ignore
                  count.Value

              let without = cleans [ "level", "warn" ]
              equal (cleans [ "logger", box ignore<Props> ]) (without + steps.Length + 1))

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
