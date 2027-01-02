// ProjectName SDK test: the telemetry feature.

module ProjectNameSdk.Test.TelemetryFeatureTest

open System
open System.Collections.Generic
open System.Text.RegularExpressions
open ProjectNameSdk
open ProjectNameSdk.Feature

let private traced (options: (string * obj) list) (server: Server) : Harness =
    Harness([ "telemetry", options ], server)

let private spansOf (harness: Harness) : Props list = (harness.Feature<TelemetryFeature>()).Spans

let spans =
    suite
        "feature: telemetry"
        [ test "a call is a span, and its request carries the ids of it" (fun () ->
              let exported = List<Props>()
              let harness = traced [ "exporter", box exported.Add ] fine
              harness.Run "load" |> ignore
              let span = List.exactlyOne (spansOf harness)
              equal [ span ] exported
              equal ("widget.load", true) (span["name"], span["ok"])
              let trace, own = string span["traceId"], string span["spanId"]
              check $"the trace is {trace}" (Regex.IsMatch(trace, @"^[0-9a-f]{32}\z"))
              check $"the span is {own}" (Regex.IsMatch(own, @"^[0-9a-f]{16}\z"))
              equal trace (harness.Header "X-Trace-Id")
              equal own (harness.Header "X-Span-Id")
              equal $"00-{trace}-{own}-01" (harness.Header "traceparent")
              equal 0 (harness.Feature<TelemetryFeature>()).ActiveSpans)

          test "a call that failed is a span that says so" (fun () ->
              let harness = traced [] (always 500 [] null)
              harness.Run "load" |> ignore
              // This one fails before its request.
              harness.Run("load", at = "{id}", point = [ "params", items [ "id" ] ]) |> ignore
              equal (1, [ false; false ]) (harness.Sent.Length, [ for span in spansOf harness -> span["ok"] ])
              equal 0 (harness.Feature<TelemetryFeature>()).ActiveSpans)

          test "the newest spans are kept, and every one is exported" (fun () ->
              for count, kept, options in maxCases do
                  let exported = List<Props>()
                  let harness = traced (("exporter", box exported.Add) :: options) fine

                  for n in 1..count do
                      harness.Run("load", entity = $"w{n}") |> ignore

                  equal count exported.Count
                  let names = [ for span in spansOf harness -> string span["name"] ]
                  equal [ for n in count - kept + 1 .. count -> $"w{n}.load" ] names)

          test "the options give the ids, the clock and the names of the headers" (fun () ->
              let clock = Clock()
              let names = mapOf [ "trace", "X-A"; "span", "X-B"; "parent", "X-C" ]

              let server: Server =
                  fun _ _ _ ->
                      clock.Advance 25
                      answer 200 [] null

              let idgen (kind: string) : string = kind + "-1"
              let harness = traced [ "idgen", box idgen; clock.Now; "headers", names ] server
              harness.Run "load" |> ignore

              for name, value in [ "X-A", "trace-1"; "X-B", "span-1"; "X-C", "00-trace-1-span-1-01" ] do
                  equal (name, value) (name, string (harness.Header name))

              equal null (harness.Header "traceparent")
              equal 25 (spansOf harness).Head["durationMs"])

          test "a trace that the caller wrote gives way, whatever the case of its name" (fun () ->
              let harness = traced [] fine
              harness.Run("load", ctrl = [ "headers", mapOf [ "TraceParent", "old" ] ]) |> ignore
              equal null (harness.Header "TraceParent")
              check "no trace of the call's own" ((string (harness.Header "traceparent")).StartsWith "00-"))

          test "an exporter that raises changes nothing" (fun () ->
              let harness = traced [ "exporter", box failing ] fine
              check "the call failed" (harness.Run "load").Ok
              equal 1 (spansOf harness).Length)

          test "calls at once each have their own" (fun () ->
              let harness = traced [] fine
              equal 200 (harness.Crowd "load")
              let ids = [ for span in spansOf harness -> span["spanId"] ]
              equal (200, 200) (ids.Length, (List.distinct ids).Length)
              equal 0 (harness.Feature<TelemetryFeature>()).ActiveSpans) ]
