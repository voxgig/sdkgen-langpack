// ProjectName SDK test: the timeout feature.

module ProjectNameSdk.Test.TimeoutFeatureTest

open System
open System.Diagnostics
open System.IO
open System.Text
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

let private limited (ms: int) (server: Server) : Harness = Harness([ "timeout", [ "ms", ms ] ], server)
let private countOf (harness: Harness) : int = (harness.Feature<TimeoutFeature>()).Count

let deadlines =
    suite
        "feature: timeout"
        [ test "a slow request fails at the deadline, and is cancelled" (fun () ->
              let cancelled = new ManualResetEventSlim()

              let harness =
                  limited 10 (fun ctx url fetchdef ->
                      try
                          slow 20000 ctx url fetchdef
                      finally
                          cancelled.Set())

              let err = (harness.Run "load").Error
              equal "timeout" (codeOf err)
              contains "Request exceeded timeout of 10ms" err.Message
              equal (1, 10) (countOf harness, (harness.Feature<TimeoutFeature>()).Ms)
              soon (fun () -> cancelled.IsSet))

          test "a quick request passes" (fun () ->
              let harness = limited 20000 fine
              check "the call failed" (harness.Run "load").Ok
              equal 0 (countOf harness))

          test "a deadline of 0 or less is none" (fun () ->
              for ms in [ 0; -5 ] do
                  let harness = limited ms (slow 30)
                  check "the call failed" (harness.Run "load").Ok
                  let ctx = harness.Root.Utility.MakeContext (mapOf [ "opname", "load" ]) harness.Root

                  harness.Root.Client.Await ctx (fun left _ ->
                      equal Timeout.Infinite left
                      true))

          test "what a transport raises is the call's failure" (fun () ->
              let ran = (limited 20000 (fun ctx _ _ -> raise (ctx.MakeError("netsim_conn", "reset")))).Run "load"
              equal "netsim_conn" ran.Code)

          test "what lands late is a timeout, however late the caller looks" (fun () ->
              let caller = Environment.CurrentManagedThreadId
              let now () = if caller = Environment.CurrentManagedThreadId then 0L else 300L

              for raises in [ false; true ] do
                  let server: Server =
                      fun _ _ _ -> if raises then failwith "late" else answer 200 [] null

                  let harness = Harness([ "timeout", [ "ms", 100; "now", box now ] ], server)
                  equal "timeout" (harness.Run "load").Code
                  equal 1 (countOf harness))

          test "an answer that lands too late is let go once" (fun () ->
              let now () = int64 Environment.CurrentManagedThreadId * 1000L

              // By the clock, after the deadline, and after a cancel.
              for options, waits, cancels, code in
                  [ [ "ms", box 500; "now", box now ], false, false, "timeout"
                    [ "ms", 5 ], true, false, "timeout"
                    [ "ms", 20000 ], true, true, "request_aborted" ] do
                  let body = new Counted()
                  let released = new ManualResetEventSlim()
                  let source = new CancellationTokenSource()

                  let server: Server =
                      fun _ _ _ ->
                          if cancels then
                              source.Cancel()

                          if waits then
                              released.Wait()

                          holding 200 body

                  let harness = Harness([ "timeout", options ], server)
                  equal code (harness.Run("load", ctrl = [ "signal", source.Token ])).Code
                  released.Set()
                  soon (fun () -> 0 < body.Released)
                  Thread.Sleep 10
                  equal 1 body.Released)

          test "a cancel ends the wait" (fun () ->
              endsAtCancel (fun () -> (limited 20000 (slow 20000)).Run("load", ctrl = cancelling 50)))

          test "direct is held to the deadline too" (fun () ->
              let harness = limited 10 (slow 20000)
              equal "timeout" (codeOf (held "err" (harness.Client.Direct [ "path", "/a" ]))))

          if carries "retry" then
              test "a deadline ends the retry beneath it" (fun () ->
                  let asked = ref 0

                  let server: Server =
                      fun _ _ fetchdef ->
                          Interlocked.Increment asked |> ignore
                          (signalOf fetchdef).WaitHandle.WaitOne 20000 |> ignore
                          failwith "the request was ended"

                  let harness = Harness([ "retry", [ "minDelay", 1 ]; "timeout", [ "ms", 30 ] ], server)
                  equal "timeout" (harness.Run "load").Code
                  Thread.Sleep 100
                  equal 1 asked.Value)

          test "what a call waits for before its request is in the time of its first attempt" (fun () ->
              let clock = Clock()
              let harness = Harness([ "timeout", [ "ms", 20000; clock.Now ] ], fine)
              let root, utility = harness.Root, harness.Root.Utility
              let ctx = utility.MakeContext (mapOf [ "opname", "load" ]) root
              let given = ref 0

              let waits (ctx: Context) (takes: int) : int =
                  root.Client.Await ctx (fun ms _ ->
                      given.Value <- ms
                      clock.Advance takes
                      true)

                  given.Value

              let ask () =
                  utility.Fetcher ctx "http://api.test/a" (mapOf [ "method", "GET"; "headers", Props() ])

              equal [ 20000; 14000; 6000; 0 ] [ for takes in [ 6000; 8000; 10000; 0 ] -> waits ctx takes ]
              refused "timeout" ask |> ignore
              equal 200 (prop "status" (ask ()))
              equal 1 (countOf harness)
              let err = refused "timeout" (fun () -> root.Client.Await ctx (fun _ _ -> false))
              contains "Request exceeded timeout of 20000ms" err.Message
              equal (2, 20000) (countOf harness, (harness.Feature<TimeoutFeature>()).Ms)

              // A file transfer has no deadline.
              let file = utility.MakeContext (mapOf [ "opname", "load"; "ctrl", mapOf (moving "file" []) ]) root
              equal Timeout.Infinite (waits file 0))

          test "calls at once each have their own" (fun () ->
              let harness = limited 1 (slow 20000)
              equal 0 (harness.Crowd "load")
              equal 200 (countOf harness)) ]

let abandoned =
    suite
        "feature: timeout: an attempt given up"
        [ test "writes nothing that its caller sees, and one taken in time does" (fun () ->
              let seen =
                  List.sum
                      [ for round in 1..10 do
                            let attempt = Abandoned(1 = round % 2, 5, [])
                            let ran = attempt.Run()
                            equal "timeout" ran.Code
                            attempt.Land ran ]

              printfn $"timeout: 10 abandoned attempt(s), {seen} write(s) seen by the caller"
              equal 0 seen

              let taken = Abandoned(false, 60000, [])
              taken.Release()
              let ran = taken.Run()
              check "the call failed" ran.Ok
              equal 3 (taken.Land ran))

          test "masks the secrets that its call held, and keeps its own to itself" (fun () ->
              for early in [ false; true ] do
                  let link = "https://files.example.test/e1?sig=LINK-SECRET-0123456789"
                  let known = "KNOWN-SECRET-0123456789"
                  let told = "TOLD-SECRET-0123456789"
                  let shown = ref null

                  // The record hands out a link to a file, as a model says it.
                  let before (ctx: Context) =
                      let linked = mapOf [ "widget", mapOf [ "links", items [ "url" ] ] ]
                      ctx.Config <- over ctx.Config (mapOf [ "entity", linked ])
                      ctx.Entity.Data(mapOf [ "url", link ]) |> ignore
                      ctx.Utility.CleanAddCall ctx known

                  let late (ctx: Context) =
                      ctx.Utility.CleanAddCall ctx told
                      shown.Value <- ctx.Utility.Clean ctx $"{link} {known} {told}"

                  let attempt = Abandoned(early, 5, [], before, late)
                  let ran = attempt.Run()
                  ran.Ctx.Entity.Data(mapOf [ "id", "e2" ]) |> ignore
                  attempt.Land ran |> ignore
                  equal "[redacted] [redacted] [redacted]" shown.Value
                  equal told (ran.Ctx.Utility.Clean ran.Ctx told))

          test "ends its wait without a report and without a request" (fun () ->
              let wait = "latency", box 10

              let waits =
                  [ "netsim", [ wait ], 0
                    "netsim", [ wait; "offline", true ], 0
                    "netsim", [ wait; "errorTimes", 1 ], 0
                    "netsim", [ wait; "rateLimitTimes", 1 ], 0
                    "netsim", [ wait; "failTimes", 1 ], 0
                    "ratelimit", [ "burst", 0 ], 0
                    "retry", [ "retries", 1; "minDelay", 10 ], 1
                    "test", [ wait ], 0 ]
                  |> List.filter (fun (name, _, _) -> carries name)

              let late =
                  List.sum
                      [ for name, options, sent in waits do
                            let waiting = new ManualResetEventSlim()
                            let released = new ManualResetEventSlim()

                            let sleep (_: int) : unit =
                                waiting.Set()
                                released.Wait()

                            let given = options @ [ "sleep", box sleep ]
                            let given = if "test" = name then [ "net", box (mapOf given) ] else given
                            let timeout = [ "ms", box 5; heldClock waiting.Wait ]
                            let harness = Harness([ name, given; "timeout", timeout ], always 503 [] null)
                            let explain = Props()
                            equal (name, "timeout") (name, (harness.Run("load", ctrl = [ "explain", explain ])).Code)
                            let told = explain.Count
                            released.Set()
                            Thread.Sleep 20
                            explain.Count - told + harness.Sent.Length - sent ]

              printfn $"timeout: {waits.Length} wait(s) ended at the deadline, {late} late report(s) or request(s)"
              equal 0 late) ]

/// An answer: what its point declares, what the server sends, and what is read of it.
[<NoEquality; NoComparison>]
type private Kind =
    { Name: string
      Status: int
      Media: string
      Text: string
      Declared: Props
      Read: Props }

let private letters = String('x', 20)

let private jsonBody =
    { Name = "a JSON body"
      Status = 200
      Media = "application/json"
      Text = $$"""{"id":"{{letters}}"}"""
      Declared = mapOf [ "kind", "json" ]
      Read = mapOf [ "id", letters ] }

let private events =
    { jsonBody with
        Name = "an event stream"
        Media = "text/event-stream"
        Text = letters
        Read = mapOf [ "$body", letters ] }

let private declaredText =
    { events with
        Name = "a declared text"
        Media = "text/csv"
        Declared = mapOf [ "kind", "raw"; "media", "text/csv" ] }

let private fileError =
    { jsonBody with
        Name = "a file point's error"
        Status = 500
        Declared = mapOf [ "kind", "raw"; "media", "image/png"; "binary", true ] }

/// Whether this SDK reads a declared text, or a file: where an operation answers one.
let private readsRaw = makeUtility().Codec.ContainsKey "raw"

let private kinds =
    [ jsonBody
      if readsRaw then
          declaredText
      events
      fileError ]

/// The declared text, or the event stream where this SDK reads no other.
let private aText = kinds |> List.find (fun kind -> letters = kind.Text)

/// Sends the text in so many parts, one at once and one after each wait.
let private inParts (kind: Kind) (parts: int) (ms: int) : Answer =
    fun stream ->
        send stream (head kind.Status [ "Content-Type", kind.Media ])

        for part in Seq.chunkBySize ((kind.Text.Length + parts - 1) / parts) kind.Text do
            send stream (String part)
            Thread.Sleep ms

/// One request for an answer of this kind by the pipeline's own steps, since an
/// operation that answers a file would first ask where it goes.
let private ask (kind: Kind) (harness: Harness) (ctrl: (string * obj) list) : Ran =
    let utility = harness.Root.Utility
    let ctx = utility.MakeContext (mapOf [ "opname", "load"; "ctrl", mapOf ctrl ]) harness.Root
    ctx.Op <- Operation(mapOf [ "name", "load"; "entity", "x" ])
    ctx.Point <- mapOf [ "response", kind.Declared; "transform", mapOf [ "res", "`body`" ] ]
    let root = SdkOption.text harness.Root "base"
    ctx.Spec <- Spec(mapOf [ "base", root; "path", "thing"; "method", "GET"; "headers", Props(); "step", "s" ])
    utility.MakeRequest ctx |> ignore
    utility.MakeResponse ctx |> ignore

    { Value = ctx.Result.Body
      Error = ctx.Result.Err
      Ctx = ctx }

/// The answer of this kind with the body, and a json of its own where it has one.
let private given (kind: Kind) (more: (string * obj) list) : Server =
    fun _ _ _ ->
        over
            (mapOf
                [ "status", kind.Status
                  "statusText", "OK"
                  "headers", mapOf [ "content-type", kind.Media ] ])
            (mapOf more)

let private overTheWire (ms: int) (origin: Origin) : Harness =
    let real: Server = fun ctx url fetchdef -> defaultFetch ctx url fetchdef
    Harness([ "timeout", [ "ms", ms ] ], real, [ "base", origin.Base ])

let private codeFor (kind: Kind) : string = if kind.Status < 400 then null else "request_status"

let bodies =
    suite
        "feature: timeout: a body"
        [ test "that comes before the deadline is read as ever" (fun () ->
              for kind in kinds do
                  use origin = new Origin(fun _ -> inParts kind 5 5)
                  let ran = ask kind (overTheWire 20000 origin) []
                  equal (kind.Name, codeFor kind) (kind.Name, ran.Code)
                  equal kind.Read ran.Body)

          test "that stalls or trickles fails at the deadline" (fun () ->
              for kind in kinds do
                  for parts, ms in [ 2, 3000; 20, 20 ] do
                      use origin = new Origin(fun _ -> inParts kind parts ms)
                      let took = Stopwatch.StartNew()
                      let ran = ask kind (overTheWire 100 origin) []
                      equal (kind.Name, parts, "timeout") (kind.Name, parts, ran.Code)
                      check $"it took {took.ElapsedMilliseconds} ms" (took.ElapsedMilliseconds < 2500L))

          test "under way ends at a cancel" (fun () ->
              for kind in kinds do
                  use origin = new Origin(fun _ -> inParts kind 2 3000)
                  endsAtCancel (fun () -> ask kind (overTheWire 20000 origin) (cancelling 150)))

          test "that its transport reads late is held to the deadline" (fun () ->
              let late () : obj =
                  Thread.Sleep 1000
                  null

              for kind in [ jsonBody; fileError ] do
                  let harness = limited 20 (given kind [ "body", "late"; "json", box late ])
                  equal (kind.Name, "timeout") (kind.Name, (ask kind harness []).Code))

          test "is let go once, whether the deadline gives it up or it is read" (fun () ->
              for kind in kinds do
                  if kind.Name <> jsonBody.Name then
                      for stalls in [ true; false ] do
                          let text = if stalls then kind.Text.Substring(0, 5) else kind.Text
                          let body = new Source(text, stalls = stalls)
                          let ms, code = if stalls then 20, "timeout" else 20000, codeFor kind
                          let ran = ask kind (limited ms (given kind [ "body", body; "stream", body ])) []
                          equal (kind.Name, code) (kind.Name, ran.Code)
                          soon (fun () -> 0 < body.Released)
                          Thread.Sleep 10
                          equal (kind.Name, 1) (kind.Name, body.Released))

          test "that ends because its call was cancelled is not whole" (fun () ->
              for kind in kinds |> List.filter (fun kind -> kind.Name <> jsonBody.Name) do
                  use source = new CancellationTokenSource()
                  let body = new Source("x", ends = (fun _ -> source.Cancel()))
                  let harness = limited 20000 (given kind [ "body", body; "stream", body ])
                  equal (kind.Name, "request_aborted") (kind.Name, (ask kind harness [ "signal", source.Token ]).Code)
                  soon (fun () -> 1 = body.Released))

          test "that breaks off keeps its error" (fun () ->
              let cut = IOException "cut"
              let body = new Source("x", cut)
              let ran = ask aText (limited 20000 (given aText [ "body", body ])) []
              equal "response_body_read" ran.Code
              check "its cause is another" (same cut (ran.Error :?> ProjectNameError).Cause))

          // A long text stops at the bound, and a file is not the pipeline's to read.
          test "is read no further than the pipeline reads it" (fun () ->
              let file = { fileError with Status = 200; Media = "image/png" }

              for kind, length, most, code in
                  [ aText, null, 8192, "response_too_large"
                    aText, "100000", 0, "response_too_large"
                    if readsRaw then
                        file, null, 0, null ] do
                  let body = new Source(String('x', 100000))
                  let headers = mapOf [ "content-type", kind.Media; "content-length", length ]
                  let server = given kind [ "body", body; "headers", headers ]
                  let harness = Harness([ "timeout", [ "ms", 20000 ] ], server, [ "limit", mapOf [ "buffer", 64 ] ])
                  let ran = ask kind harness []
                  equal (kind.Name, code) (kind.Name, ran.Code)
                  check $"read {body.Taken} bytes" (body.Taken <= most)
                  equal (kind.Name, 1) (kind.Name, body.Released))

          test "that was read ahead is the answer's as it came, and reads twice" (fun () ->
              let sent =
                  mapOf
                      [ "status", 203
                        "statusText", "Fine"
                        "url", "http://h/b"
                        "headers", mapOf [ "x-n", "7" ]
                        "body", "text"
                        "json", box (fun () -> box (mapOf [ "n", 1 ])) ]

              let answer = asProps ((limited 20000 (fun _ _ _ -> sent)).Fetch "GET")

              for name in [ "status"; "statusText"; "url"; "headers"; "body" ] do
                  equal (held name sent) (held name answer)

              let json = held "json" answer :?> (unit -> obj)
              equal (mapOf [ "n", 1 ]) (json ())
              check "the second is another" (same (json ()) (json ())))

          test "that stalls is asked for again by retry" (fun () ->
              let server: Server =
                  let stalling = new Source("x", stalls = true)
                  let replies = [ given aText [ "body", stalling ]; given aText [ "body", new Source(letters) ] ]
                  let count = ref 0
                  fun ctx url fetchdef -> replies[Interlocked.Increment count - 1] ctx url fetchdef

              let harness = Harness([ "timeout", [ "ms", 300 ]; "retry", [ "retries", 1; "minDelay", 0 ] ], server)
              let ran = ask aText harness []
              equal (null, 2) (ran.Code, harness.Sent.Length)
              equal aText.Read ran.Body) ]
