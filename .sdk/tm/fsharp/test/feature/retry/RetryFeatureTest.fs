// ProjectName SDK test: the retry feature.

module ProjectNameSdk.Test.RetryFeatureTest

open System
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

/// A client that tries again, where no option says otherwise three times and after
/// a millisecond more or less.
let private retrying (options: (string * obj) list) (server: Server) : Harness =
    let quick = mapOf [ "retries", 3; "minDelay", 1; "jitter", false ]
    Harness([ "retry", pairs (over quick (mapOf options)) ], server)

/// A server that answers with each status in turn, and then with the last.
let private statuses (given: int list) : Server =
    numbered (fun n -> answer (List.item (min n given.Length - 1) given) [] (mapOf [ "ok", true ]))

let private attemptsOf (harness: Harness) : int = (harness.Feature<RetryFeature>()).Attempts

let attempts =
    suite
        "feature: retry"
        [ test "a failure that passes is tried again, each wait longer" (fun () ->
              let clock = Clock()
              let harness = retrying [ "minDelay", 10; clock.Sleep ] (statuses [ 503; 500; 200 ])
              check "the call failed" (harness.Run "load").Ok
              equal (2, 30L) (attemptsOf harness, clock.Time)

              equal
                  [ mapOf [ "attempt", 1; "status", 503; "wait", 10 ]
                    mapOf [ "attempt", 2; "status", 500; "wait", 20 ] ]
                  (harness.Feature<RetryFeature>()).Retries)

          test "the last answer stands once no retry is left" (fun () ->
              let harness = retrying [ "retries", 2 ] (statuses [ 500 ])
              equal 500 (harness.Run "load").Result.Status
              equal 3 harness.Sent.Length)

          test "the newest records are kept, and every attempt is counted" (fun () ->
              for count, kept, options in maxCases do
                  let options = [ "retries", box count; "factor", 1; Clock().Sleep ] @ options
                  let harness = retrying options (numbered (fun n -> answer (if n <= count then 503 else 200) [] null))
                  check "the call failed" (harness.Run "load").Ok
                  let feature = harness.Feature<RetryFeature>()
                  equal (count, kept) (feature.Attempts, feature.Retries.Length)

                  if 0 < kept then
                      equal 2 (held "attempt" feature.Retries.Head))

          test "only a status that may pass is tried again, by the list of the option" (fun () ->
              let sent (options: (string * obj) list) (status: int) : int =
                  let harness = retrying options (statuses [ status; 200 ])
                  harness.Run "load" |> ignore
                  harness.Sent.Length

              for status in [ 408; 425; 429; 500; 502; 503; 504 ] do
                  equal (status, 2) (status, sent [] status)

              for status in [ 400; 401; 404; 409; 501 ] do
                  equal (status, 1) (status, sent [] status)

              equal [ 2; 1 ] [ for status in [ 404; 503 ] -> sent [ "statuses", items [ 404 ] ] status ]
              equal 1 (sent [ "statuses", Items() ] 503)
              equal 2 (sent [ "statuses", null ] 503))

          test "a transport that raises is tried again, and its failure stands at last" (fun () ->
              let harness = retrying [ "retries", 2 ] (fun _ _ _ -> raise (InvalidOperationException "boom"))
              let err = (harness.Run "load").Error
              equal "ProjectNameSDK: load: boom" err.Message
              equal 3 harness.Sent.Length)

          test "no answer at all is tried again" (fun () ->
              let harness = retrying [] (numbered (fun n -> if n < 2 then null else answer 200 [] (Props())))
              check "the call failed" (harness.Run "load").Ok
              equal 2 harness.Sent.Length)

          test "an answer without a status is not" (fun () ->
              let harness = retrying [] (fun _ _ _ -> over (answer 200 [] null) (mapOf [ "status", "weird" ]))
              harness.Run "load" |> ignore
              equal 1 harness.Sent.Length)

          test "a refusal of the SDK's own is not repeated, a failure is" (fun () ->
              let sent (code: string) =
                  let clock = Clock()

                  let harness =
                      retrying [ "retries", 2; clock.Sleep ] (fun ctx _ _ -> raise (ctx.MakeError(code, "no answer")))

                  equal code (harness.Run "load").Code
                  code, harness.Sent.Length, attemptsOf harness, clock.Time

              for code in
                  [ "binary_source_spent"
                    "fetch_getonly_block"
                    "fetch_tls"
                    "hmac_secret"
                    "request_aborted"
                    "request_body_encode" ] do
                  equal (code, 1, 0, 0L) (sent code)

              for code in [ "timeout"; "netsim_conn" ] do
                  equal (code, 3, 2, 3L) (sent code))

          test "a fingerprint that is none is refused once" (fun () ->
              let clock = Clock()
              let client = idleClient [ "base", box "https://127.0.0.1:1"; "tls", mapOf [ "fingerprint", "none" ] ]
              install client "retry" [ clock.Sleep ]
              let answer = client.Direct [ "path", "/w" ]
              equal ("fetch_tls", 0L) (codeOf (held "err" answer), clock.Time))

          test "a record masks a secret that its error quotes" (fun () ->
              let secret = "sk-retry-secret-0123456789"

              let harness =
                  retrying [ "retries", 1 ] (fun _ url _ -> failwith $"no answer from {url}?key={secret}")

              harness.Root.Utility.CleanAdd harness.Root secret
              harness.Run "load" |> ignore

              equal
                  "no answer from http://api.test/widget?key=[redacted]"
                  (held "error" (harness.Feature<RetryFeature>()).Retries.Head))

          test "calls at once each have their own attempts" (fun () ->
              let harness = retrying [ "retries", 1; "minDelay", 0 ] (always 503 [] null)
              equal 0 (harness.Crowd "load")
              equal (200, 400) (attemptsOf harness, harness.Sent.Length)) ]

let waits =
    /// The wait before the second attempt, where the first was answered so.
    let waited (options: (string * obj) list) (headers: (string * obj) list) : int =
        let waits = List<int>()
        let sleep = "sleep", box (fun (ms: int) -> waits.Add ms)
        let server = numbered (fun n -> answer (if 1 = n then 503 else 200) (if 1 = n then headers else []) null)
        (retrying ([ sleep; "minDelay", 7 ] @ options) server).Run "load" |> ignore
        // A wait of nothing is not slept.
        Seq.sum waits

    let patient = [ "maxDelay", box 10000000 ]
    let after (text: string) = waited patient [ "Retry-After", text ]

    suite
        "feature: retry: a wait"
        [ test "is the server's, in seconds" (fun () ->
              equal [ 3000; 3000; 0 ] [ for text in [ "3"; " 3 "; "0" ] -> after text ]
              equal 3000 (waited patient [ "retry-after", 3 ]))

          test "is the server's, up to a date" (fun () ->
              equal 0 (after "Sun, 06 Nov 1994 08:49:37 GMT")
              let hour = DateTimeOffset.UtcNow.AddHours 1.0
              let wait = after (hour.ToString("r", CultureInfo.InvariantCulture))
              check $"an hour ahead waits {wait} ms" (3500000 < wait && wait <= 3600000))

          test "is the feature's own where the server's text is neither" (fun () ->
              for text in [ ""; "-5"; "0x10"; "1e3"; "1.5"; "nan"; "+5"; "soon" ] do
                  equal (text, 7) (text, after text))

          test "is at most the longest that the options allow" (fun () ->
              equal 2000 (waited [] [ "Retry-After", "60" ])
              equal 5 (waited [ "maxDelay", 5 ] []))

          test "has up to its least again added, so that clients do not return at once" (fun () ->
              let seen = [ for _ in 1..40 -> waited [ "minDelay", 50; "jitter", true ] [] ]
              check $"waited {seen}" (List.forall (fun wait -> 50 <= wait && wait < 100) seen)
              check "each waited as long" (1 < (List.distinct seen).Length))

          test "without a clock of the test's own is waited for" (fun () ->
              let harness = retrying [ "minDelay", 15 ] (statuses [ 503; 200 ])
              let took = Diagnostics.Stopwatch.StartNew()
              check "the call failed" (harness.Run "load").Ok
              check $"it took {took.ElapsedMilliseconds} ms" (8L <= took.ElapsedMilliseconds))

          test "ends at a cancel, and nothing more is sent" (fun () ->
              let source = new CancellationTokenSource()

              let harness =
                  retrying [ "minDelay", 20000; "maxDelay", 20000 ] (fun _ _ _ ->
                      source.CancelAfter 50
                      answer 503 [] null)

              endsAtCancel (fun () -> harness.Run("load", ctrl = [ "signal", source.Token ]))
              equal 1 harness.Sent.Length)

          test "is not begun once the call is cancelled" (fun () ->
              for raises in [ false; true ] do
                  let source = new CancellationTokenSource()

                  let harness =
                      retrying [] (fun _ _ _ ->
                          source.Cancel()
                          if raises then failwith "stopped" else answer 503 [] null)

                  equal "request_aborted" (harness.Run("load", ctrl = [ "signal", source.Token ])).Code
                  equal (1, 0) (harness.Sent.Length, attemptsOf harness)) ]

let bodies =
    /// A client whose answers hold bodies, each of which is counted.
    let held (options: (string * obj) list) (given: int list) =
        let answers = List<Counted>()

        let server: Server =
            fun _ _ _ ->
                let body = new Counted()
                answers.Add body
                holding (List.item (min answers.Count given.Length - 1) given) body

        retrying options server, (fun () -> [ for body in answers -> body.Released ])

    /// What each request sends, where the server answers with these statuses.
    let sending (given: int list) =
        let bodies = List<string>()

        let server: Server =
            fun _ _ fetchdef ->
                match prop "body" fetchdef with
                | :? Stream as body -> bodies.Add((new StreamReader(body)).ReadToEnd())
                | :? (byte[]) as body -> bodies.Add(Text.Encoding.UTF8.GetString body)
                | body -> bodies.Add(string body)

                answer (List.item (min bodies.Count given.Length - 1) given) [] null

        retrying [] server, bodies

    let reopened = "reopen", box (fun () -> streamOf "abc")
    let statusOf (answer: obj) = prop "status" answer

    suite
        "feature: retry: a body"
        [ test "of an answer that is tried again is let go once" (fun () ->
              let harness, released = held [] [ 503; 503; 200 ]
              check "the call failed" (harness.Run "load").Ok
              equal [ 1; 1 ] (List.take 2 (released ())))

          test "of the answer in hand is let go where a spent stream cannot be sent again" (fun () ->
              let harness, released = held [] [ 503 ]
              let call () = harness.Fetch("PUT", [ "body", streamOf "abc" ])
              let err = refused "binary_source_spent" call
              contains "status 503" err.Message
              equal [ 1 ] (released ()))

          test "of the answer in hand is let go where the wait is cancelled" (fun () ->
              let source = new CancellationTokenSource()
              let harness, released = held [ "sleep", box (fun (_: int) -> source.Cancel()) ] [ 503 ]
              refused "request_aborted" (fun () -> harness.Fetch("GET", [ "signal", source.Token ])) |> ignore
              equal [ 1 ] (released ()))

          test "that is a stream is sent again from its reopen" (fun () ->
              let harness, bodies = sending [ 503; 503; 200 ]
              equal 200 (statusOf (harness.Fetch("PUT", [ "body", streamOf "abc"; reopened ])))
              equal [ "abc"; "abc"; "abc" ] bodies)

          test "that is a stream is sent again only where the method may be repeated" (fun () ->
              let harness, bodies = sending [ 503; 200 ]
              equal 503 (statusOf (harness.Fetch("POST", [ "body", streamOf "abc"; reopened ])))
              equal [ "abc" ] bodies

              let keyed = "headers", box (mapOf [ "Idempotency-Key", "k1" ])
              let harness, bodies = sending [ 503; 200 ]
              equal 200 (statusOf (harness.Fetch("POST", [ "body", streamOf "abc"; reopened; keyed ])))
              equal [ "abc"; "abc" ] bodies)

          test "that is bytes or text is sent again as it is" (fun () ->
              for body in [ box "abc"B; "abc" ] do
                  let harness, bodies = sending [ 503; 503; 200 ]
                  equal 200 (statusOf (harness.Fetch("POST", [ "body", body ])))
                  equal [ "abc"; "abc"; "abc" ] bodies)

          test "of an answer that breaks off is not asked for again" (fun () ->
              let broken =
                  { new MemoryStream() with
                      override _.Read(_: byte[], _: int, _: int) : int = raise (IOException "the body broke") }

              let harness = retrying [] (fun _ _ _ -> over (answer 200 [] null) (mapOf [ "body", broken ]))
              let answer = harness.Fetch "GET"
              equal 1 harness.Sent.Length
              equal "the body broke" (raised (fun () -> (prop "body" answer :?> Stream).CopyTo Stream.Null)).Message) ]
