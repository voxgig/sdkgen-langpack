// ProjectName SDK test: the rules of a file's transfer, each asked directly: its
// numbers and headers, its types, redirects and secrets, what goes again, its clock.

module ProjectNameSdk.Test.TransferTest

open System
open System.IO
open System.Text
open System.Threading
open System.Threading.Tasks
open ProjectNameSdk
open ProjectNameSdk.Util

let private safest = 9007199254740991L

/// What a call records that it moved, by its transfer and the body of its request.
let private movedBy (transfer: (string * obj) list) (body: obj) : int64 option =
    let ctx = context "update" []
    ctx.Ctrl.Transfer <- mapOf transfer
    ctx.Spec.Body <- body
    (transferMoved ctx).Value.Bytes

/// A call whose transfers have these limits, in milliseconds.
let private limited (connect: int) (idle: int) : Context =
    context "load" [ "feature", mapOf [ "binary", mapOf [ "connect", connect; "idle", idle ] ] ]

let suite =
    suite
        "transfer"
        [ test "a count is a whole number of any type up to 2^53 - 1, else the default" (fun () ->
              for given in [ box 5; 5L; 5s; 5.0; 5.0f; 5m ] do
                  equal 5L (wholeOr given -7L)

              equal safest (wholeOr (box safest) -7L)
              equal safest (wholeOr (box (double safest)) -7L)
              equal 0L (wholeOr (box 0) -7L)
              equal -7L (wholeFrom 1L (box 0) -7L)
              let above = safest + 1L

              for given in
                  [ box above; double above; decimal above; infinity; nan; -1; -1.0; 1.5; 1.5m; "5"; true; null ] do
                  equal -7L (wholeOr given -7L))

          test "a header's number is digits alone, whatever space is around them" (fun () ->
              for text, number in
                  [ "12", Number 12L
                    " 12\t", Number 12L
                    "007", Number 7L
                    string safest, Number safest
                    string (safest + 1L), PastSafe
                    "99999999999999999999999", PastSafe
                    for text in [ ""; "+12"; "-12"; "1 2"; "1.0"; "0x1"; "12\n13"; "١٢" ] do
                        text, NoNumber ] do
                  check $"{show text} is another number" (number = headerNumber (mapOf [ "N", text ]) "n"))

          test "a Content-Range names bytes of one file, or none" (fun () ->
              for text, first, last, total in
                  [ "bytes 0-4/10", 0L, 4L, Some 10L
                    " bytes 0-9/10 ", 0L, 9L, Some 10L
                    "bytes 3-3/*", 3L, 3L, None ] do
                  let range = (contentRange text).Value
                  check $"{text} is another range" ((first, last, total) = (range.First, range.Last, range.Total))

              for text in
                  [ ""
                    "bytes 4-0/10"
                    "bytes 4-0/*"
                    "bytes 0-10/10"
                    "bytes */10"
                    "bytes 0-4"
                    "items 0-4/10"
                    $"bytes 0-{safest + 1L}/*"
                    $"bytes 0-4/{safest + 1L}"
                    "bytes 0-4/10\nx" ] do
                  check $"{show text} is a range" (contentRange text).IsNone)

          test "a partial answer is for the range asked for, up to the file's end" (fun () ->
              let asked start length : (string * obj) list = [ "start", box start; "length", box length ]

              for wanted, given, holds in
                  [ asked 2 4, "bytes 2-5/10", true
                    asked 2 4, "bytes 2-5/*", true
                    asked 2 4, "bytes 2-3/4", true
                    asked 2 4, "bytes 1-5/10", false
                    asked 2 4, "bytes 2-6/10", false
                    asked 2 4, "bytes 2-3/10", false
                    asked 2 4, "bytes 2-3/*", false
                    asked 2 4, "", false
                    [ "last", 4 ], "bytes 6-9/10", true
                    [ "last", 4 ], "bytes 0-2/3", true
                    [ "last", 4 ], "bytes 5-9/10", false
                    [ "last", 4 ], "bytes 6-8/10", false
                    [ "last", 4 ], "bytes 6-9/*", false ] do
                  check $"{given} for {show (mapOf wanted)}" (holds = isRangeAnswered (mapOf wanted) (contentRange given))

              check "an answer fits no range" (not (isRangeAnswered null (contentRange "bytes 0-4/10"))))

          test "a transfer's limits are whole milliseconds that a timer holds, else their defaults" (fun () ->
              for connect, idle, want in
                  [ null, null, struct (10000, 30000)
                    box 0, box 0, struct (0, 0)
                    5, 2147483647, struct (5, 2147483647)
                    2147483648L, 1.5, struct (10000, 30000)
                    -1, "9", struct (10000, 30000) ] do
                  let binary = mapOf [ "connect", connect; "idle", idle ]
                  let limits = transferLimits (context "load" [ "feature", mapOf [ "binary", binary ] ])
                  check $"{show connect} and {show idle}" (want = limits))

          test "a host that transfers may reach is a name without letter case or space" (fun () ->
              let binary = mapOf [ "hosts", items [ " CDN.Test "; ""; "b.test" ] ]
              equal [ "cdn.test"; "b.test" ] (transferHosts (context "load" [ "feature", mapOf [ "binary", binary ] ])))

          test "an answer's type is one that its point declares, or of a declared kind" (fun () ->
              let point (media: string) (others: string list) =
                  let others = items [ for other in others -> mapOf [ "media", other ] ]
                  mapOf [ "response", mapOf [ "media", media; "alternatives", others ] ]

              for media, others, answered, holds in
                  [ "image/png; q=1", [], "image/png", true
                    "application/json", [ "Text/CSV; charset=utf-8" ], "text/csv", true
                    "image/*", [], "image/png", true
                    "image/*", [], "imagex/png", false
                    "image/*", [], "text/csv", false
                    "*/*", [], "text/csv", true
                    "*/*", [], "", false ] do
                  check $"{answered} for {media}" (holds = isDeclaredType (point media others) answered))

          test "the text of an error's body is its first bytes, or none where the body breaks" (fun () ->
              let most (body: Stream) = boundedText body 4 CancellationToken.None
              equal [ "abcd"; "ab"; "" ] [ for text in [ "abcdef"; "ab"; "" ] -> most (streamOf text) ]
              equal "" (most (new Source("ab", fails = IOException "reset"))))

          test "an origin is a scheme, a host in any case, and a port" (fun () ->
              let here = Uri "https://a.test/x"

              for url, holds in
                  [ "https://A.test:443/y", true
                    "https://a.test:444/", false
                    "http://a.test:443/", false
                    "https://b.test/", false ] do
                  check url (holds = isSameOrigin here (Uri url)))

          test "a file's redirect stays on http or https, and goes elsewhere only as its rules allow" (fun () ->
              let read, write = "read", "write"

              for way, hosts, here, next, why in
                  [ read, [], "https://a.test/x", "https://a.test/y", null
                    read, [], "https://a.test/x", "ftp://a.test/x", "leaves http and https"
                    read, [], "https://a.test/x", "http://a.test/x", "leaves https for http"
                    read, [], "https://a.test/x", "https://b.test/x", null
                    write, [], "https://a.test/x", "https://a.test/y", null
                    write, [], "https://a.test/x", "https://b.test/x", "an upload never follows"
                    write, [ "b.test" ], "https://a.test/x", "https://b.test/x", null
                    write, [ "B.test:444" ], "https://a.test/x", "https://b.test:444/x", null
                    write, [ "b.test:444" ], "https://a.test/x", "https://b.test/x", "an upload never follows"
                    read, [ "b.test" ], "https://a.test/x", "https://c.test/x", "hosts option names"
                    read, [], "http://a.test/x", "http://b.test/x", "only over https"
                    read, [ "b.test" ], "http://a.test/x", "http://b.test/x", null
                    read, [], "http://127.0.0.1:1/x", "http://localhost:2/x", null
                    read, [], "http://127.0.0.1:1/x", "http://b.test/x", "only over https"
                    read, [], "http://a.test/x", "http://localhost:2/x", "only over https" ] do
                  let hosts = mapOf [ "hosts", items [ for host in hosts -> box host ] ]
                  let ctx = context "load" [ "feature", mapOf [ "binary", hosts ] ]

                  match why, hopRefusal ctx (mapOf [ "direction", way ]) null (Uri here) (Uri next) with
                  | null, None -> ()
                  | null, Some why -> failwith $"{way} {here} to {next}: {why}"
                  | why, refusal -> contains why (Option.toObj refusal))

          test "a signed URL is a secret as it came, in parts, and by each value that may be one" (fun () ->
              let query =
                  "token=a+b&x=3600&kind=text%2Fplain-and-long&y=0123456789abcdef&z=two+words+of+text"

              // .NET writes `%7E` as `~`, so the text as it came is another.
              let url = $"https://s.test/%%7Ef?{query}#p"
              let forms = capabilityForms (context "load" []) (Uri url)

              for form in
                  [ url; $"https://s.test/~f?{query}#p"; $"s.test/~f?{query}"; query; "a b"; "0123456789abcdef" ] do
                  check $"it lacks {form}" (List.contains form forms)

              for form in [ "3600"; "text/plain-and-long"; "two words of text" ] do
                  check $"it holds {form}" (not (List.contains form forms)))

          test "a request goes again by its method, or under the key that idempotency gives" (fun () ->
              let named = context "create" [ "feature", mapOf [ "idempotency", mapOf [ "header", "X-Once" ] ] ]

              for ctx, method, header, holds in
                  [ named, "get", "", true
                    named, "PUT", "", true
                    named, "PATCH", "", false
                    named, "POST", "x-once", true
                    named, "POST", "idempotency-key", false
                    context "create" [], "POST", "Idempotency-Key", true ] do
                  let headers = mapOf [ (header, "k1") ]
                  check $"{method} {header}" (holds = isIdempotent ctx (mapOf [ "method", method; "headers", headers ])))

          test "a stream goes again from its reopen alone, and any other body as it is" (fun () ->
              let again (fetchdef: (string * obj) list) =
                  match resendBody (mapOf fetchdef) with
                  | Again body -> body
                  | Spent -> box "spent"

              let first, second = streamOf "x", streamOf "x"
              equal "spent" (again [ "body", first ])
              check "another stream" (same second (again [ "body", first; "reopen", box (fun () -> second) ]))
              equal [ box "x"; null ] [ again [ "body", "x" ]; again [] ])

          test "an error says what failed before a stream that could not go again" (fun () ->
              let answer = mapOf [ "status", 503 ]
              let lost = IOException "reset"

              for answer, lost, says, cause in
                  [ answer, null, "(status 503)", box answer; null, lost, "(reset)", lost ] do
                  let err = bodySpent (context "create" []) answer lost "repeated"
                  equal "binary_source_spent" err.Code
                  contains $"The request failed {says} and is not repeated" err.Message
                  check "its cause" (same cause err.Cause))

          test "a request that states no bytes reads what its body gives first" (fun () ->
              let read (length: string) =
                  let body = new Source("x")
                  checkEmpty null (mapOf [ "body", body; "headers", mapOf [ "content-length", length ] ])
                  body.Position

              equal [ 1L; 0L ] [ read "0"; read "1" ])

          test "a transfer's transport hears a cancel, and a limit that has passed" (fun () ->
              for connect, cancels in [ 30, false; 0, true ] do
                  use source = new CancellationTokenSource()
                  let heard = TaskCompletionSource<bool>()

                  let send (_: Context) (fetchdef: Props) : obj =
                      if cancels then
                          source.Cancel()

                      heard.SetResult((signalOf fetchdef).WaitHandle.WaitOne 5000)
                      null

                  let ask () =
                      timedTransfer (limited connect 0) (mapOf [ "signal", source.Token ]) false send

                  if cancels then
                      ask () |> ignore
                  else
                      equal "connect" (textOf (prop "kind" (refused "timeout" ask).Timeout))

                  check $"{connect}: the transport was not told" heard.Task.Result)

          test "a transfer has one clock, which its call's links and a body sent again go by" (fun () ->
              let given, seen, links = ref null, ref null, ref null

              let send (own: Context) (fetchdef: Props) : obj =
                  given.Value <- fetchdef
                  links.Value <- box own.Links

                  timedTransfer own fetchdef false (fun _ fetchdef ->
                      seen.Value <- fetchdef
                      mapOf [ "status", 200 ])

              let reopen () : Stream = streamOf "x"
              let fetchdef = mapOf [ "body", box (reopen ()); "reopen", reopen ]
              timedTransfer (limited 5000 5000) fetchdef false send |> ignore
              check "a layer beneath has another clock" (same given.Value seen.Value)
              check "the exchange looks for links itself" (not (isNull links.Value))
              let again = (held "reopen" given.Value :?> (unit -> Stream)) ()
              check "a body sent again is not timed" (box again :? IHearing))

          test "the connect limit ends with the first piece of a request's body that is taken" (fun () ->
              let send (_: Context) (fetchdef: Props) : obj =
                  (held "body" fetchdef :?> Stream).ReadByte() |> ignore
                  Thread.Sleep 1200
                  mapOf [ "status", 200 ]

              let answer = timedTransfer (limited 800 20000) (mapOf [ "body", streamOf "x" ]) false send
              equal 200 (prop "status" answer))

          test "a transport that tells of each piece has the connect limit, though another started its clock" (fun () ->
              // Without word of its pieces, this body has both limits for its answer.
              let silent (_: Context) (fetchdef: Props) : obj =
                  (signalOf fetchdef).WaitHandle.WaitOne 2000 |> ignore
                  null

              let telling (own: Context) (fetchdef: Props) : obj = timedTransfer own fetchdef true silent
              let ask () = timedTransfer (limited 50 20000) (mapOf [ "body", "x"B ]) false telling
              equal "connect" (textOf (prop "kind" (refused "timeout" ask).Timeout)))

          test "a read given up on writes to no buffer of its caller's" (fun () ->
              let late = TaskCompletionSource()
              let wrote = TaskCompletionSource()
              let waits = Task.WhenAny(late.Task, Task.Delay 5000)

              let body =
                  { new MemoryStream() with
                      override _.ReadAsync(buffer: byte[], offset: int, _: int, _: CancellationToken) : Task<int> =
                          task {
                              let! _ = waits
                              buffer[offset] <- 1uy
                              wrote.SetResult()
                              return 1
                          } }

              let answer = mapOf [ "status", 200; "body", body ]
              let body = prop "body" (timedTransfer (limited 0 30) (Props()) false (fun _ _ -> answer)) :?> Stream
              let buffer = Array.zeroCreate<byte> 4
              equal "idle" (textOf (prop "kind" (refused "timeout" (fun () -> body.Read(buffer, 0, 4))).Timeout))
              check "the read went on past its limit" (not waits.IsCompleted)
              late.SetResult()
              wrote.Task.Wait()
              equal [| 0uy; 0uy; 0uy; 0uy |] buffer)

          test "a transfer's clock stays stopped once its answer's body has ended" (fun () ->
              let moved = ref ignore

              let send (own: Context) (_: Props) : obj =
                  moved.Value <- own.Moved
                  mapOf [ "status", 200; "body", streamOf "x" ]

              let body = prop "body" (timedTransfer (limited 0 20) (Props()) false send) :?> Stream
              equal [ int 'x'; -1 ] [ body.ReadByte(); body.ReadByte() ]
              moved.Value()
              Thread.Sleep 100
              equal -1 (body.ReadByte()))

          test "what a call moved is counted in bytes, whatever its request holds" (fun () ->
              let write: (string * obj) list = [ "slot", "x"; "direction", "write" ]
              let data = Encoding.UTF8.GetBytes "é1"

              for body in [ box "é1"; data; ReadOnlyMemory data ] do
                  equal (Some 3L) (movedBy write body)

              equal (Some 0L) (movedBy write null)
              equal (Some 5L) (movedBy (("count", box 5L) :: write) data)
              equal (Some 3L) (movedBy [ "direction", "read"; "bytes", data ] "a body")
              equal None (movedBy (("streamed", box true) :: write) data))

          test "a body that fails as it is let go changes nothing" (fun () ->
              letGo
                  { new IDisposable with
                      member _.Dispose() = failwith "closed already" })

          test "a failure as a body is read keeps the SDK's own code, and any other is a transfer cut short" (fun () ->
              let ctx = context "load" []

              for code in [ "binary_digest_mismatch"; "timeout"; "request_aborted" ] do
                  let err = ctx.MakeError(code, "told")
                  check code (same err (bodyFailure ctx err 5L (Some 9L)))

              for total, text in [ Some 9L, "5 of 9 bytes"; None, "5 bytes" ] do
                  for err in [ ctx.MakeError("load_failed", "told") :> exn; IOException "reset" ] do
                      let failed = bodyFailure ctx err 5L total
                      equal "binary_truncated" failed.Code
                      contains $"stopped after {text}." failed.Message
                      check "its cause is another" (same err failed.Cause))

          test "a body fails as it passes its declared length, or ends short of it" (fun () ->
              let ctx = context "load" []

              for count, length, ended, text in
                  [ 5L, Some 4L, false, "more than the 4 bytes"
                    5L, Some 4L, true, "more than the 4 bytes"
                    3L, Some 4L, true, "3 of the 4 bytes"
                    3L, Some 4L, false, null
                    4L, Some 4L, true, null
                    5L, None, true, null ] do
                  match lengthFailure ctx count length ended with
                  | None -> equal null text
                  | Some err ->
                      equal "binary_truncated" err.Code
                      contains text err.Message)

          test "a stream that ends at a cancel by itself is read by its caller, and another beside it" (fun () ->
              use stop = new CancellationTokenSource()

              let reader (source: Stream) (signal: CancellationToken) =
                  use reading = new Reading(source, signal)

                  reading.Run(fun read ->
                      equal 1 (read [| 0uy |] 0 1)
                      Environment.CurrentManagedThreadId)

              let heard =
                  { new MemoryStream("a"B) with
                      override _.CanWrite = false
                    interface IHearing with
                        member _.Hears _ = true }

              let here = Environment.CurrentManagedThreadId
              equal here (reader heard stop.Token)
              equal here (reader (new MemoryStream "a"B) CancellationToken.None)
              check "the caller read it" (here <> reader (new MemoryStream "a"B) stop.Token))

          test "nothing is read of a stream once its call is cancelled" (fun () ->
              use stop = new CancellationTokenSource()
              let source = streamOf "abc"
              use reading = new Reading(source, stop.Token)
              stop.Cancel()

              match raised (fun () -> reading.Run(fun read -> read [| 0uy |] 0 1)) with
              | :? OperationCanceledException -> equal 0L source.Position
              | err -> raise err) ]
