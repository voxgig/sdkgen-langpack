// ProjectName SDK test: the cache feature.

module ProjectNameSdk.Test.CacheFeatureTest

open System
open System.Collections.Generic
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

/// A client whose answers are good for ten seconds, unless an option says otherwise.
let private caching (options: (string * obj) list) (server: Server) : Harness =
    Harness([ "cache", ("ttl", box 10000) :: options ], server)

let private cacheOf (harness: Harness) : CacheFeature = harness.Feature<CacheFeature>()
let private counts (harness: Harness) = let cache = cacheOf harness in cache.Hit, cache.Miss, cache.Bypass
let private load (harness: Harness) (path: string) : Ran = harness.Run("load", at = path)

/// An answer of JSON text, as the SDK's own transport gives it.
let private jsonText (text: string) : obj = texted "application/json" text

let private tenant (name: string) (value: obj) = [ "headers", box (mapOf [ name, value ]) ]

let stores =
    suite
        "feature: cache"
        [ test "a read is answered again without a request" (fun () ->
              let harness = caching [] (numbered (fun n -> answer 200 [] (mapOf [ "n", n ])))
              equal (mapOf [ "n", 1 ]) (load harness "/w/1").Body
              equal (mapOf [ "n", 1 ]) (load harness "/w/1").Body
              equal (1, (1, 1, 0)) (harness.Sent.Length, counts harness))

          test "only a GET is, unless the options name other methods" (fun () ->
              for methods, sent in [ null, 2; box (items [ "GET"; "post" ]), 1 ] do
                  let harness = caching [ "methods", methods ] fine
                  harness.Run "create" |> ignore
                  harness.Run "create" |> ignore
                  equal sent harness.Sent.Length)

          test "an answer that failed is not kept" (fun () ->
              let harness = caching [] (always 500 [] null)
              load harness "/w" |> ignore
              load harness "/w" |> ignore
              equal (2, (0, 0, 2)) (harness.Sent.Length, counts harness))

          test "nor is one that says to ask again" (fun () ->
              let harness =
                  caching [] (numbered (fun n ->
                      answer 202 (if 2 = n then [] else [ "Retry-After", "1" ]) (mapOf [ "n", n ])))

              equal [ 1; 2; 2 ] [ for _ in 1..3 -> held "n" (asProps (load harness "/w").Body) ]
              equal (1, 1, 1) (counts harness))

          test "nor is one whose text was no JSON" (fun () ->
              let unreadable = over (texted "application/json" "oops") (mapOf [ "unreadable", true ])
              let harness = caching [] (fun _ _ _ -> unreadable)
              load harness "/w" |> ignore
              load harness "/w" |> ignore
              equal 2 harness.Sent.Length)

          test "an answer is good for the ttl" (fun () ->
              let clock = Clock()
              let harness = Harness([ "cache", [ "ttl", 1000; clock.Now ] ], fine)

              for wait, sent in [ 0, 1; 999, 1; 1, 2; 1500, 3 ] do
                  clock.Advance wait
                  load harness "/w" |> ignore
                  equal (wait, sent) (wait, harness.Sent.Length))

          test "a max-age shortens the ttl, and never lengthens it" (fun () ->
              let sent (ttl: int) (control: string) (waits: int list) : int list =
                  let clock = Clock()
                  let server = always 200 [ "cache-control", control ] null
                  let harness = Harness([ "cache", [ "ttl", ttl; clock.Now ] ], server)

                  [ for wait in waits do
                        clock.Advance wait
                        load harness "/w" |> ignore
                        harness.Sent.Length ]

              equal [ 1; 1; 2 ] (sent 10000 "max-age=1" [ 0; 500; 600 ])
              equal [ 1; 1; 2 ] (sent 10000 "public, Max-Age = \"1\"" [ 0; 500; 600 ])
              equal [ 1; 1; 2 ] (sent 1000 "max-age=60" [ 0; 999; 1 ])
              equal [ 1; 2 ] (sent 10000 "max-age=0" [ 0; 0 ]))

          test "an answer whose Cache-Control forbids it is not kept" (fun () ->
              for control in [ "no-store"; "private"; "No-Cache"; "max-age=60, private" ] do
                  let harness = caching [] (always 200 [ "Cache-Control", control ] null)
                  load harness "/w" |> ignore
                  load harness "/w" |> ignore
                  equal (control, 2, 2) (control, harness.Sent.Length, (cacheOf harness).Bypass))

          test "a point that hands out a link to a file is asked each time" (fun () ->
              let urlOf (n: int) = $"https://files.example.test/e1?sig={n}"
              let harness = caching [] (numbered (fun n -> answer 200 [] (mapOf [ "url", urlOf n ])))
              let link = mapOf [ "url", "url"; "slot", "audio"; "dir", "read" ]

              for n in [ 1; 2 ] do
                  let ran = harness.Run("load", at = "/e/e1/audio-link", point = [ "links", items [ link ] ])
                  equal (urlOf n) (held "url" (asProps ran.Body))

              equal ((0, 0, 2), 0) (counts harness, (cacheOf harness).Size)
              // Another point's answer is kept as ever.
              load harness "/e/e1/audio-link" |> ignore
              load harness "/e/e1/audio-link" |> ignore
              equal 3 harness.Sent.Length)

          test "without a clock of the test's own, the time is the machine's" (fun () ->
              let harness = Harness([ "cache", [ "ttl", 40 ] ], fine)
              load harness "/w" |> ignore
              load harness "/w" |> ignore
              equal 1 harness.Sent.Length
              Thread.Sleep 60
              load harness "/w" |> ignore
              equal 2 harness.Sent.Length)

          test "a failure of the transport is the call's, and is not kept" (fun () ->
              let harness = caching [] (numbered (fun n -> if 1 = n then failwith "reset" else answer 200 [] null))
              contains "reset" (load harness "/w").Error.Message
              check "the second failed" (load harness "/w").Ok
              check "the third failed" (load harness "/w").Ok
              equal 2 harness.Sent.Length)

          test "reads at once are one answer, whole" (fun () ->
              let harness = caching [] (always 200 [] (mapOf [ "ok", true ]))
              equal 200 (harness.Crowd "load")
              let hit, miss, bypass = counts harness
              equal (200, 0) (hit + miss, bypass)
              equal harness.Sent.Length miss) ]

let keys =
    /// How many requests were sent after each of these reads.
    let sent (headers: (string * obj) list list) : int list =
        let harness = caching [] fine

        [ for own in headers do
              harness.Run("load", ctrl = [ "headers", mapOf own ]) |> ignore
              harness.Sent.Length ]

    suite
        "feature: cache: a key"
        [ test "holds the request's headers, whatever the case of a name" (fun () ->
              equal
                  [ 1; 2; 2; 3 ]
                  (sent
                      [ [ "x-tenant", "a" ]
                        [ "X-Tenant", "b" ]
                        [ "x-tenant", "b" ]
                        [ "x-other", "b" ] ])

              // A list counts as the text that goes out.
              equal
                  [ 1; 2; 2 ]
                  (sent
                      [ [ "x-tenant", items [ "a"; "b" ] ]
                        [ "x-tenant", items [ "a"; "c" ] ]
                        [ "x-tenant", "a,c" ] ]))

          test "is the same for two headers in either order" (fun () ->
              equal [ 1; 1 ] (sent [ [ "x-a", "1"; "x-b", "2" ]; [ "x-b", "2"; "x-a", "1" ] ]))

          test "leaves out a header that a feature writes anew for each call" (fun () ->
              needs [ "clienttrack"; "telemetry" ]

              // A feature, the names that it gives its headers, and one of the caller's.
              for name, names, own in
                  [ "clienttrack", [], "X-Client-Id"
                    "clienttrack", [ "request", box "X-Call" ], "X-Request-Id"
                    "telemetry", [], "X-Mine"
                    "telemetry", [ "trace", "X-A"; "span", "X-B"; "parent", "X-C" ], "traceparent" ] do
                  let harness = Harness([ "cache", []; name, [ "headers", mapOf names ] ], fine)

                  let sent =
                      [ for mine in [ []; []; [ own, box "a" ]; [ own, "b" ]; [ own, "b" ] ] do
                            harness.Run("load", ctrl = [ "headers", mapOf mine ]) |> ignore
                            harness.Sent.Length ]

                  equal (name, own, [ 1; 1; 2; 3; 3 ]) (name, own, sent))

          test "keeps two equal writes apart by their idempotency keys" (fun () ->
              let options = [ "methods", box (items [ "GET"; "POST" ]) ]
              let harness = Harness([ "cache", options; "idempotency", [] ], fine)
              harness.Run "create" |> ignore
              harness.Run "create" |> ignore
              equal 2 harness.Sent.Length) ]

let writes =
    let paths = [ "/w/1"; "/w"; "/w/1/part"; "/other/1"; "/w/2" ]

    /// The paths that are asked for again after a write to the first.
    let dropped (op: string) (server: Server) : string list =
        let harness = caching [] server

        for path in paths do
            load harness path |> ignore

        harness.Run(op, at = "/w/1") |> ignore

        [ for path in paths do
              let before = harness.Sent.Length
              load harness path |> ignore

              if before < harness.Sent.Length then
                  path ]

    suite
        "feature: cache: a write"
        [ test "drops its path, what lies under it, and the list that it is in" (fun () ->
              for op in [ "create"; "update"; "patch"; "remove" ] do
                  equal (op, [ "/w/1"; "/w"; "/w/1/part" ]) (op, dropped op fine))

          test "that failed drops them too, and one that raised" (fun () ->
              let isRead (fetchdef: Props) = "GET" = methodOf fetchdef

              for failure in [ (fun () -> box (answer 500 [] null)); (fun () -> failwith "reset") ] do
                  let server: Server = fun _ _ fetchdef -> if isRead fetchdef then answer 200 [] null else failure ()
                  equal [ "/w/1"; "/w"; "/w/1/part" ] (dropped "remove" server))

          test "to a route with a query drops what its path had" (fun () ->
              let harness = caching [] fine
              let query = mapOf [ "name", "q"; "orig", "q"; "kind", "query" ]
              let given = [ "args", box (mapOf [ "query", items [ query ] ]) ]
              let args = [ "q", box "x" ]
              harness.Run("load", at = "/w/1", point = given, args = args) |> ignore
              harness.Run("load", at = "/w/1", point = given, args = args) |> ignore
              equal [ "http://api.test/w/1?q=x" ] harness.Urls
              harness.Run("remove", at = "/w/1") |> ignore
              harness.Run("load", at = "/w/1", point = given, args = args) |> ignore
              equal 3 harness.Sent.Length) ]

let sizes =
    suite
        "feature: cache: its size"
        [ test "the oldest answer goes where one is over the most that are kept" (fun () ->
              let harness = caching [ "max", 1 ] fine

              for path in [ "/a"; "/b"; "/a" ] do
                  load harness path |> ignore

              equal 3 harness.Sent.Length)

          test "a most of 0 or less keeps nothing" (fun () ->
              for most in [ 0; -1 ] do
                  let harness = caching [ "max", most ] (numbered (fun n -> jsonText $"\"{n}\""))
                  equal [ "1"; "2" ] [ for _ in 1..2 -> (harness.Run "load").Body ]
                  equal ((0, 0, 2), 0) (counts harness, (cacheOf harness).Size))

          test "the text of all that is kept is within `size.max`" (fun () ->
              let sizes = Map [ "/a", 40; "/b", 40; "/c", 40; "/large", 90; "/over", 101 ]

              let server: Server =
                  fun _ url _ -> jsonText ("\"" + String('x', sizes[url.Substring(url.LastIndexOf '/')] - 2) + "\"")

              let harness = caching [ "size", mapOf [ "max", 100 ] ] server

              for path, sent, size in
                  [ "/a", 1, 40
                    "/b", 2, 80
                    // The oldest goes, and the two newest stay.
                    "/c", 3, 80
                    "/b", 3, 80
                    "/c", 3, 80
                    // Too long by itself: handed on whole, and nothing goes.
                    "/over", 4, 80
                    "/b", 4, 80
                    "/large", 5, 90
                    "/large", 5, 90
                    "/b", 6, 40 ] do
                  equal (sizes[path] - 2) (string (load harness path).Body).Length
                  equal (path, sent, size) (path, harness.Sent.Length, (cacheOf harness).Size)

              equal 1 (cacheOf harness).Bypass)

          test "an answer that goes gives its size back" (fun () ->
              let clock = Clock()

              let server =
                  numbered (fun n -> if 9 = n then box (answer 500 [] null) else jsonText $"\"{n}\"")

              let harness = caching [ "max", 2; clock.Now ] server

              for op, path, wait, size in
                  [ "load", "/a", 0, 3
                    // It takes the place of the one whose time is over.
                    "load", "/a", 20000, 3
                    "load", "/b", 0, 6
                    "load", "/c", 0, 6
                    "update", "/b", 0, 3
                    "update", "/c", 0, 0
                    "load", "/d", 0, 3
                    "load", "/e", 20000, 6
                    // Its time was over, and the read then failed.
                    "load", "/d", 0, 3 ] do
                  clock.Advance wait
                  harness.Run(op, at = path) |> ignore
                  equal (op, path, size) (op, path, (cacheOf harness).Size)) ]

let bodies =
    /// Changes an answer where a later one would show it: at its top and under it.
    let change (data: obj) : unit =
        let data = asProps data
        (asProps (asItems data["list"]).[1])["deep"] <- "changed"
        data["id"] <- "changed"

    suite
        "feature: cache: a body"
        [ test "is each answer's own" (fun () ->
              let text =
                  """{"bare":{},"empty":[],"id":"w1","list":[1,{"deep":true}],"none":null,"part":1.5,"whole":3}"""

              let harness = caching [] (fun _ _ _ -> jsonText text)

              for _ in 1..3 do
                  let ran = load harness "/w/1"
                  equal (readJson text) ran.Body
                  equal text ran.Ctx.Response.Body
                  change ran.Body

              // An entry would count the values that it held beside its text.
              equal (1, text.Length) (harness.Sent.Length, (cacheOf harness).Size))

          test "keeps a byte order mark in its text alone" (fun () ->
              let text = "\ufeff" + """{"id":"w1"}"""
              let sent = mapOf [ "body", text; "json", box (fun () -> readJson (text.Substring 1)) ]
              let harness = caching [] (fun _ _ _ -> over (texted "application/json" "") sent)

              for _ in 1..2 do
                  let ran = load harness "/w/1"
                  equal (mapOf [ "id", "w1" ]) ran.Body
                  equal text ran.Ctx.Response.Body

              equal (1, text.Length) (harness.Sent.Length, (cacheOf harness).Size))

          // Read from its text, each number would be an int64.
          test "has the values that the transport gave" (fun () ->
              let made () =
                  mapOf [ "id", "w1"; "moons", 3; "list", items [ 1; mapOf [ "deep", true ] ] ]

              for text in [ "not-used"; """{"id":"w1","moons":3,"list":[1,{"deep":true}]}""" ] do
                  let seed = made ()
                  let harness = caching [] (fun _ _ _ -> over (answer 200 [] seed) (mapOf [ "body", text ]))

                  for _ in 1..3 do
                      let ran = load harness "/w/1"
                      equal (made ()) ran.Body
                      check "a number has another type" (held "moons" (asProps ran.Body) :? int)
                      // A wrapper above the cache may change the body in place.
                      check "another body at the next read" (same ran.Body (ran.Ctx.Response.JsonFunc.Value()))
                      change ran.Body
                      equal (made ()) seed

                  seed["id"] <- "theirs"
                  equal (made ()) (load harness "/w/1").Body
                  equal 1 harness.Sent.Length)

          test "has what a wrapper beneath the cache changed" (fun () ->
              let ours = """{"id":"w1","name":"ours"}"""
              let jsonOf (answer: Props) = answer["json"] :?> (unit -> obj)

              let renamed (data: obj) =
                  (asProps data)["name"] <- "ours"
                  data

              let changes: (string * (Props -> unit)) list =
                  [ "in place", (fun answer -> renamed (jsonOf answer ()) |> ignore)
                    "by a json of its own", (fun answer -> answer["json"] <- box (fun () -> readJson ours))
                    "in place, once it is read",
                    (fun answer ->
                        let read = jsonOf answer
                        answer["json"] <- box (fun () -> renamed (read ()))) ]

              for how, change in changes do
                  let harness =
                      caching [] (fun _ _ _ ->
                          let text = """{"id":"w1","name":"theirs"}"""
                          let answer = texted "application/json" text
                          answer["json"] <- TextJson(text, readJson text)
                          change answer
                          answer)

                  for _ in 1..2 do
                      equal (how, readJson ours) (how, (load harness "/w/1").Body)

                  equal 1 harness.Sent.Length)

          // The text is no JSON, so that a read of it would show.
          test "is the value that the transport read, and its text is not read again" (fun () ->
              for features in [ []; [ "timeout", [ "ms", box 10000 ] ] ] do
                  if List.forall (fst >> carries) features then
                      let value = mapOf [ "id", "w1" ]

                      let server: Server =
                          fun _ _ _ ->
                              over (answer 200 [] null) (mapOf [ "body", "unread"; "json", TextJson("unread", value) ])

                      let harness = Harness(features @ [ "cache", [] ], server)
                      check "the value is another" (same value (load harness "/w/1").Body)
                      equal 6 (cacheOf harness).Size)

          test "that will not be kept is handed on unread" (fun () ->
              let long = String('x', 99)
              let brief = texted "application/json" "\"x\""
              brief["headers"] <- mapOf [ "cache-control", "no-store" ]

              for what, sent, reads in
                  [ "a text over the bound", texted "application/json" ("\"" + long + "\""), 0
                    "no lifetime", brief, 0
                    // How long values are shows only once they are read.
                    "values over the bound", answer 200 [] long, 1 ] do
                  let want = (sent["json"] :?> (unit -> obj)) ()
                  let seen = ref 0

                  sent["json"] <-
                      box (fun () ->
                          seen.Value <- seen.Value + 1
                          want)

                  let harness = caching [ "size", mapOf [ "max", 100 ] ] (fun _ _ _ -> sent)
                  let answer = asProps (harness.Fetch "GET")
                  equal (what, reads) (what, seen.Value)
                  equal want ((answer["json"] :?> (unit -> obj)) ())
                  equal (1, 0) ((cacheOf harness).Bypass, (cacheOf harness).Size))

          test "of another type than JSON passes by unread" (fun () ->
              let sent = List<Props>()

              let server: Server =
                  fun _ _ _ ->
                      sent.Add(over (answer 200 [ "content-type", "audio/wav" ] null) (mapOf [ "body", "RIFF"B ]))
                      sent[sent.Count - 1]

              let harness = caching [] server
              let bodies = [ for _ in 1..2 -> (load harness "/w/1/audio").Ctx.Response.Body ]
              equal 2 sent.Count

              for handed, answer in Seq.zip bodies sent do
                  check "a copy was handed on" (same handed answer["body"])

              equal 2 (cacheOf harness).Bypass)

          test "that could not be read fails the call, and is not kept" (fun () ->
              let harness =
                  caching [] (numbered (fun n ->
                      let broken () : obj = if 1 = n then raise (IO.IOException "cut") else null
                      over (answer 200 [] null) (mapOf [ "json", box broken ])))

              equal "response_body_read" (load harness "/w").Code
              check "the second failed" (load harness "/w").Ok
              equal (1, 1) ((cacheOf harness).Miss, (cacheOf harness).Bypass))

          test "that a replay stands in for, and no one reads, is let go once" (fun () ->
              for shape, more, released in
                  [ "a null body", (fun body -> [ "stream", box body; "body", null ]), 1
                    "one that its json reads", (fun _ -> []), 0
                    "one that the pipeline reads", (fun _ -> [ "json", null ]), 0 ] do
                  let body = new Counted()
                  let harness = caching [] (fun _ _ _ -> over (holding 200 body) (mapOf (more (body: Counted))))
                  harness.Fetch "GET" |> ignore
                  equal (shape, released) (shape, body.Released)) ]
