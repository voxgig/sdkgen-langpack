// ProjectName SDK test: requests in flight at once on one client. Each finds its
// operation through the cache that the client's root context shares with every request,
// and registers and masks secrets through the one registry that the client holds. With
// the secrets feature those that need a token share the one refresh of it.

module ProjectNameSdk.Test.ConcurrencyTest

open System
open System.Collections.Concurrent
open System.Diagnostics
open System.Text
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

let private rounds = 200
let private width = 8
let private ops = 32

let private atOnce = crowd width

/// A live client whose transport answers at once. A project may start a rate limit for
/// every client, which would hold these requests.
let private live () : ProjectNameSDK =
    let fetch (_: string) (_: Props) : obj = answer 200 [] (mapOf [ "ok", true ])
    once [ transport fetch; "feature", mapOf [ "ratelimit", off ] ]

let private asks (client: ProjectNameSDK) (n: int) : unit =
    let answer = client.Direct [ "path", $"p{n}" ]
    check (textOf (held "err" answer)) (isTrue (held "ok" answer))

/// Registers secrets on half of the threads, while the others do this until each is
/// registered, and requires every one to be masked after. Gives how many there were.
let private whileRegistering (client: ProjectNameSDK) (meanwhile: int -> unit) : int =
    let utility, root = client.GetUtility(), client.GetRootCtx()
    let secrets (n: int) = [ for k in 1..ops -> $"ADDED-SECRET-{n}-{k}" ]
    use left = new CountdownEvent(width / 2)

    atOnce (fun n ->
        if n <= width / 2 then
            try
                secrets n |> List.iter (fun secret -> utility.CleanAdd root secret)
            finally
                left.Signal() |> ignore
        else
            while not left.IsSet do
                meanwhile n)
    |> equal []

    let added = List.collect secrets [ 1 .. width / 2 ]

    for secret in added do
        equal "[redacted]" (utility.Clean root secret)

    added.Length

/// An entity whose record loads by what its route takes, with that, as a client in
/// test mode finds it.
let private loadable: Lazy<(string * (string * obj) list) option> =
    lazy
        ([ for entity in entitiesOf (tester []) do
               let points = propAt [ "entity"; entity.GetName(); "op"; "load"; "points" ] config

               for point in mapsIn points do
                   let isRouted = not (itemsIn (propAt [ "args"; "params" ] point)).IsEmpty

                   if isRouted && not (Response.IsBinary(point, "")) then
                       entity.GetName(), neededArgs point ]
         |> List.tryHead)

let concurrency =
    suite
        "concurrency"
        [ test "first requests at once on a new client succeed" (fun () ->
              for _ in 1..rounds do
                  equal [] (atOnce (asks (live ()))))

          test "operations resolved at once are one cached operation" (fun () ->
              for _ in 1..rounds do
                  let client = live ()
                  let utility, root = client.GetUtility(), client.GetRootCtx()
                  let op (k: int) = (utility.MakeContext (mapOf [ "opname", $"op{k}" ]) root).Op
                  let found = ConcurrentQueue<int * Operation>()

                  atOnce (fun _ ->
                      for k in 1..ops do
                          found.Enqueue(k, op k))
                  |> equal []

                  equal (width * ops) found.Count

                  for k, one in found do
                      check $"op{k} has another operation" (same one (op k)))

          test "every secret is masked, and the longest whole, while others are registered" (fun () ->
              let masked =
                  [ for _ in 1 .. rounds / 4 do
                        let client = live ()
                        let utility, root = client.GetUtility(), client.GetRootCtx()
                        utility.CleanAdd root "INNER-SECRET"
                        utility.CleanAdd root "OUTER-INNER-SECRET-TAIL"

                        whileRegistering client (fun _ ->
                            let text = "a INNER-SECRET b OUTER-INNER-SECRET-TAIL c"
                            equal "a [redacted] b [redacted] c" (utility.Clean root text)) ]
                  |> List.sum

              printfn $"masking: {masked} of {masked} values that {width / 2} threads registered at once are masked")

          test "requests succeed while secrets are registered" (fun () ->
              for _ in 1 .. rounds / 4 do
                  let client = live ()
                  whileRegistering client (asks client) |> ignore)

          test "loads at once of a client in test mode find their record" (fun () ->
              match loadable.Value with
              | None -> skip "this SDK loads no record by its route"
              | Some(name, args) ->
                  let id = args |> List.tryFind (fst >> (=) "id") |> Option.defaultValue (List.last args)
                  let seeds = mapOf [ name, mapOf [ textOf (snd id), mapOf args ] ]
                  let client = ProjectNameSDK.TestSDK([ "entity", seeds ], pairs (atPath (Props())))

                  atOnce (fun _ ->
                      for _ in 1..25 do
                          operate (entityOf client name).Value "load" args |> ignore)
                  |> equal []) ]

// ---- more calls than the program's thread pool has threads

let private many = 64

/// A client with this feature alone, whose transport does this before each answer.
let private occupied (feature: (string * obj) list) (before: unit -> unit) : ProjectNameSDK =
    let fetch (_: string) (_: Props) : obj =
        before ()
        answer 200 [] (mapOf [ "ok", true ])

    let features = [ for name in [ "ratelimit"; "secrets"; "timeout" ] -> name, box off ]
    once [ transport fetch; "feature", over (mapOf features) (mapOf feature) ]

/// Requires of requests that are answered once all of them are sent that none reaches
/// its limit before, as it waits for a thread.
let private sentAtOnce (name: string) (feature: (string * obj) list) (send: ProjectNameSDK -> int -> unit) : unit =
    use sent = new CountdownEvent(many)

    let client =
        occupied feature (fun () ->
            sent.Signal() |> ignore
            sent.Wait 20000 |> ignore)

    let raised = crowd many (send client)
    printfn $"{name}: {many - raised.Length} of {many} sent at once"
    equal [] raised

let private limited (ms: int) : (string * obj) list =
    [ "timeout", mapOf [ "active", true; "ms", ms ] ]

let threads =
    suite
        "concurrency: threads"
        [ test "each of many requests ends at its own deadline" (fun () ->
              needs [ "timeout" ]
              let released = new ManualResetEventSlim()
              let client = occupied (limited 50) released.Wait
              let clock = Stopwatch.StartNew()
              let ended = ref 0

              crowd many (fun n ->
                  let answer = client.Direct [ "path", $"p{n}" ]

                  if "timeout" = codeOf (held "err" answer) && clock.ElapsedMilliseconds < 10000L then
                      Interlocked.Increment ended |> ignore)
              |> equal []

              released.Set()
              printfn $"limits: {ended.Value} of {many} calls ended at their deadline"
              equal many ended.Value)

          test "each of many requests is sent at once, whatever its deadline" (fun () ->
              needs [ "timeout" ]
              sentAtOnce "attempts" (limited 5000) asks)

          test "each of many file transfers is sent at once" (fun () ->
              sentAtOnce "transfers" [] (fun client n ->
                  let utility, root = client.GetUtility(), client.GetRootCtx()
                  let transfer = mapOf [ "slot", "file"; "direction", "read" ]
                  let fetchdef = mapOf [ "method", "GET"; "headers", Props(); "transfer", transfer ]
                  let ctx = utility.MakeContext (mapOf [ "opname", "load" ]) root
                  utility.Fetcher ctx $"http://h/e{n}" fetchdef |> ignore)) ]

// ---- requests that share a refresh

let private tokenUrl = "http://concurrency.test/auth/token"
let private stale = "CONCURRENCY-STALE"

/// A token endpoint and an API behind one transport. A refresh takes `pause`
/// milliseconds, and where it fails 300. The API refuses the stale token, each request
/// with it `gap` milliseconds later than the one before.
type private TokenApi(pause: int, gap: int) =
    // Under HTTP Basic: with its colon in whole groups, whatever password comes after.
    let encoded = Convert.ToBase64String(Encoding.UTF8.GetBytes(stale + ":"))
    let mutable refreshes = 0
    let mutable refused = 0

    let isStale (text: string) = text.Contains stale || text.Contains encoded

    member val IsFailing = false with get, set

    /// The life of a token in seconds, or 0 for one that states none.
    member val Life = 0 with get, set

    /// Refusals are answered once as many requests have met one.
    member val Together = 0 with get, set

    member _.Refreshes = Volatile.Read &refreshes
    member _.Refused = Volatile.Read &refused

    member this.Fetch (url: string) (fetchdef: Props) : obj =
        if tokenUrl = url then
            let token = $"CONCURRENCY-ACCESS-{Interlocked.Increment &refreshes}"
            let isFailing = this.IsFailing
            Thread.Sleep(if isFailing then 300 else pause)

            let granted =
                mapOf
                    [ "access_token", token
                      if 0 < this.Life then
                          "expires_in", this.Life ]

            if isFailing then answer 503 [] (Props()) else answer 200 [] granted
        elif isStale url || Seq.exists (textOf >> isStale) (asProps (held "headers" fetchdef)).Values then
            let before = Interlocked.Increment &refused - 1
            SpinWait.SpinUntil((fun () -> this.Together <= this.Refused), 5000) |> ignore
            Thread.Sleep(before * gap)
            answer 401 [] (Props())
        else
            answer 200 [] (mapOf [ "ok", true ])

/// A test of a client whose secrets feature refreshes its token.
let private refreshing (name: string) (body: unit -> unit) : Test =
    test name (fun () ->
        needs [ "secrets" ]

        if isNull (atHome (asProps (held "options" config)) |> held "auth") then
            skip "this SDK's config declares no auth, so it places no credential"

        if (keyed placing (Props())).IsNone then
            skip unkeyed

        body ())

/// A client that this API and its endpoint answer, with a token to start with or none.
let private refresher (api: TokenApi) (token: string) : ProjectNameSDK =
    let scheme = keyed placing (Props()) |> Option.bind schemeOf |> Option.toObj
    let exchange = mapOf [ "active", true; "url", tokenUrl ]
    let secrets = box (mapOf [ "active", box true; "exchange", exchange ])

    mapOf
        [ "base", "http://concurrency.test/api"
          "refresh", "CONCURRENCY-REFRESH"
          transport api.Fetch
          "feature", mapOf [ "ratelimit", off; "retry", off; "cache", off; "secrets", secrets ] ]
    |> over (if "" = token then Props() else credentialOf scheme [ token ])
    |> keyedClient

/// What requests at once got, each begun this much later than the one before.
let private answers (client: ProjectNameSDK) (gap: int) : Props list =
    let found = ConcurrentQueue<Props>()

    atOnce (fun n ->
        Thread.Sleep((n - 1) * gap)
        found.Enqueue(client.Direct [ "path", $"p{n}" ]))
    |> equal []

    List.ofSeq found

let private succeeded (answers: Props list) : int =
    answers |> List.filter (held "ok" >> isTrue) |> List.length

let refreshes =
    suite
        "concurrency: a refresh"
        [ refreshing "first requests share one that fails, and the next request refreshes again" (fun () ->
              let api = TokenApi(10, 0, IsFailing = true)
              let client = refresher api ""
              let found = answers client 0
              let first = api.Refreshes
              let failed (answer: Props) = (textOf (held "err" answer)).Contains "token exchange failed: 503"
              let shared = found |> List.filter failed |> List.length
              api.IsFailing <- false
              asks client 0

              printfn $"refresh: {shared} of {width} first requests shared {first} failed refresh(s)"
              equal (width, 1, 2) (shared, first, api.Refreshes))

          refreshing "refused requests share one" (fun () ->
              let api = TokenApi(10, 5, Together = width)
              let found = succeeded (answers (refresher api stale) 0)

              printfn $"refusal: {found} of {api.Refused} refused requests shared {api.Refreshes} refresh(s)"
              equal (width, width, 1) (found, api.Refused, api.Refreshes))

          // Each carries the token that the client held as it began. Refused for that one,
          // it takes the one refreshed since.
          refreshing "requests made meanwhile are judged by the token that each carried" (fun () ->
              let api = TokenApi(20, 5)
              let found = succeeded (answers (refresher api stale) 5)

              printfn
                  "%s"
                  ($"placement: {found} of {width} requests made while a token was refreshed "
                   + $"shared {api.Refreshes} refresh(s)")

              equal (width, 1) (found, api.Refreshes))

          refreshing "requests past their token's life share one" (fun () ->
              let api = TokenApi(20, 0, Life = 1)
              let client = refresher api ""
              asks client 0
              api.Life <- 0
              Thread.Sleep 1100
              let found = succeeded (answers client 5)
              let renewed = api.Refreshes - 1

              printfn $"renewal: {found} of {width} requests past their token's life shared {renewed} refresh(s)"
              equal (width, 1) (found, renewed)) ]
