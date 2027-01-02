// ProjectName SDK test: the cost feature.

module ProjectNameSdk.Test.CostFeatureTest

open System.Collections.Generic
open System.Globalization
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Feature

let private costing (options: (string * obj) list) (server: Server) : Harness =
    Harness([ "cost", options ], server)

let private costOf (harness: Harness) : CostFeature = harness.Feature<CostFeature>()

/// The options of a price that the answer states in a header, and of the unit.
let private stated = [ "header", box "x-cost"; "perUnit", 1; "unit", 5 ]

/// What the last record says of an amount, and where it is from.
let private lastOf (harness: Harness) : obj * obj * obj =
    let last = (costOf harness).Last
    last["amount"], last["source"], last["attempts"]

let prices =
    suite
        "feature: cost: a price"
        [ test "is what the answer states, else the rate, else the unit" (fun () ->
              let rates = "rates", box (mapOf [ "widget.load", 3; "*", 2 ])

              for what, options, units, amount, source in
                  [ "a header", [ "header", box "x-cost"; "perUnit", 0.5; rates; "unit", 1 ], box "4", 2.0, "header"
                    "a header that is a number", [ "header", "x-cost"; "perUnit", 0.5 ], 4, 2.0, "header"
                    "no header", [ "header", "x-cost"; "perUnit", 0.5; rates; "unit", 1 ], null, 3.0, "table"
                    "a header without a number", [ "header", "x-cost"; "perUnit", 1; "unit", 1 ], "some", 1.0, "unit"
                    "a header that no option names", [ rates; "unit", 1 ], "4", 3.0, "table"
                    "another operation's rate", [ "rates", mapOf [ "widget.list", 3 ]; "unit", 1 ], null, 1.0, "unit"
                    "a rate of zero", [ "rates", mapOf [ "load", 0 ]; "unit", 1 ], null, 0.0, "table"
                    "nothing", [], "4", 0.0, "none" ] do
                  let headers = if isNull units then [] else [ "x-cost", units ]
                  let harness = costing options (always 200 headers null)
                  harness.Run "load" |> ignore
                  equal (what, (amount, source, 1)) (what, lastOf harness))

          test "is looked up by the keys of the operation, the most exact first" (fun () ->
              let keys = [ "episode.load:audio"; "episode.load"; "load"; "*" ]

              for at in 0..3 do
                  let rates = mapOf [ for key in List.skip at keys -> key, box key.Length ]
                  let harness = costing [ "rates", rates ] fine
                  harness.Run("load", entity = "episode", args = [ "$action", "audio" ]) |> ignore
                  equal (keys[at], keys[at].Length) (keys[at], (costOf harness).Last["amount"]))

          test "that the body states is for the whole call" (fun () ->
              let server =
                  numbered (fun n -> answer (if n < 3 then 503 else 200) [] (mapOf [ "usage", mapOf [ "total", 40 ] ]))

              let cost = [ "path", box "usage.total"; "perUnit", 0.25; "unit", 1 ]
              let harness = Harness([ "cost", cost; "retry", [ "minDelay", 0 ] ], server)
              check "the call failed" (harness.Run "load").Ok
              equal (10.0, "body", 3) (lastOf harness)
              let total = (costOf harness).Total
              equal (10.0, 0.0) (total.Reported, total.Estimated)) ]

let charges =
    suite
        "feature: cost"
        [ test "each attempt is charged, and one call is counted" (fun () ->
              let server = numbered (fun n -> answer (if n < 3 then 503 else 200) [] null)
              let harness = Harness([ "cost", [ "unit", 2 ]; "retry", [ "minDelay", 0 ] ], server)
              check "the call failed" (harness.Run "load").Ok
              let cost = costOf harness
              equal (1, 3, 6.0) (cost.Total.Calls, cost.Total.Attempts, cost.Total.Amount)
              equal { CostBucket.Calls = 1; Amount = 6.0 } cost.Ops["widget.load"])

          test "so is one without an answer" (fun () ->
              let down: Server = fun _ _ _ -> failwith "down"
              let harness = Harness([ "cost", [ "unit", 2 ]; "retry", [ "retries", 1; "minDelay", 0 ] ], down)
              check "the call was answered" (not (harness.Run "load").Ok)
              let total = (costOf harness).Total
              equal (1, 2, 4.0) (total.Calls, total.Attempts, total.Amount))

          test "a call that is refused costs nothing" (fun () ->
              let harness = Harness([ "cost", [ "unit", 1 ]; "rbac", [ "deny", true ] ], fine)
              equal "rbac_denied" (harness.Run "load").Code
              let cost = costOf harness
              equal (0, 0, 0) (cost.Total.Calls, cost.Ops.Count, harness.Sent.Length))

          test "one that fails before its request is a call at no cost" (fun () ->
              let harness = costing [ "unit", 1 ] fine
              let ran = harness.Run("load", at = "{id}", point = [ "params", items [ "id" ] ])
              equal "url_param_missing" ran.Code
              equal (1, 0.0, 0) ((costOf harness).Total.Calls, (costOf harness).Total.Amount, harness.Sent.Length))

          test "one that the cache answers is a call at no cost" (fun () ->
              let harness = Harness([ "cost", [ "unit", 1 ]; "cache", [] ], fine)

              for _ in 1..3 do
                  harness.Run "load" |> ignore

              let total = (costOf harness).Total
              equal (3, 1, 1.0) (total.Calls, total.Attempts, total.Amount)
              equal (0.0, "none", 0) (lastOf harness))

          test "a direct call is charged, apart from every operation" (fun () ->
              let harness = costing [ "unit", 1 ] fine
              harness.Client.Direct [ "path", "/a" ] |> ignore
              let cost = costOf harness
              equal [ "_.direct" ] cost.Ops.Keys
              equal ("_", "direct", 1) (held "entity" cost.Last, held "op" cost.Last, cost.Total.Calls))

          test "a spend is filed by its actor" (fun () ->
              let harness = costing [ "unit", 1; "actor", "svc" ] fine
              harness.Run "load" |> ignore

              for _ in 1..2 do
                  harness.Run("list", ctrl = [ "actor", "token-bot" ]) |> ignore

              let actors = (costOf harness).Actors
              equal (1, 2) (actors["svc"].Calls, actors["token-bot"].Calls)
              equal "token-bot" (costOf harness).Last["actor"]

              harness.Root.Utility.CleanAdd harness.Root "act0r-s3cret-canary"
              harness.Run("list", ctrl = [ "actor", "act0r-s3cret-canary" ]) |> ignore
              equal [ "[redacted]"; "svc"; "token-bot" ] (costOf harness).Actors.Keys)

          // Clean masks a value by the name of its field, and an operation is no field.
          test "the sink has a record of each operation, whatever its name" (fun () ->
              let seen = List<Props>()
              let harness = costing [ "unit", 1; "currency", "EUR"; "sink", box seen.Add ] fine
              harness.Run("list", entity = "api_key_scope") |> ignore
              harness.Run("load", entity = "token") |> ignore

              equal
                  [ "api_key_scope", "list", 1; "token", "load", 2 ]
                  [ for record in seen -> held "entity" record, held "op" record, held "seq" record ]

              let wanted =
                  [ "actor"; "amount"; "attempts"; "currency"; "entity"; "op"; "seq"; "source" ]

              equal wanted (List.sort (List.map fst (pairs seen[0])))
              equal ("anonymous", "EUR") (held "actor" seen[0], held "currency" seen[0])
              equal [ "api_key_scope.list"; "token.load" ] (costOf harness).Ops.Keys)

          test "a sink that raises changes nothing" (fun () ->
              let harness = costing [ "unit", 1; "sink", box failing ] fine
              check "the call failed" (harness.Run "load").Ok
              equal 1.0 (costOf harness).Total.Amount)

          test "calls at once are each charged" (fun () ->
              let harness = costing [ "unit", 1 ] fine
              equal 200 (harness.Crowd "load")
              let total = (costOf harness).Total
              equal (200, 200, 200.0) (total.Calls, total.Attempts, total.Amount)) ]

let budgets =
    suite
        "feature: cost: a budget"
        [ test "that is spent refuses the next call, or notes it" (fun () ->
              for onBudget, sent, code in [ "deny", 1, "cost_budget"; "warn", 2, null ] do
                  let harness = costing [ "unit", 5; "budget", 2; "onBudget", onBudget ] fine
                  check "the first call failed" (harness.Run "load").Ok
                  let ran = harness.Run "load"
                  equal (onBudget, sent, code) (onBudget, harness.Sent.Length, ran.Code)

                  equal
                      { Limit = 2.0
                        Spent = 5.0 * float sent
                        Remaining = 0.0
                        Exceeded = true }
                      (costOf harness).Budget)

          test "counts down" (fun () ->
              let harness = costing [ "unit", 4; "budget", 10; "onBudget", "deny" ] fine

              let after =
                  [ for _ in 1..4 do
                        let isSent = (harness.Run "load").Ok
                        let budget = (costOf harness).Budget
                        isSent, budget.Remaining, budget.Exceeded ]

              equal [ true, 6.0, false; true, 2.0, false; true, 0.0, true; false, 0.0, true ] after)

          // Many cultures write 1.25 as 1,25, and read 1.25 as 125.
          test "has a point in its fractions, whatever the culture" (fun () ->
              let was = CultureInfo.CurrentCulture

              // Made by hand, since a machine without ICU knows no culture by name.
              let comma = CultureInfo.InvariantCulture.Clone() :?> CultureInfo
              comma.NumberFormat.NumberDecimalSeparator <- ","
              comma.NumberFormat.NumberGroupSeparator <- "."

              try
                  CultureInfo.CurrentCulture <- comma
                  let options = stated @ [ "budget", 2.5; "onBudget", "deny" ]
                  let harness = costing options (always 200 [ "x-cost", "1.25" ] null)
                  let errors = [ for _ in 1..3 -> (harness.Run "load").Error ]
                  equal [ null; null; "cost_budget" ] (List.map codeOf errors)
                  contains "Cost budget of 2.5 USD is spent (2.5 USD used)" (List.last errors).Message
              finally
                  CultureInfo.CurrentCulture <- was) ]

let abandoned =
    suite
        "feature: cost: an attempt given up"
        [ test "is charged to its operation, and once" (fun () ->
              // Every other one comes to the feature only after its operation ended.
              let all =
                  [ for round in 1..10 do
                        let early = 1 = round % 2
                        let attempt = Abandoned(early, 5, [ "cost", [ "unit", 1 ] ])
                        let ran = attempt.Run()
                        equal "timeout" ran.Code
                        let cost = costOf attempt.Harness
                        equal (if early then 0 else 1) cost.Total.Attempts
                        attempt.Land ran |> ignore
                        equal (1, 1, 1.0) (cost.Total.Calls, cost.Total.Attempts, cost.Total.Amount)
                        cost.Ops ]

              let filed (key: string) =
                  all |> List.sumBy (Map.tryFind key >> Option.fold (fun _ bucket -> int bucket.Amount) 0)

              let own, direct = filed "widget.load", filed "_.direct"
              printfn $"cost: 10 timed out request(s) charged {own} attempt(s) to their operation, {direct} to _.direct"
              equal (10, 0) (own, direct))

          test "does not name the source where another was answered" (fun () ->
              let release = new ManualResetEventSlim()

              let server =
                  numbered (fun n ->
                      if 1 = n then
                          release.Wait()

                      answer 200 [ "x-cost", "2" ] null)

              let features =
                  [ "cost", stated; "timeout", [ "ms", 250 ]; "retry", [ "retries", 1; "minDelay", 0 ] ]

              let harness = Harness(features, server)
              check "the call failed" (harness.Run "load").Ok
              release.Set()
              equal (7.0, "header", 2) (lastOf harness)
              let total = (costOf harness).Total
              equal (2.0, 5.0) (total.Reported, total.Estimated))

          test "does not name it where it ends after the one that was answered" (fun () ->
              let release = new ManualResetEventSlim()
              let charged = ref (fun () -> 0)

              // The first request ends past its deadline, as the second one's body is read.
              let server =
                  numbered (fun n ->
                      if 1 = n then
                          release.Wait()
                          answer 200 [] null
                      else
                          let json () : obj =
                              release.Set()
                              soon (fun () -> 2 = charged.Value())
                              null

                          over (answer 200 [ "x-cost", "2" ] null) (mapOf [ "json", box json ]))

              let features =
                  [ "cost", stated; "timeout", [ "ms", 1000 ]; "retry", [ "retries", 1; "minDelay", 0 ] ]

              let harness = Harness(features, server)
              charged.Value <- fun () -> (costOf harness).Total.Attempts
              check "the call failed" (harness.Run "load").Ok
              equal (7.0, "header", 2) (lastOf harness)) ]

let origins =
    /// An answer as a transport that followed a redirect reports it: with its URL.
    let landed (url: string) : Server =
        fun _ _ _ -> over (answer 200 [ "x-cost", "2" ] null) (mapOf [ "url", url ])

    suite
        "feature: cost: another origin"
        [ test "states no price" (fun () ->
              let files = [ "servers", box (items [ mapOf [ "url", "https://files.api.test/v1" ] ]) ]

              for url, point, source in
                  [ "http://api.test/landed", files, "header"
                    "https://files.api.test/landed", files, "header"
                    "https://files.api.test/landed", [], "unit"
                    "https://elsewhere.test/landed", files, "unit"
                    null, [], "header" ] do
                  let harness = costing stated (landed url)
                  harness.Run("load", point = point) |> ignore
                  equal (url, source) (url, (costOf harness).Last["source"]))

          test "nor does one behind the cache" (fun () ->
              let features = [ "cache", []; "cost", stated ]
              let harness = Harness(features, landed "https://elsewhere.test/landed")

              for _ in 1..2 do
                  harness.Run "load" |> ignore
                  equal "unit" (costOf harness).Last["source"]

              equal 1 harness.Sent.Length)

          test "is none where the client's base names none" (fun () ->
              let harness = Harness([ "cost", stated ], landed null, [ "base", "/api" ])
              harness.Run "load" |> ignore
              equal "header" (costOf harness).Last["source"]) ]

let actions =
    let episode (harness: Harness) (args: (string * obj) list) : unit =
        harness.Run("load", entity = "episode", args = args) |> ignore

    suite
        "feature: cost: an action"
        [ test "is priced and filed apart from its operation" (fun () ->
              let seen = List<Props>()
              let rates = mapOf [ "episode.load", 1; "episode.load:audio", 5 ]
              let harness = costing [ "rates", rates; "sink", box seen.Add ] fine
              episode harness [ "id", "e1" ]
              episode harness [ "$action", "audio"; "id", "e1" ]
              let cost = costOf harness
              equal [ "episode.load", 1.0; "episode.load:audio", 5.0 ] [ for kv in cost.Ops -> kv.Key, kv.Value.Amount ]
              equal [ null; "audio" ] [ for record in seen -> held "action" record ])

          test "that is a secret is masked in the key, and its rate still found" (fun () ->
              let secret = "act10n-s3cret-canary"
              let rates = mapOf [ "episode.load:" + secret, 7; "episode.load", 1 ]
              let harness = costing [ "rates", rates ] fine
              harness.Root.Utility.CleanAdd harness.Root secret
              episode harness [ "$action", secret ]
              let cost = costOf harness
              equal [ "episode.load:[redacted]", 7.0 ] [ for kv in cost.Ops -> kv.Key, kv.Value.Amount ]
              equal "[redacted]" cost.Last["action"]) ]
