// ProjectName SDK test: requests in flight at once on one client. Each finds its
// operation through the cache that the client's root context shares with every request,
// and registers and masks secrets through the one registry that the client holds.

module ProjectNameSdk.Test.ConcurrencyTest

open System.Collections.Concurrent
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

let private rounds = 200
let private width = 8
let private ops = 32

/// Runs this on threads released together, and gives what it raised.
let private atOnce (body: int -> unit) : exn list =
    use start = new Barrier(width)
    let raised = ConcurrentQueue<exn>()

    let threads =
        [ for n in 1..width ->
              Thread(fun () ->
                  try
                      start.SignalAndWait()
                      body n
                  with err ->
                      raised.Enqueue err) ]

    threads |> List.iter _.Start()
    threads |> List.iter _.Join()
    List.ofSeq raised

/// A live client whose transport answers at once. A project may start a rate limit for
/// every client, which would hold these requests.
let private live () : ProjectNameSDK =
    let fetch (_: string) (_: Props) : obj = answer 200 [] (mapOf [ "ok", true ])
    once [ transport fetch; "feature", mapOf [ "ratelimit", off ] ]

let private asks (client: ProjectNameSDK) (n: int) : unit =
    let answer = client.Direct [ "path", $"p{n}" ]
    check (textOf (held "err" answer)) (isTrue (held "ok" answer))

/// Registers secrets on half of the threads, while the others do this until each is
/// registered, and requires every one to be masked after.
let private whileRegistering (client: ProjectNameSDK) (meanwhile: int -> unit) : unit =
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

    for secret in List.collect secrets [ 1 .. width / 2 ] do
        equal "[redacted]" (utility.Clean root secret)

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
              for _ in 1 .. rounds / 4 do
                  let client = live ()
                  let utility, root = client.GetUtility(), client.GetRootCtx()
                  utility.CleanAdd root "INNER-SECRET"
                  utility.CleanAdd root "OUTER-INNER-SECRET-TAIL"

                  whileRegistering client (fun _ ->
                      let text = "a INNER-SECRET b OUTER-INNER-SECRET-TAIL c"
                      equal "a [redacted] b [redacted] c" (utility.Clean root text)))

          test "requests succeed while secrets are registered" (fun () ->
              for _ in 1 .. rounds / 4 do
                  let client = live ()
                  whileRegistering client (asks client))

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
