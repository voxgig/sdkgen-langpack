// ProjectName SDK test: the idempotency feature.

module ProjectNameSdk.Test.IdempotencyFeatureTest

open System
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

let private keying (options: (string * obj) list) : Harness = Harness([ "idempotency", options ], fine)

/// The key that one request goes out with, and null for none.
let private keyOf (options: (string * obj) list) (op: string) (point: (string * obj) list) : obj =
    let harness = keying options
    harness.Run(op, point = point) |> ignore
    let key = harness.Header(foptStr (mapOf options) "header" "Idempotency-Key")
    let feature = harness.Feature<IdempotencyFeature>()
    equal (if isNull key then 0, "" else 1, string key) (feature.Issued, feature.Last)
    key

let keys =
    suite
        "feature: idempotency"
        [ test "an operation that changes something has a key" (fun () ->
              for op in [ "create"; "update"; "patch"; "remove" ] do
                  let key = string (keyOf [] op [])
                  check $"{op} has the key {key}" (24 = key.Length && Seq.forall Char.IsAsciiHexDigitLower key))

          test "so has a request whose method does" (fun () ->
              for method in [ "POST"; "put"; "PATCH"; "DELETE" ] do
                  check $"{method} has none" (not (isNull (keyOf [] "act" [ "method", method ])))

              equal null (keyOf [] "act" []))

          test "a read has none" (fun () ->
              equal null (keyOf [] "load" [])
              equal null (keyOf [] "list" []))

          test "the options name the methods and the operations" (fun () ->
              let options = [ "methods", box (items [ "put" ]); "ops", items [ "load" ] ]
              check "load has none" (not (isNull (keyOf options "load" [])))
              check "update has none" (not (isNull (keyOf options "update" [])))
              equal null (keyOf options "create" []))

          test "a key that the caller wrote stands, whatever the case of its name" (fun () ->
              let harness = keying [ "header", "X-Idem" ]

              for name in [ "X-Idem"; "x-idem" ] do
                  harness.Run("create", ctrl = [ "headers", mapOf [ name, "caller-1" ] ]) |> ignore

                  let sent =
                      [ for key, value in pairs (asProps (held "headers" (snd (List.last harness.Sent)))) do
                            if "x-idem" = lower key then
                                value ]

                  equal [ "caller-1" ] sent

              equal 0 (harness.Feature<IdempotencyFeature>()).Issued)

          test "the keys are the ones that the options' function gives" (fun () ->
              let count = ref 0

              let keygen () : string =
                  count.Value <- count.Value + 1
                  $"key-{count.Value}"

              let harness = keying [ "keygen", box keygen ]
              harness.Run "create" |> ignore
              equal "key-1" (harness.Header "Idempotency-Key")
              harness.Run "create" |> ignore
              equal "key-2" (harness.Header "Idempotency-Key")
              let feature = harness.Feature<IdempotencyFeature>()
              equal (2, "key-2") (feature.Issued, feature.Last))

          test "a request that is sent again keeps its key" (fun () ->
              let server = numbered (fun n -> answer (if n < 3 then 503 else 200) [] null)
              let harness = Harness([ "retry", [ "retries", 2; "minDelay", 0 ]; "idempotency", [] ], server)
              check "the call failed" (harness.Run "create").Ok
              let keys = harness.Headers "Idempotency-Key"
              equal (3, 1) (keys.Length, (List.distinct keys).Length))

          test "calls at once each have their own" (fun () ->
              let harness = keying []
              equal 200 (harness.Crowd "create")
              let keys = List.distinct (harness.Headers "Idempotency-Key")
              equal (200, 200) (keys.Length, (harness.Feature<IdempotencyFeature>()).Issued)) ]
