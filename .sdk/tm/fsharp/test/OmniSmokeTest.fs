// ProjectName SDK test: the vendored runner can fail. A corpus whose comparison
// passes anything would be no check.

module ProjectNameSdk.Test.OmniSmokeTest

open System
open Voxgig.Omni
open ProjectNameSdk

let private cases =
    lazy
        (let set (rows: (string * obj) list list) = mapOf [ "set", Items(rows |> Seq.map (mapOf >> box)) ]

         let spec =
             mapOf
                 [ "primary",
                   mapOf
                       [ "smoke",
                         mapOf
                             [ "basic", set [ [ "in", 1; "out", 2 ]; [ "in", 41; "out", 42 ] ]
                               "bad", set [ [ "in", 1; "out", 999 ] ]
                               "err", set [ [ "in", 0; "err", "zero refused" ] ] ] ] ]

         corpus spec "smoke")

let private next =
    subject (fun args ->
        match toInt args.Head with
        | 0 -> raise (InvalidOperationException "smoke: zero refused")
        | count -> box (count + 1))

let private run (set: string) (call: Subject) : unit =
    cases.Value.RunSet(cases.Value.Set set, call)

let private failure (set: string) (call: Subject) : string =
    match raised (fun () -> run set call) with
    | :? OmniError as err -> err.Message
    | err -> raise err

let tests =
    suite
        "omni runner"
        [ test "a right result passes" (fun () -> run "basic" next)
          test "a wrong one fails" (fun () -> contains "result mismatch" (failure "bad" next))

          test "an expected error passes, and a missing one fails" (fun () ->
              run "err" next
              contains "expected error did not occur" (failure "err" (subject List.head))) ]
