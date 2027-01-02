// ProjectName SDK test: the rbac feature.

module ProjectNameSdk.Test.RbacFeatureTest

open ProjectNameSdk
open ProjectNameSdk.Feature

let private guarded (rules: (string * obj) list) (permissions: string list) : Harness =
    Harness([ "rbac", [ "rules", mapOf rules; "permissions", Items(Seq.map box permissions) ] ], fine)

let private rbacOf (harness: Harness) : RbacFeature = harness.Feature<RbacFeature>()
let private audio = [ "$action", box "audio"; "id", "e1" ]
let private record = [ "id", box "e1" ]

let private episode (harness: Harness) (args: (string * obj) list) : Ran =
    harness.Run("load", entity = "episode", args = args)

let rules =
    suite
        "feature: rbac"
        [ test "an operation without its permission is refused before any request" (fun () ->
              let harness = guarded [ "widget.remove", "admin" ] []
              let err = (harness.Run "remove").Error
              equal "rbac_denied" (codeOf err)
              contains "Permission \"admin\" required for operation \"remove\"" err.Message
              equal 0 harness.Sent.Length
              let rbac = rbacOf harness
              equal (0, 1) (rbac.Allowed, rbac.Denied)
              equal (mapOf [ "required", "admin"; "allowed", false; "op", "remove" ]) rbac.Last)

          test "one that is permitted goes out" (fun () ->
              for permission in [ "admin"; "*" ] do
                  let harness = guarded [ "widget.remove", "admin" ] [ "other"; permission ]
                  check "the call failed" (harness.Run "remove").Ok
                  let rbac = rbacOf harness
                  equal (1, 0) (rbac.Allowed, rbac.Denied)
                  equal (mapOf [ "required", "admin"; "allowed", true; "op", "remove" ]) rbac.Last)

          test "a rule stands for an entity's operation, for an operation, or for all" (fun () ->
              let code (rules: (string * obj) list) = (guarded rules [ "r" ]).Run("load").Code
              equal null (code [ "load", "r"; "*", "never" ])
              equal "rbac_denied" (code [ "load", "never"; "*", "r" ])
              equal null (code [ "widget.load", "r"; "load", "never" ])
              equal "rbac_denied" (code [ "*", "never" ])
              equal null (code [ "other.load", "never"; "remove", "never" ]))

          test "an operation without a rule goes out, unless the options deny it" (fun () ->
              check "the call failed" ((guarded [] []).Run "load").Ok

              let strict = Harness([ "rbac", [ "deny", true; "permissions", items [ "*" ] ] ], fine)
              let ran = strict.Run "load"
              equal "rbac_denied" ran.Code
              contains "\"<default-deny>\"" ran.Error.Message)

          test "calls at once are each checked" (fun () ->
              let harness = guarded [ "*", "read" ] [ "read" ]
              equal 200 (harness.Crowd "load")
              equal 200 (rbacOf harness).Allowed) ]

let actions =
    suite
        "feature: rbac: an action"
        [ test "has a rule apart from its operation's" (fun () ->
              let harness = guarded [ "episode.load", "read"; "episode.load:audio", "listen" ] [ "read" ]
              check "the record was refused" (episode harness record).Ok
              let err = (episode harness audio).Error
              equal "rbac_denied" (codeOf err)
              contains "\"listen\" required for operation \"load:audio\"" err.Message
              equal "audio" (rbacOf harness).Last["action"]

              let harness = guarded [ "episode.load", "read"; "episode.load:audio", "listen" ] [ "listen" ]
              equal [ "rbac_denied"; null ] [ for args in [ record; audio ] -> (episode harness args).Code ])

          test "without one has its operation's" (fun () ->
              equal "rbac_denied" (episode (guarded [ "episode.load", "read" ] []) audio).Code)

          test "of a write is the one that its data names" (fun () ->
              let harness = guarded [ "episode.create:audio", "never" ] []
              let create (args: (string * obj) list) = (harness.Run("create", entity = "episode", args = args)).Code
              equal [ "rbac_denied"; null ] [ for args in [ audio; record ] -> create args ])

          test "that is a secret is masked in the record, and its rule still decides" (fun () ->
              let secret = "act10n-s3cret-canary"
              let harness = guarded [ "episode.load:" + secret, "never" ] []
              harness.Root.Utility.CleanAdd harness.Root secret
              let ran = episode harness [ "$action", secret; "id", "e1" ]
              equal "rbac_denied" ran.Code
              lacks secret ran.Error.Message
              equal "[redacted]" (rbacOf harness).Last["action"])

          test "is masked where `action` is a sensitive name, and its rule still decides" (fun () ->
              let rules = mapOf [ "episode.load:audio", "listen" ]
              let options = [ "rules", box rules; "permissions", items [ "listen" ] ]
              let clean = [ "clean", box (mapOf [ "keys", items [ "action" ] ]) ]
              let harness = Harness([ "rbac", options ], fine, clean)
              check "the action was refused" (episode harness audio).Ok
              let last = (rbacOf harness).Last
              equal ("listen", "[redacted]") (last["required"], last["action"])) ]
