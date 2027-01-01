// ProjectName SDK test: the functions that a client's `utility` option gives.

module ProjectNameSdk.Test.CustomUtilityTest

open System
open ProjectNameSdk

// Other names for some steps, which no member of the utility has.
let private aliases =
    [ "auth"; "body"; "contextify"; "error"; "findparam"; "fullurl"; "headers"; "method"; "params"; "query"; "reqform"
      "request"; "resbasic"; "resbody"; "resform"; "resheaders"; "response"; "result"; "spec" ]

let private tag (text: string) : obj = box (fun () -> text)

// A client whose transport is the option's: in test mode, so that a server's
// required variable has a value, with the feature off that would replace it.
let private offline (utility: (string * obj) list) : ProjectNameSDK =
    client
        [ "test", [ "active", true ]
          "feature", props [ "test", [ "active", false ] ]
          "utility", mapOf utility ]

let private answer = mapOf [ "status", 200; "statusText", "OK"; "headers", Props(); "body", "{}" ]

/// Calls the client's fetcher, and gives what it answered.
let private fetched (client: ProjectNameSDK) : obj =
    let utility = client.GetUtility()
    let ctx = utility.MakeContext (Props()) (client.GetRootCtx())
    check "the fetcher was kept beside the utility" (not (utility.Custom.ContainsKey "fetcher"))
    utility.Fetcher ctx "http://example.test/probe" (Props())

let tests =
    suite
        "custom utility"
        [ test "a name that the utility lacks is kept beside it" (fun () ->
              let given = credential [ "APIKEY01" ]
              given["utility"] <- mapOf [ for name in aliases -> name, tag (upper name) ]
              let custom = ProjectNameSDK.TestSDK([], pairs (atPath given)).GetUtility().Custom

              for name in aliases do
                  match held name custom with
                  | :? (unit -> string) as call -> equal (upper name) (call ())
                  | _ -> failwith $"the utility option {name} was dropped"

              check
                  "an unknown name was dropped"
                  ((offline [ "notAUtilityMember", tag "EXTRA" ]).GetUtility().Custom.ContainsKey "notAUtilityMember"))

          test "a member's name replaces it" (fun () ->
              let forms: obj list =
                  [ box (fun (_: Context) (_: string) (_: Props) -> box answer)
                    box (fun (_: Context) (_: string) (_: Props) -> answer)
                    box (Func<Context, string, Props, obj>(fun _ _ _ -> answer)) ]

              for form in forms do
                  check "another function answered" (same answer (fetched (offline [ "fetcher", form ]))))

          test "a value that is no such function is refused" (fun () ->
              let err = refused "options_invalid" (fun () -> offline [ "fetcher", 7 ])
              contains "utility.fetcher" err.Message) ]
