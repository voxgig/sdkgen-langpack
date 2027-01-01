// ProjectName SDK test: a test client can be made.

module ProjectNameSdk.Test.ExistsTest

open ProjectNameSdk

let tests =
    suite
        "exists"
        [ test "a test client is made" (fun () ->
              let client = ProjectNameSDK.TestSDK()
              equal "test" client.Mode
              check "the client has no utilities" (not (isNull (client.GetUtility().Fetcher |> box)))) ]
