// ProjectName SDK test: the config that every client reads, after every other
// suite has run.

module ProjectNameSdk.Test.SharedConfigTest

open Voxgig.Struct
open ProjectNameSdk

let tests =
    suite
        "shared config"
        [ test "the suites leave it as it was built" (fun () ->
              equal (StructUtils.jsonify (SdkConfig.makeConfig ())) (StructUtils.jsonify (SdkConfig.sharedConfig ()))) ]
