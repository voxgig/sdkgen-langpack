// ProjectName SDK client.

namespace ProjectNameSdk

open Voxgig.Struct
open ProjectNameSdk.Entity
open ProjectNameSdk.Util

/// The client of the API: a member for each entity, and the raw requests of its
/// base class.
[<AllowNullLiteral>]
type ProjectNameSDK(?options: (string * obj) list) =
    inherit ProjectNameClientBase()
    do base.Construct(defaultArg options [])

    // <[SLOT]>

    // #Secrets
    /// A client of the mock transport, which needs no network. `testopts` are options
    /// of the test feature, such as `entity`, its records, and `sdkopts` the client's.
    static member TestSDK(?testopts: (string * obj) list, ?sdkopts: (string * obj) list) : ProjectNameSDK =
        // The caller's own maps are not written to.
        let taken (given: (string * obj) list option) = defaultArg given [] |> props |> copied |> asProps
        let options = taken sdkopts
        let set (path: string) (value: obj) = StructUtils.setpath (options, path, value) |> ignore

        set (SdkOption.path "feature" + ".test") (Props())

        for name, value in pairs (taken testopts) @ [ "active", true ] do
            set (SdkOption.featurePath "test" name) value

        let client = ProjectNameSDK(pairs options)
        client.Mode <- "test"
        client
