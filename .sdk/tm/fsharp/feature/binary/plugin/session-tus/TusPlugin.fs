// ProjectName SDK feature: binary, plugin session-tus - upload sessions in tus 1.0.0,
// the core protocol. No extension is asked for.

namespace ProjectNameSdk.Feature

open ProjectNameSdk.Util

[<RequireQualifiedAccess>]
module internal BinarySessionTus =
    let private version = "tus-resumable", "1.0.0"

    let plugin =
        Sessions
            { Plugin = "session-tus"
              Dialect = "tus"
              OffsetHeaders = [ version ]
              AppendHeaders =
                fun offset _ _ ->
                    [ version
                      "upload-offset", string offset
                      "content-type", "application/offset+octet-stream" ]
              Offset = fun headers -> headerNumber headers "upload-offset"
              Size = fun headers -> headerNumber headers "upload-length"
              Limit = fun _ -> None
              Complete = None }
