// ProjectName SDK - operation result.

namespace ProjectNameSdk

open System.Text.Json.Serialization

[<AllowNullLiteral; JsonConverter(typeof<RawJson<Result>>)>]
type Result(resmap: Props) =
    member val Ok = isTrue (prop "ok" resmap) with get, set
    member val Status = toInt (prop "status" resmap) with get, set
    member val StatusText = textOr "" (prop "statusText" resmap) with get, set
    member val Headers = asProps (prop "headers" resmap) |> orElse Props with get, set
    member val Body: obj = prop "body" resmap with get, set

    /// The body verbatim, where the transport read it as text.
    member val Text: string = textOr null (prop "text" resmap) with get, set

    member val Err: exn =
        (match prop "err" resmap with
         | :? exn as err -> err
         | _ -> null) with get, set

    member val Resdata: obj = prop "resdata" resmap with get, set
    member val Resmatch: Props = asProps (prop "resmatch" resmap) with get, set

    /// Set while the paging feature is active.
    member val Paging: Props = null with get, set

    /// Set while the streaming feature is active, which makes the items of Stream.
    member val Streaming = false with get, set
    member val Stream: (unit -> seq<obj>) option = None with get, set

    /// This result, with data of its own.
    member internal this.Detached() : Result =
        let copy = this.MemberwiseClone() :?> Result
        copy.Body <- copied this.Body
        copy.Resdata <- copied this.Resdata
        copy
