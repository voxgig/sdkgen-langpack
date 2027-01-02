namespace Voxgig.Plugin

open System
open System.Collections.Generic

/// An instance's name: the definition, and which one of it.
type Ref = { Name: string; Tag: string }

/// Where an instance is in its life.
[<RequireQualifiedAccess>]
type Status =
    | Declared
    | Loaded
    | Pending
    | Live
    | Failed

    override this.ToString() =
        match this with
        | Declared -> "declared"
        | Loaded -> "loaded"
        | Pending -> "pending"
        | Live -> "live"
        | Failed -> "failed"

module internal Message =

    let private DETAIL_ORDER =
        [ "host"
          "ref"
          "name"
          "tag"
          "point"
          "key"
          "capability"
          "range"
          "version"
          "match"
          "candidates"
          "cycle"
          "holders"
          "refs"
          "path"
          "cause" ]

    /// `plugin/<code>: <text> [<key>=<value> …]`
    let formaterror (code: string) (text: string) (details: Dictionary<string, obj>) : string =
        let parts =
            [ for key in DETAIL_ORDER do
                  match details.TryGetValue key with
                  | true, value -> key + "=" + Json.text value
                  | _ -> () ]

        let tail = if parts.IsEmpty then "" else " [" + String.Join(" ", parts) + "]"
        "plugin/" + code + ": " + text + tail

/// Every error the library raises. Compare the code, never the wording.
type PluginError(code: string, text: string, details: Dictionary<string, obj>, cause: exn) =
    inherit Exception(Message.formaterror code text details, cause)
    new(code, text, details) = PluginError(code, text, details, null)
    new(code, text) = PluginError(code, text, Dictionary(), null)
    member _.Code = code
    member _.Text = text
    member _.Details = details

[<AutoOpen>]
module internal Fail =

    let fail (code: string) (text: string) (details: (string * obj) list) : 'never =
        raise (PluginError(code, text, Json.map details))

    /// A value inside a message: a string as it is, anything else as JSON.
    let show (value: obj) : string =
        match value with
        | :? string as text -> text
        | _ -> Json.text value
