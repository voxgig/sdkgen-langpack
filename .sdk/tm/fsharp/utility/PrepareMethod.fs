// ProjectName SDK utility: prepareMethod.

[<AutoOpen>]
module ProjectNameSdk.Util.PrepareMethod

open ProjectNameSdk

/// The API's definition decides: one may take an update as a POST. Without its
/// word the operation's name does, and another name has no method.
let internal prepareMethod (ctx: Context) : string =
    match prop "method" ctx.Point with
    | Filled verb -> upper verb
    | _ ->
        match ctx.Op.Name with
        | "create" -> "POST"
        | "update" -> "PUT"
        | "patch" -> "PATCH"
        | "load"
        | "list" -> "GET"
        | "remove" -> "DELETE"
        | _ -> null
