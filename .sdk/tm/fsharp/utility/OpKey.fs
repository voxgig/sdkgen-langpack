// ProjectName SDK utility: opKeys - the keys that an operation is looked up and
// filed by.

[<AutoOpen>]
module ProjectNameSdk.Util.OpKey

open ProjectNameSdk

/// The action that a call names: `$action` in what it asks for, and never in an
/// answer.
let internal opAction (ctx: Context) : string option =
    let asked =
        if not (isNull ctx.Op) && "data" = ctx.Op.Input then
            ctx.Reqdata
        else
            ctx.Reqmatch

    match held "$action" asked with
    | Filled action -> Some action
    | _ -> None

let private opName (ctx: Context) : string =
    match (if isNull ctx.Op then null else ctx.Op.Name) |> box with
    | Filled name -> name
    | _ -> "_"

let private opBaseKey (ctx: Context) : string =
    let entity =
        match (if isNull ctx.Op then null else ctx.Op.Entity) |> box with
        | Filled name -> name
        | _ ->
            match (if isNull ctx.Entity then null else ctx.Entity.GetName()) |> box with
            | Filled name -> name
            | _ -> "_"

    entity + "." + opName ctx

/// The most exact first: `<entity>.<op>:<action>`, `<entity>.<op>`, `<op>`, `*`.
let internal opKeys (ctx: Context) : string list =
    let key = opBaseKey ctx

    [ match opAction ctx with
      | Some action -> key + ":" + action
      | None -> ()
      key
      opName ctx
      "*" ]

/// The first of them, for a consumer to read. Its action is cleaned as the field
/// `action` of a record, so that a sensitive name masks it as a secret value does.
let internal opFileKey (ctx: Context) : string =
    match opAction ctx with
    | None -> opBaseKey ctx
    | Some action ->
        let cleaned = ctx.Utility.Clean ctx (mapOf [ "action", action ])
        opBaseKey ctx + ":" + textOr action (prop "action" cleaned)
