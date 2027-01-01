// ProjectName SDK utility: done - the end of an operation: what it gives, and
// its explain record, cleaned.

[<AutoOpen>]
module ProjectNameSdk.Util.Done

open ProjectNameSdk

/// The body is serialised here, where clean cannot mask a field by its name, so
/// only its size is kept; explain.spec.body holds the payload. A record cleaned
/// before has no body left, and keeps the size it was given.
let private sentFetchdef (cleaned: Props) (live: Props) : Props =
    mapOf
        [ for name in [ "url"; "method"; "headers" ] do
              match cleaned.TryGetValue name with
              | true, value -> name, value
              | _ -> ()

          match held "body" live with
          | :? string as text -> "bodySize", text.Length
          | :? (byte[]) as data -> "bodySize", data.Length
          | _ ->
              match live.TryGetValue "bodySize" with
              | true, size -> "bodySize", size
              | _ -> () ]

/// Filled again in place: the caller holds this very map.
let internal cleanExplain (ctx: Context) : unit =
    let explain = ctx.Ctrl.Explain

    if not (isNull explain) then
        match clean ctx explain with
        | :? Props as cleaned when not (same cleaned explain) ->
            match held "fetchdef" cleaned, held "fetchdef" explain with
            | (:? Props as fetchdef), (:? Props as live) -> cleaned["fetchdef"] <- sentFetchdef fetchdef live
            | _ -> ()

            explain.Clear()

            for name, value in pairs cleaned do
                explain[name] <- value
        | _ -> ()

        match held "result" explain with
        | :? Props as result -> result.Remove "err" |> ignore
        // With clean off it is the live result, whose data the entity holds.
        | :? Result as result -> explain["result"] <- result.Detached()
        | _ -> ()

let internal ``done`` (ctx: Context) : obj =
    cleanExplain ctx

    if not (isNull ctx.Result) && ctx.Result.Ok then
        ctx.Result.Resdata
    else
        ctx.Utility.MakeError ctx null
