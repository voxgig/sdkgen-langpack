// ProjectName SDK utility: prepareQuery - what of a call travels in its query.

[<AutoOpen>]
module ProjectNameSdk.Util.PrepareQuery

open Voxgig.Struct
open ProjectNameSdk

let internal prepareQuery (ctx: Context) : Props =
    let point = ctx.Point
    let asked = declaredArgs point "query"

    // A path parameter travels in the path, a header or a cookie in the headers,
    // and a field that the body declares in the body. A query argument that
    // shares its name with one of the last three is sent as well.
    let elsewhere =
        let others =
            List.map (argText "name") (declaredArgs point "header" @ declaredArgs point "cookie")
            @ List.map (textOr null) (itemsIn (prop "fields" point))

        let asked = List.map (argText "name") asked
        pathNames point @ List.filter (fun name -> not (List.contains name asked)) others

    let wireName (name: string) : string =
        asked
        |> List.tryFind (fun arg -> name = argText "name" arg)
        |> Option.bind (argText "orig" >> Option.ofObj)
        |> Option.defaultValue name

    let query =
        mapOf
            [ for name, value in StructUtils.items ctx.Reqmatch do
                  if not (isNull value || "$action" = name || List.contains name elsewhere) then
                      wireName name, value ]

    // A create or an update passes its query arguments in its data, and the
    // client's params option gives one that the call does not.
    for arg in callArgs ctx "query" do
        if not (List.contains arg.Name elsewhere) then
            let value =
                arg.Value
                |> orElse (fun () ->
                    if isNull (held arg.Wire query) then
                        paramDefault ctx arg.Name arg.Wire
                    else
                        null)

            if not (isNull value) then
                query[arg.Wire] <- value

    query
