// ProjectName SDK utility: graphql - the body of a GraphQL operation, and the
// failure that an answer reports. The operations and their documents are data of
// the generated config.

[<AutoOpen>]
module ProjectNameSdk.Util.Graphql

open System
open ProjectNameSdk

let internal GraphqlContentType = "application/json"

/// What a server calls an error's kind, less its separators, by the SDK's code.
let private kinds =
    [ "request_notfound", [ "NOTFOUND" ]
      "request_auth", [ "AUTH"; "FORBIDDEN"; "ACCESSDENIED"; "INSUFFICIENTSCOPES" ]
      "request_ratelimit", [ "RATELIMIT"; "TOOMANY"; "THROTTLED" ]
      "request_invalid", [ "BADUSERINPUT"; "VALIDATION"; "INVALID" ] ]

/// The SDK's code for a GraphQL error. A server names its kind in
/// `extensions.code`, in `extensions.type` or beside the message in `type`; the
/// first of them that says one listed here decides.
let internal graphqlErrorCode (err: obj) : string =
    let codeOf (kind: obj) : string option =
        let said = upper (textOr "" kind) |> String.filter Char.IsAsciiLetterOrDigit

        kinds
        |> List.tryFind (snd >> List.exists (fun word -> said.Contains(word, StringComparison.Ordinal)))
        |> Option.map fst

    let extensions = prop "extensions" err

    [ prop "code" extensions; prop "type" extensions; prop "type" err ]
    |> List.tryPick codeOf
    |> Option.defaultValue "request_graphql"

/// The document, and its variables. One takes the argument of its name, or what
/// the entity holds under it; one without a name to take is the whole of the
/// request's data, less what the others take.
let internal graphqlBody (ctx: Context) : obj =
    match prop "graphql" ctx.Point with
    | :? Props as graphql ->
        let given, stored =
            if not (isNull ctx.Op) && "data" = ctx.Op.Input then
                ctx.Reqdata, ctx.Data
            else
                ctx.Reqmatch, ctx.Match

        let variables = mapsIn (held "vars" graphql)
        let takes (variable: Props) = textOr "" (held "from" variable)
        let taken = "$action" :: List.map takes variables
        let declared = declaredArgs ctx.Point "params" |> List.map (argText "name")

        let valueOf (variable: Props) : obj =
            match takes variable with
            | "" ->
                mapOf
                    [ for name, value in pairs given do
                          if not (List.contains name taken) then
                              name, value ]
            | name ->
                let value = prop name given |> orElse (fun () -> prop name stored)

                // An argument is its text, as in a URL; an input object keeps
                // its JSON form.
                if List.contains name declared && not (isTrue (held "json" variable)) then
                    sentForm value
                else
                    value

        mapOf
            [ "query", held "doc" graphql
              "variables",
              mapOf
                  [ for variable in variables do
                        // One that the caller left out is not sent: a null would
                        // clear the field on many APIs.
                        match held "name" variable, valueOf variable with
                        | _, null -> ()
                        | (:? string as name), value -> name, value
                        | _ -> () ] ]
    | _ -> null

/// GraphQL answers a failure with `errors`, under a status of 200. Data beside
/// them is a failure too: half a record is no record.
let internal graphqlErrors (ctx: Context) : bool =
    let result = ctx.Result

    let errors =
        if isNull result || not (isText "graphql" (prop "kind" ctx.Point)) then
            []
        else
            itemsIn (prop "errors" result.Body)

    match errors with
    | [] -> false
    | first :: others ->
        let said =
            match prop "message" first with
            | Filled text -> text
            | _ -> "graphql error"

        let more = if others.IsEmpty then "" else $" (+{others.Length} more)"
        result.Err <- ctx.MakeError(graphqlErrorCode first, "graphql: " + said + more)
        result.Ok <- false
        true
