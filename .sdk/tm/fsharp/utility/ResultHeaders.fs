// ProjectName SDK utility: resultHeaders.

[<AutoOpen>]
module ProjectNameSdk.Util.ResultHeaders

open ProjectNameSdk

let internal resultHeaders (ctx: Context) : Result =
    let result = ctx.Result

    if not (isNull result) then
        result.Headers <-
            (if isNull ctx.Response then null else asProps ctx.Response.Headers)
            |> orElse Props

    result
