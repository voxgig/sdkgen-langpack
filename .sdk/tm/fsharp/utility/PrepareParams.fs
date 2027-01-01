// ProjectName SDK utility: prepareParams - the values of the path's parameters.

[<AutoOpen>]
module ProjectNameSdk.Util.PrepareParams

open ProjectNameSdk

let internal prepareParams (ctx: Context) : Props =
    mapOf
        [ for def in paramDefs ctx.Point do
              match box def.Name, ctx.Utility.Param ctx def with
              | _, null -> ()
              | Filled name, value -> name, value
              | _ -> () ]
