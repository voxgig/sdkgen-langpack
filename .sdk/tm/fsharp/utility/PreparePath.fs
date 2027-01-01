// ProjectName SDK utility: preparePath - the route, its parameters unfilled.

[<AutoOpen>]
module ProjectNameSdk.Util.PreparePath

open Voxgig.Struct
open ProjectNameSdk

let internal preparePath (ctx: Context) : string =
    StructUtils.join (Items(itemsIn (prop "parts" ctx.Point)), "/", true)
