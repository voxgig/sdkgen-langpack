// ProjectName SDK - resolved operation definition.

namespace ProjectNameSdk

open System.Collections.Generic

[<AllowNullLiteral>]
type Operation(opmap: Props) =
    let named (name: string) =
        match prop name opmap with
        | Filled text -> text
        | _ -> "_"

    member val Entity = named "entity" with get, set
    member val Name = named "name" with get, set
    member val Input = named "input" with get, set
    member val Points = List<Props>(mapsIn (prop "points" opmap)) with get, set
    member val Alias = asProps (prop "alias" opmap) with get, set
