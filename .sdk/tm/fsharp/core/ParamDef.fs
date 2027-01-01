// ProjectName SDK - the arguments a point declares.

namespace ProjectNameSdk

/// One entry of a point's args.params.
[<NoEquality; NoComparison>]
type ParamDef =
    { Name: string
      Orig: string
      Type: string
      Kind: string
      Reqd: bool
      Example: obj }

    static member Named(name: string) =
        { Name = name
          Orig = null
          Type = null
          Kind = null
          Reqd = false
          Example = null }

[<AutoOpen>]
module internal PointArgs =

    let declaredArgs (point: Props) (kind: string) : obj list =
        if isNull point then [] else itemsIn (propAt [ "args"; kind ] point)

    let argText (name: string) (arg: obj) : string =
        match prop name arg with
        | Filled text -> text
        | _ -> null

    /// The query parameter of a name: the one sent under it, else the one the
    /// model calls so.
    let queryArg (point: Props) (name: string) : obj =
        let args = declaredArgs point "query"

        args
        |> List.tryFind (fun arg -> name = argText "orig" arg)
        |> Option.orElse (args |> List.tryFind (fun arg -> name = argText "name" arg))
        |> Option.toObj

    /// The parameters of a point's path, by the model's names. An older config
    /// lists them in `params` alone.
    let pathNames (point: Props) : string list =
        itemsIn (prop "params" point) @ List.map (prop "name") (declaredArgs point "params")
        |> List.choose (textOr null >> Option.ofObj)

    /// A point's args.params: the one place the map form becomes a record.
    let paramDefs (point: Props) : ParamDef list =
        let text (name: string) (entry: Props) = textOr null (held name entry)

        declaredArgs point "params"
        |> List.choose (asProps >> Option.ofObj)
        |> List.map (fun entry ->
            { Name = text "name" entry
              Orig = text "orig" entry
              Type = text "type" entry
              Kind = text "kind" entry
              Reqd = isTrue (held "reqd" entry)
              Example = held "example" entry })
