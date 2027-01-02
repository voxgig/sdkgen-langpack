namespace Voxgig.Plugin

/// Where a definition that no catalogue holds can be looked for.
[<RequireQualifiedAccess>]
type Source =
    /// A package, by each prefix in turn.
    | Module of prefix: string list
    /// A file in a folder.
    | Path of dir: string

module internal Resolve =

    let private DEFAULT_SOURCES =
        [ Source.Module [ "@voxgig/plugin-"; "voxgig-plugin-"; "plugin-"; "" ] ]

    /// The names to try, in order. A scoped name is a package already.
    let resolvecandidates (name: string) (sources: Source list) : string list =
        if name.StartsWith '@' then
            [ name ]
        else
            (if sources.IsEmpty then DEFAULT_SOURCES else sources)
            |> List.collect (function
                | Source.Module [] -> [ name ]
                | Source.Module prefix -> prefix |> List.map (fun prefix -> prefix + name)
                | Source.Path dir -> [ dir.TrimEnd '/' + "/" + name ])
            |> List.distinct

    let resolvefrom (from: string) : string list = [ from ]
