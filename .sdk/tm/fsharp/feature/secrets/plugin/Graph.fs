namespace Voxgig.Plugin

open System.Collections.Generic

/// An instance in a graph. `Provides` and `Requires` hold maps.
type Node =
    { Ref: string
      Pos: int
      Provides: obj list
      Requires: obj list }

/// Why a requirement is not met.
[<RequireQualifiedAccess>]
type Why =
    | Absent
    /// Providers, and no version in the range.
    | Version of range: obj * found: string list
    /// Providers, and an attribute that does not match.
    | Match of failing: string * want: obj * found: obj
    /// Providers that are blocked themselves.
    | Blocked of chain: string list

type Blocked =
    {
        Ref: string
        /// The name it requires.
        Unmet: string
        Why: Why
    }

type Resolution =
    { Resolved: string list
      Blocked: Blocked list }

module internal Graph =

    /// What a name can mean: the instance of that ref, and every other that
    /// provides a capability of that name.
    let candidates (name: obj) (nodes: Node list) : Candidate list =
        let ref =
            match name with
            | :? string as name -> Refs.tryref name
            | _ -> None

        [ for node in nodes do
              let provides =
                  if Some node.Ref = ref then
                      [ box (Json.map [ "name", name ]) ]
                  else
                      node.Provides |> List.filter (fun provided -> same name (prop provided "name"))

              for provided in provides do
                  { Candidate.Ref = node.Ref
                    Pos = node.Pos
                    Provides = provided } ]

    /// Which test none of the providers passes.
    let private mismatch (req: obj) (found: Candidate list) : Why =
        let range = lookup req "range"
        let want = prop req "match"

        let outside =
            [ for candidate in found do
                  if range.IsSome && not (Capability.inrange range.Value candidate.Provides) then
                      match textof candidate.Provides "version" with
                      | "" -> "(none)"
                      | version -> version ]

        let failing =
            seq {
                for candidate in found do
                    let attrs = prop candidate.Provides "attrs"

                    for key in List.sort (keysof want) do
                        if not (Capability.matchattr want attrs key) then
                            Why.Match(key, prop want key, prop attrs key)
            }

        match outside, Seq.tryHead failing with
        | [], Some why -> why
        | [], None -> Why.Absent
        | versions, _ -> Why.Version(range.Value, List.sort versions)

    /// The first requirement that keeps a node from resolving.
    let private unmet (nodes: Node list) (resolved: HashSet<string>) (node: Node) : Blocked option =
        node.Requires
        |> List.filter (fun req -> not (truthy (prop req "optional")))
        |> List.tryPick (fun req ->
            let found = candidates (prop req "name") nodes
            let fitting = Capability.resolvecapability req found |> List.map _.Ref

            if fitting |> List.exists resolved.Contains then
                None
            else
                Some
                    { Ref = node.Ref
                      Unmet = show (prop req "name")
                      Why =
                        if found.IsEmpty then Why.Absent
                        elif fitting.IsEmpty then mismatch req found
                        else Why.Blocked(List.sort fitting) })

    let resolvegraph (nodes: Node list) : Resolution =
        let resolved = HashSet<string>()
        let unmet = unmet (nodes |> List.sortBy _.Ref) resolved
        let mutable moved = true

        while moved do
            moved <- false

            for node in nodes do
                if not (resolved.Contains node.Ref) && (unmet node).IsNone then
                    resolved.Add node.Ref |> ignore
                    moved <- true

        { Resolved = List.sort (List.ofSeq resolved)
          Blocked = nodes |> List.choose unmet |> List.sortBy _.Ref }
