namespace Voxgig.Plugin

open System.Collections.Generic
open System.Runtime.CompilerServices

/// One requirement an instance's options state.
type internal Requirement =
    {
        Name: string
        /// As stated, for its `name`, `range` and `match`.
        Want: obj
        /// The instance waits in `pending` until something satisfies it.
        Gates: bool
        /// The instance restarts when the provider it took goes.
        Restarts: bool
    }

module internal Depend =

    let requirements (options: obj) : Requirement list =
        let optional = itemsof (prop options "optional")

        [ for item in itemsof (prop options "requires") do
              let want: obj =
                  match item with
                  | :? string -> Json.map [ "name", item ]
                  | _ -> item

              let marked = optional |> List.exists (same (prop want "name"))
              let policy = lookup want "policy" |> ValueOption.orElse (lookup options "policy")

              { Name = textof want "name"
                Want = want
                Gates = not (truthy (prop want "optional") || marked)
                Restarts = not (same "dynamic" (policy |> ValueOption.defaultValue null)) } ]

    /// An instance, the names it provides, and what it requires.
    type Node = string * string list * Requirement list

    /// A cycle of instances that restart each other, as the walk that finds
    /// it: the first ref is the last one too.
    let dependencycycle (nodes: Node list) : string list option =
        let refs = HashSet<string>()
        let byname = Dictionary<string, List<string>>()

        for ref, provides, _ in nodes do
            refs.Add ref |> ignore

            for name in provides do
                byname.TryAdd(name, List<string>()) |> ignore
                byname[name].Add ref

        let providers (need: Requirement) : string list =
            [ match byname.TryGetValue need.Name with
              | true, found -> yield! found
              | _ -> ()

              match Refs.tryref need.Name with
              | Some ref when refs.Contains ref -> ref
              | _ -> () ]

        let edges =
            nodes
            |> List.map (fun (ref, _, needs) ->
                ref,
                needs
                |> List.filter (fun need -> need.Gates || need.Restarts)
                |> List.collect providers
                |> List.filter ((<>) ref)
                |> List.sort)
            |> Map.ofList

        let finished = HashSet<string>()

        // `path` is the way here, the nearest first.
        let rec walk (path: string list) (ref: string) : string list option =
            RuntimeHelpers.EnsureSufficientExecutionStack()

            if finished.Contains ref then
                None
            elif List.contains ref path then
                Some(List.rev (ref :: List.takeWhile ((<>) ref) path @ [ ref ]))
            else
                let cycle = edges[ref] |> List.tryPick (walk (ref :: path))

                if cycle.IsNone then
                    finished.Add ref |> ignore

                cycle

        edges |> Map.keys |> Seq.tryPick (walk [])

    let checkcycle (nodes: Node list) : unit =
        match dependencycycle nodes with
        | Some cycle ->
            fail "plugin_dependency_cycle" ("requirements cycle: " + String.concat " -> " cycle) [ "cycle", strings cycle ]
        | None -> ()
