namespace Voxgig.Plugin

open System
open System.Collections.Generic

/// One thing to place: its ref, its position, and its order block, a map of
/// `before`, `after` and `band`.
type Binding = { Ref: string; Pos: int; Order: obj }

/// Where a host pins a name in a point's order.
[<RequireQualifiedAccess>]
type Place =
    | Outermost
    | Innermost
    | First
    | Last

module internal Order =

    // NaN is no band: it has no place in a sort.
    let bandof (value: obj) : double =
        match value with
        | JNum number when not (Double.IsNaN number) -> number
        | _ -> 0.0

    /// The bindings a `before` or an `after` names, by ref or by name.
    let private targets (spec: obj) (bindings: Binding list) : string list =
        let named (one: obj) (binding: Binding) =
            same one binding.Ref || same one (Refs.parseref binding.Ref).Name

        match spec with
        | null -> []
        | JList specs ->
            [ for one in specs do
                  for binding in bindings do
                      if named one binding then
                          binding.Ref ]
            |> List.distinct
        | one -> bindings |> List.filter (named one) |> List.map _.Ref

    let private pinned (pin: Map<string, Place>) (order: string list) : string list =
        let move (order: string list) (name: string) (place: Place) =
            match order |> List.tryFindIndex (fun ref -> name = (Refs.parseref ref).Name) with
            | None -> order
            | Some index ->
                let rest = List.removeAt index order

                match place with
                | Place.First
                | Place.Outermost -> order[index] :: rest
                | Place.Last
                | Place.Innermost -> rest @ [ order[index] ]

        Map.fold move order pin

    let resolveorder (bindings: Binding list) (pin: Map<string, Place>) : string list =
        let byref = Dictionary<string, Binding>()
        let edges = Dictionary<string, List<string>>()
        let waits = Dictionary<string, int>()

        for binding in bindings do
            byref[binding.Ref] <- binding
            edges[binding.Ref] <- List<string>()
            waits[binding.Ref] <- 0

        let edge (before: string) (after: string) =
            edges[before].Add after
            waits[after] <- waits[after] + 1

        for binding in bindings do
            for before in targets (prop binding.Order "after") bindings do
                edge before binding.Ref

            for after in targets (prop binding.Order "before") bindings do
                edge binding.Ref after

        let placed = List<string>()
        let ready = PriorityQueue<Binding, struct (double * int * int)>()

        // By band, then by position, then the first that became ready.
        let free (binding: Binding) =
            ready.Enqueue(binding, struct (bandof (prop binding.Order "band"), binding.Pos, placed.Count + ready.Count))

        for binding in bindings do
            if 0 = waits[binding.Ref] then
                free binding

        while 0 < ready.Count do
            let next = ready.Dequeue().Ref
            placed.Add next

            for after in edges[next] do
                waits[after] <- waits[after] - 1

                if 0 = waits[after] then
                    free byref[after]

        if placed.Count <> bindings.Length then
            let stuck = bindings |> List.map _.Ref |> List.filter (placed.Contains >> not)

            fail
                "plugin_order_cycle"
                ("before/after constraints cycle: " + String.Join(" -> ", stuck))
                [ "cycle", strings stuck ]

        let order = pinned pin (List.ofSeq placed)

        if not pin.IsEmpty then
            let at = order |> List.mapi (fun index ref -> ref, index) |> dict

            for binding in bindings do
                for after in edges[binding.Ref] do
                    if at[binding.Ref] > at[after] then
                        fail
                            "plugin_order_pinned"
                            ("a pin would move a binding an ordering constrains: "
                             + binding.Ref
                             + " must precede "
                             + after)
                            [ "before", binding.Ref; "after", after ]

        order
