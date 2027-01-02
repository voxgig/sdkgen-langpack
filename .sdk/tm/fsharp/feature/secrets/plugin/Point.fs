namespace Voxgig.Plugin

[<RequireQualifiedAccess>]
type Kind =
    /// Every binding is called, in order.
    | Hook
    /// Each binding wraps the next, and the last wraps the host's base.
    | Chain
    /// One binding answers, and shadows the rest.
    | Provider

    override this.ToString() =
        match this with
        | Hook -> "hook"
        | Chain -> "chain"
        | Provider -> "provider"

/// How a hook calls its bindings.
[<RequireQualifiedAccess>]
type Mode =
    /// Stop at the first error.
    | Emit
    /// Call them all, and answer with the errors as an `exn list`.
    | Parallel
    | Serial
    /// Stop at the first answer that is not null.
    | Bail

/// The rest of a chain. On a hook or a provider it does nothing.
type Next = obj[] -> obj

/// What a plugin binds to a point.
type Handler = Next -> obj[] -> obj

/// An extension point, as its host declares it. Start from `Hook`, `Chain`
/// or `Provider`.
[<NoEquality; NoComparison>]
type PointSpec =
    {
        Kind: Kind
        Mode: Mode
        /// What a chain ends in.
        Base: Next
        /// A second binding on a provider is an error, not a shadow.
        Exclusive: bool
        /// What a provider without a binding answers.
        Default: obj
        Pin: Map<string, Place>
    }

    static member Hook =
        { Kind = Kind.Hook
          Mode = Mode.Emit
          Base = Array.tryHead >> Option.toObj
          Exclusive = false
          Default = null
          Pin = Map.empty }

    static member Chain = { PointSpec.Hook with Kind = Kind.Chain }

    static member Provider = { PointSpec.Hook with Kind = Kind.Provider }

/// One binding on a point.
[<NoEquality; NoComparison>]
type Bound =
    { Ref: string
      Point: string
      Fn: Handler
      Band: double }

/// The binding a provider point answers with, and the refs it shadows.
[<NoEquality; NoComparison>]
type Picked =
    { Winner: Bound option
      Shadowed: string list }

module internal Point =

    let private nothing: Next = fun _ -> null

    let attempt (action: unit -> unit) : exn option =
        try
            action ()
            None
        with err ->
            Some err

    /// Calls one binding of a hook or a provider.
    let call (bound: Bound) (args: obj[]) : obj = bound.Fn nothing args

    let emit (bindings: Bound list) (mode: Mode) (arg: obj) : obj =
        match mode with
        | Mode.Bail ->
            bindings
            |> Seq.map (fun bound -> call bound [| arg |])
            |> Seq.tryFind (isNull >> not)
            |> Option.toObj
        | Mode.Emit ->
            for bound in bindings do
                call bound [| arg |] |> ignore

            null
        | Mode.Parallel
        | Mode.Serial -> box (bindings |> List.choose (fun bound -> attempt (fun () -> call bound [| arg |] |> ignore)))

    let compose (bindings: Bound list) (start: Next) : Next =
        List.foldBack (fun bound next -> fun args -> bound.Fn next args) bindings start

    let provider (bindings: Bound list) (spec: PointSpec) : Picked =
        if spec.Exclusive && 1 < bindings.Length then
            let refs = bindings |> List.map _.Ref |> List.sort

            fail
                "plugin_point_exclusive"
                ("point is exclusive and has " + string refs.Length + " bindings: " + String.concat ", " refs)
                [ "refs", strings refs ]

        match bindings |> List.sortBy (fun bound -> -(Order.bandof bound.Band), bound.Ref) with
        | winner :: shadowed ->
            { Winner = Some winner
              Shadowed = shadowed |> List.map _.Ref }
        | [] -> { Winner = None; Shadowed = [] }
