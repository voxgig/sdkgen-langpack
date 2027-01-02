namespace Voxgig.Plugin

open System.Collections.Generic

/// What happens to the instances that require one a caller takes down.
[<RequireQualifiedAccess>]
type Dependency =
    /// They go down with it, and come back with another provider.
    | Restart
    /// The caller is refused.
    | Hold

/// Where an instance stands in a point's order.
type Position =
    { Index: int
      Count: int
      Outermost: bool
      Innermost: bool }

/// One lifecycle callback, as it was called. `Seq` tells an instance from a
/// later one of the same ref.
type LifecycleEvent =
    { Ref: string
      Event: string
      Seq: int
      Status: Status }

/// What a host shows of itself. `Open` counts the resources it holds.
type Snapshot =
    { Status: Map<string, Status>
      Open: int
      Log: string list
      Result: obj }

/// What a declaration states beside the ref.
type internal Declaration =
    { Definition: string option
      Options: Dictionary<string, obj> option
      Order: obj
      Pos: int option
      Tag: string option
      HostOwned: bool }

    static member Empty =
        { Definition = None
          Options = None
          Order = null
          Pos = None
          Tag = None
          HostOwned = false }

/// A plugin. Start from `Definition.Named` and set what the plugin needs.
[<NoEquality; NoComparison>]
type Definition =
    {
        Name: string
        /// The options and their defaults, or null.
        Shape: obj
        Define: Instance -> unit
        Activate: Instance -> unit
        Deactivate: Instance -> unit
        Close: Instance -> unit
        /// Takes new options without a restart: the instance, its options and
        /// the previous ones. Without it, new options restart the instance.
        Reconfigure: (Instance -> Dictionary<string, obj> -> Dictionary<string, obj> -> unit) option
    }

    static member Named(name: string) : Definition =
        { Name = name
          Shape = null
          Define = ignore
          Activate = ignore
          Deactivate = ignore
          Close = ignore
          Reconfigure = None }

/// The definitions a host can load, by name.
and [<Sealed>] Catalog(definitions: Definition list) =
    let known = Dictionary<string, Definition>()

    let add (definition: Definition) : unit =
        if not (Refs.checkname definition.Name) then
            fail "plugin_definition_name" ("invalid definition name: " + definition.Name) []

        Config.checkshape definition.Shape
        known[definition.Name] <- definition

    do List.iter add definitions

    member _.Add(definition: Definition) : unit = add definition

    member _.Get(name: string) : Definition option =
        match known.TryGetValue name with
        | true, definition -> Some definition
        | _ -> None

    member _.Has(name: string) : bool = known.ContainsKey name

    member _.Names() : string list = List.sort (List.ofSeq known.Keys)

/// What a host is built from. Start from `HostOptions.Default`.
and [<NoEquality; NoComparison>] HostOptions =
    {
        /// Without one, the host makes its own.
        Catalog: Catalog option
        /// The names only the host itself may declare.
        Reserved: string list
        Keys: Keys
        /// Options by definition name, above those of the definition's shape.
        Defaults: Dictionary<string, obj>
        Profile: string option
        Points: Map<string, PointSpec>
        Dependency: Dependency
    }

    static member Default =
        { Catalog = None
          Reserved = []
          Keys = (NormalizeInput.Of null).Keys
          Defaults = Dictionary()
          Profile = None
          Points = Map.empty
          Dependency = Dependency.Restart }

/// One instance of a definition. A callback works with it, and a host
/// answers with it for a ref.
and [<Sealed>] Instance internal (host: Host, ref: string, definition: Definition, seq: int) =
    let parts = Refs.parseref ref
    let state = Dictionary<string, obj>()
    let mutable status = Status.Declared
    let mutable pos = 0
    let mutable options = Dictionary<string, obj>()
    let mutable inner: Host option = None

    member _.Ref = ref
    member _.Name = parts.Name
    member _.Tag = parts.Tag
    member _.Seq = seq
    member _.Host = host

    /// The plugin's own. It outlives a restart.
    member _.State = state

    member _.Status
        with get () = status
        and internal set value = status <- value

    member _.Pos
        with get () = pos
        and internal set value = pos <- value

    member _.Options
        with get () = options
        and internal set value = options <- value

    /// The names a pending instance waits for.
    member this.Unmet: string list = host.Unmet this

    /// The host this instance made with `Nest`.
    member _.Inner
        with get () = inner
        and internal set value = inner <- value

    member internal _.Definition = definition
    member val internal Order: obj = null with get, set
    member val internal Barred = false with get, set
    member val internal Bindings = List<Bound>()
    member val internal Exported = Dictionary<string, obj>()
    member val internal Provided = List<obj>()

    /// The provider taken for each requirement, for one activation.
    member val internal Selected = Dictionary<string, string>()

    /// What to release, the newest first.
    member val internal Scope = Stack<unit -> unit>()

    /// Only in `Define`. The binding takes effect while the instance is live.
    member this.Bind(point: string, fn: Handler) : unit = host.Bind(this, point, fn)

    member this.Export(key: string, value: obj) : unit = this.Exported[key] <- value

    /// A map of a `name` and, where stated, a `version`, a `priority` and
    /// `attrs`.
    member this.Provides(provided: Dictionary<string, obj>) : unit = this.Provided.Add provided

    /// Only in `Activate`. Counts one resource until the instance goes down or
    /// the caller calls the answer.
    member this.Acquire() : unit -> unit = host.Hold(this, "acquire", ignore)

    /// Only in `Activate`. Calls `fn` when the instance goes down, the newest
    /// first.
    member this.Release(fn: unit -> unit) : unit = host.Hold(this, "release", fn) |> ignore

    /// The provider this instance took for a name it requires.
    member this.Capability(name: string) : string option = host.Chosen(this, name)

    member this.Position(point: string) : Position = host.Place(this, point)

    /// Only in a callback. Makes a host that closes when this instance goes
    /// down.
    member this.Nest(options: HostOptions) : Host = host.Nest(this, options)

/// Loads plugins, connects them to extension points, and takes them down
/// again. It is not safe to use from two threads at once.
and [<Sealed>] Host(settings: HostOptions) as this =
    let catalog = settings.Catalog |> Option.defaultWith (fun () -> Catalog [])
    let instances = Dictionary<string, Instance>()
    let log = List<string>()
    let events = List<LifecycleEvent>()
    let mutable declared = 0
    let mutable held = 0
    let mutable transition = false
    let mutable phase = ""
    let mutable closing = false

    let all () : Instance list =
        instances.Values |> Seq.sortBy _.Ref |> List.ofSeq

    let live () : Instance list =
        all () |> List.filter (fun inst -> Status.Live = inst.Status)

    let guard () : unit =
        if transition then
            fail "plugin_reentrant" "transition attempted from inside a lifecycle callback" []

    let find (ref: string) : Instance option =
        match instances.TryGetValue(Refs.canonref ref) with
        | true, inst -> Some inst
        | _ -> None

    let need (ref: string) : Instance =
        match find ref with
        | Some inst -> inst
        | None -> fail "plugin_not_loaded" ("no such instance: " + Refs.canonref ref) [ "ref", Refs.canonref ref ]

    let usable (inst: Instance) : unit =
        if Status.Failed = inst.Status then
            fail "plugin_bad_state" ("instance has failed: " + inst.Ref) [ "ref", inst.Ref ]

    let run (inst: Instance) (at: string) (callback: Instance -> unit) : unit =
        log.Add(inst.Ref + ":" + at)

        events.Add
            { Ref = inst.Ref
              Event = at
              Seq = inst.Seq
              Status = inst.Status }

        transition <- true
        phase <- at

        try
            try
                callback inst
            with
            // An error that has a code keeps it.
            | :? PluginError as err when "" <> err.Code -> reraise ()
            | err ->
                raise (
                    PluginError(
                        "plugin_" + at + "_failed",
                        inst.Ref + " raised in " + at + ": " + err.Message,
                        Json.map [ "ref", inst.Ref; "cause", err.Message ],
                        err
                    )
                )
        finally
            transition <- false
            phase <- ""

    // --- requirements -------------------------------------------------

    let providersof (need: Requirement) : Candidate list =
        live ()
        |> List.map (fun inst ->
            { Node.Ref = inst.Ref
              Pos = inst.Pos
              Provides = List.ofSeq inst.Provided
              Requires = [] })
        |> Graph.candidates (prop need.Want "name")
        |> Capability.resolvecapability need.Want

    let unmetof (inst: Instance) : Requirement list =
        Depend.requirements inst.Options
        |> List.filter (fun need -> need.Gates && (providersof need).IsEmpty)

    /// The provider an instance keeps while it can, else the best one.
    let chosen (remember: bool) (inst: Instance) (need: Requirement) : string option =
        let found = providersof need |> List.map _.Ref

        match inst.Selected.TryGetValue need.Name with
        | true, ref when List.contains ref found -> Some ref
        | _ ->
            let best = List.tryHead found

            if remember && best.IsSome then
                inst.Selected[need.Name] <- best.Value

            best

    /// The live instances that took `provider` for a requirement of a kind.
    let takers (kind: Requirement -> bool) (provider: string) : Instance list =
        live ()
        |> List.filter (fun inst ->
            provider <> inst.Ref
            && Depend.requirements inst.Options
               |> List.exists (fun need -> kind need && Some provider = chosen false inst need))

    // --- up and down --------------------------------------------------

    let unwind (inst: Instance) : exn list =
        inst.Selected.Clear()

        [ while 0 < inst.Scope.Count do
              match Point.attempt (inst.Scope.Pop()) with
              | Some err -> err
              | None -> () ]

    /// Runs `Activate`. An error leaves the instance failed, and holding
    /// nothing.
    let start (inst: Instance) : unit =
        try
            run inst "activate" inst.Definition.Activate
        with _ ->
            unwind inst |> ignore
            inst.Status <- Status.Failed
            reraise ()

    /// Takes a live instance down. Any error leaves it failed.
    let stop (inst: Instance) : unit =
        try
            run inst "deactivate" inst.Definition.Deactivate
        with _ ->
            unwind inst |> ignore
            inst.Status <- Status.Failed
            reraise ()

        match unwind inst |> List.map _.Message with
        | [] -> inst.Status <- Status.Loaded
        | causes ->
            inst.Status <- Status.Failed

            fail
                "plugin_release_failed"
                ("release failed for " + inst.Ref + ": " + String.concat "; " causes)
                [ "ref", inst.Ref; "cause", strings causes ]

    /// Takes down an instance that lost its provider. It waits for another.
    let lose (inst: Instance) : unit =
        if (Point.attempt (fun () -> stop inst)).IsNone then
            inst.Status <- Status.Pending

    let rec cascade (seen: HashSet<string>) (provider: Instance) : unit =
        if seen.Add provider.Ref then
            for inst in takers _.Restarts provider.Ref do
                if Status.Live = inst.Status then
                    cascade seen inst
                    lose inst

    /// Takes a live instance down, and what depends on it first.
    let release (inst: Instance) : unit =
        if Dependency.Hold = settings.Dependency && not closing then
            match takers _.Gates inst.Ref |> List.map _.Ref with
            | [] -> ()
            | holders ->
                fail
                    "plugin_dependency_held"
                    ("instance is required by live consumers: " + inst.Ref)
                    [ "ref", inst.Ref; "holders", strings holders ]

        cascade (HashSet<string>()) inst
        stop inst

    /// Settles the rest of the host after an instance came up or went down.
    let reconcile () : unit =
        let mutable moved = true
        let mutable rounds = 0

        while moved && rounds < 1000 do
            moved <- false
            rounds <- rounds + 1

            // Losses first, so that a cascade settles in one pass.
            for inst in live () do
                if Status.Live = inst.Status && unmetof inst |> List.exists _.Restarts then
                    lose inst
                    moved <- true

            for inst in all () do
                if Status.Pending = inst.Status && (unmetof inst).IsEmpty then
                    if (Point.attempt (fun () -> start inst)).IsNone then
                        inst.Status <- Status.Live

                    moved <- true

    // --- the lifecycle ------------------------------------------------

    let autotag (name: string) : string =
        Seq.initInfinite (fun index -> Refs.formatref name (string (index + 1)))
        |> Seq.find (fun ref -> not (instances.ContainsKey ref))

    let stated definition options order pos tag : Declaration =
        { Definition = definition
          Options = options
          Order = Option.toObj order
          Pos = pos
          Tag = tag
          HostOwned = false }

    let declare (spec: Declaration) (ref: string) : Instance =
        let ref = if Some "?" = spec.Tag then autotag (Refs.parseref ref).Name else Refs.canonref ref

        if not spec.HostOwned then
            Refs.checkreserved settings.Reserved ref

        let name = spec.Definition |> Option.defaultValue (Refs.parseref ref).Name

        match catalog.Get name, find ref with
        | None, _ -> fail "plugin_unknown_definition" ("not in catalog: " + name) [ "name", name ]
        | Some definition, Some inst ->
            if inst.Definition.Name <> definition.Name then
                fail "plugin_ref_duplicate" ("instance already declared: " + ref) [ "ref", ref ]

            inst
        | Some definition, None ->
            let inst = Instance(this, ref, definition, declared)
            inst.Pos <- spec.Pos |> Option.defaultValue instances.Count
            inst.Order <- spec.Order
            spec.Options |> Option.iter (fun options -> inst.Options <- options)
            declared <- declared + 1
            instances[ref] <- inst
            inst

    let load (spec: Declaration) (ref: string) : Instance =
        guard ()
        let inst = declare spec ref

        if Status.Declared = inst.Status then
            spec.Options |> Option.iter (fun options -> inst.Options <- options)

            try
                run inst "define" inst.Definition.Define

                Depend.checkcycle
                    [ for inst in all () ->
                          inst.Ref,
                          [ for provided in inst.Provided -> textof provided "name" ],
                          Depend.requirements inst.Options ]

                inst.Status <- Status.Loaded
            with _ ->
                inst.Status <- Status.Failed
                reraise ()

        inst

    let activate (ref: string) : Instance =
        guard ()
        let inst = need ref

        if Status.Live <> inst.Status then
            usable inst

            if inst.Barred then
                fail "plugin_inactive" ("instance is barred by active: false: " + inst.Ref) [ "ref", inst.Ref ]

            if Status.Declared = inst.Status then
                load Declaration.Empty inst.Ref |> ignore

            if (unmetof inst).IsEmpty then
                start inst

                // Before it is live, or it could take itself as a provider.
                for need in Depend.requirements inst.Options do
                    chosen true inst need |> ignore

                inst.Status <- Status.Live
                reconcile ()
            else
                inst.Status <- Status.Pending

        inst

    let deactivate (ref: string) : Instance =
        guard ()
        let inst = need ref
        usable inst

        if Status.Live = inst.Status then
            release inst
            reconcile ()
        elif Status.Pending = inst.Status then
            inst.Status <- Status.Loaded

        inst

    let unload (ref: string) : unit =
        guard ()
        let inst = need ref

        if Status.Live = inst.Status then
            release inst

        if Status.Pending = inst.Status then
            inst.Status <- Status.Loaded

        try
            if Status.Declared <> inst.Status then
                run inst "close" inst.Definition.Close
        finally
            instances.Remove inst.Ref |> ignore

    let ready (ref: string) : Instance =
        guard ()

        let inst =
            match find ref with
            | Some inst -> inst
            | None -> declare Declaration.Empty ref

        if Status.Declared = inst.Status then
            load Declaration.Empty inst.Ref |> ignore

        activate inst.Ref

    // --- points -------------------------------------------------------

    /// The live instances, in a point's order.
    let order (point: string option) : string list =
        let pin =
            point
            |> Option.bind (fun point -> settings.Points.TryFind point)
            |> Option.map _.Pin
            |> Option.defaultValue Map.empty

        let bindings =
            [ for inst in instances.Values |> Seq.sortBy _.Seq do
                  if Status.Live = inst.Status then
                      { Binding.Ref = inst.Ref
                        Pos = inst.Pos
                        Order = inst.Order } ]

        Order.resolveorder bindings pin

    let place (ref: string) (point: string) : Position =
        let ranked = order (Some point)
        let index = ranked |> List.tryFindIndex ((=) ref) |> Option.defaultValue -1

        { Index = index
          Count = ranked.Length
          Outermost = 0 = index
          Innermost = index = ranked.Length - 1 }

    /// The live bindings on a point. The band is the instance's own.
    let bound (point: string) : Bound list =
        [ for ref in order (Some point) do
              let inst = instances[ref]

              for binding in inst.Bindings do
                  if point = binding.Point then
                      { binding with
                          Band = Order.bandof (prop inst.Order "band") } ]

    let pointof (point: string) : PointSpec =
        match settings.Points.TryFind point with
        | Some spec -> spec
        | None -> fail "plugin_point_unknown" ("no such point: " + point) [ "point", point ]

    let pointas (kind: Kind) (point: string) : PointSpec =
        let spec = pointof point

        if kind <> spec.Kind then
            fail
                "plugin_point_kind"
                ("point is not a " + string kind + ": " + point)
                [ "point", point; "kind", string spec.Kind ]

        spec

    // --- documents ----------------------------------------------------

    let shapeof (ref: string) : obj =
        match catalog.Get (Refs.parseref ref).Name with
        | Some definition -> definition.Shape
        | None -> null

    // In place: the map can be the caller's own, and a plugin can hold it.
    let refill (target: Dictionary<string, obj>) (source: obj) : unit =
        target.Clear()

        for key in keysof source do
            target[key] <- prop source key

    let apply (doc: obj) (profile: string option) : unit =
        guard ()
        let profile = profile |> Option.filter ((<>) "") |> Option.orElse settings.Profile

        let stated =
            Config.normalizeconfig
                { Doc = doc
                  Profile = profile
                  Keys = settings.Keys
                  Reserved = settings.Reserved }

        let entry (ref: string) : obj = prop (prop stated "instance") ref

        let wanted =
            [ for ref in keysof (prop stated "instance") ->
                  ref,
                  Config.resolveoptions
                      { ResolveInput.Of ref with
                          Shape = shapeof ref
                          HostDefaults = prop settings.Defaults (Refs.parseref ref).Name
                          Doc = doc
                          Profile = profile } ]

        let wantlive (ref: string) : bool =
            truthy (prop (entry ref) "active") && same "eager" (prop (entry ref) "start")

        // What no longer belongs goes first, in reverse load order.
        for inst in all () |> List.rev |> List.sortBy (fun inst -> -inst.Pos) do
            if Status.Declared <> inst.Status && not (wantlive inst.Ref) then
                unload inst.Ref

        wanted
        |> List.iteri (fun pos (ref, options) ->
            let inst = declare Declaration.Empty ref
            inst.Barred <- not (truthy (prop (entry ref) "active"))
            inst.Order <- prop (entry ref) "order"
            inst.Pos <- pos
            refill inst.Options options)

        for ref, _ in wanted do
            if wantlive ref then
                load Declaration.Empty ref |> ignore

        for ref, _ in wanted do
            if wantlive ref then
                activate ref |> ignore

    member internal _.Bind(inst: Instance, point: string, fn: Handler) : unit =
        if "define" <> phase then
            fail "plugin_bind_scope" ("bind called outside define: " + point) [ "ref", inst.Ref; "point", point ]

        pointof point |> ignore

        inst.Bindings.Add
            { Ref = inst.Ref
              Point = point
              Fn = fn
              Band = 0.0 }

    member internal _.Hold(inst: Instance, call: string, fn: unit -> unit) : unit -> unit =
        if "activate" <> phase then
            fail "plugin_release_scope" (call + " called outside activate") []

        let holding = ref true

        let release () =
            if holding.Value then
                holding.Value <- false
                held <- held - 1
                fn ()

        inst.Scope.Push release
        held <- held + 1
        release

    member internal _.Chosen(inst: Instance, name: string) : string option =
        Depend.requirements inst.Options
        |> List.tryFind (fun need -> name = need.Name)
        |> Option.bind (chosen true inst)

    member internal _.Unmet(inst: Instance) : string list =
        if Status.Pending = inst.Status then
            unmetof inst |> List.map _.Name
        else
            []

    member internal _.Place(inst: Instance, point: string) : Position = place inst.Ref point

    member internal _.Nest(inst: Instance, options: HostOptions) : Host =
        if not transition then
            fail "plugin_release_scope" "nest called outside a lifecycle callback" []

        let inner = Host options
        inst.Scope.Push inner.Close
        inst.Inner <- Some inner
        inner

    member _.Catalog = catalog
    member _.Define(definition: Definition) : unit = catalog.Add definition

    /// A ref of a name that no instance has: the lowest free number is the tag.
    member _.Autotag(name: string) : string = autotag name

    /// Adds an instance. Nothing of the plugin runs. A `tag` of "?" asks for a
    /// free one.
    member _.Declare
        (ref: string, ?definition: string, ?options: Dictionary<string, obj>, ?order: obj, ?pos: int, ?tag: string)
        : Instance =
        declare (stated definition options order pos tag) ref

    /// Declares an instance whose name is reserved.
    member _.HostDeclare
        (ref: string, ?definition: string, ?options: Dictionary<string, obj>, ?order: obj, ?pos: int, ?tag: string)
        : Instance =
        guard ()

        declare
            { stated definition options order pos tag with
                HostOwned = true }
            ref

    /// Declares the instance where it is new, and runs `Define`. A reserved
    /// name needs `hostowned`.
    member _.Load
        (
            ref: string,
            ?definition: string,
            ?options: Dictionary<string, obj>,
            ?order: obj,
            ?pos: int,
            ?tag: string,
            ?hostowned: bool
        ) : Instance =
        load
            { stated definition options order pos tag with
                HostOwned = Some true = hostowned }
            ref

    /// Runs `Activate`. Without a provider for what it requires, the instance
    /// waits in `pending`.
    member _.Activate(ref: string) : Instance = activate ref

    /// Runs `Deactivate`, and releases what the instance holds.
    member _.Deactivate(ref: string) : Instance = deactivate ref

    /// Takes the instance down, runs `Close`, and forgets it.
    member _.Unload(ref: string) : unit = unload ref

    /// Declares, loads and activates, as far as each is still to do.
    member _.Ready(ref: string) : Instance = ready ref

    /// Makes the host what a document says: its instances, their options and
    /// which of them are live.
    member _.Apply(doc: obj, ?profile: string) : unit = apply doc profile

    /// Changes options of an instance. The rest keep their values.
    member _.Options(ref: string, patch: Dictionary<string, obj>) : unit =
        guard ()
        let inst = need ref
        let previous = Dictionary<string, obj> inst.Options
        let patched = Dictionary<string, obj> inst.Options

        for key in keysof patch do
            patched[key] <- prop patch key

        refill
            inst.Options
            (Config.resolveoptions
                { ResolveInput.Of inst.Ref with
                    Shape = shapeof inst.Ref
                    Patch = patched })

        if Status.Live = inst.Status then
            match inst.Definition.Reconfigure with
            | Some reconfigure ->
                transition <- true

                try
                    reconfigure inst inst.Options previous
                finally
                    transition <- false
            | None ->
                deactivate inst.Ref |> ignore
                activate inst.Ref |> ignore

    /// Unloads every instance.
    member _.Close() : unit =
        closing <- true

        try
            for inst in List.rev (all ()) do
                unload inst.Ref
        finally
            closing <- false

    /// Calls every binding of a hook.
    member _.Emit(point: string, ?arg: obj) : obj =
        let spec = pointas Kind.Hook point
        Point.emit (bound point) spec.Mode (Option.toObj arg)

    /// Calls a chain through its bindings.
    member _.Call(point: string, [<System.ParamArray>] args: obj[]) : obj =
        let spec = pointas Kind.Chain point
        Point.compose (bound point) spec.Base args

    /// Calls the binding that a provider point answers with.
    member _.Provider(point: string, [<System.ParamArray>] args: obj[]) : obj =
        let spec = pointas Kind.Provider point

        match (Point.provider (bound point) spec).Winner with
        | Some winner -> Point.call winner args
        | None -> spec.Default

    /// The refs that the binding of a provider point shadows.
    member _.Shadowed(point: string) : string list =
        match settings.Points.TryFind point with
        | Some spec -> (Point.provider (bound point) spec).Shadowed
        | None -> []

    /// The live instances in a point's order, or in their own.
    member _.Order(?point: string) : string list = order point

    member _.PositionOf(ref: string, point: string) : Position = place (need ref).Ref point

    /// The status of each instance, by ref.
    member _.List() : Map<string, Status> =
        Map [ for inst in instances.Values -> inst.Ref, inst.Status ]

    member _.Instance(ref: string) : Instance option = find ref

    /// What an instance exports: `<ref or name>/<key>`, or null.
    member _.Exports(spec: string) : obj =
        Export.resolveexport
            spec
            [ for inst in all () do
                  if Status.Declared <> inst.Status && Status.Failed <> inst.Status then
                      for entry in inst.Exported do
                          { Exported.Ref = inst.Ref
                            Key = entry.Key
                            Value = entry.Value } ]

    /// The live instances that provide a capability, the best first.
    member _.Capability(name: string) : string list =
        [ for inst in live () do
              for provided in inst.Provided do
                  { Candidate.Ref = inst.Ref
                    Pos = inst.Pos
                    Provides = provided } ]
        |> Capability.resolvecapability (Json.map [ "name", name ])
        |> List.map _.Ref

    /// Every lifecycle callback so far.
    member _.Trace() : LifecycleEvent list = List.ofSeq events

    member this.Observable(?result: obj) : Snapshot =
        { Status = this.List()
          Open = held
          Log = List.ofSeq log
          Result = Option.toObj result }
