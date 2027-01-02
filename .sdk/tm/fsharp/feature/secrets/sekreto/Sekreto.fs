namespace Voxgig.Sekreto

open System
open System.Collections.Generic
open Voxgig.Plugin
// Again: compiled into one assembly with voxgig/plugin, this would else see that
// library's internal helpers in place of its own.
open Voxgig.Sekreto

/// Hides secrets in a text.
module Redact =

    /// Each value of four characters or more, replaced. The longest goes
    /// first, or a shorter one that begins it would leave its end to read.
    let redact (text: string) (values: string seq) : string =
        (if isNull values then Seq.empty else values)
        |> Seq.filter (fun value -> not (isNull value) && 4 <= value.Length)
        |> Seq.sortBy (fun value -> -value.Length)
        |> Seq.fold (fun (out: string) value -> out.Replace(value, "[redacted]")) (if isNull text then "" else text)

/// A provider in a chain: one that is there already, or what a plugin builds
/// it from.
[<NoEquality; NoComparison; StructuredFormatDisplay("{Display}")>]
type ProviderEntry =
    | Live of Provider
    | Spec of ProviderSpec

    /// The kind alone: a spec holds credentials.
    member internal this.Display =
        match this with
        | Live provider -> "Live " + provider.Describe()
        | Spec spec -> "Spec " + textof spec "kind"

    override this.ToString() = this.Display

/// What a `Sekreto` is built from. Start from `SekretoOptions.Default`.
[<NoEquality; NoComparison>]
type SekretoOptions =
    {
        /// The chain, in the order it is asked.
        Providers: ProviderEntry list
        /// The kinds a spec may name beyond the built-in ones.
        Plugins: Definition list
        Cache: bool
        /// Handed to each provider that is built from a spec.
        Refuse: Refuse option
    }

    static member Default =
        { Providers = []
          Plugins = []
          Cache = true
          Refuse = None }

[<NoEquality; NoComparison>]
type internal Store = { Name: string; Provider: Provider }

/// Secrets, from the first provider of a chain that has them.
///
/// It has no properties, because a serialiser writes those, and the host and
/// the catalog lead to the specs.
[<Sealed>]
type Sekreto(options: SekretoOptions) =
    let catalog = Catalog(Providers.BUILTINS @ options.Plugins)

    let host =
        Host
            { HostOptions.Default with
                Catalog = Some catalog }

    let unknownkind (kind: string) : 'never =
        let hint =
            if List.contains kind Providers.KINDS.Plugin then
                " - " + kind + " is a sekreto plugin, not built in: pass it in the plugins option"
            else
                ""

        fail ("unknown provider kind: " + kind + " (available: " + String.Join(", ", catalog.Names()) + ")" + hint)

    let declare (spec: ProviderSpec) : Store =
        let kind =
            match prop spec "kind" with
            | :? string as kind when catalog.Has kind -> kind
            | _ -> unknownkind (shown spec "kind")

        let store =
            match prop spec "name" with
            | name when not (truthy name) -> kind
            | :? string as name when Plugin.checktag name -> name
            | name -> fail ("invalid store name: " + stringof name)

        let named = if store = kind then kind else Plugin.formatref kind store
        let ref = if (host.Instance named).IsSome then host.Autotag kind else named
        let stated = Dictionary<string, obj> spec
        options.Refuse |> Option.iter (fun refuse -> stated["refuse"] <- refuse)

        try
            host.Load(ref, options = stated) |> ignore
            host.Activate ref |> ignore
        with :? PluginError as err when Providers.ERROR_CODE = err.Code ->
            match prop err.Details "cause" with
            | :? string as cause -> raise (SekretoError cause)
            | _ -> reraise ()

        { Name = store
          Provider = host.Exports(ref + "/" + Providers.PROVIDER_EXPORT) :?> Provider }

    let mutable stores =
        options.Providers
        |> List.map (function
            | Live provider ->
                { Name = (provider.Describe().Split ':')[0]
                  Provider = provider }
            | Spec spec -> declare spec)

    let gate = obj ()
    let cache = Dictionary<struct (string * string), string>()

    // Every value found, for `Redact`. It is not the cache, which may be off.
    let seen = List<string>()

    let cached (key: struct (string * string)) : string option =
        lock gate (fun () ->
            match cache.TryGetValue key with
            | true, value -> Some value
            | _ -> None)

    let keep (key: struct (string * string)) (value: string) : unit =
        lock gate (fun () ->
            if options.Cache then
                cache[key] <- value

            if not (seen.Contains value) then
                seen.Add value)

    /// The first answer of these stores. What was read from a named one is
    /// cached apart from what the chain gave.
    let resolve (named: string) (name: string) (among: Store list) : string option =
        let key = struct (named, Names.checkname name)

        match cached key with
        | Some value -> Some value
        | None ->
            let ask store = store.Provider.Lookup name |> Option.filter (isNull >> not)
            let found = List.tryPick ask among
            Option.iter (keep key) found
            found

    new() = Sekreto SekretoOptions.Default

    /// The plugin host that each provider built from a spec is an instance of.
    member _.Host() : Host = host

    /// The kinds that a spec of this chain may name.
    member _.Catalog() : Catalog = catalog

    /// The secret, or none where no provider has it.
    member _.TryGet(name: string) : string option = resolve "" name stores

    /// The secret. Raises where no provider has it.
    member this.Get(name: string) : string =
        match this.TryGet name with
        | Some value -> value
        | None -> fail ("unknown secret: " + name)

    /// The secret from one store alone, or none where that store has it not.
    member _.TryFrom(store: string, name: string) : string option =
        match stores |> List.filter (fun one -> one.Name = store) with
        | [] -> fail ("unknown store: " + store)
        | among -> resolve store name among

    /// The secret from one store alone. Raises where that store has it not.
    member this.GetFrom(store: string, name: string) : string =
        match this.TryFrom(store, name) with
        | Some value -> value
        | None -> fail ("unknown secret: " + store + ":" + name)

    member this.Has(name: string) : bool = (this.TryGet name).IsSome

    member this.HasIn(store: string, name: string) : bool = this.TryFrom(store, name).IsSome

    /// The secrets by name. Raises at the first that no provider has.
    member this.All(names: string seq) : Map<string, string> =
        Map [ for name in names -> name, this.Get name ]

    /// What each provider of the chain says of itself.
    member _.Sources() : string list =
        stores |> List.map (fun store -> store.Provider.Describe())

    /// The names that `GetFrom` takes.
    member _.Stores() : string list =
        stores |> List.map _.Name |> List.distinct

    /// The text, with each secret found so far hidden.
    member _.Redact(text: string) : string =
        lock gate (fun () -> Redact.redact text seen)

    /// Forgets what was read, so that it is read again.
    member _.Refresh() : unit = lock gate cache.Clear

    /// Takes the chain down. `Redact` still knows what was found.
    member this.Close() : unit =
        host.Close()
        stores <- []
        this.Refresh()

    override this.ToString() =
        "Sekreto { stores: [ " + String.Join(", ", this.Stores()) + " ] }"
