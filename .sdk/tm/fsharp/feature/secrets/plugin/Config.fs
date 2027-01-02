namespace Voxgig.Plugin

open System
open System.Collections.Generic
open System.Runtime.CompilerServices

/// The keys a document states its instances and its defaults under.
type Keys = { Instance: string; Default: string }

/// What `normalizeconfig` reads.
type NormalizeInput =
    { Doc: obj
      Profile: string option
      Keys: Keys
      Reserved: string list }

    static member Of(doc: obj) =
        { Doc = doc
          Profile = None
          Keys =
            { Instance = "instance"
              Default = "default" }
          Reserved = [] }

/// What `resolveoptions` merges: the layers of one instance's options, the
/// lowest first. A layer is a map, or null.
type ResolveInput =
    { Ref: string
      /// The definition's options and their defaults.
      Shape: obj
      HostDefaults: obj
      Doc: obj
      Profile: string option
      Env: obj
      HostOptions: obj
      LoadOptions: obj
      Patch: obj }

    static member Of(ref: string) =
        { Ref = ref
          Shape = null
          HostDefaults = null
          Doc = null
          Profile = None
          Env = null
          HostOptions = null
          LoadOptions = null
          Patch = null }

module internal Config =

    /// What a document states under its profile of that name, or null.
    let private overlayof (doc: obj) (profile: string option) : obj =
        match profile with
        | None
        | Some "" -> null
        | Some name -> prop (prop doc "profile") name

    /// A document's instances by canonical ref, and the order it gives them.
    let private entries (source: obj) : Dictionary<string, obj> * string list =
        let found = Dictionary<string, obj>()

        match source with
        | JList list ->
            let order =
                [ for item in list do
                      let ref = Refs.refof item
                      found[ref] <- item
                      ref ]

            found, order
        | _ ->
            for key in keysof source do
                found[Refs.canonref key] <- prop source key

            found, List.sort (List.ofSeq found.Keys)

    let normalizeconfig (input: NormalizeInput) : Dictionary<string, obj> =
        let overlay = overlayof input.Doc input.Profile
        let defaults = prop input.Doc input.Keys.Default
        let overdefaults = prop overlay input.Keys.Default
        let stated, order = entries (prop input.Doc input.Keys.Instance)
        let overstated, overorder = entries (prop overlay input.Keys.Instance)

        for ref in Seq.concat [ List.ofSeq stated.Keys; List.ofSeq overstated.Keys; keysof defaults; keysof overdefaults ] do
            Refs.checkreserved input.Reserved ref

        // What an overlay lists comes first. It is no filter: the rest keep
        // the order the document gives them.
        let order = List.distinct (overorder @ order)
        let instances = Dictionary<string, obj>()

        order
        |> List.iteri (fun pos ref ->
            let name = (Refs.parseref ref).Name
            let under, over = prop stated ref, prop overstated ref

            let pick (key: string) : obj voption =
                lookup over key |> ValueOption.orElse (lookup under key)

            let layers =
                [ for source in [ prop defaults name; under; prop overdefaults name; over ] do
                      match lookup source "options" with
                      | ValueSome options -> options
                      | ValueNone -> () ]

            let entry =
                Json.map
                    [ "pos", pos
                      "active", pick "active" |> ValueOption.defaultValue true
                      "start", pick "start" |> ValueOption.defaultValue "eager"
                      "optionlayers", Json.list layers ]

            match pick "order" with
            | ValueSome block -> entry["order"] <- block
            | ValueNone -> ()

            instances[ref] <- entry)

        let merged = Dictionary<string, obj>()

        for source in [ defaults; overdefaults ] do
            for name in keysof source do
                merged[name] <- prop source name

        Json.map [ "instance", instances; "order", strings order; "default", merged ]

    /// Refuses a shape whose `$MERGE` says nothing a merge can do.
    let checkshape (shape: obj) : unit =
        let check (key: string) (directive: obj) : unit =
            let invalid (what: string) (value: string) =
                fail
                    "plugin_shape_invalid"
                    ("invalid $MERGE " + what + " at " + key + ": " + value)
                    [ "key", key; "directive", directive ]

            match directive, lookup directive "deep" with
            | :? string as word, _ when "replace" = word || "append" = word -> ()
            | _, ValueSome(JNum depth) when Double.IsInteger depth && 1.0 <= depth -> ()
            | _, ValueSome depth -> invalid "deep" (Json.text depth)
            | _, ValueNone -> invalid "directive" (show directive)

        match shape with
        | JMap shape ->
            for entry in shape do
                lookup entry.Value "$MERGE" |> ValueOption.iter (check entry.Key)
        | _ -> ()

    let private defaultsof (shape: obj) : Dictionary<string, obj> =
        let out = Dictionary<string, obj>()

        for key in keysof shape do
            let value = prop shape key

            if (lookup value "$MERGE").IsNone then
                out[key] <- value

        out

    /// The options a document states for a ref or a name, or null.
    let private optionsof (source: obj) (ref: string) : obj =
        let entry =
            match source with
            | JList list -> list |> Seq.tryFind (fun item -> ref = Refs.refof item)
            | _ ->
                keysof source
                |> List.tryFind (fun key -> ref = Refs.canonref key)
                |> Option.map (prop source)

        match entry with
        | Some entry -> prop entry "options"
        | None -> null

    let rec private deepto (depth: double) (under: obj) (over: obj) : obj =
        RuntimeHelpers.EnsureSufficientExecutionStack()

        match under, over with
        | JMap under, JMap over when 0.0 < depth ->
            let out = Dictionary<string, obj> under

            for entry in over do
                out[entry.Key] <- deepto (depth - 1.0) (prop under entry.Key) entry.Value

            out
        | _ -> clone over

    let private append (under: obj) (over: obj) : obj =
        let out =
            match under with
            | JList list -> List<obj> list
            | _ -> List<obj>()

        match over with
        | JList list -> out.AddRange list
        | item -> out.Add item

        out

    /// Maps merge, key by key. Anything else over a value replaces it, a list
    /// included, except where the shape's `$MERGE` says otherwise.
    let rec private mergeone (shape: obj) (under: obj) (over: obj) : obj =
        RuntimeHelpers.EnsureSufficientExecutionStack()

        match under, over with
        | JMap under, JMap over ->
            let out = Dictionary<string, obj> under

            for entry in over do
                let below = prop under entry.Key
                let directive = prop (prop shape entry.Key) "$MERGE"

                out[entry.Key] <-
                    match directive, lookup directive "deep" with
                    | :? string as word, _ when "append" = word -> append below entry.Value
                    | :? string, _ -> clone entry.Value
                    | _, ValueSome(JNum depth) -> deepto depth below entry.Value
                    | _ ->
                        match below, entry.Value with
                        | JMap _, JMap _ -> mergeone null below entry.Value
                        | _ -> clone entry.Value

            out
        | _ -> clone over

    let resolveoptions (input: ResolveInput) : obj =
        checkshape input.Shape
        let ref = Refs.canonref input.Ref
        let name = (Refs.parseref ref).Name
        let overlay = overlayof input.Doc input.Profile

        [ box (defaultsof input.Shape)
          input.HostDefaults
          optionsof (prop input.Doc "default") name
          optionsof (prop input.Doc "instance") ref
          optionsof (prop overlay "default") name
          optionsof (prop overlay "instance") ref
          input.Env
          input.HostOptions
          input.LoadOptions
          input.Patch ]
        |> List.filter (isNull >> not)
        |> List.fold (mergeone input.Shape) (Dictionary<string, obj>())
