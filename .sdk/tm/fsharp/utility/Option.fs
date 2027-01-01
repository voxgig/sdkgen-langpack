// ProjectName SDK utility: option - a client's options, read through the table
// that makeOptions builds.

[<RequireQualifiedAccess>]
module ProjectNameSdk.Util.SdkOption

open System
open System.Collections
open System.Collections.Generic
open Voxgig.Struct
open ProjectNameSdk

let private prop (key: string) (map: obj) : obj =
    match map with
    | :? Props as map -> held key map
    | :? IDictionary as map when map.Contains key -> map[key]
    | _ -> null

/// A value at a dotted path through nested maps, and null where any step is not
/// a map.
let walk (path: string) (map: obj) : obj =
    (map, path.Split '.')
    ||> Array.fold (fun node key -> if node :? IDictionary then prop key node else null)

/// Whether a path is set, to null as well, which a read does not tell from absent.
let internal has (path: string) (map: obj) : bool =
    let dot = path.LastIndexOf '.'
    let parent = if dot < 0 then map else walk (path.Substring(0, dot)) map

    match parent with
    | :? IDictionary as map -> map.Contains(path.Substring(dot + 1))
    | _ -> false

/// An option by its id. One that this SDK has no option for is null.
let entry (id: string) : OptionEntry =
    match SdkSchema.option.TryGetValue id with
    | true, entry -> entry
    | _ -> null

/// Each option in the order of the slots. What makeOptions derives is in the
/// slots after.
let entries: OptionEntry list =
    SdkSchema.option.Values |> Seq.sortBy _.Slot |> List.ofSeq

/// The value at an option's path, else the default that makeOptions fills there.
let private given (entry: OptionEntry) (options: obj) : obj =
    if isNull entry then
        null
    else
        match walk entry.Path options with
        | null when entry.Active -> copied entry.Default
        | value -> value

/// The names an allow option lists, matched in any case.
let allowSet (list: obj) : HashSet<string> =
    let names = HashSet<string> StringComparer.OrdinalIgnoreCase

    match list with
    | :? IList as list ->
        for name in list do
            match name with
            | :? string as name when "" <> name.Trim() -> names.Add(name.Trim()) |> ignore
            | _ -> ()
    | _ -> ()

    names

let private derived (at: int) (derive: (obj -> obj) option) : OptionSlot =
    OptionSlot(Slot = entries.Length + at, Derive = derive)

let featureOrder = derived 0 None
let testMode = derived 1 None
let set = derived 2 None
let allowMethod = derived 3 (Some(given (entry "allow.method") >> allowSet >> box))
let allowOp = derived 4 (Some(given (entry "allow.op") >> allowSet >> box))

/// A base that the caller gave wins over a point's servers; its variables fill theirs.
let server =
    derived 5 (Some(fun options ->
        mapOf [ "base", true; "variable", given (entry "server.variable") options ] :> obj))

/// The slot of a scheme's kind that carries its credential. Basic's password is
/// its `pass` slot, and a signing key's secret its `secret` slot.
let private credentialSlot (kind: string) : string =
    match kind with
    | "apikey" -> "key"
    | "bearer"
    | "client"
    | "refresh" -> "token"
    | "basic" -> "user"
    | "hmac" -> "id"
    | _ -> null

/// Each feature's options by the key that its source reads.
let private byFeature: Map<string, (string * OptionEntry) list> =
    entries
    |> List.filter (fun entry -> not (isNull entry.Feature || isNull entry.Key))
    |> List.groupBy _.Feature
    |> List.map (fun (name, own) -> name, own |> List.map (fun entry -> entry.Key, entry))
    |> Map.ofList

let private ofFeature (name: string) : (string * OptionEntry) list =
    byFeature |> Map.tryFind name |> Option.defaultValue []

let private featureEntry (name: string) (key: string) : OptionEntry =
    ofFeature name
    |> List.tryFindBack (fst >> (=) key)
    |> Option.map snd
    |> Option.toObj

/// The path a caller sets an option at, by its id.
let path (id: string) : string =
    match entry id with
    | null -> id
    | entry -> entry.Path

/// A context made by hand has no table: its options map is read as makeOptions
/// would read it, else its client's table, else its client's options.
let private untabled (ctx: Context) (slot: OptionSlot) : obj =
    let client = if isNull ctx then null else ctx.Client
    let root = if isNull client then null else client.GetRootCtx()
    let own = if isNull ctx then null else ctx.Options

    if isNull own && not (isNull root) && not (isNull root.Optable) then
        root.Optable[slot.Slot]
    else
        let options: obj =
            if not (isNull own) then own
            elif isNull client then null
            else client.Options()

        match slot.Derive, slot with
        | Some derive, _ -> derive options
        | None, (:? OptionEntry as entry) when entry.Active -> given entry options
        | None, (:? OptionEntry as entry) -> copied entry.Default
        | _ -> null

/// The value of a slot, from the table that the client's context carries.
let read (ctx: Context) (slot: OptionSlot) : obj =
    if isNull slot then null
    elif isNull ctx || isNull ctx.Optable then untabled ctx slot
    else ctx.Optable[slot.Slot]

/// An option's value, by its id.
let option (ctx: Context) (id: string) : obj = read ctx (entry id)

/// An option's text, and "" where it is none.
let internal text (ctx: Context) (id: string) : string = textOr "" (option ctx id)

let configOption (ctx: Context) (id: string) : obj =
    match entry id with
    | null -> null
    | entry when isNull ctx -> walk entry.Path null
    | entry -> walk entry.Path (held "options" ctx.Config)

/// The active options by the path a caller sets them at.
let private byPath: Map<string, OptionEntry> =
    entries
    |> List.filter _.Active
    |> List.map (fun entry -> entry.Path, entry)
    |> Map.ofList

/// The option that a caller sets at a path, as the config's `needs` names it.
let optionAt (ctx: Context) (path: string) : obj =
    byPath |> Map.tryFind path |> Option.toObj |> read ctx

/// A feature's option by the key that its source reads. The feature need not be
/// in this SDK: one given by `extend` has its place in the feature map alone.
let featureOption (ctx: Context) (name: string) (key: string) : obj =
    match featureEntry name key with
    | null -> option ctx "feature" |> prop name |> prop key
    | entry -> read ctx entry

let featurePath (name: string) (key: string) : string =
    match featureEntry name key with
    | null -> path "feature" + "." + name + "." + key
    | entry -> entry.Path

/// The one answer that the constructor's credential check and the mark a call
/// carries both take.
let secretsActive (ctx: Context) : bool =
    isTrue (featureOption ctx "secrets" "active")
    || isTrue (featureOption ctx "station" "active")

let private plainMap (map: IDictionary) : Props =
    mapOf [ for entry in Seq.cast<DictionaryEntry> map -> textOf entry.Key, entry.Value ]

/// A copy of a map without the value at a path, and without a map that held it
/// alone.
let rec internal without (keys: string list) (map: Props) : Props =
    match keys with
    | key :: rest when map.ContainsKey key ->
        let copy = Props map

        match rest, map[key] with
        | [], _ ->
            copy.Remove key |> ignore
            copy
        | _, (:? IDictionary as inner) ->
            let left = without rest (plainMap inner)

            if 0 = left.Count then
                copy.Remove key |> ignore
            else
                copy[key] <- left

            copy
        | _ -> map
    | _ -> map

/// A copy of a map with a value at a path, which makes the maps on the way.
let rec private within (keys: string list) (value: obj) (map: obj) : obj =
    match keys with
    | [] -> value
    | key :: rest ->
        let copy =
            match map with
            | :? IDictionary as map -> plainMap map
            | _ -> Props()

        copy[key] <- within rest value (held key copy)
        copy

/// A feature's options by the keys that its source reads, a dotted key as a
/// map's member, wherever the records place them.
let featureOptions (ctx: Context) (name: string) : Props =
    let own = ofFeature name
    let prefix = path "feature" + "." + name + "."

    let given =
        match option ctx "feature" |> prop name with
        | :? IDictionary as map -> plainMap map
        | _ -> Props()

    // Every path that a key replaces goes before any key is placed: a key may
    // be another one's path.
    let cleared =
        (given, own)
        ||> List.fold (fun map (key, entry) ->
            if entry.Path.StartsWith(prefix, StringComparison.Ordinal) && entry.Path <> prefix + key then
                without (entry.Path.Substring(prefix.Length).Split '.' |> List.ofArray) map
            else
                map)

    (cleared, own)
    ||> List.fold (fun map (key, entry) ->
        match read ctx entry with
        | null -> map
        | value -> within (key.Split '.' |> List.ofArray) value map :?> Props)

/// What makeOptions derives beside the options themselves.
[<NoEquality; NoComparison>]
type internal Derived =
    { FeatureOrder: string list
      TestMode: bool
      Set: Props
      AllowMethod: HashSet<string>
      AllowOp: HashSet<string>
      Server: Props }

/// Each option read once at its path, or its default where it is off, then the
/// derived values.
let internal makeTable (options: Props) (from: Derived) : obj[] =
    let table = Array.zeroCreate<obj> (entries.Length + 6)

    for entry in entries do
        table[entry.Slot] <- if entry.Active then walk entry.Path options else copied entry.Default

    table[featureOrder.Slot] <- from.FeatureOrder
    table[testMode.Slot] <- from.TestMode
    table[set.Slot] <- from.Set
    table[allowMethod.Slot] <- from.AllowMethod
    table[allowOp.Slot] <- from.AllowOp
    table[server.Slot] <- from.Server
    table

/// A value's kind, as the table names a former form.
let kindOf (value: obj) : string =
    match value with
    | null -> "null"
    | :? string -> "string"
    | :? bool -> "boolean"
    | :? IDictionary -> "map"
    | :? IList -> "list"
    | _ when StructUtils.typify value &&& StructUtils.T_number <> 0 -> "number"
    | _ -> "other"

let private beneath (at: string) : Set<string> =
    entries
    |> List.filter (fun entry -> entry.Active && entry.Path.StartsWith(at + ".", StringComparison.Ordinal))
    |> List.map (fun entry -> entry.Path.Substring(at.Length + 1).Split('.')[0])
    |> Set.ofList

/// Whether a value is of the kind that an option's former form took. A map,
/// where the options now sit beneath the same path, is the former form only
/// with a key of its own.
let private isFormer (at: string) (from: string) (value: obj) : bool =
    from = kindOf value
    && match value with
       | :? IDictionary as map ->
           let keys = beneath at

           keys.IsEmpty
           || map.Keys |> Seq.cast<obj> |> Seq.exists (fun key -> not (keys.Contains(textOf key)))
       | _ -> true

/// Where an option that was set at a former path is set now: each one that names it.
let private movedTo (at: string) : string =
    entries
    |> List.filter (fun entry -> entry.Active && List.contains at entry.Was)
    |> List.map _.Path
    |> List.sortWith (fun one other -> String.CompareOrdinal(one, other))
    |> String.concat " or "

/// A refusal before validation: its code, the path, and the words that follow it.
type internal Refused =
    { Code: string
      At: string
      Text: string }

/// The refusal for the deepest path that a caller set in a former form or at a
/// former path, or at all where it is retired or unused, and the first by id of
/// paths as deep. A path that an active option lists as its former one stays moved.
let internal refusedOption (options: Props) : Refused option =
    let found =
        entries
        |> List.collect (fun entry ->
            let paths = entry.Path :: entry.Was

            [ match entry.Earlier with
              | null -> ()
              | earlier when has earlier.At options && isFormer earlier.At earlier.From (walk earlier.At options) ->
                  { Code = earlier.Code
                    At = earlier.At
                    Text = earlier.Text }
              | _ -> ()

              if entry.Active then
                  for at in entry.Was do
                      { Code = "option_moved"
                        At = at
                        Text = "has moved: set " + movedTo at + " instead" }

              if not (isNull entry.Retired) then
                  { Code = "option_retired"
                    At = entry.Path
                    Text = "is retired: " + entry.Retired }

              if not (isNull entry.Unused) then
                  for at in paths do
                      if not (entries |> List.exists (fun other -> other.Active && List.contains at other.Was)) then
                          { Code = "option_unused"
                            At = at
                            Text = "is not used: " + entry.Unused } ])
        |> List.filter (fun refused -> has refused.At options)

    if found.IsEmpty then
        None
    else
        Some(found |> List.maxBy (fun refused -> refused.At.Split('.').Length))

/// The client's set of schemes, whether or not auth is on.
let declaredSet (ctx: Context) : Props =
    match read ctx set with
    | :? Props as set -> set
    | _ when isNull ctx -> null
    | _ -> held "sets" ctx.Config |> mapsIn |> List.tryHead |> Option.toObj

/// The client's set of schemes, and none where auth is off.
let authSet (ctx: Context) : Props =
    if isFalse (option ctx "auth.active") then null else declaredSet ctx

let setSchemes (set: Props) : Props list =
    mapsIn (held "scheme" set)

/// A credential's value: what the secrets feature resolved, else the option's.
let heldOption (ctx: Context) (id: string) : obj =
    if isNull id then
        null
    else
        let resolved =
            Option.ofObj ctx
            |> Option.bind (fun ctx -> Option.ofObj ctx.Client)
            |> Option.bind _.Secrets
            |> Option.bind (fun secrets -> secrets id)

        match resolved with
        | Some value when not (String.IsNullOrEmpty value) -> value
        | _ -> option ctx id

/// The id of the option that a slot of a scheme reads.
let slotId (slot: string) (scheme: Props) : string =
    if isNull slot then null else textOr null (prop slot (held "slot" scheme))

/// The id of the option that holds a scheme's credential.
let credentialId (scheme: Props) : string =
    match held "kind" scheme with
    | :? string as kind -> slotId (credentialSlot kind) scheme
    | _ -> null

/// For a project's own code, and unused here: the first scheme of the client's
/// set, whether or not auth is on.
let declaredScheme (ctx: Context) : Props =
    let first = declaredSet ctx |> setSchemes |> List.tryHead |> Option.toObj
    let listed = if isNull ctx then [] else mapsIn (held "schemes" ctx.Config)

    listed
    |> List.tryFind (fun scheme -> Object.Equals(held "name" first, held "name" scheme))
    |> Option.defaultValue first

/// The same, and none where auth is off.
let authScheme (ctx: Context) : Props =
    if isFalse (option ctx "auth.active") then null else declaredScheme ctx

/// For a project's own code: the value of the option that holds a scheme's credential.
let credentialOption (ctx: Context) (scheme: Props) : obj =
    match credentialId scheme with
    | null -> null
    | id -> option ctx id

/// An allow list as a refusal names it: its entries joined by commas.
let listText (value: obj) : string =
    match value with
    | :? IList as list -> String.Join(",", list |> Seq.cast<obj> |> Seq.map textOf)
    | _ -> textOf value

/// Whether an allow option lets a name through.
let allows (ctx: Context) (slot: OptionSlot) (name: string) : bool =
    match read ctx slot with
    | :? HashSet<string> as names -> not (isNull name) && names.Contains name
    | _ -> false
