// ProjectName SDK - the loose object model, as the vendored Voxgig.Struct port
// has it: maps of names to values, lists, and boxed scalars.

namespace ProjectNameSdk

open System
open System.Collections
open System.Collections.Generic
open System.Globalization
open System.Runtime.CompilerServices
open Voxgig.Struct

/// Names with their values: what a call takes, and a record.
type Props = Dictionary<string, obj>

/// A list of values.
type Items = List<obj>

[<AutoOpen>]
module Helpers =

    /// A map of these names and values, each value as it is.
    let internal mapOf (pairs: (string * obj) list) : Props =
        let map = Props()

        for name, value in pairs do
            map[name] <- value

        map

    let internal listOf (values: obj list) : Items = Items values

    let private isForm (form: Type) (kind: Type) : bool =
        kind.IsGenericType && form = kind.GetGenericTypeDefinition()

    let internal isOption (kind: Type) : bool =
        isForm typedefof<option<_>> kind || isForm typedefof<voption<_>> kind

    let internal isPair (kind: Type) : bool = isForm typedefof<KeyValuePair<_, _>> kind

    /// Whether a value is an F# list of names with their values.
    let private isPairList (kind: Type) : bool =
        isForm typedefof<list<_>> kind
        && (let item = kind.GetGenericArguments()[0]
            isForm typedefof<_ * _> item && typeof<string> = item.GetGenericArguments()[0])

    let internal isDictionary (value: obj) : bool =
        value :? IDictionary
        || value.GetType().GetInterfaces()
           |> Seq.exists (fun kind ->
               isForm typedefof<IDictionary<_, _>> kind || isForm typedefof<IReadOnlyDictionary<_, _>> kind)

    /// Whether the value holds names with their values, as every dictionary
    /// does, and a list of pairs.
    let internal holdsNames (value: obj) : bool =
        isDictionary value || isPairList (value.GetType())

    /// What an F# option holds; any other value as it is.
    let internal unwrapped (value: obj) : obj =
        if isNull value || not (isOption (value.GetType())) then
            value
        else
            // None is null already, but ValueNone is not.
            match value.GetType().GetProperty "Value" with
            | held when value.ToString() <> "ValueNone" -> held.GetValue value
            | _ -> null

    /// The names of a dictionary, or of a list of pairs, with their values as they
    /// are. Null for any other value.
    let internal namesOf (value: obj) : Props =
        match unwrapped value with
        | null -> null
        | :? Props as map -> map
        | :? IEnumerable as entries when holdsNames entries ->
            mapOf
                [ for entry in entries do
                      match entry with
                      | :? DictionaryEntry as entry -> string entry.Key, entry.Value
                      | :? ITuple as pair -> string pair[0], pair[1]
                      | _ ->
                          let kind = entry.GetType()
                          string (kind.GetProperty("Key").GetValue entry), kind.GetProperty("Value").GetValue entry ]
        | _ -> null

    let rec private formIn (forms: Dictionary<obj, obj>) (value: obj) : obj =
        // Each map and list is read once. One that holds itself stays there, for the
        // call to refuse.
        let once (form: unit -> obj) : obj =
            match forms.TryGetValue value with
            | true, form -> form
            | _ ->
                RuntimeHelpers.EnsureSufficientExecutionStack()
                forms[value] <- value
                forms[value] <- form ()
                forms[value]

        match value with
        | null
        | :? string
        | :? bool
        | :? int
        | :? double
        | :? (byte[]) -> value
        | :? Props as map ->
            once (fun () ->
                let mutable changed: Props = null

                for kv in map do
                    let item = formIn forms kv.Value

                    if not (Object.ReferenceEquals(item, kv.Value)) then
                        if isNull changed then
                            changed <- Props(map, map.Comparer)

                        changed[kv.Key] <- item

                if isNull changed then map else changed)
        | :? Items as list ->
            once (fun () ->
                let items = list |> Seq.map (formIn forms) |> Items

                if Seq.forall2 (fun one other -> Object.ReferenceEquals(one, other)) items list then
                    list
                else
                    items)
        | _ when isOption (value.GetType()) -> formIn forms (unwrapped value)
        | _ when holdsNames value ->
            once (fun () -> mapOf [ for kv in namesOf value -> kv.Key, formIn forms kv.Value ])
        | :? IEnumerable as entries when isForm typedefof<list<_>> (value.GetType()) || value.GetType().IsArray ->
            let entries = Seq.cast<obj> entries

            // Every empty list of a type is one object.
            if Seq.isEmpty entries then
                Items()
            else
                once (fun () -> Items(entries |> Seq.map (formIn forms)))
        | _ -> value

    /// A value with every map and list in it, in whatever form F# writes one,
    /// as the two that the SDK reads. A map or a list that changes nothing stays
    /// the one it was.
    let internal formed (value: obj) : obj =
        formIn (Dictionary ReferenceEqualityComparer.Instance) value

    /// A map: `props [ "id", "p01"; "size", 3 ]`. A map within one takes its
    /// own `props` where its values are of more than one type.
    let props (pairs: (string * obj) list) : Props =
        mapOf [ for name, value in pairs -> name, formed value ]

    /// A list of values of any type.
    let items (values: obj list) : Items = Items(values |> Seq.map formed)

    /// A map as the pairs an operation takes.
    let pairs (map: Props) : (string * obj) list =
        if isNull map then [] else [ for kv in map -> kv.Key, kv.Value ]

    let internal prop (name: string) (node: obj) : obj = StructUtils.getprop (node, name)

    let internal propAt (path: string list) (node: obj) : obj =
        StructUtils.getpath (node, path |> List.map box |> Items)

    let internal asProps (value: obj) : Props =
        match value with
        | :? Props as map -> map
        | _ -> null

    let internal asItems (value: obj) : Items =
        match value with
        | :? Items as list -> list
        | _ -> null

    /// A list's items, and none of any other value.
    let internal itemsIn (value: obj) : obj list =
        match value with
        | :? Items as list -> List.ofSeq list
        | _ -> []

    /// The maps that a list holds.
    let internal mapsIn (value: obj) : Props list =
        itemsIn value |> List.choose (asProps >> Option.ofObj)

    /// A caller's function of a record, which may take it as any type that holds one.
    let internal recordCall (given: obj) : (Props -> unit) option =
        match given with
        | :? (Props -> unit) as call -> Some call
        | :? (IDictionary<string, obj> -> unit) as call -> Some(fun record -> call record)
        | :? (obj -> unit) as call -> Some(fun record -> call record)
        | _ -> None

    /// The values of one type that a list holds.
    let internal instancesIn<'T> (value: obj) : 'T list =
        itemsIn value
        |> List.choose (function
            | :? 'T as one -> Some one
            | _ -> None)

    let internal textOr (alt: string) (value: obj) : string =
        match value with
        | :? string as text -> text
        | _ -> alt

    /// A text that holds something, or None.
    let internal (|Filled|_|) (value: obj) : string option =
        match value with
        | :? string as text when text <> "" -> Some text
        | _ -> None

    let internal isText (text: string) (value: obj) : bool =
        match value with
        | :? string as held -> held = text
        | _ -> false

    let internal isTrue (value: obj) : bool =
        match value with
        | :? bool as flag -> flag
        | _ -> false

    let internal isFalse (value: obj) : bool =
        match value with
        | :? bool as flag -> not flag
        | _ -> false

    let internal same (one: obj) (other: obj) : bool = Object.ReferenceEquals(one, other)

    /// The value, or where it is null what the function gives.
    let internal orElse (alt: unit -> 'T) (value: 'T) : 'T when 'T: null = if isNull value then alt () else value

    /// Any value's text, the same in every culture.
    let internal textOf (value: obj) : string =
        match Convert.ToString(value, CultureInfo.InvariantCulture) with
        | null -> ""
        | text -> text

    /// A map's names with their values: a Dictionary that is enumerated as it stands
    /// gives pairs of another type than other maps do.
    let internal entriesOf (map: IDictionary) : (string * obj) list =
        let each = map.GetEnumerator()
        [ while each.MoveNext() do textOf each.Key, each.Value ]

    let internal lower (text: string) : string = text.ToLowerInvariant()

    let internal upper (text: string) : string = text.ToUpperInvariant()

    /// A member's name as ts has it.
    let internal camel (name: string) : string =
        if "" = name then name else lower (name.Substring(0, 1)) + name.Substring 1

    /// A number as an int, cut short as a cast does, and -1 for anything else.
    let internal toInt (value: obj) : int =
        match value with
        | :? int as n -> n
        | :? int64 as n -> int n
        | :? double as n -> int n
        | :? single as n -> int n
        | :? int16 as n -> int n
        | :? byte as n -> int n
        | _ -> -1

    let internal toLong (value: obj) : int64 =
        match value with
        | :? int as n -> int64 n
        | :? int64 as n -> n
        | :? double as n -> int64 n
        | :? single as n -> int64 n
        | :? int16 as n -> int64 n
        | :? byte as n -> int64 n
        | _ -> -1L

    /// A copy of a value's maps and lists. The struct port's clone reads a text
    /// that looks like one of its own references as one.
    let rec internal copied (value: obj) : obj =
        RuntimeHelpers.EnsureSufficientExecutionStack()

        match value with
        | :? Props as map ->
            let copy = Props(map.Comparer)

            for kv in map do
                copy[kv.Key] <- copied kv.Value

            copy
        | :? Items as list -> Items(list |> Seq.map copied)
        | _ -> value

    /// A copy of a map, one level deep; an empty one for anything else.
    let internal shallow (value: obj) : Props =
        match value with
        | :? Props as map -> Props(map, map.Comparer)
        | _ -> Props()

    /// A map's value under a name, without the struct port's reading of the name.
    let internal held (name: string) (map: Props) : obj =
        if isNull map then
            null
        else
            match map.TryGetValue name with
            | true, value -> value
            | _ -> null

    /// Every entity class has every operation: one its API does not define is
    /// refused when it is called.
    let internal unsupportedOp (opname: string) (entname: string) : exn =
        InvalidOperationException($"operation '{opname}' not supported by entity '{entname}'")
