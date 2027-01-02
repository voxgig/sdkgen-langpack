namespace Voxgig.Plugin

open System
open System.Collections.Generic
open System.Globalization
open System.Runtime.CompilerServices

/// How the library reads data: a map is a `Dictionary<string, obj>`, a list
/// a `List<obj>`, and a number any of .NET's number types.
[<AutoOpen>]
module internal Value =

    [<return: Struct>]
    let (|JMap|_|) (value: obj) =
        match value with
        | :? Dictionary<string, obj> as map -> ValueSome map
        | _ -> ValueNone

    [<return: Struct>]
    let (|JList|_|) (value: obj) =
        match value with
        | :? List<obj> as list -> ValueSome list
        | _ -> ValueNone

    [<return: Struct>]
    let (|JNum|_|) (value: obj) =
        match value with
        | :? double as n -> ValueSome n
        | :? int as n -> ValueSome(double n)
        | :? int64 as n -> ValueSome(double n)
        | :? single as n -> ValueSome(double n)
        // By their digits: a cast of these two can miss the nearest double.
        | :? decimal
        | :? uint64 ->
            let digits = (value :?> IFormattable).ToString(null, CultureInfo.InvariantCulture)
            ValueSome(Double.Parse(digits, CultureInfo.InvariantCulture))
        | :? uint32 as n -> ValueSome(double n)
        | :? int16 as n -> ValueSome(double n)
        | :? uint16 as n -> ValueSome(double n)
        | :? sbyte as n -> ValueSome(double n)
        | :? byte as n -> ValueSome(double n)
        | _ -> ValueNone

    /// A band or a priority. What is no number is none given, and so is NaN,
    /// which has no place in a sort.
    let bandof (value: obj) : double =
        match value with
        | JNum number when not (Double.IsNaN number) -> number
        | _ -> 0.0

    /// The canonical's `===`.
    let same (a: obj) (b: obj) : bool =
        match a, b with
        | JNum a, JNum b -> a = b
        | _ -> Object.Equals(a, b)

    /// JavaScript's `Boolean(value)`.
    let truthy (value: obj) : bool =
        match value with
        | null -> false
        | :? bool as flag -> flag
        | :? string as text -> "" <> text
        | JNum n -> 0.0 <> n && not (Double.IsNaN n)
        | _ -> true

    /// The value of a key, which may be a stated null, or none. The keys of a
    /// list and of a string are their indexes, as in the canonical: one of
    /// them where a document should have a map is not read as an empty map.
    let lookup (value: obj) (key: string) : obj voption =
        let at (count: int) (item: int -> obj) : obj voption =
            match Int32.TryParse(key, NumberStyles.None, CultureInfo.InvariantCulture) with
            | true, index when index < count && key = string index -> ValueSome(item index)
            | _ -> ValueNone

        match value with
        | JMap map ->
            match map.TryGetValue key with
            | true, item -> ValueSome item
            | _ -> ValueNone
        | JList list -> at list.Count (fun index -> list[index])
        | :? string as text -> at text.Length (fun index -> string text[index])
        | _ -> ValueNone

    /// The value of a key, or null.
    let prop (value: obj) (key: string) : obj =
        lookup value key |> ValueOption.defaultValue null

    /// The text a key states, or "".
    let textof (value: obj) (key: string) : string =
        match prop value key with
        | :? string as text -> text
        | _ -> ""

    let keysof (value: obj) : string list =
        match value with
        | JMap map -> List.ofSeq map.Keys
        | JList list -> List.init list.Count string
        | :? string as text -> List.init text.Length string
        | _ -> []

    /// The items of a list, or a value alone as a list of one.
    let itemsof (value: obj) : obj list =
        match value with
        | JList list -> List.ofSeq list
        | one when truthy one -> [ one ]
        | _ -> []

    let strings (items: seq<string>) : List<obj> = List<obj>(Seq.cast<obj> items)

    /// A copy of the maps and the lists. Anything else is kept as given.
    let rec clone (value: obj) : obj =
        match value with
        | JMap map ->
            RuntimeHelpers.EnsureSufficientExecutionStack()
            let out = Dictionary<string, obj>(map.Count)

            for entry in map do
                out[entry.Key] <- clone entry.Value

            out
        | JList list ->
            RuntimeHelpers.EnsureSufficientExecutionStack()
            List<obj>(Seq.map clone list)
        | _ -> value
