namespace Voxgig.Sekreto

open System
open System.Collections.Generic
open System.Globalization
open System.Text
open System.Text.RegularExpressions
open Voxgig.Plugin

/// Every error the library itself raises.
type SekretoError(message: string) =
    inherit Exception(message)

/// Asked before each HTTP request a plugin sends, with its method and URL. An
/// error refuses the request, and is raised as it is.
type Refuse = string -> string -> exn option

/// A place that keeps secrets. `Lookup` answers `None` for one it does not
/// hold, and raises where it cannot tell.
[<NoEquality; NoComparison>]
type Provider =
    { Lookup: string -> string option
      Describe: unit -> string }

/// What a provider is built from: its `kind`, and the options of that kind.
type ProviderSpec = Dictionary<string, obj>

/// How the library reads an option, and what a store answers.
[<AutoOpen>]
module internal Value =

    let fail (message: string) : 'never = raise (SekretoError("sekreto: " + message))

    [<return: Struct>]
    let (|JNum|_|) (value: obj) =
        match value with
        | :? double as n -> ValueSome n
        | :? int as n -> ValueSome(double n)
        | :? int64
        | :? uint64
        | :? single
        | :? decimal
        | :? uint32
        | :? int16
        | :? uint16
        | :? sbyte
        | :? byte ->
            // By its own digits, since a cast can miss the nearest double.
            let digits = (value :?> IFormattable).ToString(null, CultureInfo.InvariantCulture)
            ValueSome(Double.Parse(digits, CultureInfo.InvariantCulture))
        | _ -> ValueNone

    /// The value of a key, or null.
    let prop (value: obj) (key: string) : obj =
        match value with
        | :? Dictionary<string, obj> as map ->
            match map.TryGetValue key with
            | true, found -> found
            | _ -> null
        | _ -> null

    /// JavaScript's `Boolean(value)`.
    let truthy (value: obj) : bool =
        match value with
        | null -> false
        | :? bool as flag -> flag
        | :? string as text -> "" <> text
        | JNum n -> 0.0 <> n && not (Double.IsNaN n)
        | _ -> true

    /// JavaScript's `String(value)`.
    let rec stringof (value: obj) : string =
        match value with
        | null -> "null"
        | :? bool as flag -> if flag then "true" else "false"
        | :? List<obj> as list ->
            String.Join(",", list |> Seq.map (fun item -> if isNull item then "" else stringof item))
        | :? Dictionary<string, obj> -> "[object Object]"
        | JNum n when Double.IsFinite n -> Json.text n
        | JNum n -> n.ToString CultureInfo.InvariantCulture
        | _ -> value.ToString()

    /// The same for what a key holds, where a missing one is `undefined`.
    let shown (value: obj) (key: string) : string =
        match value with
        | :? Dictionary<string, obj> as map when map.ContainsKey key -> stringof map[key]
        | _ -> "undefined"

    /// The text of an option, or the fallback where it states none.
    let textor (fallback: string) (spec: obj) (key: string) : string =
        match prop spec key with
        | value when truthy value -> stringof value
        | _ -> fallback

    /// The text of an option, or "" where it states none.
    let textof (spec: obj) (key: string) : string = textor "" spec key

    /// What a store answers for a field: null is none.
    let answer (value: obj) : string option =
        if isNull value then None else Some(stringof value)

    // JavaScript's white space. .NET's has U+0085 and lacks U+FEFF.
    let private SPACE =
        "\t\n\v\f\r \u00a0\u1680\u2000\u2001\u2002\u2003\u2004\u2005\u2006"
        + "\u2007\u2008\u2009\u200a\u2028\u2029\u202f\u205f\u3000\ufeff"

    let trim (text: string) : string = text.Trim(SPACE.ToCharArray())

    let private spaces = Regex("[" + SPACE + "]+", RegexOptions.CultureInvariant)

    /// Each run of white space replaced.
    let respace (text: string) (instead: string) : string = spaces.Replace(text, instead)

    let private NUMERAL =
        Regex(@"^[+-]?([0-9]+\.?[0-9]*|\.[0-9]+)([eE][+-]?[0-9]+)?\z", RegexOptions.CultureInvariant)

    /// JavaScript's `Number(value)`, for what a store gives as a number.
    let numberof (value: obj) : double =
        match value with
        | JNum n -> n
        | :? string as text when NUMERAL.IsMatch(trim text) ->
            Double.Parse(trim text, NumberStyles.Float, CultureInfo.InvariantCulture)
        | _ -> nan

    /// The text that a base64 text encodes, or none where it is not base64.
    let unbase64 (text: string) : string option =
        try
            Some(Encoding.UTF8.GetString(Convert.FromBase64String(respace text "")))
        with :? FormatException ->
            None
