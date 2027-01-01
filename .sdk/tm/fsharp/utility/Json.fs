// ProjectName SDK utility: json - a JSON text as the loose object model. A
// whole number that an int64 holds is one, and any other number a double.

[<AutoOpen>]
module ProjectNameSdk.Util.Json

open System
open System.Globalization
open System.Runtime.CompilerServices
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open ProjectNameSdk

// The reader refuses an escaped lone surrogate, which a .NET string can hold.
let private unescape (raw: string) : string =
    Regex.Replace(
        raw,
        @"\\(u[0-9a-fA-F]{4}|.)",
        fun (found: Match) ->
            match found.Value[1] with
            | 'b' -> "\b"
            | 'f' -> "\f"
            | 'n' -> "\n"
            | 'r' -> "\r"
            | 't' -> "\t"
            | 'u' -> string (char (Convert.ToInt32(found.Value.Substring 2, 16)))
            | other -> string other
    )

let private readText (reader: byref<Utf8JsonReader>) : string =
    try
        reader.GetString()
    with :? InvalidOperationException ->
        unescape (Encoding.UTF8.GetString reader.ValueSpan)

// GetDouble rounds some ties of many digits up, and Double.Parse takes an
// exponent written far out for zero or for infinite. It reads every number
// right once the point stands before the first digit that counts.
let private nearest (text: string) : double =
    let parts = text.TrimStart('-').Split('e', 'E')
    let whole = (parts[0] + ".").IndexOf '.'
    let all = parts[0].Replace(".", "")
    let digits = all.TrimStart '0'
    let written = if 1 < parts.Length then bigint.Parse(parts[1], CultureInfo.InvariantCulture) else 0I
    let exp = written + bigint (whole - all.Length + digits.Length)
    let size = Double.Parse("0." + digits + "e" + string exp, CultureInfo.InvariantCulture)
    if text.StartsWith '-' then -size else size

let rec private read (reader: byref<Utf8JsonReader>) : obj =
    RuntimeHelpers.EnsureSufficientExecutionStack()

    match reader.TokenType with
    | JsonTokenType.StartObject ->
        let map = Props()

        while reader.Read() && JsonTokenType.EndObject <> reader.TokenType do
            let name = readText &reader
            reader.Read() |> ignore
            map[name] <- read &reader

        map
    | JsonTokenType.StartArray ->
        let list = Items()

        while reader.Read() && JsonTokenType.EndArray <> reader.TokenType do
            list.Add(read &reader)

        list
    | JsonTokenType.String -> readText &reader
    | JsonTokenType.Number ->
        let mutable whole = 0L

        if reader.TryGetInt64 &whole then
            whole
        else
            nearest (Encoding.UTF8.GetString reader.ValueSpan)
    | JsonTokenType.True -> true
    | JsonTokenType.False -> false
    | _ -> null

/// The value of a body's text, past a byte order mark at its start: a blank one
/// has none. Raises a JsonException where the text is not JSON.
let readJson (text: string) : obj =
    let json = if text.StartsWith '\uFEFF' then text.Substring 1 else text

    if String.IsNullOrWhiteSpace json then
        null
    else
        // The reader's own limit is 64 levels, and JSON has none.
        let options = JsonReaderOptions(MaxDepth = Int32.MaxValue)
        let mutable reader = Utf8JsonReader(ReadOnlySpan(Encoding.UTF8.GetBytes json), options)
        reader.Read() |> ignore

        let value =
            try
                read &reader
            with :? InsufficientExecutionStackException as err ->
                raise (JsonException("The text holds too many levels.", err))

        // A second read refuses whatever follows the value.
        reader.Read() |> ignore
        value

/// The value of a text, or null where it is not JSON.
let internal jsonOrNull (text: string) : obj =
    try
        readJson text
    with :? JsonException ->
        null
