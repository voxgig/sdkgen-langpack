namespace Voxgig.Plugin

open System
open System.Collections.Generic
open System.Globalization
open System.Runtime.CompilerServices
open System.Text
open System.Text.Json
open System.Text.RegularExpressions

/// JSON, as the library holds it: a map is a `Dictionary<string, obj>`, a
/// list a `List<obj>`, a number a `double`.
module Json =

    /// A map of the given entries.
    let map (entries: (string * obj) list) : Dictionary<string, obj> =
        let out = Dictionary<string, obj>()

        for key, value in entries do
            out[key] <- value

        out

    /// A list of the given items.
    let list (items: obj list) : List<obj> = List<obj> items

    // The reader refuses an escaped lone surrogate, which a .NET string can
    // hold and the canonical keeps.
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
                | ch -> string ch
        )

    let private readtext (reader: byref<Utf8JsonReader>) : string =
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
            let map = Dictionary<string, obj>()

            while reader.Read() && JsonTokenType.EndObject <> reader.TokenType do
                let key = readtext &reader
                reader.Read() |> ignore
                map[key] <- read &reader

            map
        | JsonTokenType.StartArray ->
            let list = List<obj>()

            while reader.Read() && JsonTokenType.EndArray <> reader.TokenType do
                list.Add(read &reader)

            list
        | JsonTokenType.String -> readtext &reader
        | JsonTokenType.Number -> nearest (Encoding.UTF8.GetString reader.ValueSpan)
        | JsonTokenType.True -> true
        | JsonTokenType.False -> false
        | _ -> null

    /// The value a JSON text states. Raises where the text is not JSON.
    let parse (source: string) : obj =
        // The reader's own limit is 64 levels, and JSON has none.
        let options = JsonReaderOptions(MaxDepth = Int32.MaxValue)
        let mutable reader = Utf8JsonReader(ReadOnlySpan(Encoding.UTF8.GetBytes source), options)
        reader.Read() |> ignore
        let value = read &reader

        // A second read refuses whatever follows the value.
        reader.Read() |> ignore
        value

    // "R" gives the digits the canonical gives, and turns to an exponent
    // sooner.
    let private digitsof (value: double) : string =
        let text = (abs value).ToString("R", CultureInfo.InvariantCulture)

        let laid =
            match text.Split 'E' with
            | [| mantissa; exponent |] ->
                let digits, power = mantissa.Replace(".", ""), int exponent

                if power < -6 || 20 < power then
                    mantissa + "e" + power.ToString("+0;-0", CultureInfo.InvariantCulture)
                elif power < 0 then
                    "0." + digits.PadLeft(digits.Length - power - 1, '0')
                else
                    digits.PadRight(power + 1, '0')
            | _ -> text

        if value < 0.0 then "-" + laid else laid

    let private quote (out: StringBuilder) (text: string) : unit =
        let paired index =
            (Char.IsHighSurrogate text[index]
             && index + 1 < text.Length
             && Char.IsLowSurrogate text[index + 1])
            || (Char.IsLowSurrogate text[index]
                && 0 < index
                && Char.IsHighSurrogate text[index - 1])

        out.Append '"' |> ignore

        for index in 0 .. text.Length - 1 do
            match text[index] with
            | '"' -> out.Append "\\\""
            | '\\' -> out.Append "\\\\"
            | '\b' -> out.Append "\\b"
            | '\f' -> out.Append "\\f"
            | '\n' -> out.Append "\\n"
            | '\r' -> out.Append "\\r"
            | '\t' -> out.Append "\\t"
            | ch when ' ' > ch || (Char.IsSurrogate ch && not (paired index)) ->
                out.Append("\\u").Append((int ch).ToString("x4", CultureInfo.InvariantCulture))
            | ch -> out.Append ch
            |> ignore

        out.Append '"' |> ignore

    let private comma (out: StringBuilder) (index: int) : unit =
        if 0 < index then
            out.Append ',' |> ignore

    let rec private write (out: StringBuilder) (value: obj) : unit =
        RuntimeHelpers.EnsureSufficientExecutionStack()

        match value with
        | null -> out.Append "null" |> ignore
        | :? bool as flag -> out.Append(if flag then "true" else "false") |> ignore
        | :? string as text -> quote out text
        | JNum n when Double.IsFinite n -> out.Append(digitsof n) |> ignore
        | JNum _ -> out.Append "null" |> ignore
        | JList list ->
            out.Append '[' |> ignore

            list
            |> Seq.iteri (fun index item ->
                comma out index
                write out item)

            out.Append ']' |> ignore
        | JMap map ->
            out.Append '{' |> ignore

            map
            |> Seq.iteri (fun index entry ->
                comma out index
                quote out entry.Key
                out.Append ':' |> ignore
                write out entry.Value)

            out.Append '}' |> ignore
        | _ -> quote out (string value)

    /// A value as compact JSON.
    let text (value: obj) : string =
        let out = StringBuilder()
        write out value
        out.ToString()
