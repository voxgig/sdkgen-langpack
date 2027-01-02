namespace Voxgig.Sekreto.Plugins

open System
open System.Text.RegularExpressions
open Voxgig.Plugin
open Voxgig.Sekreto

/// What the store clients share.
[<AutoOpen>]
module internal Client =

    /// The address without the slash that ends it.
    let slashless (addr: string) : string =
        if addr.EndsWith '/' then addr.Substring(0, addr.Length - 1) else addr

    let refusal (spec: ProviderSpec) : Refuse option =
        match prop spec "refuse" with
        | null -> None
        | :? Refuse as refuse -> Some refuse
        | _ -> fail "refuse is not a function of a method and a URL"

    /// What is at the end of a path of keys, or null.
    let at (body: obj) (path: string list) : obj = List.fold prop body path

    let bearer (token: string) : string * string = "authorization", "Bearer " + token

/// A number as a store writes it.
module internal Numeral =

    let private DECIMAL =
        Regex(@"^([+-]?)(?=\.?[0-9])([0-9]*)(?:\.([0-9]*))?(?:[eE]([+-]?[0-9]+))?\z", RegexOptions.CultureInvariant)

    // What a literal of another base starts with, and the base.
    let private BASES = Map [ "0x", 16; "0o", 8; "0b", 2 ]

    let private radixed (size: int) (digits: string) : double =
        let values = [ for digit in digits.ToLowerInvariant() -> "0123456789abcdef".IndexOf digit ]

        if values.IsEmpty || values |> List.exists (fun value -> value < 0 || size <= value) then
            nan
        else
            match values |> List.skipWhile ((=) 0) with
            // A digit holds a bit at least, and no double has as many.
            | long when 1024 < long.Length -> infinity
            | digits ->
                let whole = digits |> List.fold (fun sum digit -> sum * bigint size + bigint digit) 0I
                Json.parse (string whole) :?> double

    /// JavaScript's `Number(value)`, except that an infinity by its name, and a
    /// text with no digit in it, is NaN.
    let numberof (value: obj) : double =
        match value with
        | JNum n -> n
        | :? bool as flag -> if flag then 1.0 else 0.0
        | _ ->
            let text = trim (stringof value)
            let found = DECIMAL.Match text
            let part (at: int) = found.Groups[at].Value

            match BASES.TryFind(text.Substring(0, min 2 text.Length).ToLowerInvariant()) with
            | Some size -> radixed size (text.Substring 2)
            | None when found.Success ->
                // As JSON writes one, whose reader rounds any number right.
                let whole = if "" = (part 2).TrimStart '0' then "0" else (part 2).TrimStart '0'
                let power = if "" = part 4 then "0" else part 4
                let size = Json.parse $"{whole}.{part 3}0e{power}" :?> double
                if "-" = part 1 then -size else size
            | None -> nan

/// A token, and the time from which it is not used any more, in milliseconds.
type internal Token =
    { Text: string
      Until: double }

    static member private Now = double (DateTimeOffset.UtcNow.ToUnixTimeMilliseconds())

    /// One that does not run out.
    static member Lasting(text: string) : Token = { Text = text; Until = infinity }

    /// One that a login gave, left a minute before its seconds are over.
    static member Leased (text: string) (seconds: obj) : Token =
        let lease = Numeral.numberof seconds

        { Text = text
          Until =
            if 0.0 < lease then
                Token.Now + max (lease - 60.0) 1.0 * 1000.0
            else
                infinity }

    /// The token that `login` gives, asked for again only once it ran out.
    static member Source(login: unit -> Token) : unit -> string =
        let live = ref None

        fun () ->
            match live.Value with
            | Some token when Token.Now < token.Until -> token.Text
            | _ ->
                let token = login ()
                live.Value <- Some token
                token.Text
