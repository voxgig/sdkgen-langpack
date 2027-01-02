namespace Voxgig.Sekreto.Plugins

open System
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

/// A token, and the time from which it is not used any more, in milliseconds.
type internal Token =
    { Text: string
      Until: double }

    static member private Now = double (DateTimeOffset.UtcNow.ToUnixTimeMilliseconds())

    /// One that does not run out.
    static member Lasting(text: string) : Token = { Text = text; Until = infinity }

    /// One that a login gave, left a minute before its seconds are over.
    static member Leased (text: string) (seconds: obj) : Token =
        let lease = numberof seconds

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
