namespace Voxgig.Plugin

open System
open System.Collections.Generic

/// What `applyenv` reads. It needs the refs a host holds: two of them can
/// have one spelling in the environment.
type EnvInput =
    { Env: IReadOnlyDictionary<string, string>
      Refs: string list
      Reserved: string list }

    static member Of(env: IReadOnlyDictionary<string, string>) = { Env = env; Refs = []; Reserved = [] }

/// What the environment says: the options are by ref.
type EnvResult =
    { Profile: string option
      Options: Dictionary<string, obj>
      Active: string list
      Inactive: string list }

module internal Env =

    [<Literal>]
    let private PREFIX = "VOXGIG_PLUGIN_"

    let encoderef (ref: string) : string =
        ref.Replace("$", "__").Replace('.', '_').ToUpperInvariant()

    let private valueof (text: string) : obj =
        try
            Json.parse text
        with _ ->
            text

    // A value a shorter key set gives way: `R_A=1` and `R_A_B=2` set a.b.
    let rec private put (node: Dictionary<string, obj>) (path: string list) (value: obj) : unit =
        match path with
        | [] -> ()
        | [ key ] -> node[key] <- value
        | key :: rest ->
            let below =
                match prop node key with
                | JMap below -> below
                | _ -> Dictionary<string, obj>()

            node[key] <- below
            put below rest value

    let applyenv (input: EnvInput) : EnvResult =
        let encoded = input.Refs |> List.map Refs.canonref |> List.groupBy encoderef

        for code, refs in List.sortBy fst encoded do
            if 1 < refs.Length then
                let refs = List.sort refs

                fail
                    "plugin_env_ambiguous"
                    ("refs collide in the environment encoding as " + code + ": " + String.concat ", " refs)
                    [ "encoded", code; "refs", strings refs ]

        // The longest first, since one code can begin another.
        let encoded = encoded |> List.sortBy (fun (code, _) -> -code.Length)
        let check = Refs.checkreserved input.Reserved
        let options = Dictionary<string, obj>()
        let mutable profile = None
        let mutable active = []
        let mutable inactive = []

        let named (text: string) : string list =
            [ for part in text.Split ',' do
                  if "" <> part.Trim() then
                      let ref = Refs.canonref (part.Trim())
                      check ref
                      ref ]

        let option (rest: string) (text: string) : unit =
            let holds (code: string, _) =
                rest = code || rest.StartsWith(code + "_", StringComparison.Ordinal)

            match encoded |> List.tryFind holds with
            | Some(code, ref :: _) ->
                check ref

                if rest <> code then
                    let path = rest.Substring(code.Length + 1).ToLowerInvariant().Split '_'
                    put options (ref :: List.ofArray path) (valueof text)
            | _ -> ()

        for entry in input.Env |> Seq.sortBy _.Key do
            if entry.Key.StartsWith(PREFIX, StringComparison.Ordinal) then
                match entry.Key.Substring PREFIX.Length with
                | "PROFILE" -> profile <- Some entry.Value
                | "ACTIVE" -> active <- named entry.Value
                | "INACTIVE" -> inactive <- named entry.Value
                | rest -> option rest entry.Value

        { Profile = profile
          Options = options
          Active = active
          Inactive = inactive }
