namespace Voxgig.Sekreto

/// Where a key-value store keeps a secret: `api.token` is the field `token`
/// of the entry `api`.
type VaultRef = { Path: string; Field: string }

/// What each kind of store calls a secret.
module Names =

    let private plain (ch: char) : bool =
        ('a' <= ch && ch <= 'z') || ('0' <= ch && ch <= '9') || '_' = ch

    /// Dotted parts of lower-case letters, digits and underscores.
    let validname (name: string) : bool =
        not (isNull name)
        && name.Split '.' |> Array.forall (fun part -> "" <> part && Seq.forall plain part)

    /// The name, which has to be valid.
    let checkname (name: string) : string =
        if validname name then name else fail ("invalid name: " + name)

    /// `api.token` is `API_TOKEN`, after a prefix. No prefix is "".
    let envkey (name: string) (prefix: string) : string =
        prefix + (checkname name).Replace('.', '_').ToUpperInvariant()

    /// A name of one part is an entry of its own, in the field `value`.
    let vaultref (name: string) : VaultRef =
        match (checkname name).LastIndexOf '.' with
        | -1 -> { Path = name; Field = "value" }
        | cut ->
            { Path = name.Substring(0, cut).Replace('.', '/')
              Field = name.Substring(cut + 1) }

    /// The parts joined by a separator. Joined by `-`, an underscore is one too.
    let flatname (name: string) (sep: string) : string =
        let flat = (checkname name).Replace(".", sep)
        if "-" = sep then flat.Replace('_', '-') else flat

    /// `db.pass.main` is `/db/pass/main`, below a prefix. No prefix is "".
    let awsparam (name: string) (prefix: string) : string =
        let path = "/" + (checkname name).Replace('.', '/')

        match prefix with
        | null
        | "" -> path
        | _ ->
            let rooted = if prefix.StartsWith '/' then prefix else "/" + prefix
            (if rooted.EndsWith '/' then rooted.Substring(0, rooted.Length - 1) else rooted) + path
