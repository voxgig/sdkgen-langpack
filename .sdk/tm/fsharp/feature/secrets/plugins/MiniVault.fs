namespace Voxgig.Sekreto.Plugins

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open Voxgig.Plugin
open Voxgig.Sekreto

/// What a key may do in its vault. A master has no grants: it reads it all.
type KeyInfo =
    { Key: string
      Master: bool
      Write: bool
      Grants: string list }

/// How to open a vault. Start from `VaultOptions.Default`.
[<StructuredFormatDisplay("{Display}")>]
type VaultOptions =
    {
        File: string
        /// The id of the key to open it with.
        Key: string
        Passphrase: string
        /// The rounds of a key that this handle makes. 0 is none given.
        Iterations: int option
        /// Make the file where there is none, with this key as its master.
        Create: bool
    }

    static member Default =
        { File = ""
          Key = "master"
          Passphrase = ""
          Iterations = None
          Create = false }

    /// Without the passphrase.
    member internal this.Display = "VaultOptions " + this.File + " " + this.Key

    override this.ToString() = this.Display

/// A restricted key to make. Start from `GrantSpec.Default`.
[<StructuredFormatDisplay("{Display}")>]
type GrantSpec =
    {
        Key: string
        /// Nobody can read it back: a key whose passphrase is lost is made anew.
        Passphrase: string
        /// What it may read. A name can be one that has no secret yet.
        Names: string list
        /// Whether it may write what it may read.
        Write: bool
        Iterations: int option
    }

    static member Default =
        { Key = ""
          Passphrase = ""
          Names = []
          Write = false
          Iterations = None }

    /// Without the passphrase.
    member internal this.Display = "GrantSpec " + this.Key + " " + String.Join(",", this.Names)

    override this.ToString() = this.Display

/// What a handle holds once its key is open.
[<NoEquality; NoComparison>]
type internal Opened =
    { Info: KeyInfo
      Root: byte[] option
      Grants: Map<string, byte[]>
      Ring: Sealed }

module internal Handle =

    // What each text is sealed for.
    let RING = "skmv1:ring:"
    let META = "skmv1:meta:"
    let NAME = "skmv1:name"
    let SECRET = "skmv1:secret:"

    let secretkey (root: byte[]) (name: string) : byte[] = Skmv.derive root (SECRET + name)
    let metakey (root: byte[]) : byte[] = Skmv.derive root "skmv1:meta"
    let namekey (root: byte[]) : byte[] = Skmv.derive root "skmv1:names"
    let entryid (key: byte[]) : byte[] = Skmv.derive key "skmv1:id"

    /// The count that was asked for, or the text of one that no stretch runs.
    let roundsof (asked: obj) (otherwise: Result<uint32, string>) : Result<uint32, string> =
        match asked with
        | asked when not (truthy asked) -> otherwise
        | JNum count when 1.0 <= count && count <= double Int32.MaxValue && count = floor count -> Ok(uint32 count)
        | asked -> Error(stringof asked)

    let checkid (id: string) (what: string) : unit =
        if String.IsNullOrEmpty id then
            Skmv.fail what

        if 255 < (Skmv.utf8 id).Length then
            Skmv.fail ("key id is longer than 255 bytes: " + id.Substring(0, min 32 id.Length) + "...")

    let jsonof (what: string) (plain: byte[]) : Dictionary<string, obj> =
        let parsed =
            try
                Json.parse (Skmv.textof plain)
            with _ ->
                null

        match parsed with
        | :? Dictionary<string, obj> as map -> map
        | _ -> Skmv.fail ("unreadable " + what)

    let private unbase64 (what: string) (value: obj) : byte[] =
        try
            Convert.FromBase64String(value :?> string)
        with _ ->
            Skmv.fail ("missing " + what)

    let private sealjson (key: byte[]) (place: string) (entries: (string * obj) list) : Sealed =
        Skmv.seal key place (Skmv.utf8 (Json.text (Json.map (("v", 1) :: entries))))

    let private newrecord
        (root: byte[])
        (id: string)
        (passphrase: string)
        (rounds: Result<uint32, string>)
        (ring: (string * obj) list)
        (meta: (string * obj) list)
        : KeyRecord =
        let rounds = Result.defaultWith Skmv.unusable rounds
        let salt = Skmv.newsalt ()

        { Id = id
          Salt = salt
          Rounds = rounds
          Ring = sealjson (Skmv.stretch passphrase salt rounds) (RING + id) ring
          Meta = sealjson (metakey root) (META + id) meta }

    let newmaster (root: byte[]) (id: string) (passphrase: string) (rounds: Result<uint32, string>) : KeyRecord =
        newrecord
            root
            id
            passphrase
            rounds
            [ "write", true; "root", Convert.ToBase64String root ]
            [ "master", true; "write", true; "grants", Json.list [] ]

    let newrestricted (root: byte[]) (spec: GrantSpec) (rounds: Result<uint32, string>) : KeyRecord =
        let names = List.sort spec.Names

        let keys: (string * obj) list =
            [ for name in names -> Names.checkname name, Convert.ToBase64String(secretkey root name) ]

        newrecord
            root
            spec.Key
            spec.Passphrase
            rounds
            [ "write", spec.Write; "grants", Json.map keys ]
            [ "master", false
              "write", spec.Write
              "grants", Json.list [ for name in names -> name ] ]

    let openring (passphrase: string) (record: KeyRecord) : byte[] =
        record.Ring
        |> Skmv.unseal
            (Skmv.stretch passphrase record.Salt record.Rounds)
            (RING + record.Id)
            ("wrong passphrase for key " + record.Id + ", or a damaged vault")

    let opened (passphrase: string) (record: KeyRecord) : Opened =
        let ring = jsonof ("key ring for " + record.Id) (openring passphrase record)

        let grants =
            match prop ring "grants" with
            | :? Dictionary<string, obj> as keys ->
                Map [ for KeyValue(name, key) in keys -> name, unbase64 "a granted key" key ]
            | _ -> Map.empty

        let root =
            match ring.TryGetValue "root" with
            | true, root -> Some(unbase64 "the root key" root)
            | _ -> None

        { Info =
            { Key = record.Id
              Master = root.IsSome
              Write = root.IsSome || true.Equals(prop ring "write")
              Grants = List.ofSeq grants.Keys }
          Root = root
          Grants = grants
          Ring = record.Ring }

    /// What a key's own record says of it. One that was sealed under a root key
    /// since replaced can be shown, and no more than that.
    let infoof (root: byte[]) (record: KeyRecord) : KeyInfo =
        let what = "metadata for key " + record.Id

        try
            let meta = record.Meta |> Skmv.unseal (metakey root) (META + record.Id) what |> jsonof what

            { Key = record.Id
              Master = true.Equals(prop meta "master")
              Write = true.Equals(prop meta "write")
              Grants =
                match prop meta "grants" with
                | :? List<obj> as names -> names |> Seq.map stringof |> Seq.sort |> List.ofSeq
                | _ -> [] }
        with :? SekretoError ->
            { Key = record.Id
              Master = false
              Write = false
              Grants = [] }

    let private gates = ConcurrentDictionary<string, obj>()

    /// One lock for each file, however a handle spells its path.
    let gateof (file: string) : obj =
        let path =
            try
                Path.GetFullPath file
            with _ ->
                file

        gates.GetOrAdd(path, (fun _ -> obj ()))

    /// Writes a file that is not there yet, for its owner alone.
    let private writenew (file: string) (vault: VaultFile) : unit =
        let options = FileStreamOptions(Mode = FileMode.CreateNew, Access = FileAccess.Write)

        if not (OperatingSystem.IsWindows()) then
            options.UnixCreateMode <- UnixFileMode.UserRead ||| UnixFileMode.UserWrite

        use stream = new FileStream(file, options)
        stream.Write(ReadOnlySpan(Skmv.write vault))

    let private EXISTS = [ 17; 0x80070050 ]

    let create (file: string) (vault: VaultFile) : unit =
        try
            writenew file vault
        with
        | :? IOException as err when List.contains err.HResult EXISTS ->
            Skmv.fail ("vault file already exists: " + file)
        | err -> Skmv.fail ("cannot write " + file + ": " + err.Message)

    /// A reader finds the file as it was or as it is now, and never a part.
    let replace (file: string) (vault: VaultFile) : unit =
        let temp =
            file + "." + (Convert.ToHexString(RandomNumberGenerator.GetBytes 8)).ToLowerInvariant() + ".tmp"

        try
            writenew temp vault
            File.Move(temp, file, true)
        with err ->
            try
                File.Delete temp
            with _ ->
                ()

            Skmv.fail ("cannot write " + file + ": " + err.Message)

/// A vault file, opened as one of its keys. What that key may not read, it
/// answers as a vault that does not have it. Nothing is read before the first
/// call that needs the file, and each call reads it again.
[<Sealed>]
type Vault
    internal (file: string, keyid: string, phrase: string, rounds: Result<uint32, string>, makes: bool) =
    do
        if String.IsNullOrEmpty file then
            Skmv.fail "a vault needs a file"

        if String.IsNullOrEmpty phrase then
            Skmv.fail "a vault needs a passphrase"

        Handle.checkid keyid "a vault needs a key id"

    let mutable passphrase = phrase
    let mutable opened: Opened option = None

    // Two handles that each read the file before either wrote it would lose
    // what the first one wrote.
    let turn (work: unit -> 'made) : 'made = lock (Handle.gateof file) work

    let create () =
        let root = Skmv.newkey ()

        Handle.create
            file
            { Keys = [ Handle.newmaster root keyid passphrase rounds ]
              Entries = [] }

    let bytes () : byte[] =
        let stored () =
            try
                Some(File.ReadAllBytes file)
            with
            | :? FileNotFoundException
            | :? DirectoryNotFoundException -> None
            | err -> Skmv.fail ("cannot read " + file + ": " + err.Message)

        let found =
            match stored () with
            | None when makes ->
                create ()
                stored ()
            | found -> found

        found |> Option.defaultWith (fun () -> Skmv.fail ("no vault file: " + file))

    /// The file, this handle's record in it, and what its key opens. A key that
    /// was revoked, or made anew under another passphrase, does not open.
    let load () : VaultFile * KeyRecord * Opened =
        let vault = Skmv.read (bytes ())
        let before = opened
        opened <- None

        match vault.Keys |> List.tryFind (fun key -> keyid = key.Id) with
        | None -> Skmv.fail ("no such key: " + keyid)
        | Some record ->
            let now =
                match before with
                | Some now when record.Ring = now.Ring -> now
                | _ -> Handle.opened passphrase record

            opened <- Some now
            vault, record, now

    let rootof (now: Opened) (doing: string) : byte[] =
        match now.Root with
        | Some root -> root
        | None -> Skmv.fail (doing + " needs a master key, and " + keyid + " is restricted")

    let keyfor (now: Opened) (name: string) : byte[] option =
        match now.Root with
        | Some root -> Some(Handle.secretkey root name)
        | None -> Map.tryFind name now.Grants

    let entryof (vault: VaultFile) (key: byte[]) : EntryRecord option =
        let id = Handle.entryid key
        vault.Entries |> List.tryFind (fun entry -> id = entry.Id)

    let nameof (root: byte[]) (entry: EntryRecord) : string =
        entry.Name
        |> Skmv.unseal (Handle.namekey root) Handle.NAME "a secret name is damaged"
        |> Skmv.textof

    let valueof (key: byte[]) (name: string) (entry: EntryRecord) : string =
        entry.Value
        |> Skmv.unseal key (Handle.SECRET + name) ("the value of " + name + " is damaged")
        |> Skmv.textof

    let newentry (root: byte[]) (name: string) (value: string) : EntryRecord =
        let key = Handle.secretkey root name

        { Id = Handle.entryid key
          Name = Skmv.seal (Handle.namekey root) Handle.NAME (Skmv.utf8 name)
          Value = Skmv.seal key (Handle.SECRET + name) (Skmv.utf8 value) }

    member internal _.Make() : unit = turn create

    member _.File = file

    /// The id of the key this handle opens the vault with.
    member _.Key = keyid

    /// Opens the key now, rather than at the first use.
    member _.Open() : KeyInfo =
        turn (fun () ->
            let _, _, now = load ()
            now.Info)

    /// Forgets what the key opened. The next call opens it again.
    member _.Close() : unit = turn (fun () -> opened <- None)

    /// The names that this key can read.
    member _.List() : string list =
        turn (fun () ->
            let vault, _, now = load ()

            match now.Root with
            | Some root -> vault.Entries |> List.map (nameof root) |> List.sort
            | None ->
                now.Info.Grants
                |> List.filter (fun name -> (entryof vault now.Grants[name]).IsSome))

    /// The secret, or none where this key does not reach one.
    member _.Get(name: string) : string option =
        let name = Names.checkname name

        turn (fun () ->
            let vault, _, now = load ()

            keyfor now name
            |> Option.bind (fun key -> entryof vault key |> Option.map (valueof key name)))

    member this.Has(name: string) : bool = (this.Get name).IsSome

    /// Writes a secret. A restricted key writes only what it was granted, and
    /// only where that has a value already.
    member _.Set(name: string, value: string) : unit =
        let name = Names.checkname name

        if isNull value then
            Skmv.fail ("a secret value must be text: " + name)

        turn (fun () ->
            let vault, _, now = load ()

            if not now.Info.Write then
                Skmv.fail ("key " + keyid + " is read-only")

            let entries =
                match keyfor now name with
                | None -> Skmv.fail ("key " + keyid + " was not granted " + name)
                | Some key ->
                    match entryof vault key with
                    | None -> newentry (rootof now ("creating the secret " + name)) name value :: vault.Entries
                    | Some found ->
                        let value = Skmv.seal key (Handle.SECRET + name) (Skmv.utf8 value)

                        vault.Entries
                        |> List.map (fun entry -> if found.Id = entry.Id then { entry with Value = value } else entry)

            Handle.replace file { vault with Entries = entries })

    /// Drops a secret. A master key alone may.
    member _.Remove(name: string) : unit =
        let name = Names.checkname name

        turn (fun () ->
            let vault, _, now = load ()
            let key = Handle.secretkey (rootof now "removing a secret") name

            match entryof vault key with
            | None -> Skmv.fail ("no such secret: " + name)
            | Some found ->
                Handle.replace
                    file
                    { vault with
                        Entries = vault.Entries |> List.filter (fun entry -> found.Id <> entry.Id) })

    /// Every key of the vault. A master key alone may ask.
    member _.Keys() : KeyInfo list =
        turn (fun () ->
            let vault, _, now = load ()
            vault.Keys |> List.map (Handle.infoof (rootof now "listing the keys")))

    /// Makes a restricted key. A master key alone may.
    member _.Grant(spec: GrantSpec) : unit =
        turn (fun () ->
            let vault, _, now = load ()
            let root = rootof now "granting a key"
            Handle.checkid spec.Key "a grant needs a key id"

            if String.IsNullOrEmpty spec.Passphrase then
                Skmv.fail "a grant needs a passphrase"

            if vault.Keys |> List.exists (fun key -> spec.Key = key.Id) then
                Skmv.fail ("key already exists: " + spec.Key)

            let asked = Handle.roundsof (Option.toObj (Option.map box spec.Iterations)) rounds

            Handle.replace
                file
                { vault with
                    Keys = vault.Keys @ [ Handle.newrestricted root spec asked ] })

    /// Drops a key, for every handle that it has open too. A copy of the file
    /// still opens with it, so `Rotate` is what takes a secret back. A master
    /// key alone may.
    member _.Revoke(key: string) : unit =
        turn (fun () ->
            let vault, _, now = load ()
            rootof now "revoking a key" |> ignore

            if keyid = key then
                Skmv.fail ("a key cannot revoke itself: " + key)

            match vault.Keys |> List.filter (fun one -> key <> one.Id) with
            | kept when kept.Length = vault.Keys.Length -> Skmv.fail ("no such key: " + key)
            | kept -> Handle.replace file { vault with Keys = kept })

    /// Seals every secret anew, and drops every key but this one. A master key
    /// alone may.
    member _.Rotate() : unit =
        turn (fun () ->
            let vault, record, now = load ()
            let old = rootof now "rotating the vault"
            let root = Skmv.newkey ()
            let fresh = Handle.newmaster root keyid passphrase (Ok record.Rounds)

            // Each entry as it is, rather than by its name: two that have the
            // same one would be one secret fewer.
            let anew (name: string, entry: EntryRecord) : EntryRecord =
                newentry root name (valueof (Handle.secretkey old name) name entry)

            let entries =
                vault.Entries
                |> List.map (fun entry -> nameof old entry, entry)
                |> List.sortBy fst
                |> List.map anew

            Handle.replace file { Keys = [ fresh ]; Entries = entries }

            opened <-
                Some
                    { now with
                        Root = Some root
                        Ring = fresh.Ring })

    /// Puts this key under another passphrase, which this handle goes on with.
    /// It keeps its rounds where none are stated, or 0.
    member _.Rekey(newphrase: string, ?iterations: int) : unit =
        if String.IsNullOrEmpty newphrase then
            Skmv.fail "a rekey needs a passphrase"

        let asked = defaultArg iterations 0

        if asked < 0 then
            Skmv.fail "rekey iterations must be a whole number from 1 to 4294967295"

        turn (fun () ->
            let vault, record, now = load ()
            let salt = Skmv.newsalt ()
            let rounds = if 0 = asked then record.Rounds else uint32 asked

            // The ring as it is, so that the key can do what it could before.
            let ring =
                Handle.openring passphrase record
                |> Skmv.seal (Skmv.stretch newphrase salt rounds) (Handle.RING + keyid)

            let fresh =
                { record with
                    Salt = salt
                    Rounds = rounds
                    Ring = ring }

            Handle.replace
                file
                { vault with
                    Keys = vault.Keys |> List.map (fun key -> if keyid = key.Id then fresh else key) }

            passphrase <- newphrase
            opened <- Some { now with Ring = ring })

/// The mini vault: every secret of a project, sealed in one file.
module MiniVault =

    /// The PBKDF2 rounds of a key for which none are stated.
    [<Literal>]
    let ITERATIONS = 210000

    /// The id of the key that a vault is opened with where none is stated.
    [<Literal>]
    let MASTERKEY = "master"

    /// What the plugin exports the vault as, beside its provider.
    [<Literal>]
    let VAULT_EXPORT = "vault"

    /// A handle on a vault file.
    let openvault (options: VaultOptions) : Vault =
        let keyid = if String.IsNullOrEmpty options.Key then MASTERKEY else options.Key
        let asked = Option.toObj (Option.map box options.Iterations)
        Vault(options.File, keyid, options.Passphrase, Handle.roundsof asked (Ok(uint32 ITERATIONS)), options.Create)

    /// Makes a vault file, and gives a handle on its master key. Refuses a file
    /// that is there already.
    let createvault (options: VaultOptions) : Vault =
        let vault = openvault options
        vault.Make()
        vault

    /// A vault as a provider.
    let providerof (vault: Vault) : Provider =
        { Lookup = vault.Get
          Describe = fun () -> "minivault:" + vault.File }

    let private vaultof' (spec: ProviderSpec) : Vault =
        let word (key: string) =
            match prop spec key with
            | :? string as text -> text
            | _ -> ""

        let keyid = if truthy (prop spec "vaultkey") then word "vaultkey" else MASTERKEY
        let rounds = Handle.roundsof (prop spec "iterations") (Ok(uint32 ITERATIONS))
        Vault(word "file", keyid, word "passphrase", rounds, true.Equals(prop spec "create"))

    /// The provider that a spec states.
    let provider (spec: ProviderSpec) : Provider = providerof (vaultof' spec)

    let plugin: Definition =
        { Definition.Named "minivault" with
            Define =
                fun inst ->
                    let vault = Providers.build inst vaultof'
                    inst.Export(Providers.PROVIDER_EXPORT, providerof vault)
                    inst.Export(VAULT_EXPORT, vault) }

    /// The vault behind a store of a chain. With no store named, that of the
    /// only one, and two raise `plugin_export_ambiguous`.
    let vaultof (secrets: Sekreto) (store: string option) : Vault =
        let host = secrets.Host()

        let ref, named =
            match store with
            | None -> Some "minivault", ""
            | Some name ->
                let ref = if "minivault" = name then name else Plugin.formatref "minivault" name
                (if (host.Instance ref).IsSome then Some ref else None), " named " + name

        match ref |> Option.map (fun ref -> host.Exports(ref + "/" + VAULT_EXPORT)) with
        | Some(:? Vault as vault) -> vault
        | _ -> Skmv.fail ("no minivault store" + named + " in this chain")
