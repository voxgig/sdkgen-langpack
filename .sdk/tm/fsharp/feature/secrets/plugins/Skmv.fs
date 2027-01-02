namespace Voxgig.Sekreto.Plugins

open System
open System.Buffers.Binary
open System.Security.Cryptography
open System.Text
open Voxgig.Sekreto

/// A text that AES-256-GCM sealed: its nonce, and the cipher text with the tag
/// at its end.
type internal Sealed = { Iv: byte[]; Blob: byte[] }

/// A key: the ring is what it can reach, under its passphrase, and the meta is
/// what a master reads of it.
type internal KeyRecord =
    { Id: string
      Salt: byte[]
      Rounds: uint32
      Ring: Sealed
      Meta: Sealed }

/// A secret. Its id comes from its own key, so the file shows no name.
type internal EntryRecord =
    { Id: byte[]
      Name: Sealed
      Value: Sealed }

type internal VaultFile =
    { Keys: KeyRecord list
      Entries: EntryRecord list }

/// The vault file: how it is sealed, and how it is laid out.
module internal Skmv =

    let private MAGIC = "SKMV"B
    let private FORMAT = 1uy
    let private PBKDF2 = 1uy
    let private AESGCM = 1uy
    let private KEYLEN = 32
    let private IVLEN = 12
    let private TAGLEN = 16
    let private SALTLEN = 16

    let fail (why: string) : 'never = Value.fail ("minivault: " + why)

    let utf8 (text: string) : byte[] = Encoding.UTF8.GetBytes text
    let textof (bytes: byte[]) : string = Encoding.UTF8.GetString bytes

    let newkey () : byte[] = RandomNumberGenerator.GetBytes KEYLEN
    let newsalt () : byte[] = RandomNumberGenerator.GetBytes SALTLEN

    let derive (key: byte[]) (label: string) : byte[] = HMACSHA256.HashData(key, utf8 label)

    let unusable (count: string) : 'never = fail ("unusable round count: " + count)

    let stretch (passphrase: string) (salt: byte[]) (rounds: uint32) : byte[] =
        if 0u = rounds || uint32 Int32.MaxValue < rounds then
            unusable (string rounds)

        Rfc2898DeriveBytes.Pbkdf2(utf8 passphrase, salt, int rounds, HashAlgorithmName.SHA256, KEYLEN)

    /// Sealed for one place, so that it cannot be moved to another.
    let seal (key: byte[]) (place: string) (plain: byte[]) : Sealed =
        let iv = RandomNumberGenerator.GetBytes IVLEN
        let body: byte[] = Array.zeroCreate plain.Length
        let tag: byte[] = Array.zeroCreate TAGLEN
        use gcm = new AesGcm(key, TAGLEN)
        gcm.Encrypt(iv, plain, body, tag, utf8 place)
        { Iv = iv; Blob = Array.append body tag }

    /// A tag that does not fit is all there is to see, whether the key is wrong
    /// or the file is damaged, so `what` has to say both.
    let unseal (key: byte[]) (place: string) (what: string) (value: Sealed) : byte[] =
        let size = value.Blob.Length - TAGLEN

        if size < 0 || IVLEN <> value.Iv.Length then
            fail (what + ": truncated")

        let plain: byte[] = Array.zeroCreate size

        try
            use gcm = new AesGcm(key, TAGLEN)
            gcm.Decrypt(value.Iv, value.Blob[.. size - 1], value.Blob[size..], plain, utf8 place)
        with _ ->
            fail what

        plain

    type private Reader(bytes: byte[]) =
        let mutable at = 0

        member _.Take(size: uint32) : byte[] =
            if uint32 (bytes.Length - at) < size then
                fail "the vault file is truncated"

            let start = at
            at <- at + int size
            bytes[start .. at - 1]

        member this.Byte() : byte = (this.Take 1u)[0]
        member this.Count() : uint32 = BinaryPrimitives.ReadUInt32BigEndian(this.Take 4u)
        member this.Small() : byte[] = this.Take(uint32 (this.Byte()))
        member this.Large() : byte[] = this.Take(this.Count())

        member this.Sealed() : Sealed =
            let iv = this.Small()
            { Iv = iv; Blob = this.Large() }

        member _.AtEnd = at = bytes.Length

    let read (bytes: byte[]) : VaultFile =
        let from = Reader bytes

        if MAGIC <> from.Take 4u then
            fail "not a vault file"

        let version = from.Byte()

        if FORMAT <> version then
            fail ("unsupported format version: " + string version)

        let kdf = from.Byte()
        let cipher = from.Byte()

        if PBKDF2 <> kdf || AESGCM <> cipher then
            fail ("unsupported kdf or cipher: " + string kdf + "/" + string cipher)

        from.Byte() |> ignore

        let keys: KeyRecord list =
            [ for _ in 1u .. from.Count() do
                  let id = textof (from.Small())
                  let salt = from.Small()
                  let rounds = from.Count()
                  let ring = from.Sealed()

                  { Id = id
                    Salt = salt
                    Rounds = rounds
                    Ring = ring
                    Meta = from.Sealed() } ]

        let entries: EntryRecord list =
            [ for _ in 1u .. from.Count() do
                  let id = from.Small()
                  let name = from.Sealed()

                  { Id = id
                    Name = name
                    Value = from.Sealed() } ]

        if not from.AtEnd then
            fail "the vault file has trailing bytes"

        { Keys = keys; Entries = entries }

    let write (vault: VaultFile) : byte[] =
        let count (value: int) : byte[] =
            [| byte (value >>> 24); byte (value >>> 16); byte (value >>> 8); byte value |]

        let small (bytes: byte[]) = Array.append [| byte bytes.Length |] bytes
        let large (bytes: byte[]) = Array.append (count bytes.Length) bytes
        let both (value: Sealed) = Array.append (small value.Iv) (large value.Blob)

        // In the order of their ids, which says nothing of when each was written.
        let entries = vault.Entries |> List.sortBy (fun entry -> Convert.ToHexString entry.Id)

        Array.concat
            [ MAGIC
              [| FORMAT; PBKDF2; AESGCM; 0uy |]
              count vault.Keys.Length
              for key in vault.Keys do
                  small (utf8 key.Id)
                  small key.Salt
                  count (int key.Rounds)
                  both key.Ring
                  both key.Meta
              count entries.Length
              for entry in entries do
                  small entry.Id
                  both entry.Name
                  both entry.Value ]
