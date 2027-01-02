// ProjectName SDK feature: binary, plugin digest - SHA-256 and SHA-512, fed chunk by
// chunk and read once as base64. MD5 is not one.

namespace ProjectNameSdk.Feature

open System
open System.Security.Cryptography

[<RequireQualifiedAccess>]
module internal BinaryDigest =
    let private hasher (algorithm: string) : IHasher =
        let hash =
            IncrementalHash.CreateHash(
                if "sha-512" = algorithm then
                    HashAlgorithmName.SHA512
                else
                    HashAlgorithmName.SHA256
            )

        { new IHasher with
            member _.Update chunk = hash.AppendData chunk
            member _.Digest() = Convert.ToBase64String(hash.GetHashAndReset()) }

    let plugin = Digests hasher
