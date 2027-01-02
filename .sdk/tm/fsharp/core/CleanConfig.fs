// ProjectName SDK - what the clean utility masks by, which the context holds.

namespace ProjectNameSdk

open System
open System.Collections.Generic

/// The clean options, as they are read.
[<NoEquality; NoComparison>]
type internal CleanRules =
    { Active: bool
      Keys: string list
      Mask: string
      Hint: int
      Min: int }

/// The links that a call holds, in every form each travels in: the URLs sorted,
/// each with the place of the longest other that it begins with, and the ones
/// that name no host, which are told by standing alone.
[<AllowNullLiteral; Sealed>]
type internal CleanLinks(held: string seq, alone: HashSet<string>) =
    let urls = Array.ofSeq held
    let inner = Array.create urls.Length -1

    do
        Array.Sort(urls, StringComparer.Ordinal)

        for at in 0 .. urls.Length - 1 do
            let mutable other = at - 1

            while -1 < other && not (urls[at].StartsWith(urls[other], StringComparison.Ordinal)) do
                other <- inner[other]

            inner[at] <- other

    static member val None = CleanLinks([], HashSet())
    member _.Urls = urls
    member _.Inner = inner
    member _.Alone = alone

/// The registry of a client's secrets, beside the options rather than in them.
/// Features register values and names later than the options are read, while requests
/// on other threads clean, so a registration sets a new list.
[<AllowNullLiteral; Sealed>]
type internal CleanConfig(given: CleanRules) =
    [<VolatileField>]
    let mutable rules = given

    [<VolatileField>]
    let mutable values: string list = []

    let registering = obj ()

    member _.Rules = rules
    member _.Values = values

    member _.Register(add: string list -> string list) : unit =
        lock registering (fun () -> values <- add values)

    member _.RegisterKey(key: string) : unit =
        lock registering (fun () -> rules <- { rules with Keys = rules.Keys @ [ key ] })
