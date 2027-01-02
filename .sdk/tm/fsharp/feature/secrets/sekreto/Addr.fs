namespace Voxgig.Sekreto

open System

/// Which addresses a credential may be sent to.
module Addr =

    // Only these three end it. A client that ends it sooner dials a host that
    // is a part of the one read here.
    let private authorityof (addr: string) (start: int) : string =
        match addr.IndexOfAny([| '/'; '?'; '#' |], start) with
        | -1 -> addr.Substring start
        | stop -> addr.Substring(start, stop - start)

    /// The address, with a user and a password in it hidden.
    let safeaddr (addr: string) : string =
        match addr.IndexOf("://", StringComparison.Ordinal) with
        | -1 -> addr
        | mark ->
            let start = mark + 3

            match (authorityof addr start).LastIndexOf '@' with
            | -1 -> addr
            | at -> addr.Substring(0, start) + "[redacted]" + addr.Substring(start + at)

    /// Refuses what is not https, unless it is http to this machine.
    let checkaddr (addr: string) : unit =
        let schemed (scheme: string) = addr.StartsWith(scheme, StringComparison.Ordinal)
        let secure = schemed "https://"

        if not (secure || schemed "http://") then
            fail ("not an http(s) address: " + safeaddr addr)

        let authority = authorityof addr (if secure then 8 else 7)

        if authority.Contains '@' then
            fail ("refusing an address with embedded credentials: " + safeaddr addr)

        let literal = authority.StartsWith '['

        if literal && not (authority.Contains ']') then
            fail ("not a valid http(s) address: " + safeaddr addr)

        if not secure then
            let host =
                if literal then
                    authority.Substring(0, authority.IndexOf ']' + 1)
                else
                    (authority.Split ':')[0]

            match host.ToLowerInvariant() with
            | "localhost"
            | "127.0.0.1"
            | "[::1]" -> ()
            | _ -> fail ("refusing to send a token in plaintext to " + safeaddr addr + " (use https)")
