// ProjectName SDK feature: cache - keeps the answers of the requests that only read,
// for as long as the server lets it, and drops what a write may have changed. A key
// holds a digest of the request's headers, so no call gets what another credential
// was answered.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open ProjectNameSdk
open ProjectNameSdk.Util
open Voxgig.Struct

/// An answer without its body, and the body as its text, or as the values that its
/// json gave where the text does not give the same.
[<NoEquality; NoComparison>]
type private Kept =
    { Answer: (string * obj) list
      Headers: Props
      Text: string option
      Values: obj option }

[<NoEquality; NoComparison>]
type private CacheEntry =
    { Key: string
      Expiry: int64
      Scope: string
      Size: int64
      Kept: Kept }

type CacheFeature() =
    inherit BaseFeature(Name = "cache")

    static let maxAge =
        Regex(@"^max-age\s*=\s*""?([0-9]+)""?\z", RegexOptions.CultureInvariant)

    static let isUnder (scope: string) (path: string) =
        scope = path || scope.StartsWith(path + "/", StringComparison.Ordinal)

    /// A URL without its query.
    static let scopeOf (url: string) : string =
        let ending = url.IndexOfAny [| '?'; '#' |]
        (if ending < 0 then url else url.Substring(0, ending)).TrimEnd '/'

    /// The path above a scope, and never the host's.
    static let above (scope: string) : string =
        let scheme = scope.IndexOf("://", StringComparison.Ordinal)
        let root = if scheme < 0 then 0 else scope.IndexOf('/', scheme + 3)
        if root < 0 then scope else scope.Substring(0, max root (scope.LastIndexOf '/'))

    /// How long an answer may be kept: the `ttl`, within what its Cache-Control says.
    static let lifetime (headers: obj) (ttl: float) : float =
        let directives =
            (Response.HeaderValue(headers, "cache-control") |> lower).Split ',' |> List.ofArray |> List.map _.Trim()

        if directives |> List.exists (fun one -> List.contains one [ "no-store"; "private"; "no-cache" ]) then
            0.0
        else
            (ttl, directives)
            ||> List.fold (fun life directive ->
                match maxAge.Match directive with
                | age when age.Success -> min life (float age.Groups[1].Value * 1000.0)
                | _ -> life)

    /// Whether two bodies are the same in kind, in value and in order. What the SDK's
    /// own reader never gives is not the same.
    static let rec isAlike (one: obj) (two: obj) : bool =
        match one, two with
        | null, null -> true
        | (:? Props as one), (:? Props as two) ->
            one.Comparer = two.Comparer
            && one.Count = two.Count
            && Seq.forall2 (fun (a, x) (b, y) -> a = b && isAlike x y) (pairs one) (pairs two)
        | (:? Items as one), (:? Items as two) -> one.Count = two.Count && Seq.forall2 isAlike one two
        | (:? double as one), (:? double as two) ->
            BitConverter.DoubleToInt64Bits one = BitConverter.DoubleToInt64Bits two
        | (:? string as one), (:? string as two) -> one = two
        | (:? int64 as one), (:? int64 as two) -> one = two
        | (:? bool as one), (:? bool as two) -> one = two
        | _ -> false

    static let jsonOf (answer: Props) : (unit -> obj) option =
        match held "json" answer with
        | :? (unit -> obj) as json -> Some json
        | _ -> None

    /// A body of one answer's own.
    static let bodyOf (kept: Kept) : obj =
        match kept with
        | { Values = Some values } -> copied values
        | { Text = Some text } -> jsonOrNull text
        | _ -> null

    /// An answer as its transport would give it: a body that was not read as text is
    /// bytes, so a replay offers no text that the first did not.
    static let replay (kept: Kept) (data: obj) : obj =
        mapOf
            [ yield! kept.Answer
              "headers", shallow kept.Headers

              match kept with
              | { Text = Some text; Values = None } ->
                  "body", text
                  "json", TextJson(text, data)
              | { Text = Some text } ->
                  "body", text
                  "json", box (fun () -> data)
              | _ -> "json", box (fun () -> data) ]

    let gate = obj ()
    let secret = RandomNumberGenerator.GetBytes 32
    let store = Dictionary<string, LinkedListNode<CacheEntry>>()

    // The oldest first.
    let order = LinkedList<CacheEntry>()
    let mutable options = Props()
    let mutable methods: string list = []
    let mutable now: unit -> int64 = fun () -> 0L
    let mutable most = 0
    let mutable size = 0L
    let mutable hit = 0
    let mutable miss = 0
    let mutable bypass = 0

    /// None where the store may hold no entry.
    let sizeMax () : float =
        if most < 1 then
            -1.0
        else
            foptNum (asProps (held "size" options)) "max" 33554432.0

    let passBy () : unit = lock gate (fun () -> bypass <- bypass + 1)

    let drop (key: string) : unit =
        match store.TryGetValue key with
        | true, node ->
            store.Remove key |> ignore
            order.Remove node
            size <- size - node.Value.Size
        | _ -> ()

    let put (entry: CacheEntry) : unit =
        drop entry.Key

        while 0 < store.Count && (most <= store.Count || sizeMax () < float (size + entry.Size)) do
            drop order.First.Value.Key

        store[entry.Key] <- order.AddLast entry
        size <- size + entry.Size

    /// What stands under a changed path, and the list that it stands in.
    let invalidate (url: string) : unit =
        let path = scopeOf url
        let list = above path

        lock gate (fun () ->
            for entry in List.ofSeq order do
                if isUnder entry.Scope path || entry.Scope = list then
                    drop entry.Key)

    /// The values are in no key, and a header that a feature writes anew for each call
    /// is no part of the request.
    let digest (ctx: Context) (headers: Props) : string =
        let percall = textsIn (held "percall" ctx.Out)

        let lines =
            [ for name, value in pairs (headers |> orElse Props) do
                  if not (isNull value || List.contains name percall) then
                      lower name, headerText name value ]
            |> List.sort
            |> List.map (fun (name, value) -> name + ":" + value + "\n")

        HMACSHA256.HashData(secret, Encoding.UTF8.GetBytes(String.Concat lines))
        |> Convert.ToHexString

    /// An answer whose body may be read and kept. One that declares another type than
    /// JSON, or is too long, is passed on unread, and so is one that says when to ask
    /// again.
    let isStorable (answer: Props) : bool =
        let header (name: string) = Response.HeaderValue(held "headers" answer, name)

        let isRead =
            match held "body" answer with
            | :? string as text -> float text.Length <= sizeMax ()
            | :? IO.Stream -> (jsonOf answer).IsSome
            | _ -> true

        match fresStatus answer with
        | Some status when 200 <= status && status < 300 ->
            not (202 = status && "" <> header "retry-after")
            && not (isTrue (held "unreadable" answer))
            && ("" = header "content-type" || isJsonMedia (header "content-type"))
            && isRead
        | _ -> false

    /// The answer as it is kept, and the body of this one.
    let keep (answer: Props) (given: obj) (isUnread: bool) : Kept * obj =
        let text = held "body" answer |> textOr null |> Option.ofObj

        let kept =
            { Answer =
                [ for name in [ "status"; "statusText"; "url" ] do
                      match held name answer with
                      | null -> ()
                      | value -> name, value
                  "body",
                  (if Response.HasBody answer then
                       box (Encoding.UTF8.GetBytes "not-used")
                   else
                       null) ]
              Headers = mapOf [ for name, value in pairs (asProps (held "headers" answer)) -> lower name, value ]
              Text = text
              Values = None }

        if isUnread then
            kept, given
        else
            match text |> Option.map jsonOrNull with
            | Some read when isAlike read given -> kept, read
            | _ ->
                let kept = { kept with Values = Some(copied given) }
                kept, bodyOf kept

    let sizeOf (kept: Kept) : int64 =
        let text = kept.Text |> Option.defaultValue ""
        let values = kept.Values |> Option.map (fun values -> StructUtils.jsonify (values, 0)) |> Option.defaultValue ""
        int64 text.Length + int64 values.Length

    /// The answer of a request that the store had none for.
    let fresh (key: string) (at: int64) (url: string) (answer: obj) : obj =
        let map = asProps answer

        let life =
            if isNull map || not (isStorable map) then
                0.0
            else
                lifetime (held "headers" map) (foptNum options "ttl" 5000.0)

        if life <= 0.0 then
            passBy ()
            answer
        else
            let isUnread = TextJson.IsUnread map

            let read () : obj =
                match jsonOf map with
                | Some json when Response.HasBody map -> json ()
                | _ -> null

            match fattempt read with
            | Error err ->
                // The operation meets the failure as it would without the cache.
                passBy ()
                let failed = shallow map
                failed["json"] <- box (fun () -> (fsettle (Error err): obj))
                failed
            | Ok given ->
                // No one reads what the replay stands in for.
                if not (Response.HasBody map) then
                    release map

                let kept, data = keep map given isUnread

                let entry =
                    { Key = key
                      Expiry = at + int64 (min life 1e15)
                      Scope = scopeOf url
                      Size = sizeOf kept
                      Kept = kept }

                lock gate (fun () ->
                    if sizeMax () < float entry.Size then
                        bypass <- bypass + 1
                    else
                        put entry
                        miss <- miss + 1)

                replay kept data

    let through (inner: Context -> string -> Props -> obj) (ctx: Context) (url: string) (fetchdef: Props) : obj =
        let method = methodOf fetchdef
        let send () = inner ctx url fetchdef

        if not (List.contains method methods) then
            if "GET" = method || "HEAD" = method then
                send ()
            else
                try
                    send ()
                finally
                    invalidate url
        // A link to a file is good for a while, and may be good once: a stored one would
        // answer the call that asks for a fresh one.
        elif not (isNull (prop "links" ctx.Point)) then
            passBy ()
            send ()
        else
            let headers = digest ctx (asProps (held "headers" fetchdef))
            let key = $"{method} {url} {headers}"
            let at = now ()

            let found =
                lock gate (fun () ->
                    match store.TryGetValue key with
                    | true, node when at < node.Value.Expiry ->
                        hit <- hit + 1
                        Some node.Value.Kept
                    | _ ->
                        drop key
                        None)

            match found with
            | Some kept -> replay kept (bodyOf kept)
            | None -> fresh key at url (send ())

    /// How many requests the store answered, how many answers it took, and how many
    /// went past it.
    member _.Hit = hit
    member _.Miss = miss
    member _.Bypass = bypass

    /// The size of the bodies that it holds, in characters.
    member _.Size = size

    override this.Init(ctx, given) =
        options <- given
        methods <- foptStrList given "methods" |> Option.defaultValue [ "GET" ] |> List.map upper
        most <- foptInt given "max" 256
        now <- foptNow this.Name given

        let inner = ctx.Utility.Fetcher

        ctx.Utility.Fetcher <-
            fun ctx url fetchdef ->
                // A request to another origin is not the API's to keep.
                if (bareOf ctx url fetchdef).IsSome then
                    inner ctx url fetchdef
                else
                    through inner ctx url fetchdef
