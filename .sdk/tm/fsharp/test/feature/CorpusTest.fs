// ProjectName SDK test: the corpus of features and options that every target's tests
// run, here by clients of this SDK: its generated config, its own constructor and an
// operation of an entity, with the transport alone scripted. A case names no entity:
// its tokens stand for operations that this SDK was seen to complete.

module ProjectNameSdk.Test.CorpusTest

open System
open System.Collections
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open System.Threading
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots

let private family (name: string) : Props =
    File.ReadAllText testJson |> readJson |> prop name |> asProps |> orElse Props

let private featureFamily = family "feature"
let private optionFamily = family "option"

let private casesOf (family: Props) (name: string) : Props list =
    mapsIn (propAt [ name; "basic"; "set" ] family)

/// The names of a case's features, in its list or its map.
let private featuresIn (given: obj) : string list =
    match given with
    | :? Props as map -> List.ofSeq map.Keys
    | _ -> [ for item in mapsIn given -> textOf (held "name" item) ]

// Operations.

/// An operation of this SDK, and the path of the request that it was seen to send.
type private Op =
    { Entity: string
      Name: string
      Path: string }

    member this.Key = this.Entity + "." + this.Name

let private pointsOf (op: Op) : Props list = Slots.pointsOf op.Entity op.Name

/// A request as the transport was given it.
[<NoEquality; NoComparison>]
type private Sent = { Url: string; Fetch: Props; At: int64 }

/// A transport that answers each request with the next of its replies, and then with
/// the last.
type private Script(replies: Props list) =
    let sent = List<Sent>()
    let clock = Stopwatch.StartNew()

    member _.Sent: Sent list = lock sent (fun () -> List.ofSeq sent)

    member _.Answer (url: string) (fetchdef: Props) : obj =
        let request = { Url = url; Fetch = fetchdef; At = clock.ElapsedMilliseconds }

        let count =
            lock sent (fun () ->
                sent.Add request
                sent.Count)

        let reply = replies[min count replies.Length - 1]
        let signal = signalOf fetchdef

        match held "delay" reply with
        | null -> ()
        | delay ->
            if signal.WaitHandle.WaitOne(toInt delay) then
                raise (OperationCanceledException signal)

        if isTrue (held "throw" reply) then
            failwith "scripted transport failure"

        let status = if isNull (held "status" reply) then 200 else toInt (held "status" reply)
        let body = if reply.ContainsKey "body" then reply["body"] else Props()

        let json () : obj =
            if isTrue (held "cut" reply) then
                raise (IOException "terminated")

            copied body

        mapOf
            [ "status", status
              "statusText", (if status < 400 then "OK" else "ERR")
              "headers", held "headers" reply |> orElse (fun () -> Props())
              "body", "not-used"
              "json", box json ]

let private scriptOf (replies: obj) : Script =
    match mapsIn replies with
    | [] -> Script [ Props() ]
    | replies -> Script replies

// Clients.

/// Each feature of a case's `extend` list becomes one of that name whose stages do
/// nothing.
let private extend (options: Props) : unit =
    let path = pathOf "extend"

    match SdkOption.walk path options with
    | :? Items as list ->
        let added =
            [ for item in list do
                  match held "name" (asProps item) with
                  | :? string as name -> box (BaseFeature(Name = name))
                  | _ -> item ]

        place options path (listOf added)
    | _ -> ()

/// A live client is refused without a server variable that its base names and the API
/// leaves empty, so each that a case leaves out has a value.
let private serverVariables (options: Props) : unit =
    if isFalse (SdkOption.walk (pathOf "test.active") options) then
        let own = held "options" config

        let at (path: string) =
            SdkOption.walk path options |> orElse (fun () -> SdkOption.walk path own) |> textOf

        for name in Regex.Matches(at (pathOf "base"), @"\{([A-Za-z0-9_]+)\}") do
            let name = name.Groups[1].Value
            let path = pathOf "server.variable" + "." + name

            if "" = at path then
                place options path ("test-" + name)

/// A case's features, and off what it does not name: the mock, whose place its script
/// takes, and each that the project starts for every client.
let private features (options: Props) (given: obj) : unit =
    let isMap = given :? Props
    let named = featuresIn given
    let root = pathOf "feature"
    let off = Props()

    for name in (asProps (held "feature" config) |> orElse Props).Keys do
        let runs = if "test" = name then not isMap else turnedOn (Props()) name

        if runs && not (List.contains name named) then
            let path = pathOf ("feature." + name + ".active")

            if path.StartsWith(root + "." + name + ".", StringComparison.Ordinal) then
                place off (path.Substring(root.Length + 1)) false
            else
                place options path false

    if isMap then
        place options root (over (asProps given) off)
    else
        let silenced = [ for kv in off -> over (mapOf [ "name", kv.Key ]) (asProps kv.Value) |> box ]
        place options root (listOf (itemsIn given @ silenced))

/// The client of a case, in test mode unless its options say otherwise.
let private clientOf (kase: Props) (answer: string -> Props -> obj) : ProjectNameSDK =
    let options, given = Props(), Props()
    place options (pathOf "test.active") true

    for name, value in pairs (asProps (held "options" kase)) do
        place given name value

    extend given

    for kv in given do
        options[kv.Key] <- kv.Value

    serverVariables options
    features options (held "feature" kase)
    let fetcher (_: Context) (url: string) (fetchdef: Props) : obj = answer url fetchdef
    place options (pathOf "utility") (mapOf [ "fetcher", box fetcher ])

    // Outside test mode each required option is set, but the one that a refusal names.
    let left = Regex.Match(textOf (held "refused" kase), @"the (\S+) option is required").Groups[1].Value
    ProjectNameSDK(pairs (filled [ left ] options))

let private entityIn (client: ProjectNameSDK) (op: Op) : ProjectNameEntityBase =
    match entityOf client op.Entity with
    | Some entity -> entity
    | None -> failwith $"no accessor of this client answers {op.Key}"

// What the tokens stand for.

/// Every operation of this SDK, its lists and loads first.
let private declared =
    lazy
        (let known = entitiesOf (clientOf (Props()) (scriptOf null).Answer) |> List.map _.GetName()

         [ for entity, held in pairs (asProps (held "entity" config)) do
               if List.contains entity known then
                   for name, _ in pairs (asProps (prop "op" held)) do
                       { Entity = entity; Name = name; Path = "" } ]
         |> List.sortBy (fun op ->
             let order = List.tryFindIndex ((=) op.Name) [ "list"; "load" ]
             Option.defaultValue 2 order, op.Key))

/// The path and the query of a URL, which may be a path alone.
let private placeOf (url: string) : string * (string * string) list =
    let text (part: string) = Uri.UnescapeDataString(part.Replace('+', ' '))
    let url = (url.Split '#')[0]
    let path, query = match url.IndexOf '?' with -1 -> url, "" | at -> url.Substring(0, at), url.Substring(at + 1)

    Regex.Replace(path, "^[a-z]+://[^/]*", ""),
    [ for pair in query.Split '&' do
          if "" <> pair then
              match pair.IndexOf '=' with
              | -1 -> text pair, ""
              | at -> text (pair.Substring(0, at)), text (pair.Substring(at + 1)) ]

/// The method and the path of the request that an operation sends with no feature on.
/// None where it does not complete, as one that needs an argument does not.
let private requestOf (op: Op) (args: (string * obj) list) : (string * string) option =
    let script = scriptOf null

    try
        operate (entityIn (clientOf (Props()) script.Answer) op) op.Name args |> ignore

        script.Sent
        |> List.tryHead
        |> Option.map (fun sent -> textOf (held "method" sent.Fetch), (fst (placeOf sent.Url)).TrimEnd '/')
    with _ ->
        None

/// What some features act on: of each `ops` option and each `methods` option the
/// names, and the one kind of list that the cases of paging and of streaming script.
type private Acts =
    { Ops: string list list
      Methods: string list list
      Numbered: bool
      Whole: bool }

let private actsOf (features: string list) : Acts =
    let named (key: string) =
        [ for name in features do
              match propAt [ "feature"; name; "options"; key ] config with
              | :? Items as names -> [ for name in names -> textOf name ]
              | _ -> () ]

    { Ops = named "ops"
      Methods = named "methods"
      Numbered = List.contains "paging" features && carries "paging"
      Whole = List.contains "streaming" features && carries "streaming" }

/// Whether each endpoint of an operation is asked for by page number, and has the
/// parts of a page where the cases of paging script them.
let private isNumbered (op: Op) : bool =
    pointsOf op
    |> List.forall (fun point ->
        let at (part: string) = (textOf (propAt [ "transform"; "page"; part ] point)).Replace("`", "")
        let args = mapsIn (propAt [ "args"; "query" ] point)
        let query = [ for arg in args do yield! [ held "name" arg; held "orig" arg ] ] |> List.map textOf
        let body = itemsIn (prop "fields" point) |> List.map textOf

        not (isText "graphql" (prop "kind" point))
        && "" = at "cursor"
        && List.contains (at "next") [ ""; "body.next" ]
        && List.contains (at "more") [ ""; "body.has_more" ]
        && not (List.contains "page" body || List.contains "cursor" body)
        && (List.contains "page" query || not (List.contains "cursor" query)))

/// Whether each endpoint answers with its records alone, and not under a field.
let private isWhole (op: Op) : bool =
    pointsOf op
    |> List.forall (fun point -> List.contains (textOf (propAt [ "transform"; "res" ] point)) [ ""; "`body`" ])

/// So many operations that these features act on, and that complete.
let private usable (want: int) (acts: Acts) (fits: Op -> bool) : Op list =
    declared.Value
    |> Seq.filter (fun op ->
        acts.Ops |> List.forall (List.contains op.Name)
        && (not acts.Numbered || isNumbered op)
        && (not acts.Whole || isWhole op))
    |> Seq.choose (fun op ->
        match requestOf op [] with
        | Some(verb, path) when acts.Methods |> List.forall (List.contains verb) -> Some { op with Path = path }
        | _ -> None)
    |> Seq.filter fits
    |> Seq.truncate want
    |> List.ofSeq

let private found = Dictionary<Acts, Op list>()

let private acting (features: string list) : Op list =
    let acts = actsOf features

    match found.TryGetValue acts with
    | true, ops -> ops
    | _ ->
        let ops = usable 2 acts (fun _ -> true)
        found[acts] <- ops
        ops

/// Whether a write to one path drops what a cache holds of another: the same path, one
/// below it, or its parent.
let private drops (write: string) (path: string) : bool =
    path = write
    || path.StartsWith(write + "/", StringComparison.Ordinal)
    || path = write.Substring(0, max 0 (write.LastIndexOf '/'))

/// A read and a write of one entity, and a write of it that names an item. With a
/// cache, each write drops the read.
type private Pair =
    { Read: Op
      Write: Op
      OfItem: Op option }

let private itemArgs: (string * obj) list = [ "id", "corpus-item" ]

let private usablePair (cached: bool) : Pair option =
    let fits (read: Op) (path: string) = not cached || drops path read.Path
    let reads = List<Op>()

    let ofItem (read: Op) =
        declared.Value
        |> List.filter (fun op -> op.Entity = read.Entity && List.contains op.Name [ "update"; "patch"; "remove" ])
        |> List.tryFind (fun op ->
            match requestOf op itemArgs with
            | Some(verb, path) -> "GET" <> verb && fits read path
            | None -> false)

    declared.Value
    |> List.tryPick (fun op ->
        let reading = "list" = op.Name || "load" = op.Name
        let own = reads |> Seq.filter (fun read -> read.Entity = op.Entity) |> List.ofSeq

        if not reading && own.IsEmpty then
            None
        else
            match requestOf op [] with
            | Some(verb, path) when reading && "GET" = verb ->
                reads.Add { op with Path = path }
                None
            | Some(verb, path) when not reading && "GET" <> verb ->
                own
                |> List.tryFind (fun read -> fits read path)
                |> Option.map (fun read ->
                    { Read = read
                      Write = { op with Path = path }
                      OfItem = ofItem read })
            | _ -> None)

let private plainPair = lazy (usablePair false)
let private cachedPair = lazy (usablePair true)

/// An operation with an action each of whose endpoints needs a field, and the action.
let private action =
    lazy
        (declared.Value
         |> List.tryPick (fun op ->
             let points = pointsOf op
             let actionOf (point: Props) = textOf (propAt [ "select"; "$action" ] point)

             let isNeedy (name: string) =
                 points
                 |> List.filter (actionOf >> (=) name)
                 |> List.forall (propAt [ "select"; "exist" ] >> itemsIn >> List.isEmpty >> not)

             if points.Length < 2 then
                 None
             else
                 points
                 |> List.map actionOf
                 |> List.tryFind (fun name -> "" <> name && isNeedy name)
                 |> Option.map (fun name -> op, name)))

/// An operation whose one endpoint declares a response type beside its first, and that
/// type.
let private alternative =
    lazy
        (declared.Value
         |> List.tryPick (fun op ->
             match pointsOf op with
             | [ point ] ->
                 match mapsIn (propAt [ "response"; "alternatives" ] point) with
                 | first :: _ when "" <> textOf (held "media" first) && (requestOf op []).IsSome ->
                     Some(op, textOf (held "media" first))
                 | _ -> None
             | _ -> None))

/// An entity, and the slot of it that the cases of binary drive: the first, by entity and
/// then by name, that is both read and written, neither with an argument outside its path.
let private slot =
    lazy
        (let isPlain (point: Props) =
             let isInPath (name: string) =
                 textsIn (held "parts" point) |> List.contains ("{" + name + "}")

             chosenBy point |> List.forall isInPath

         [ for name in names do
               for slot in slotsOf name do
                   match slot.Read with
                   | Some read when
                       not slot.Writes.IsEmpty
                       && List.forall isPlain (read :: List.map snd slot.Writes)
                       ->
                       name, slot
                   | _ -> () ]
         |> List.sortBy (fun (name, slot) -> name, slot.Name)
         |> List.tryHead)

// Credentials.

let private schemesOf (sets: Props list) : Props list =
    sets |> List.collect (held "scheme" >> mapsIn) |> List.distinctBy (held "name" >> textOf)

/// Every scheme that a set sends.
let private sendable = schemesOf sets

let private schemeTokens = [ "#APIKEY"; "#BEARER"; "#BASIC"; "#CLIENT"; "#REFRESH"; "#HMAC" ]

/// The name of the first declared scheme that a token stands for: one that a set sends
/// alone, and, where the case states a format, that signs with exactly that one.
let private schemeFor (format: obj) (token: string) : string option =
    let alone = sets |> List.filter (held "scheme" >> mapsIn >> List.length >> (=) 1) |> schemesOf
    let named (scheme: Props) = textOf (held "name" scheme)
    let kind = lower (token.Substring 1)

    let fits (scheme: Props) =
        isText kind (held "kind" scheme)
        && ("hmac" <> kind || isNull format || alike format (held "hmac" scheme))

    let known = if "hmac" = kind then schemes else alone

    known
    |> List.tryFind (fun scheme -> fits scheme && List.exists (fun one -> named one = named scheme) alone)
    |> Option.map named

/// The values that a case gives by scheme and slot, each by the id of its option.
let private credentialOf (given: Props) (names: (string * string option) list) : (string * obj) list =
    [ for token, slots in pairs given do
          let name = List.tryPick (fun (known, name) -> if token = known then name else None) names
          let scheme = sendable |> List.tryFind (fun scheme -> name = Some(textOf (held "name" scheme)))

          for slot, value in pairs (asProps slots) do
              match scheme |> Option.map (propAt [ "slot"; slot ]) with
              | Some(:? string as id) -> id, value
              | _ -> skip token ]

/// Whether the project requires a credential.
let private isRequired =
    sets |> List.exists (held "credential" >> itemsIn >> List.isEmpty >> not)

/// Skips a case that runs only where a client made without its credential is refused,
/// or only where it is not, in any other SDK.
let private credentialRule (kase: Props) : unit =
    let supplied = [ "secrets"; "station" ] |> List.exists (turnedOn (Props()))

    match held "required" kase with
    | :? bool as required when required ->
        if not isRequired || supplied then
            skip "a credential that the project requires"
    | :? bool ->
        if isRequired || sets.IsEmpty then
            skip "a credential that the project does not require"
    | _ -> ()

/// Skips a live client, by its options, whose set signs while its signer is off: it is
/// refused for that, whatever feature supplies its credential.
let private signerRule (options: Props) : unit =
    let isOff (id: string) = isFalse (SdkOption.walk (pathOf id) options)

    if
        isRequired
        && isOff "test.active"
        && not (isOff "auth.active")
        && signs options
        && not (turnedOn options "hmac")
    then
        skip "a signer that is on"

let private headerIn (headers: Props) (name: string) : obj =
    pairs headers
    |> List.tryPick (fun (held, value) -> if lower name = lower held then Some value else None)
    |> Option.toObj

/// What a request has where a scheme places its credential, or its signature.
let private carried (sent: Sent) (scheme: Props) : obj =
    let signs = isText "hmac" (held "kind" scheme)
    let headers = asProps (held "headers" sent.Fetch)

    let name =
        if signs then
            textOf (propAt [ "hmac"; "header" ] scheme)
        else
            textOr "Authorization" (propAt [ "auth"; "name" ] scheme)

    let found =
        match (if signs then "header" else textOr "header" (propAt [ "auth"; "in" ] scheme)) with
        | "query" -> [ for key, value in snd (placeOf sent.Url) do if name = key then value ]
        | "cookie" ->
            [ for piece in (textOf (headerIn headers "cookie")).Split ';' do
                  let piece = piece.Trim()

                  if piece.StartsWith(name + "=", StringComparison.Ordinal) then
                      piece.Substring(name.Length + 1) ]
        | _ -> [ textOf (headerIn headers name) ]

    match found |> List.filter ((<>) "") with
    | [] -> null
    | found -> String.concat ", " found

let private withPrefix (scheme: Props) (value: string) : string =
    match textOr "header" (propAt [ "auth"; "in" ] scheme), propAt [ "auth"; "prefix" ] scheme with
    | "header", Filled prefix -> prefix + " " + value
    | _ -> value

// Options.

/// A former path of one option alone, and the path that it is set at now; one that is
/// retired; and a required one that a test client starts without. Each is one that the
/// options of a case can hold: none is in the map of features or of utilities.
let private optionTokens =
    lazy
        (let entries = [ for id in Seq.sort SdkSchema.option.Keys -> SdkSchema.option[id] ]
         let start = ProjectNameSDK.TestSDK().Options()

         let isFree (path: string) =
             [ "feature"; "utility" ]
             |> List.map pathOf
             |> List.forall (fun whole ->
                 path <> whole && not (path.StartsWith(whole + ".", StringComparison.Ordinal)))

         let isSole (path: string) =
             let had = entries |> List.filter (fun entry -> entry.Active && List.contains path entry.Was)
             isFree path && 1 = had.Length

         let moved =
             entries
             |> List.filter (fun entry -> entry.Active && isFree entry.Path)
             |> List.tryPick (fun entry ->
                 entry.Was |> List.tryFind isSole |> Option.map (fun was -> was, entry.Path))

         let pathWhere (fits: OptionEntry -> bool) =
             entries |> List.tryFind (fun entry -> fits entry && isFree entry.Path) |> Option.map _.Path

         [ "#WAS", Option.map fst moved
           "#NOW", Option.map snd moved
           "#RETIRED", pathWhere (fun entry -> not (isNull entry.Retired))
           "#REQUIRED",
           pathWhere (fun entry ->
               entry.Active
               && entry.Required
               && isNull entry.Feature
               && "" = textOf (SdkOption.walk entry.Path start)) ])

/// Skips a case that sets an option which the model switched off: one retired, or a
/// feature's own, which validation refuses.
let private offRule (kase: Props) : unit =
    let given = HashSet<string>()

    let rec visit (prefix: string) (node: obj) : unit =
        for name, value in pairs (asProps node) do
            given.Add(prefix + name) |> ignore
            visit (prefix + name + ".") value

    visit "" (held "options" kase)

    match held "feature" kase with
    | :? Props as map -> visit "feature." map
    | list ->
        for item in mapsIn list do
            visit ("feature." + textOf (held "name" item) + ".") item

    for id in Seq.sort SdkSchema.option.Keys do
        let entry = SdkSchema.option[id]
        let isOff = not (isNull entry.Retired) || (not (isNull entry.Feature) && not entry.Active)

        if
            isOff
            && List.exists given.Contains [ id; entry.Path; "feature." + entry.Feature + "." + entry.Key ]
        then
            skip $"the {id} option"

// Cases.

/// A case with each text, and each name, that holds a token given what it stands for.
let rec private resolved (tokens: (string * string) list) (node: obj) : obj =
    let text (value: string) =
        tokens |> List.fold (fun (text: string) (token, meant) -> text.Replace(token, meant)) value

    match node with
    | :? string as value -> text value
    | :? Items as list -> Items(list |> Seq.map (resolved tokens))
    | :? Props as map -> mapOf [ for kv in map -> text kv.Key, resolved tokens kv.Value ]
    | _ -> node

/// The cases of paging name the page and the cursor in the usual way, and start at page
/// 1, where a model or a project can have it otherwise.
let private fromPageOne (given: obj) : obj =
    let usual =
        mapOf [ "start", 1; "param", mapOf [ "page", "page"; "cursor", "cursor" ] ]

    match given with
    | :? Items as list ->
        listOf
            [ for item in list ->
                  if isText "paging" (prop "name" item) then box (over usual (asProps item)) else item ]
    | _ -> given

/// A case for this SDK, its options where this SDK sets them. It is skipped where it
/// needs what this SDK has not.
let private prepared (section: string list) (raw: Props) : Props =
    credentialRule raw
    let text = StructUtils.jsonify (raw, 0)
    let uses (token: string) = Regex.IsMatch(text, Regex.Escape token + @"\b")
    let features = section @ featuresIn (held "feature" raw)
    let ops = acting features
    let need = [ 1..9 ] |> List.filter (fun n -> uses $"#OP{n}") |> List.fold max 0

    if ops.Length < need then
        skip $"{need} operation(s) that its features act on, where this SDK has {ops.Length}"

    let cached = List.contains "cache" features
    let isPaired = [ "#READ"; "#WRITE"; "#ITEM"; "#OTHER" ] |> List.exists uses
    let pair = if isPaired then (if cached then cachedPair else plainPair).Value else None

    /// An operation of another entity. With a cache, the write drops nothing of it.
    let other =
        match pair with
        | Some pair when uses "#OTHER" ->
            usable 1 (actsOf features) (fun op ->
                op.Entity <> pair.Read.Entity && not (cached && drops pair.Write.Path op.Path))
            |> List.tryHead
        | _ -> None

    let keyOf: Op option -> string option = Option.map _.Key
    let schemeNames =
        [ for token in schemeTokens -> token, schemeFor (held "format" raw) token ]

    let tokens =
        [ for n in 1..need -> $"#OP{n}", Some ops[n - 1].Key ]
        @ [ "#READ", pair |> Option.map _.Read |> keyOf
            "#WRITE", pair |> Option.map _.Write |> keyOf
            "#ITEM", pair |> Option.bind _.OfItem |> keyOf
            "#OTHER", keyOf other
            "#ACTION", action.Value |> Option.map fst |> keyOf
            "#ACTNAME", Option.map snd action.Value
            "#ALT", alternative.Value |> Option.map fst |> keyOf
            "#ACCEPT", Option.map snd alternative.Value
            "#SLOT1", slot.Value |> Option.map (fun (_, slot) -> slot.Name)
            "#MEDIA", slot.Value |> Option.map (fun (_, slot) -> mediaOf "response" slot.Read.Value) ]
        @ schemeNames
        @ optionTokens.Value

    for token, meant in tokens do
        if meant.IsNone && uses token then
            skip token

    let options =
        over
            (orElse Props (asProps (held "options" raw)))
            (mapOf (credentialOf (asProps (held "credential" raw)) schemeNames))

    let extended = mapsIn (held "extend" options) |> List.map (held "name" >> textOf)

    for name in features do
        if not (carries name || List.contains name extended) then
            skip $"the {name} feature"

    offRule (over raw (mapOf [ "options", options ]))

    let options =
        match held "feature" raw with
        | null -> translated options
        | given -> translated (over options (mapOf [ "feature", fromPageOne given ]))

    if isNull (held "refused" raw) then
        signerRule options

    let root = pathOf "feature"
    let meant = tokens |> List.choose (fun (token, meant) -> meant |> Option.map (fun meant -> token, meant))

    [ "options", box (SdkOption.without (List.ofArray (root.Split '.')) options)
      "feature", SdkOption.walk root options ]
    |> mapOf
    |> over raw
    |> resolved meant
    |> asProps

/// Each option written #SINK or #FAILSINK becomes a callback that keeps what it is
/// given; the second then fails.
let rec private withSinks (kept: List<obj>) (node: obj) : obj =
    match node with
    | :? string as text when "#SINK" = text || "#FAILSINK" = text ->
        let sink (record: Props) : unit =
            lock kept (fun () -> kept.Add record)

            if "#FAILSINK" = text then
                failwith "corpus sink failure"

        box sink
    | :? Items as list -> Items(list |> Seq.map (withSinks kept))
    | :? Props as map -> mapOf [ for kv in map -> kv.Key, withSinks kept kv.Value ]
    | _ -> node

/// A case states only the fields that it is about.
let rec private holds (at: string) (want: obj) (got: obj) : unit =
    match want, got with
    | (:? Props as want), _ ->
        for kv in want do
            match memberOf got kv.Key with
            | Some got -> holds (at + "." + kv.Key) kv.Value got
            | None -> failwith $"{at}: nothing at {kv.Key} in {show got}"
    | (:? Items as want), (:? IEnumerable as got) ->
        let got = List.ofSeq (Seq.cast<obj> got)
        check $"{at}: want {want.Count} item(s), got {show (listOf got)}" (got.Length = want.Count)
        Seq.iteri2 (fun n want got -> holds $"{at}[{n}]" want got) want got
    | _ -> equal (at, want) (at, got)

/// A body that a case states as a map is compared as the map that the text encodes, by
/// the content type of the request.
let private decoded (sent: Sent) : obj =
    let text = textOf (held "body" sent.Fetch)
    let media = textOf (headerIn (asProps (held "headers" sent.Fetch)) "content-type")

    if media.StartsWith("application/x-www-form-urlencoded", StringComparison.OrdinalIgnoreCase) then
        mapOf [ for name, value in snd (placeOf ("?" + text)) -> name, box value ]
    else
        jsonOrNull text

/// Each request that a case expects, in order: its path, its whole query, the headers
/// that it names, null where one must be absent, its body, and the credential of each
/// scheme that it names.
let private checkSent (label: string) (want: obj) (sent: Sent list) : unit =
    let want = mapsIn want
    let urls = sent |> List.map _.Url |> String.concat " | "
    check $"{label}want {want.Length} request(s), sent {sent.Length}: {urls}" (sent.Length = want.Length)

    for n, want, sent in List.zip3 [ 0 .. want.Length - 1 ] want sent do
        let same (part: string) (want: obj) (got: obj) : unit =
            equal ($"{label}request {n}: {part}", want) ($"{label}request {n}: {part}", got)

        let path, query = placeOf sent.Url
        let headers = asProps (held "headers" sent.Fetch)

        match held "path" want with
        // An SDK without a base gives a path without its slash.
        | :? string as want -> same "path" (want.TrimStart '/') (path.TrimStart '/')
        | _ -> ()

        match held "query" want with
        | null -> ()
        | want -> same "query" want (mapOf [ for name, value in query -> name, box value ])

        for name, value in pairs (asProps (held "headers" want)) do
            same ("header " + name) value (headerIn headers name)

        match held "body" want with
        | null -> ()
        | :? string as text -> same "body" text (held "body" sent.Fetch)
        | map -> same "body" map (decoded sent)

        if want.ContainsKey "credential" then
            match held "credential" want with
            | null ->
                for scheme in sendable do
                    same ("credential for " + textOf (held "name" scheme)) null (carried sent scheme)
            | each ->
                for name, value in pairs (asProps each) do
                    let scheme = sendable |> List.find (fun scheme -> isText name (held "name" scheme))
                    let has = carried sent scheme

                    match value with
                    | null -> same $"credential for {name}" null has
                    | :? bool -> check $"{label}request {n} has no credential for {name}" (not (isNull has))
                    | value -> same $"credential for {name}" (withPrefix scheme (textOf value)) has

/// One call of a step: an operation, a walk of its stream, or a raw request, which fails
/// unless it is answered with success.
let private callStep (client: ProjectNameSDK) (ops: Op list) (step: Props) (ctrl: Props) : unit =
    use timer = new CancellationTokenSource()
    let given (name: string) = asProps (held name step)

    let ctrl =
        over
            ctrl
            (mapOf
                [ if not (isNull (given "headers")) then
                      "headers", over (orElse Props (asProps (held "headers" ctrl))) (given "headers")

                  if not (isNull (held "cancel" step)) then
                      timer.CancelAfter(toInt (held "cancel" step))
                      "signal", timer.Token ])

    if isNull (held "direct" step) then
        let key = textOf (held "op" step)
        let op = ops |> List.find (fun op -> key = op.Key)
        let entity = entityIn client op
        let args = pairs (given "args")

        if isTrue (held "stream" step) then
            let count = entity.Stream(op.Name, args, [ "ctrl", ctrl ]) |> Seq.length

            if not (isNull (held "items" step)) then
                equal ("items", held "items" step) ("items", count)
        else
            operateWith (pairs ctrl) entity op.Name args |> ignore
    else
        let answer = client.Direct(pairs (over (given "direct") (mapOf [ "ctrl", ctrl ])))

        if not (isTrue (held "ok" answer)) then
            match held "err" answer with
            | :? exn as err -> raise err
            | _ -> failwith ("direct: " + textOf (held "status" answer))

/// The calls of a step, all at once where it says how many, and what each raised.
let private runStep (client: ProjectNameSDK) (ops: Op list) (step: Props) (ctrl: Props) : exn list =
    let number (name: string) (alt: int) = if isNull (held name step) then alt else toInt (held name step)
    let count, wait, within = number "together" 1, number "wait" 0, number "within" Int32.MaxValue
    let raised = Array.create<exn> count null

    let failed =
        crowd count (fun n ->
            Thread.Sleep wait
            let took = Stopwatch.StartNew()

            try
                callStep client ops step ctrl
            with err ->
                raised[n - 1] <- err

            let took = took.ElapsedMilliseconds
            check $"settled after {took} ms, want within {within} ms" (took <= int64 within))

    failed |> List.iter raise
    List.ofArray raised

/// The text of a body, stated as it is or by what it repeats.
let private statedBody (body: obj) : string =
    match held "repeat" (asProps body) with
    | null -> textOf body
    | part -> String.replicate (toInt (prop "times" body)) (textOf part)

/// A case of binary is one call of the slot's handle: what it gives, or fails with, what
/// the handle then records, and the last request, or how many were sent.
let private runHandle (kase: Props) (call: Props) : unit =
    let name, slot = slot.Value.Value
    let replies = mapsIn (held "res" kase)
    let sent = List<Props>()
    let utf8 = Text.Encoding.UTF8

    let answer (_: string) (fetchdef: Props) : obj =
        let headers = asProps (held "headers" fetchdef)
        let body = utf8.GetString(contentIn (held "body" fetchdef))

        sent.Add(
            mapOf
                [ "headers", mapOf [ for name, value in pairs headers -> lower name, box (textOf value) ]
                  "body", body ]
        )

        let reply = if replies.IsEmpty then Props() else replies[min sent.Count replies.Length - 1]
        let status = if isNull (held "status" reply) then 200 else toInt (held "status" reply)

        mapOf
            [ "status", status
              "statusText", (if status < 400 then "OK" else "ERR")
              "headers", held "headers" reply |> orElse (fun () -> Props())
              "body", new MemoryStream(utf8.GetBytes(statedBody (held "body" reply))) ]

    let client = clientOf kase answer
    let handle = handleOf (placed client name slot.Read.Value) slot.Name
    let given (part: string) = pairs (asProps (held part call))

    let got =
        try
            if isText "put" (held "call" call) then
                handle.Put(held "source" call, given "opts", given "ctrl") |> ignore
                Ok [||]
            else
                Ok(handle.Bytes(given "opts", given "ctrl"))
        with :? ProjectNameError as err ->
            Error err

    let out = asProps (held "out" kase) |> orElse Props

    match textOf (held "err" out), got with
    | "", Ok _ -> ()
    | "", Error err -> failwith $"failed: {err.Message}"
    | code, Ok _ -> failwith $"was to fail with {code}, and did not"
    | code, Error err when code.StartsWith("status:", StringComparison.Ordinal) ->
        equal code $"status:{err.Status}"
    | code, Error err -> equal code err.Code

    match held "bytes" out, got with
    | null, _
    | _, Error _ -> ()
    | want, Ok data -> equal (statedBody want) (utf8.GetString data)

    if out.ContainsKey "info" then
        holds "info" out["info"] (handle.Info())

    match held "sent" out with
    | null -> ()
    | :? Props as want -> holds "sent" want (Seq.last sent)
    | count -> equal ("sent", count) ("sent", sent.Count)

/// The most requests within any time of so many milliseconds.
let private busiest (ms: int) (sent: Sent list) : int =
    [ for first in sent ->
          sent
          |> List.filter (fun one -> first.At <= one.At && one.At < first.At + int64 ms)
          |> List.length ]
    |> List.fold max 0

/// A case is refused when its client is built, or its steps run by a client of its
/// options. Then come the requests that were sent, what its callback was given, and the
/// feature's own record.
let private runCase (feature: string option) (kase: Props) : unit =
    let kept = List<obj>()
    let script, exchange = scriptOf (held "res" kase), scriptOf (propAt [ "exchange"; "res" ] kase)
    let options = shallow (held "options" kase)

    if not (isNull (held "exchange" kase)) then
        let ask (url: string) (fetchdef: Props) : obj = exchange.Answer url fetchdef
        place options (pathOf "system.fetch") (box ask)

    let build () =
        let given = [ "options", box options; "feature", withSinks kept (held "feature" kase) ]
        clientOf (over kase (mapOf given)) script.Answer

    match held "refused" kase, held "slot" kase with
    | (:? string as text), _ -> contains text (raised build).Message
    | _, (:? Props as call) -> runHandle kase call
    | _ ->
        let client = build ()
        let shared = asProps (held "ctrl" kase) |> orElse Props

        for step in mapsIn (held "op" kase) do
            let ctrl = asProps (held "ctrl" step) |> orElse (fun () -> shared)
            let name = textOf (held "op" step)

            for err in runStep client declared.Value step ctrl do
                match held "err" step, err with
                | null, null -> ()
                | null, err -> failwith $"{name} failed: {err.Message}"
                | _, null -> failwith $"{name} was to fail, and did not"
                | :? string as code, err -> equal (name, code) (name, codeOf err)
                | _ -> ()

        match held "pace" kase with
        | null -> ()
        | pace ->
            let ms = toInt (prop "ms" pace)
            let most = busiest ms script.Sent
            check $"{most} requests within {ms} ms" (most <= toInt (prop "max" pace))

        if kase.ContainsKey "sent" then
            checkSent "" kase["sent"] script.Sent

        match propAt [ "exchange"; "sent" ] kase with
        | null -> ()
        | sent -> checkSent "exchange: " sent exchange.Sent

        if kase.ContainsKey "sink" then
            holds "sink" kase["sink"] kept

        match feature with
        | None -> ()
        | Some name ->
            let record = client.Features |> Seq.tryFind (fun feature -> name = feature.GetName())
            holds name (held "out" kase) (Option.toObj record)

/// Runs a section's cases, and says of each that it leaves out what this SDK lacks.
let private runSection (section: string) (cases: Props list) (names: string list) (against: string) : unit =
    check $"the corpus section {section} has no case" (not cases.IsEmpty)
    let failed = List<string>()
    let mutable ran = 0

    for raw in cases do
        let name = textOf (held "name" raw)

        let kase =
            try
                Some(prepared names raw)
            with Skipped lacking ->
                printfn $"skip \"{name}\": needs {lacking}, which this SDK does not have"
                None

        match kase with
        | None -> ()
        | Some kase ->
            ran <- ran + 1

            try
                runCase (List.tryHead names) kase
            with err ->
                failed.Add $"{name}: {err.Message}"

    if 0 = ran then
        printfn $"{section}: inert (this SDK can drive none of its cases)"
        skip $"this SDK can drive no {section} case"

    printfn $"{section}: ran {ran} of {cases.Length} case(s){against}"
    let lines = String.concat "\n" failed
    check $"{failed.Count} case(s) failed:\n{lines}" (0 = failed.Count)

let private rescaffold =
    "re-scaffold the project with the current create-sdkgen to add it"

let features' =
    suite
        "corpus: features"
        [ test "the corpus has them" (fun () ->
              if 0 = featureFamily.Count then
                  skip $"this project's test.json has no section of features: {rescaffold}")

          test "an operation can be driven" (fun () ->
              if (acting []).IsEmpty then
                  skip "no operation of this SDK completes without an argument")

          for name, _ in pairs featureFamily do
              test name (fun () ->
                  let section = "feature." + name

                  if not (carries name) then
                      printfn $"{section}: inert (this SDK does not generate the feature)"
                      skip $"this SDK was generated without the {name} feature"

                  if "binary" = name && slot.Value.IsNone then
                      printfn $"{section}: inert (this SDK has no binary slot to drive)"
                      skip "this SDK has no binary slot that the cases can drive"

                  let acts = actsOf [ name ]
                  let ops = acting [ name ]
                  let actedOn = List.concat (acts.Ops @ acts.Methods)

                  if ops.IsEmpty && not actedOn.IsEmpty then
                      let listed = String.concat ", " actedOn
                      printfn $"{section}: inert (this SDK has no usable operation that it acts on: {listed})"
                      skip $"this SDK has no usable operation that the {name} feature acts on"

                  let against =
                      match slot.Value with
                      | Some(_, slot) when "binary" = name -> $" against slot {StructUtils.jsonify slot.Name}"
                      | _ -> $" against {ops.Length} operation(s)"

                  runSection section (casesOf featureFamily name) [ name ] against) ]

let options =
    suite
        "corpus: options"
        [ test "the corpus has them" (fun () ->
              if 0 = optionFamily.Count then
                  skip $"this project's test.json has no section of options: {rescaffold}")

          for name, _ in pairs optionFamily do
              test name (fun () -> runSection ("option." + name) (casesOf optionFamily name) [] "") ]
