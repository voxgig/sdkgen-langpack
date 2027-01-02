// ProjectName SDK test: the environment and the control file of a live run, and
// the content that a file flow moves.

[<AutoOpen>]
module ProjectNameSdk.Test.Live

open System
open System.IO
open System.Text.Json
open System.Text.RegularExpressions
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

/// The content of a file flow's step, by the rule that wrote the flow: unit k is
/// (seed + 7 * floor(i / 2)) mod n. A text maps k to the character 32 + k, and 95
/// to a line feed.
let private units (count: int) (size: int) (seed: int) : int[] =
    Array.init size (fun i -> (seed + 7 * (i / 2)) % count)

let fileBytes (size: int) (seed: int) : byte[] = units 256 size seed |> Array.map byte

let fileText (size: int) (seed: int) : string =
    units 96 size seed
    |> Array.map (fun k -> if 95 = k then '\n' else char (32 + k))
    |> String

// A quoted value ends at its closing quote, and any other at the first #.
let private setting (line: string) : (string * string) option =
    let line = line.Trim()

    match line.IndexOf '=' with
    | at when 0 < at && not (line.StartsWith '#') ->
        let name = Regex.Replace(line.Substring(0, at).Trim(), @"^export\s+", "")
        let text = line.Substring(at + 1).Trim()

        let value =
            if text.StartsWith '\'' || text.StartsWith '"' then
                match text.IndexOf(text[0], 1) with
                | close when 0 < close -> text.Substring(1, close - 1)
                | _ -> text.Substring 1
            else
                text.Split('#')[0] |> _.Trim()

        Some(name, value)
    | _ -> None

/// What a .env.local file sets, as dotenv reads it.
let settingsOf (text: string) : (string * string) list =
    Regex.Split(text, "\r?\n") |> List.ofArray |> List.choose setting

let private envLocal =
    lazy
        (let file = Path.Combine(__SOURCE_DIRECTORY__, "..", "SDKREL", ".env.local")

         if File.Exists file then
             for name, value in settingsOf (File.ReadAllText file) do
                 if isNull (Environment.GetEnvironmentVariable name) then
                     Environment.SetEnvironmentVariable(name, value))

let isSet (name: string) : bool =
    envLocal.Force()
    "TRUE" = Environment.GetEnvironmentVariable name

let isLive () : bool = isSet "PROJECTENV_TEST_LIVE"

/// A live run that may send nothing but a GET.
let isGetOnly () : bool = isLive () && isSet GetOnlyEnv

/// Settings by variable name, each from the environment in a live run or with the
/// override on. A value that starts a JSON map is read as one.
let envOverride (settings: (string * obj) list) : Props =
    let isRead = isLive () || isSet "PROJECTENV_TEST_OVERRIDE"

    let given (name: string) : string option =
        match Environment.GetEnvironmentVariable name with
        | null -> None
        | text when String.IsNullOrWhiteSpace text -> None
        | text -> Some(text.Trim())

    mapOf
        [ for name, value in settings do
              name,
              match (if isRead then given name else None) with
              | Some text when text.StartsWith '{' ->
                  try
                      readJson text
                  with :? JsonException ->
                      box text
              | Some text -> box text
              | None -> value

          match given "PROJECTENV_TEST_EXPLAIN" with
          | Some text -> "PROJECTENV_TEST_EXPLAIN", box text
          | None -> () ]

// A missing or broken control file skips nothing.
let private control =
    lazy
        (try
            readJson (File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "sdk-test-control.json")))
         with
         | :? IOException
         | :? JsonException -> null)

/// Skips the running test where the control file lists it: a `direct` one by its
/// name, an `entityOp` by entity and operation.
let skipControlled (kind: string) (name: string) : unit =
    let nameOf (entry: Props) =
        if "direct" = kind then
            textOf (held "test" entry)
        else
            textOf (held "entity" entry) + "." + textOf (held "op" entry)

    let mode = if isLive () then "live" else "unit"

    for entry in mapsIn (propAt [ "test"; "skip"; mode; kind ] control.Value) do
        if name = nameOf entry then
            skip (textOr "listed in sdk-test-control.json" (held "reason" entry))

// The suite's own settings, which the control file never gives.
let private reserved =
    [ "base"; "path"; "server"; "apikey"; "token"; "username"; "password"; "key"; "prefix"; "suffix"; "secret" ]

/// The client options of a live run that the control file adds.
let liveOptions () : Props =
    match propAt [ "test"; "client"; "options" ] control.Value with
    | :? Props as options ->
        mapOf
            [ for name, value in pairs options do
                  if not (List.contains name reserved) then
                      name, value ]
    | _ -> Props()

/// Waits before a live request, half a second where the control file says nothing.
let livePace () : unit =
    if isLive () then
        match toLong (propAt [ "test"; "live"; "delayMs" ] control.Value) with
        | wait when 0L <= wait -> Thread.Sleep(int wait)
        | _ -> Thread.Sleep 500

/// A live check that did not pass: a strict run fails, and another skips.
let liveMiss (reason: string) : 'T =
    if LiveFacts.strict then failwith reason else skip reason

/// A failure in a live run that is not strict skips the test with its reason.
let liveObserved (call: unit -> 'T) : 'T =
    try
        call ()
    with
    | Skipped _ -> reraise ()
    | err when isLive () && not LiveFacts.strict ->
        skip ("live run, main.kit.test.live.strict is false: " + err.Message)

let liveOk (result: Props) : bool =
    let status = toInt (held "status" result)
    isNull (held "err" result) && isTrue (held "ok" result) && 200 <= status && status < 300

/// The records of a live list's answer: the body, or the first list that it holds.
let liveList (data: obj) : Items option =
    match data with
    | :? Items as list -> Some list
    | :? Props as map ->
        pairs map
        |> List.sortWith (fun (a, _) (b, _) -> String.CompareOrdinal(a, b))
        |> List.tryPick (fun (_, value) ->
            match value with
            | :? Items as list -> Some list
            | _ -> None)
    | _ -> None

/// An answer for a message: the SDK's error, or its status and content type, never
/// its body.
let describeLive (result: Props) : string =
    match held "err" result with
    | :? exn as err -> err.Message
    | null ->
        let mediatype = textOf (Response.HeaderValue(asProps (held "headers" result), "content-type"))
        ("HTTP " + textOf (held "status" result) + " " + mediatype.Split(';')[0]).Trim()
    | err -> textOf err

/// Identities by their text: a route's value is a text where the record may hold a
/// number.
let sameId (a: obj) (b: obj) : bool = textOf a = textOf b

/// The record that a flow without a create reads in a live run: the first that the
/// call lists. One with no identity takes the fallback.
let liveExisting (name: string) (field: string) (fallback: obj) (list: unit -> #IEntity list) : Props =
    let listed =
        try
            list ()
        with err ->
            liveMiss ("Live list discovery failed: " + err.Message)

    match listed with
    | [] -> skip $"The account has no {name} record to load"
    | first :: _ ->
        let record = shallow ((first :> IEntity).Data())

        if isNull (held field record) then
            if isNull fallback then
                liveMiss (
                    $"Live entity test blocked: the listed {name} record has no {field}, and neither "
                    + "*_ENTID nor the load route's example gives one"
                )

            record[field] <- fallback

        record

/// A live test without the ids that its requests need is blocked, rather than sent
/// without them: a variable of the environment gives them.
let needIds (variable: string) (ids: Props) (names: string list) : unit =
    match (if isLive () then names |> List.filter (fun name -> isNull (held name ids)) else []) with
    | [] -> ()
    | missing ->
        let missing = String.concat ", " missing
        liveMiss $"Live test blocked: needs {missing} via {variable}"
