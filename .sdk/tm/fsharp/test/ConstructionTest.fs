// ProjectName SDK test: a client at construction. One that lacks what its project
// requires is refused, and so is an option that this SDK does not take as it was
// given, the deepest first. Any other client is made, and its one request carries
// the credential that it was given, or none.

module ProjectNameSdk.Test.ConstructionTest

open System
open System.Collections.Generic
open System.Text
open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

// A base of its own, so that no server chooses the scheme.
let private here = "https://keyless.example.test"

let private idPath = SdkOption.path
let private ids (list: obj) : string list = textsIn list |> List.map idPath
let private schemesOf (set: Props) : Props list = mapsIn (held "scheme" set)
let private isKind (kind: string) (scheme: Props) : bool = isText kind (held "kind" scheme)
let private isPlacing (scheme: Props) : bool = List.contains (textOf (held "kind" scheme)) placing
let private isSigning (set: Props) : bool = List.exists (isKind "hmac") (schemesOf set)
let private named (set: Props) : string = textOf (held "name" set)

/// The schemes that place a credential, where a signer signs.
let private placers (schemes: Props list) : Props list = schemes |> List.filter (isKind "hmac" >> not)

// What a client of this SDK sends where its options choose nothing: the first set, or
// the one scheme of an SDK that lists no set.
let private first = List.tryHead sets

let private firstSchemes =
    match first with
    | Some set -> schemesOf set
    | None -> List.truncate 1 schemes

/// What the first set is refused without, and the options that set it, by path.
let private firstOf (inSet: string) (inScheme: string) : string list =
    match first with
    | Some set -> ids (held inSet set)
    | None ->
        let scheme = List.tryHead schemes |> Option.toObj
        ids (held inScheme scheme |> orElse (fun () -> held inScheme config))

let private required = firstOf "credential" "credential"
let private needs = firstOf "option" "needs"

// The options that the first scheme reads its credential from.
let private bound =
    schemes |> List.truncate 1 |> List.collect slotIds |> List.truncate 2

let private configured = atHome (asProps (held "options" config)) |> orElse Props

let private lone = List.tryHead firstSchemes

/// Whether the config itself sets a credential that the first scheme reads.
let private isKeyed =
    bound
    |> List.truncate 1
    |> List.exists (fun id -> not (isText "" (SdkOption.walk (settingPath id) configured |> orElse (fun () -> ""))))

let private joined (parts: Props list) : Props = List.fold over (Props()) parts

let private holding (paths: string list) (value: obj) : Props =
    let map = Props()

    for path in paths do
        place map path value

    map

let private authOff = mapOf [ "auth", off ]
let private quiet (given: (string * obj) list) : Props = joined [ mapOf given; authOff ]

// ---- a config of its own

// The name of this SDK's own server, where it requires one.
let private ownServer =
    match SdkOption.entry "server.name" with
    | null -> "production"
    | entry -> textOr "production" entry.Example

let private template = "https://{region}.api.example.test"
let private region (name: string) : string * obj = "server", mapOf [ "variable", mapOf [ "region", name ] ]

/// A config that requires a credential and has two servers, one of them with a
/// variable.
let private probe (features: string list) : Props =
    mapOf
        [ "main", mapOf [ "name", "Probe" ]
          "feature", mapOf [ for name in features -> name, box (Props()) ]
          "options", atPath (mapOf [ "base", template; region "eu" ])
          "servers",
          items
              [ mapOf [ "name", ownServer; "url", template; "variables", mapOf [ "region", "eu" ] ]
                mapOf [ "name", "sandbox"; "url", "https://sandbox.example.test" ] ]
          "credential", Items(bound |> Seq.map (idPath >> box)) ]

/// What makeOptions makes of options under a config, each at its path.
let private made (config: Props) (options: Props) : Props =
    let client = ProjectNameSDK.TestSDK()
    let utility = client.GetUtility()

    let ctx =
        utility.MakeContext (mapOf [ "client", client; "utility", utility; "options", options; "config", config ]) null

    utility.MakeOptions ctx

let private probed = made (probe [ "secrets"; "test" ])

/// The same, given and answered where the generator sets each option. A base or a
/// scheme filled in here would replace the config's.
let private construct (options: Props) : Props =
    asGiven options |> filled [ pathOf "base"; pathOf "auth.scheme" ] |> probed |> atHome

let private says (words: string list) (err: ProjectNameError) : unit =
    for word in words do
        contains word err.Message

let private denied (options: Props) (code: string) (words: string list) : unit =
    refused code (fun () -> construct options) |> says words

/// The options that a client of this SDK's own config makes, where the generator
/// sets each.
let private chosen (options: Props) : Props =
    joined [ mapOf [ "base", here ]; options ] |> atPath |> made config |> atHome

let private chosenSet (options: Props) : obj = propAt [ "auth"; "scheme" ] (chosen options)

let private denies (options: Props) (code: string) (words: string list) : unit =
    refused code (fun () -> chosen options) |> says words

// ---- requests

/// What a transport was given, each header as it is spelled.
type private Wire = { Url: string; Headers: Props }

let private replied (status: int) (text: string) : obj =
    mapOf
        [ "status", status
          "statusText", text
          "headers", mapOf [ "content-type", "application/json" ]
          "body", "{}"
          "json", box (fun () -> box (Props())) ]

/// The options of a client that its test answers, and what it sent.
let private heard (reply: obj) (options: Props) : Props * List<Wire> =
    let sent = List<Wire>()

    let fetch (url: string) (fetchdef: Props) : obj =
        sent.Add { Url = url; Headers = shallow (held "headers" fetchdef) }
        reply

    joined [ options; mapOf [ "base", here; transport fetch ] ], sent

let private ok = replied 200 "OK"
let private live (options: Props) : ProjectNameSDK = client (pairs options)

/// What one direct call of a client of these options sent.
let private directly (options: Props) (call: Props) : ProjectNameSDK * Wire =
    let options, sent = heard ok options
    let client = live options
    let res = client.Direct(pairs (joined [ mapOf [ "path", "/probe"; "method", "GET" ]; call ]))
    equal [ null; box true ] [ held "err" res; held "ok" res ]
    check $"{sent.Count} requests went out" (1 = sent.Count)
    client, sent[0]

let private whereOf (scheme: Props) : string = propAt [ "auth"; "in" ] scheme |> textOr "header"

// The config omits a name that is the default.
let private nameOf (scheme: Props) : string = propAt [ "auth"; "name" ] scheme |> textOr "Authorization"
let private schemeAt (where: string) (name: string) : Props = mapOf [ "auth", mapOf [ "in", where; "name", name ] ]

/// Whether both schemes send under one name in one place.
let private isSamePlace (one: Props) (other: Props) : bool =
    let fold (scheme: Props) = if "header" = whereOf scheme then lower (nameOf scheme) else nameOf scheme
    whereOf one = whereOf other && fold one = fold other

let private spellings (name: string) : string list =
    let small = lower name
    [ small; small.Substring(0, 1).ToUpperInvariant() + small.Substring 1 ]

/// The options that set a value under a scheme's name for every call: a header or a
/// cookie, in each spelling of the header, or a parameter's default.
let private ways (scheme: Props) (value: string) : Props list =
    let name = nameOf scheme

    match whereOf scheme with
    | "query" -> [ mapOf [ "params", mapOf [ name, value ] ] ]
    | "cookie" ->
        [ for header in spellings "cookie" ->
              mapOf [ "headers", mapOf [ header, $"theme=dark; {name}={value}" ] ] ]
    | _ -> [ for header in spellings name -> mapOf [ "headers", mapOf [ header, value ] ] ]

let private valuesOf (name: string) (headers: Props) : string list =
    [ for kv in headers do if lower name = lower kv.Key then textOf kv.Value ]

/// What a request carries under a scheme's name, where that scheme places it.
let private carried (scheme: Props) (wire: Wire) : string list =
    let split (text: string) = text.Split('=', 2)

    let under (pairs: string seq) =
        [ for pair in pairs |> Seq.map (_.Trim() >> split) do
              if 2 = pair.Length && nameOf scheme = Uri.UnescapeDataString pair[0] then
                  Uri.UnescapeDataString pair[1] ]

    match whereOf scheme with
    | "query" -> under (wire.Url.Split('#')[0] |> fun url -> url.Substring(1 + url.IndexOf '?').Split '&')
    | "cookie" -> valuesOf "cookie" wire.Headers |> Seq.collect _.Split(';') |> under
    | _ -> valuesOf (nameOf scheme) wire.Headers

/// Nothing stands where a scheme would place a credential, or any other.
let private carriesNone (scheme: Props) (wire: Wire) : unit =
    let seen = show (mapOf [ "url", wire.Url; "headers", wire.Headers ])

    for name in [ "authorization"; "cookie" ] do
        equal [] (valuesOf name wire.Headers)

    if not (isNull (propAt [ "auth"; "name" ] scheme)) then
        check $"a credential was sent: {seen}" (List.isEmpty (carried scheme wire))

    for kv in wire.Headers do
        check $"a credential header was sent: {seen}" (not (Regex.IsMatch(textOf kv.Value, @"\A(?i:basic|bearer)\b")))

let private operation (scheme: Props) : Props =
    let args =
        match scheme with
        | null -> []
        | _ ->
            let name, kind = nameOf scheme, whereOf scheme
            [ kind, box (items [ mapOf [ "name", name; "orig", name; "kind", kind ] ]) ]

    mapOf
        [ "parts", Items()
          "args", mapOf (("params", box (Items())) :: args)
          "params", Items()
          "alias", Props()
          "transform", Props() ]

type private Denied =
    { Client: ProjectNameSDK
      Wire: Wire
      Said: string }

/// A request that the server refuses as unauthorized, through the steps of an
/// operation that declares the scheme's name as an argument: what it sent, and the
/// message.
let private unauthorized (scheme: Props) (call: (string * obj) list) (options: Props) : Denied =
    let options, sent = heard (replied 401 "Unauthorized") options
    let client = live options
    let utility = client.GetUtility()
    let map = mapOf ([ "opname", box "list"; "point", operation scheme ] @ call)
    let ctx = utility.MakeContext map (client.GetRootCtx())
    utility.MakeSpec ctx |> ignore
    utility.MakeRequest ctx |> ignore
    utility.MakeResponse ctx |> ignore
    equal "request_status" (codeOf ctx.Result.Err)
    equal 401 ctx.Result.Status

    { Client = client
      Wire = sent[0]
      Said = ctx.Result.Err.Message }

let private bare = "request: 401: Unauthorized"

/// Whether the cleaned copies mask a value, as they do one that went out as a
/// credential.
let private isMasked (client: ProjectNameSDK) (value: string) : bool =
    let copy = client.GetUtility().Clean (client.GetRootCtx()) (mapOf [ "probe", value ])
    not ((StructUtils.jsonify copy).Contains value)

/// The feature that resolves the credential of a client of these options.
let private resolver (options: Props) : string option =
    [ "secrets"; "station" ]
    |> List.tryFind (fun name -> isTrue (SdkOption.walk (pathOf $"feature.{name}.active") options))

let private signer = "the first scheme signs, which the hmac feature does"

/// Skips where no client of this SDK can lack its credential.
let private needKeyless () : unit =
    if firstSchemes |> List.exists (isKind "hmac") then
        skip ("keyless: skipped, " + signer)

    match resolver ((live (quiet [ "base", here ])).Options()) with
    | Some name -> skip $"keyless: skipped, the {name} feature resolves the credential"
    | None -> ()

    if isKeyed then
        skip "keyless: skipped, this SDK's config sets a credential"

/// The credential of the first set.
let private keys (value: string) : Props =
    if needs.IsEmpty then credential [ value; value ] else holding needs value

let credentials =
    suite
        "construction"
        [ test "a client without a credential is refused" (fun () ->
              if bound.IsEmpty then
                  skip "this SDK declares no scheme, so no credential is required"

              let paths = bound |> List.map idPath
              let asked = "set the " + String.concat " and " paths + " option"
              denied (Props()) "auth_required" [ asked; $"""set {pathOf "auth.active"} to false""" ]

              match List.rev paths with
              | last :: (_ :: _ as others) ->
                  for blank in [ false; true ] do
                      let some = holding others "k1"

                      if blank then
                          place some last ""

                      denied some "auth_required" [ $"the {last} option" ]
              | _ -> ()

              for name in [ "secrets"; "station" ] do
                  denied (mapOf [ "feature", mapOf [ name, off ] ]) "auth_required" [])
          test "one with a credential, without auth, in test mode or with secrets is not" (fun () ->
              let on = mapOf [ "active", true ]

              for options in
                  [ credential [ "k1"; "s1" ]
                    authOff
                    mapOf [ "test", on ]
                    mapOf [ "feature", mapOf [ "test", on ] ]
                    mapOf [ "feature", mapOf [ "secrets", on ] ] ] do
                  construct options |> ignore)
          // Station places the credential at the transport, as secrets does:
          // generated, or carried by an instance that the caller extends the client by.
          test "nor is one with an active station" (fun () ->
              if bound.IsEmpty then
                  skip "this SDK declares no scheme, so no credential is required"

              let station (active: bool) = mapOf [ "feature", mapOf [ "station", mapOf [ "active", active ] ] ]
              let stationed = made (probe [ "secrets"; "station"; "test" ])
              stationed (atPath (station true)) |> ignore
              refused "auth_required" (fun () -> stationed (atPath (station false))) |> ignore
              denied (station true) "feature_unknown" [ "no feature is named 'station'" ]

              if isNull (SdkOption.entry "extend").Retired then
                  let own = BaseFeature(Name = "station")
                  construct (joined [ station true; mapOf [ "extend", items [ own ] ] ]) |> ignore

              equal (Some "station") (resolver (atPath (station true)))
              equal None (resolver (atPath (station false))))
          test "keyless" (fun () ->
              needKeyless ()
              let options, sent = heard ok (Props())

              if not required.IsEmpty then
                  refused "auth_required" (fun () -> live options)
                  |> says ($"""set {pathOf "auth.active"} to false""" :: required)

                  equal 0 sent.Count
                  printfn $"""keyless: refused without {String.concat ", " required}"""
              else
                  let _, wire = directly (Props()) (Props())

                  let placing =
                      match first with
                      | Some _ -> placers firstSchemes
                      | None -> [ mapOf [ "auth", held "auth" configured ] ]

                  for scheme in placing do
                      carriesNone scheme wire

                  printfn "keyless: sent 1 request, no credential")
          test "keyless with auth off" (fun () ->
              if isKeyed then
                  skip "keyless: skipped, this SDK's config sets a credential"

              let _, wire = directly authOff (Props())
              carriesNone (Option.defaultWith Props lone) wire
              printfn "keyless: with auth off, sent 1 request, no credential")
          test "a credential partly set" (fun () ->
              if required.Length < 2 then
                  skip "keyless: skipped, the scheme requires fewer than two options"

              needKeyless ()

              for missing in required do
                  let given = List.except [ missing ] required
                  let some = holding given "k1"

                  // Named, so that the refusal names this set's options alone.
                  match first with
                  | Some set when "" <> named set -> place some (pathOf "auth.scheme") (named set)
                  | _ -> ()

                  let options, sent = heard ok some
                  refused "auth_required" (fun () -> live options) |> says [ $"set the {missing} option," ]
                  equal 0 sent.Count
                  printfn $"""keyless: refused without {missing}, given {String.concat ", " given}""")
          test "a credential set" (fun () ->
              if isKeyed || bound.IsEmpty then
                  skip "keyed: skipped, this SDK's config sets a credential or no scheme reads one"

              if firstSchemes |> List.exists (isKind "hmac") then
                  skip ("keyed: skipped, " + signer)

              let paths = if required.IsEmpty then [ idPath bound.Head ] else required
              let given = Props()

              for path in paths do
                  place given path (if bound |> List.tryItem 1 |> Option.map idPath = Some path then "s1" else "k1")

              let _, wire = directly given (Props())
              let scheme = firstSchemes.Head

              let went =
                  match carried scheme wire, whereOf scheme with
                  | [ value ], "query" -> $"{nameOf scheme}={value} in the query"
                  | [ value ], "cookie" -> $"cookie: {nameOf scheme}={value}"
                  | [ value ], _ -> $"{lower (nameOf scheme)}: {value}"
                  | values, _ -> failwith $"{values.Length} credentials were sent"

              printfn $"""keyed: {String.concat ", " paths} set, sent 1 request with {went}""") ]

/// What an unauthorized answer says where the first set lacks these options, and the
/// feature that would place a credential for one of its schemes.
let private unset (names: string list) : string =
    let lacking = firstSchemes |> List.filter (slotIds >> List.exists (fun id -> List.contains (idPath id) names))
    let feature = lacking |> List.tryPick (held "feature" >> Option.ofObj)

    let listed =
        match List.rev names with
        | last :: (_ :: _ :: _ as others) -> String.concat ", " (List.rev others) + " and " + last
        | _ -> String.concat " and " names

    let several = 1 < names.Length
    let verb = if several then "options are" else "option is"

    let ending =
        match feature with
        | None -> ""
        | Some feature -> (if several then ", and" else " and") + $" the {textOf feature} feature is not active"

    $": the {listed} {verb} not set{ending}"

let refusals =
    suite
        "construction: a 401"
        [ test "names the options that the client has not set, and only those" (fun () ->
              needKeyless ()
              let said (options: Props) = (unauthorized null [] options).Said

              if required.IsEmpty then
                  equal (if needs.IsEmpty then bare else bare + unset needs) (said (Props()))
                  printfn $"""keyless: 401 names {if needs.IsEmpty then "no option" else String.concat " and " needs}"""

                  match needs with
                  | first :: (_ :: _ as others) ->
                      equal (bare + unset [ first ]) (said (holding others "k1"))
                      printfn $"""keyless: 401 with {String.concat " and " others} set names {first}"""
                  | _ -> ()

              if not needs.IsEmpty then
                  equal (bare + ": auth is switched off for this client") (said authOff)
                  printfn "keyless: 401 with auth off says so"

              let keyed = said (keys "k1")
              equal bare keyed
              printfn $"keyless: 401 with a credential reads {keyed}"

              // Station places the credential after the auth step, which leaves no mark.
              if isNull (SdkOption.entry "extend").Retired && not (carries "station") then
                  let station = BaseFeature(Name = "station", Active = true)
                  let active = mapOf [ "station", mapOf [ "active", true ] ]
                  equal bare (said (mapOf [ "feature", active; "extend", items [ station ] ]))
                  printfn "keyless: 401 with station active reads bare")
          // What the caller sets under the scheme's name goes out where the client places
          // no credential, and gives way to the one that it places.
          test "names nothing where the caller's own value went out" (fun () ->
              needKeyless ()

              if not required.IsEmpty then
                  skip "the project requires its credential"

              let scheme = lone |> Option.defaultWith (fun () -> mapOf [ "auth", held "auth" configured ])

              if 1 < firstSchemes.Length || (isNull (propAt [ "auth"; "name" ] scheme) && needs.IsEmpty) then
                  printfn "keyless: 401 with the caller's own credential: none, the first set has no one name"
              else
                  let mutable sent = 0
                  let mutable replaced = 0

                  for way in ways scheme "OWN01" do
                      for options in [ Props(); authOff ] do
                          let res = unauthorized scheme [] (joined [ way; options ])
                          equal [ "OWN01" ] (carried scheme res.Wire)
                          equal bare res.Said
                          sent <- sent + 1

                      let res = unauthorized scheme [] (joined [ way; keys "k1" ])

                      match carried scheme res.Wire with
                      | [ value ] -> lacks "OWN01" value
                      | values -> failwith $"{values.Length} values were sent"

                      equal bare res.Said
                      replaced <- replaced + 1

                  let count = $"sent {sent}, replaced {replaced}, bare {sent + replaced}"
                  printfn $"keyless: 401 with the caller's own {whereOf scheme}: {count}")
          // The signer, or the secrets feature that refreshes a token which the caller does
          // not hold. Where the project requires its credential, such a client is refused.
          test "names the feature that a set needs and that is off" (fun () ->
              let needing =
                  sets
                  |> List.filter (fun set ->
                      "" <> named set && schemesOf set |> List.exists (held "feature" >> isNull >> not))

              if needing.IsEmpty then
                  skip "no set of this SDK needs a feature"

              let mutable built = 0
              let mutable denied = 0
              let mutable stood = 0

              for set in needing do
                  let features = schemesOf set |> List.choose (held "feature" >> Option.ofObj) |> List.map textOf
                  let signs = isSigning set
                  let options = if signs then holding (setIds set |> List.map idPath) "v1" else Props()

                  for name in List.filter carries features do
                      place options (pathOf $"feature.{name}.active") false

                  let options = joined [ options; mapOf [ "auth", mapOf [ "scheme", named set ] ] ]

                  if not (textsIn (held "credential" set)).IsEmpty then
                      denies options (if signs then "hmac_inactive" else "auth_required") []
                      denied <- denied + 1
                  else
                      let said = (unauthorized null [] options).Said

                      for name in features do
                          contains $"the {name} feature is not active" said

                      built <- built + 1

                      let own =
                          match schemesOf set with
                          | [ one ] when signs ->
                              match propAt [ "hmac"; "header" ] one with
                              | null -> []
                              | header -> [ schemeAt "header" (textOf header) ]
                          | [ one ] -> [ one ]
                          | _ -> []

                      for scheme in own do
                          for way in ways scheme "CALLER01" do
                              let res = unauthorized scheme [] (joined [ options; way ])
                              equal bare res.Said
                              equal [ "CALLER01" ] (carried scheme res.Wire)
                              stood <- stood + 1

              let made = $"{built} set(s) constructed with a feature off and a 401 named it, {denied} refused"
              printfn $"features: {made}, the caller's credential sent for one on {stood} request(s)") ]

// ---- options

let private placed (path: string) (value: obj) : Props = holding [ path ] value

/// An option that this SDK refuses before anything else, where it was set, and the
/// words of its refusal.
type private Case =
    { Options: Props
      Code: string
      At: string
      Text: string }

/// Each former path that an active option lists, naming each option set there now.
let private moved: Case list =
    [ for entry in SdkOption.entries do
          for was in (if entry.Active then entry.Was else []) do
              was, entry.Path ]
    |> List.groupBy fst
    |> List.sortBy fst
    |> List.map (fun (at, paths) ->
        let now = paths |> List.map snd |> List.sort |> String.concat " or "

        { Options = placed at "sample"
          Code = "option_moved"
          At = at
          Text = $"has moved: set {now} instead" })

/// A value as an option's record writes it: null, a whole number, or a quoted text.
let private literal (text: string) : obj =
    if "null" = text then null
    elif Regex.IsMatch(text, @"\A-?[0-9]+\z") then box (int64 text)
    else box (text.Trim(text[0]))

/// A value in the form that an option had, where it had it.
let private earlier: Case list =
    let samples: Map<string, obj> =
        Map [ "string", "prod"; "map", mapOf [ "region", "eu" ]; "number", 1; "null", null ]

    [ for entry in SdkOption.entries do
          if entry.Active && not (isNull entry.Earlier) then
              let form = entry.Earlier

              let value =
                  if "option_retyped" = form.Code then
                      literal (Array.last (form.Text.Split " in place of "))
                  else
                      samples[form.From]

              { Options = placed form.At value
                Code = form.Code
                At = form.At
                Text = form.Text } ]

let private retired: Case list =
    [ for entry in SdkOption.entries do
          if not (isNull entry.Retired) then
              { Options = placed entry.Path true
                Code = "option_retired"
                At = entry.Path
                Text = "is retired: " + entry.Retired } ]

/// A credential that no scheme reads, at its path or at a former path that only such
/// options list, the first of them giving the reason.
let private unused: Case list =
    let listed = moved |> List.map _.At

    [ for entry in SdkOption.entries do
          if not (isNull entry.Unused) then
              for at in entry.Path :: entry.Was do
                  if not (List.contains at listed) then
                      { Options = placed at "sample"
                        Code = "option_unused"
                        At = at
                        Text = "is not used: " + entry.Unused } ]
    |> List.distinctBy _.At

let private message (case: Case) : string = $": the {case.At} option {case.Text}"

/// Each is refused alone, with auth off beside it where that is another key.
let private refusesAll (cases: Case list) : unit =
    let isApart (case: Case) = case.At.Split('.')[0] <> (pathOf "auth.active").Split('.')[0]

    for case in cases do
        let options = copied case.Options :?> Props

        if isApart case then
            place options (pathOf "auth.active") false

        let err = refused case.Code (fun () -> probed options)
        check $"expected an end of {show (message case)}, got {show err.Message}" (err.Message.EndsWith(message case))

/// Options in test mode, of a base and no credential, with these switches on.
let private turning (on: string list) : Props =
    let options = asGiven (quiet [ "base", here ])

    for path in on do
        place options path true

    options

let private switch (name: string) : string = pathOf $"feature.{name}.active"

/// The config as a model that turns the feature on leaves it.
let private turnedOnIn (name: string) : Props =
    let map = copied config :?> Props
    let inside = pathOf "feature" + "." + name + "."

    let path =
        if (switch name).StartsWith inside then
            $"feature.{name}.options.{(switch name).Substring inside.Length}"
        else
            "options." + switch name

    place map path true
    map

let options =
    suite
        "construction: an option"
        [ test "the server in use, by name, base or variable" (fun () ->
              let server (name: string) : string * obj = "server", mapOf [ "name", name ]

              for given, want in
                  [ [ server "sandbox" ], "https://sandbox.example.test"
                    [ server ownServer ], "https://eu.api.example.test"
                    [ server "sandbox"; "base", box "http://localhost:9000" ], "http://localhost:9000"
                    [], "https://eu.api.example.test"
                    [ region "us" ], "https://us.api.example.test" ] do
                  equal want (construct (quiet given) |> held "base")

              denied (quiet [ server "prod" ]) "server_unknown" [ "'prod'"; ownServer + ", sandbox" ]
              denied (quiet [ server "prod"; "test", mapOf [ "active", true ] ]) "server_unknown" [])
          test "a server's variable that is left empty is refused, but in test mode" (fun () ->
              denied
                  (quiet [ region "" ])
                  "server_var_required"
                  [ "the server variable 'region' is required"; template ]

              let mocked = mapOf [ region ""; "test", mapOf [ "active", true ] ]
              equal "https://test-region.api.example.test" (construct mocked |> held "base")

              // The refusal quotes the URL, which may hold a credential.
              let secret = "ZZSECRET9"
              let url = $"https://zzuser:{secret}@api.example.test/bot{{zzvar}}"
              let given = quiet [ "base", url; "clean", mapOf [ "values", items [ secret ] ] ]
              let err = refused "server_var_required" (fun () -> live given)
              contains "the server variable 'zzvar' is required" err.Message
              lacks secret err.Message)
          test "an invalid one is refused, without a credential that it holds" (fun () ->
              denied (quiet [ "base", mapOf [ "zz", "ZZVALUE1" ] ]) "options_invalid" [ "base"; "ZZVALUE1" ]

              // The value is a credential where the SDK takes one, else a value to clean.
              let given = credential [ "ZZSECRET1"; "s1" ]
              let listed = mapOf [ "clean", mapOf [ "values", items [ "ZZSECRET1" ] ] ]
              let given = if 0 < given.Count then given else listed
              let bad = joined [ given; mapOf [ "base", mapOf [ "zz", "ZZSECRET1" ] ] ]
              let err = refused "options_invalid" (fun () -> construct bad)
              lacks "ZZSECRET1" (string err))
          test "a feature that the SDK does not generate is refused where it is on" (fun () ->
              let on = mapOf [ "active", true ]
              let feature (entries: (string * obj) list) : string * obj = "feature", mapOf entries
              let words = [ "no feature is named 'nosuch'"; "the SDK generates secrets, test" ]
              denied (quiet [ feature [ "nosuch", on ] ]) "feature_unknown" words

              let listed = items [ mapOf [ "name", "nosuch"; "active", true ] ]
              denied (quiet [ "feature", listed ]) "feature_unknown" [ "'nosuch'" ]
              denied (mapOf [ feature [ "nosuch", on; "secrets", on ] ]) "feature_unknown" [ "'nosuch'" ]

              let mask = construct (quiet []) |> SdkOption.walk (settingPath "clean.mask")
              let clean: string * obj = "clean", mapOf [ "values", items [ "nosuch" ] ]
              let words = [ $"no feature is named '{textOf mask}'" ]
              denied (quiet [ clean; feature [ "nosuch", on ] ]) "feature_unknown" words

              for entry in [ off; Props() ] do
                  construct (quiet [ feature [ "nosuch", entry ] ]) |> ignore

              let carried = quiet [ feature [ "nosuch", on ]; "extend", items [ BaseFeature(Name = "nosuch") ] ]
              let extend = SdkOption.entry "extend"

              if isNull extend.Retired then
                  construct carried |> ignore
              else
                  denied carried "option_retired" [ $"the {extend.Path} option is retired" ])
          test "one at a key that it has left is refused" (fun () ->
              let cases = moved @ (earlier |> List.filter (fun case -> "option_moved" = case.Code))
              check "this SDK's table moves no option" (not cases.IsEmpty)
              refusesAll cases
              let twice = cases |> List.filter _.Text.Contains(" or ")
              printfn $"moved: refused {cases.Length} key(s), {twice.Length} naming more than one option")
          test "a value of the type that one had is refused" (fun () ->
              let cases = earlier |> List.filter (fun case -> "option_retyped" = case.Code)
              let values = cases |> List.map (fun case -> SdkOption.walk case.At case.Options)
              check "this SDK's table retypes no text" (values |> List.exists (fun value -> value :? string))
              check "this SDK's table retypes no null" (values |> List.exists isNull)
              refusesAll cases
              printfn $"retyped: refused {cases.Length} value(s)")
          test "a retired one is refused" (fun () ->
              check "this SDK's table retires no option" (not retired.IsEmpty)
              refusesAll retired
              printfn $"retired: refused {retired.Length} option(s)")
          test "a credential that no scheme reads is refused" (fun () ->
              // A path that an active option lists is refused as moved, though an unused
              // option is set at it.
              let taken =
                  [ for entry in SdkOption.entries do
                        if not (isNull entry.Unused) then
                            yield! moved |> List.filter (fun case -> entry.Path = case.At) ]

              if unused.IsEmpty && taken.IsEmpty then
                  skip "this SDK reads every credential that its table holds"

              refusesAll (unused @ taken)
              printfn $"unused: refused {unused.Length} key(s), {taken.Length} an active option took over")
          // Of keys as deep, the first in the option table, whatever order they come in.
          test "of several refused, the deepest is named" (fun () ->
              let slots =
                  [ for entry in SdkOption.entries do
                        for at in (if entry.Active then entry.Was else []) do
                            at, entry.Slot

                        if not (isNull entry.Retired) then
                            entry.Path, entry.Slot ]

              let slot (case: Case) = slots |> List.find (fst >> (=) case.At) |> snd
              let cases = moved @ retired |> List.sortBy slot
              let depth (case: Case) = case.At.Split('.').Length
              let root (case: Case) = case.At.Split('.')[0]

              let pair (isDeeper: bool) =
                  List.allPairs cases cases
                  |> List.find (fun (one, other) ->
                      slot one < slot other
                      && root one <> root other
                      && (if isDeeper then depth one < depth other else depth one = depth other))

              // A shallow key early in the table and a deeper one after it: the first in
              // the table alone would name the shallow one.
              let shallow, deep = pair true
              let early, late = pair false

              for want, other in [ deep, shallow; early, late ] do
                  for order in [ [ want; other ]; [ other; want ] ] do
                      let err = refused want.Code (fun () -> probed (joined (order |> List.map _.Options)))
                      check $"{show err.Message} names another" (err.Message.EndsWith(message want))

              printfn $"deepest: {deep.At} over {shallow.At}, {early.At} over {late.At}")
          // One of a feature only where the client has that feature on, however it does.
          test "a required one" (fun () ->
              let asked = SdkOption.entries |> List.filter _.Required

              if asked.IsEmpty then
                  skip "this SDK requires no option"

              let names =
                  asked
                  |> List.choose (_.Feature >> Option.ofObj)
                  |> List.distinct
                  |> List.filter ((<>) "test")

              let mocked (names: string list) =
                  made config (turning (SdkOption.path "test.active" :: List.map switch names))

              // A test client is refused for none, and shows which start with no value.
              let held = mocked names

              let unset =
                  asked
                  |> List.filter (fun entry -> "" = textOf (SdkOption.walk entry.Path held))

              let own = names |> List.filter (fun name -> isTrue (SdkOption.walk (switch name) (mocked [])))
              let mutable refusals = 0
              let mutable created = 0

              let judge (config: Props) (on: string list) (options: Props) =
                  match unset |> List.tryFind (fun entry -> isNull entry.Feature || List.contains entry.Feature on) with
                  | None ->
                      made config options |> ignore
                      created <- created + 1
                  | Some entry ->
                      refused "option_required" (fun () -> made config options)
                      |> says [ $": the {entry.Path} option is required" ]

                      refusals <- refusals + 1

              judge config own (turning [])

              for name in names do
                  let others = List.except [ name ] own
                  let without = turning []
                  place without (switch name) false
                  judge config (name :: others) (turning [ switch name ])
                  judge (turnedOnIn name) (name :: others) (turning [])
                  judge config others without
                  judge (turnedOnIn name) others without

                  if switch name = pathOf "feature" + "." + name + ".active" then
                      let listed = turning []
                      place listed (pathOf "feature") (items [ mapOf [ "name", name; "active", true ] ])
                      judge config (name :: others) listed

              printfn $"required: refused {refusals} client(s), created {created} with its feature off")
          test "test.active puts the client in test mode" (fun () ->
              let mocked = placed (SdkOption.path "test.active") true

              for options in [ probed mocked; (ProjectNameSDK(pairs mocked)).Options() ] do
                  equal true (SdkOption.walk (SdkOption.path "test.active") options)
                  equal true (SdkOption.walk (switch "test") options)

              equal "test" (ProjectNameSDK(pairs mocked)).Mode)
          test "a list replaces its default whole, of the option or of the config" (fun () ->
              let lists =
                  SdkOption.entries
                  |> List.filter (fun entry -> entry.Active && 1 < (itemsIn entry.Default).Length)

              check "this SDK's table has no list of two or more defaults" (not lists.IsEmpty)
              let plain = probe [ "secrets"; "test" ]
              let listed = copied plain :?> Props
              let authoff = pathOf "auth.active"

              for entry in lists do
                  place listed ("options." + entry.Path) (Items(List.rev (itemsIn entry.Default)))

              for entry in lists do
                  for config in [ plain; listed ] do
                      let beneath = SdkOption.walk ("options." + entry.Path) config |> orElse (fun () -> entry.Default)
                      let one = Items [ (itemsIn entry.Default).Head ]
                      let given = placed authoff false
                      place given entry.Path one
                      equal one (SdkOption.walk entry.Path (made config given))
                      equal beneath (SdkOption.walk entry.Path (made config (placed authoff false)))

              printfn $"""lists: {lists |> List.map _.Path |> String.concat ", "} replaced whole""")
          // Whether its switch alone is given or the model starts it, wherever this SDK sets
          // the switch.
          test "a feature that starts has the model's settings" (fun () ->
              let features = held "feature" config |> asProps |> pairs |> List.map fst
              let mutable count = 0

              for on in [] :: [ for name in features -> [ switch name ] ] do
                  let options = filled [] (turning on)
                  let out = made config options

                  for name in features do
                      if isTrue (SdkOption.walk (switch name) out) then
                          for key, value in pairs (asProps (propAt [ "feature"; name; "options" ] config)) do
                              let path = $"""{pathOf "feature"}.{name}.{key}"""

                              if "active" <> key && isNull (SdkOption.walk path options) then
                                  equal value (SdkOption.walk path out)
                                  count <- count + 1

              printfn $"features: a client held {count} setting(s) of the model")
          // Each map that an option with a default sits in: an empty one is filled, and so is
          // none of another kind, nor one in place of the feature map that test mode
          // switches the mock on in.
          test "a value given where a map is expected is refused" (fun () ->
              let typed = SdkOption.entries |> List.filter (fun entry -> entry.Active && not (isNull entry.Default))

              let maps =
                  [ for entry in typed do
                        let keys = List.ofArray (entry.Path.Split '.')
                        for size in 1 .. keys.Length - 1 -> String.concat "." (List.truncate size keys) ]
                  |> List.distinct
                  |> List.sort

              check "this SDK's table has no option with a default inside a map" (not maps.IsEmpty)

              for path in maps do
                  let given = placed path (Props())
                  place given (pathOf "auth.active") false
                  let out = probed given

                  for entry in typed do
                      if entry.Path.StartsWith(path + ".") then
                          equal entry.Default (SdkOption.walk entry.Path out)

              let mocked (path: string) =
                  let map = placed path 5
                  place map (SdkOption.path "test.active") true
                  map

              let cases =
                  [ for path in maps do
                        for value in [ box 123; "x" ] -> placed path value ]
                  @ List.map mocked [ SdkOption.path "feature"; pathOf "feature.test" ]

              for given in cases do
                  refused "options_invalid" (fun () -> probed given) |> ignore

              printfn $"construction: refused {cases.Length} value(s) given where a map is expected")
          // A built client's options are fixed: neither a write into them, nor a new map in
          // their place, nor a write into the copy that options gives reaches a request.
          test "a write into the options of a client changes no request" (fun () ->
              let given =
                  quiet [ "headers", mapOf [ "x-probe-a", "1" ]; "feature", mapOf [ "cache", off ] ]

              let options, sent = heard ok given
              let client = live options
              let root = client.GetRootCtx()

              let call () =
                  let res = client.Direct [ "path", "/probe" ]
                  equal [ null; box true ] [ held "err" res; held "ok" res ]
                  let utility = client.GetUtility()
                  let map = mapOf [ "opname", "list"; "point", operation null ]
                  let ctx = utility.MakeContext map root
                  utility.MakeSpec ctx |> ignore
                  utility.MakeRequest ctx |> ignore
                  utility.MakeResponse ctx |> ignore
                  equal null ctx.Result.Err

              let writes: (unit -> unit) list =
                  [ for map in [ root.Options; client.Options() ] do
                        fun () -> (SdkOption.walk (pathOf "headers") map :?> Props)["x-probe-b"] <- "2"
                        fun () -> place map (pathOf "base") "https://written.example.test"
                    fun () ->
                        root.Options <-
                            atPath (
                                mapOf
                                    [ "base", "https://written.example.test"
                                      "headers", mapOf [ "x-probe-c", "3" ] ]
                            ) ]

              call ()

              for write in writes do
                  write ()
                  call ()

              let probes (headers: Props) =
                  [ for kv in headers do if (lower kv.Key).StartsWith "x-probe-" then lower kv.Key ]

              equal (2 * (1 + writes.Length)) sent.Count

              for wire in sent do
                  check $"a request went to {wire.Url}" (wire.Url.StartsWith here)
                  equal [ "x-probe-a" ] (probes wire.Headers)

              let held' = atHome (client.Options())
              equal here (held "base" held')
              equal [ "x-probe-a" ] (probes (held "headers" held' :?> Props)))
          test "no program outside this SDK can replace them" (fun () ->
              let setter = typeof<Context>.GetProperty("Options").SetMethod
              check $"the setter is {setter}" (isNull setter || setter.IsAssembly)
              check "a client takes an assignment" (isNull (typeof<ProjectNameSDK>.GetProperty "Options")))
          // A name in any case replaces the client's, null removes one, and a credential is
          // masked.
          test "a call's own headers reach that call alone" (fun () ->
              let probes (wire: Wire) =
                  [ for kv in wire.Headers do
                        if (lower kv.Key).StartsWith "x-probe-" then
                            $"{lower kv.Key}={textOf kv.Value}" ]
                  |> List.sort

              let sends (client: ProjectNameSDK) (sent: List<Wire>) (headers: (string * obj) list) =
                  let ctrl = if headers.IsEmpty then [] else [ "ctrl", box [ "headers", headers ] ]
                  let res = client.Direct([ "path", box "/probe" ] @ ctrl)
                  equal [ null; box true ] [ held "err" res; held "ok" res ]
                  probes (Seq.last sent)

              let options, sent = heard ok (quiet [ "headers", mapOf [ "x-probe-a", "1"; "x-probe-b", "2" ] ])
              let client = live options
              let changed = [ "X-Probe-A", box "9"; "x-probe-b", null; "x-probe-c", "3" ]
              equal [ "x-probe-a=9"; "x-probe-c=3" ] (sends client sent changed)
              equal [ "x-probe-a=1"; "x-probe-b=2" ] (sends client sent [])
              sends client sent [ "Authorization", "Bearer call-token-k3v8" ] |> ignore
              let said = client.GetUtility().Clean (client.GetRootCtx()) "sent Bearer call-token-k3v8"
              lacks "call-token-k3v8" (textOf said)

              // Where the scheme places its credential in a header, a call's own goes there.
              match firstSchemes with
              | [ scheme ] when "header" = whereOf scheme && (not (isKind "hmac" scheme) || carries "hmac") ->
                  let quietly = mapOf [ "secrets", off ]
                  let given = joined [ credential [ "client-key-q7"; "client-pass-q7" ]; mapOf [ "feature", quietly ] ]
                  let options, sent = heard ok (joined [ given; mapOf [ "auth", mapOf [ "name", "x-probe-key" ] ] ])
                  equal [ "x-probe-key=call-key-w2" ] (sends (live options) sent [ "X-Probe-Key", "call-key-w2" ])
              | _ -> printfn "construction: no one scheme sends a header, so a call's own goes unpinned") ]

// ---- sets of schemes

/// A value for every option of a set, and its signer on.
let private keysOf (set: Props) : Props =
    let map = holding (setIds set |> List.map idPath) "v1"

    if isSigning set && carries "hmac" then
        place map (pathOf "feature.hmac.active") true

    map

/// Less the features that resolve a credential once the client is built.
let private quietly (options: Props) : Props =
    let map = copied options :?> Props

    for name in [ "secrets"; "station" ] do
        if carries name then
            place map (pathOf $"feature.{name}.active") false

    map

let private asked (set: Props) : string list = ids (held "credential" set)

/// Whether a client can send the set: where the project requires its credential, one
/// that signs needs the signer.
let private isBuildable (set: Props) : bool =
    not (isSigning set) || carries "hmac" || (asked set).IsEmpty

let private several =
    sets |> List.filter (fun set -> 1 < (schemesOf set).Length)

let private namedSets = sets |> List.filter (fun set -> "" <> named set && isBuildable set)

let private byName (name: string) : Props = mapOf [ "auth", mapOf [ "scheme", name ] ]

let credentialSets =
    suite
        "construction: a set of schemes"
        [ // A set of one scheme by a kind that no other scheme has, too.
          test "is named by its schemes, in any order" (fun () ->
              if namedSets.IsEmpty then
                  skip "this SDK declares no named set"

              let all = sets |> List.collect schemesOf |> List.distinctBy named
              let kindOf (scheme: Props) = textOf (held "kind" scheme)
              let count (kind: string) = all |> List.filter (isKind kind) |> List.length
              let isName (name: string) = all |> List.exists (named >> (=) name)

              let chooses (set: Props) (name: string) =
                  equal (named set) (chosenSet (joined [ keysOf set; byName name ]))

              let mutable byKind = 0

              for set in namedSets do
                  let schemes = schemesOf set
                  chooses set (named set)
                  chooses set (schemes |> List.map named |> List.rev |> String.concat "+")

                  match schemes with
                  | [ one ] when 1 = count (kindOf one) && not (isName (kindOf one)) ->
                      chooses set (kindOf one)
                      byKind <- byKind + 1
                  | _ -> ()

              let listed = sets |> List.map named |> String.concat ", "
              denies (byName "zznoset") "scheme_unknown" [ "'zznoset'"; listed ]

              // A scheme that no set sends alone, whose refusal names the set that has it.
              let inner =
                  several
                  |> List.collect (fun set -> schemesOf set |> List.map (fun scheme -> named scheme, set))
                  |> List.tryFind (fun (name, _) -> not (sets |> List.exists (named >> (=) name)))

              for name, set in Option.toList inner do
                  denies (byName name) "scheme_unknown" [ $"'{name}'"; named set ]

              let shared =
                  all |> List.map kindOf |> List.tryFind (fun kind -> 1 < count kind && not (isName kind))

              for kind in Option.toList shared do
                  denies (byName kind) "scheme_ambiguous" [ $"'{kind}'" ]

              let refusals = 1 + Option.count inner + Option.count shared
              printfn $"sets: named {namedSets.Length} set(s), {byKind} by kind, refused {refusals} name(s)")
          // Or the one that the server in use takes, else the first, sent with what it has.
          test "is the first whose every option has a value where none is named" (fun () ->
              let usable = List.filter isBuildable sets

              if usable.Length < 2 then
                  skip "this SDK declares one set"

              let mutable met = 0

              for set in usable do
                  let given = setIds set

                  let first =
                      sets |> List.find (setIds >> List.forall (fun id -> List.contains id given))

                  equal (named first) (chosenSet (keysOf set))

                  if same first set then
                      met <- met + 1

              equal (named sets.Head) (chosenSet (mapOf [ "test", mapOf [ "active", true ] ]))

              let byServer =
                  [ for server in mapsIn (held "servers" config) do
                        for set in usable do
                            if isText (named set) (held "set" server) then
                                let chosen = mapOf [ "server", mapOf [ "name", held "name" server ] ]
                                equal (named set) (chosenSet (joined [ keysOf set; chosen ]))
                                set ]

              printfn
                  $"sets: chose {met} of {usable.Length} set(s) by their values, {byServer.Length} by the server")
          test "a client that can send none is refused, naming each" (fun () ->
              let needing = sets |> List.filter (asked >> List.isEmpty >> not)

              match sets with
              | first :: _ when not (asked first).IsEmpty -> ()
              | _ -> skip "the project requires no credential of the first set of this SDK"

              let words =
                  match needing with
                  | [ one ] -> $"""set the {String.concat " and " (asked one)} option"""
                  | _ ->
                      needing
                      |> List.map (asked >> List.map (fun path -> $"`{path}`") >> String.concat " and ")
                      |> String.concat ", or "
                      |> (+) "set "

              denies (quietly (Props())) "auth_required" [ words; $"""set {pathOf "auth.active"} to false""" ]
              let named' = needing |> List.filter (fun set -> List.exists (same set) namedSets)

              for set in named' do
                  let name = byName (named set)
                  let words = $"""set the {String.concat " and " (asked set)} option"""
                  denies (joined [ quietly (Props()); name ]) "auth_required" [ words ]
                  chosen (joined [ quietly (keysOf set); name ]) |> ignore

              let each = $"{named'.Length} named set(s) without their own options"
              printfn $"sets: refused naming {needing.Length} set(s), and {each}")
          test "of several takes no auth.name or auth.prefix" (fun () ->
              let several = List.filter isBuildable several

              if several.IsEmpty then
                  skip "every set of this SDK holds one scheme"

              for set in several do
                  for key in [ "name"; "prefix" ] do
                      let options = joined [ keysOf set; mapOf [ "auth", mapOf [ "scheme", named set; key, "zz" ] ] ]
                      denies options "set_placement" [ $"'{named set}'"; pathOf ("auth." + key) ]

              printfn $"sets: refused auth.name and auth.prefix for {several.Length} set(s) of several schemes") ]

// ---- where a credential goes, and what gives way to it

let private userOf (key: string) (pass: string) : string =
    Convert.ToBase64String(Encoding.UTF8.GetBytes $"{key}:{pass}")

/// Skips where a client of this SDK places no one credential that a caller could set
/// under another name.
let private renamable () : Props =
    let scheme =
        match firstSchemes with
        | [ one ] when not (isKind "hmac" one || isKeyed) -> one
        | _ -> skip "the first set of this SDK places no one credential a client could rename"

    match resolver ((live (quiet [ "base", here ])).Options()) with
    | Some name -> skip $"keyless: skipped, the {name} feature resolves the credential"
    | None -> scheme

let placements =
    suite
        "construction: a credential"
        [ test "goes where its scheme places it, and nowhere with auth off" (fun () ->
              let alone =
                  sets
                  |> List.choose (fun set ->
                      match schemesOf set with
                      | [ one ] when isPlacing one -> Some one
                      | _ -> None)

              let alone = if sets.IsEmpty then List.filter isPlacing (List.truncate 1 schemes) else alone

              if alone.IsEmpty then
                  skip "this SDK declares no scheme placing a credential that a set sends alone"

              for scheme in alone do
                  let want =
                      if isKind "basic" scheme then userOf "ZZKEY01" "ZZPASS01" else "ZZKEY01"

                  let name = if "" = named scheme then Props() else byName (named scheme)
                  let keys = credentialOf scheme [ "ZZKEY01"; "ZZPASS01" ]

                  for active in [ true; false ] do
                      let options = quietly (joined [ keys; name ])
                      place options "auth.active" active
                      let _, wire = directly options (Props())

                      match carried scheme wire with
                      | [ one ] when active -> contains want one
                      | [] when not active -> ()
                      | other -> failwith $"with auth.active {active}, {other.Length} credential(s) were sent"

                  let paths = slotIds scheme |> List.map idPath |> String.concat ", "
                  printfn $"""credential: {textOf (held "kind" scheme)} through {paths}, none with auth off""")
          test "of a set of several goes where each scheme places its own" (fun () ->
              let raw = several |> List.filter (fun set -> List.forall isPlacing (schemesOf set))

              if raw.IsEmpty then
                  skip "no set of this SDK places several credentials"

              let mutable count = 0

              for set in raw do
                  let values = schemesOf set |> List.mapi (fun at scheme -> scheme, $"SETKEY0{at}", $"SETPASS0{at}")

                  let keys =
                      [ for scheme, key, pass in values -> credentialOf scheme [ key; pass ] ]

                  let _, wire = directly (quietly (joined (byName (named set) :: keys))) (Props())

                  for scheme, key, pass in values do
                      let want = if isKind "basic" scheme then userOf key pass else key

                      match carried scheme wire with
                      | [ one ] -> contains want one
                      | other -> failwith $"{other.Length} credentials stand where {named scheme} places one"

                      count <- count + 1

              let many = $"{count} credential(s) of {raw.Length} set(s) of several schemes"
              printfn $"sets: placed {many}, each where its scheme declares it")
          // What the caller sets under either name goes out where the client places none,
          // and is a value to clean. Both names give way to the client's own.
          test "that a client renames" (fun () ->
              let declared = renamable ()
              let auth = mapOf [ "name", "X-App-Id" ]

              let without =
                  mapOf [ "auth", over auth (mapOf [ "active", false ]) ]
                  :: (if required.IsEmpty then [ mapOf [ "auth", auth ] ] else [])

              let where = whereOf declared
              let renamed = schemeAt where "X-App-Id"
              let mutable sent = 0
              let mutable replaced = 0

              for scheme in [ declared; renamed ] do
                  for way in ways scheme "RENAMED01" do
                      for options in without do
                          let res = unauthorized scheme [] (joined [ way; options ])
                          equal [ "RENAMED01" ] (carried scheme res.Wire)
                          check $"{show way} went out unregistered" (isMasked res.Client "RENAMED01")
                          sent <- sent + 1

                      let keys = credential [ "KEYED01"; "KEYED02" ]
                      let res = unauthorized scheme [] (joined [ way; mapOf [ "auth", auth ]; keys ])
                      lacks "RENAMED01" (show (mapOf [ "url", res.Wire.Url; "headers", res.Wire.Headers ]))
                      equal 1 (carried renamed res.Wire).Length
                      replaced <- replaced + 1

              printfn $"renamed: the caller's {where} went out {sent} time(s) and gave way {replaced} time(s)")
          test "or any header that a client sets replaces a default of its name, in any case" (fun () ->
              let defaults = held "headers" configured |> asProps |> pairs |> List.map fst

              if defaults.IsEmpty then
                  skip "this SDK sends no header by default"

              for name in defaults do
                  for own in spellings name do
                      let _, wire = directly (quiet [ "headers", mapOf [ own, "CLIENT01" ] ]) (Props())
                      equal [ "CLIENT01" ] (valuesOf own wire.Headers))
          // Itself, or as its operation's header or cookie argument, in place of the
          // client's and of the credential. A query argument gives way to a credential, and
          // is then no secret.
          test "that a call passes goes out, and the call is not changed" (fun () ->
              let declared = placers firstSchemes |> List.tryHead
              let keys = credential [ "KEYED01"; "KEYED02" ]

              let cases =
                  [ schemeAt "header" "x-probe-a", false
                    for scheme in Option.toList declared do
                        scheme, false

                        if 1 = firstSchemes.Length then
                            scheme, true ]

              let mutable sent = 0
              let mutable replaced = 0

              for scheme, isKeyed in cases do
                  let name = nameOf scheme
                  let isQuery = "query" = whereOf scheme
                  let isDeclared = declared |> Option.exists (same scheme)

                  let calls =
                      if isQuery then
                          [ mapOf [ "query", mapOf [ name, "CALL01" ] ]
                            mapOf [ "path", $"/probe?{name}=CALL01" ] ]
                      else
                          List.rev (ways scheme "CALL01")

                  let clients = ways scheme "CLIENT01"

                  for at, call in List.indexed calls do
                      let own = clients[at % clients.Length]
                      let given = quietly (joined [ (if isKeyed then keys else authOff); own ])
                      let before = StructUtils.jsonify call
                      let client, wire = directly given call
                      equal [ "CALL01" ] (carried scheme wire)
                      equal before (StructUtils.jsonify call)
                      check $"{before} went out unregistered" (not isDeclared || isMasked client "CALL01")
                      sent <- sent + 1

                      let givesWay = isKeyed && isQuery

                      // An operation through a binary handle takes its arguments from the
                      // entity's match, and counts for neither.
                      let transfer = mapOf [ "slot", ""; "direction", "write" ]
                      let matching = mapOf [ name, "CALL01" ]

                      for how in
                          [ [ "reqmatch", box matching ]
                            [ "match", matching; "ctrl", mapOf [ "transfer", transfer ] ] ] do
                          let res = unauthorized scheme how given

                          if givesWay then
                              match carried scheme res.Wire with
                              | [ one ] -> contains "KEYED01" one
                              | other -> failwith $"{other.Length} values were sent"

                              check "what gave way was registered" (not (isMasked res.Client "CALL01"))
                          else
                              equal [ "CALL01" ] (carried scheme res.Wire)

                      if givesWay then replaced <- replaced + 1 else sent <- sent + 1

              printfn $"call: what a call passed went out {sent} time(s) and gave way {replaced} time(s)")
          // In a set of several it stands in for the scheme that it names, beside the
          // credentials of the others. Under the first set's name it gives way to another
          // set, and goes out where that one sends nothing.
          test "that a caller sets beside a set" (fun () ->
              let isFree (set: Props) = (asked set).IsEmpty && List.forall isPlacing (schemesOf set)
              let first = placers firstSchemes

              let isApart (set: Props) =
                  List.allPairs (schemesOf set) first
                  |> List.forall (fun (one, other) -> not (isSamePlace one other))

              let others =
                  sets
                  |> List.skip (min 1 sets.Length)
                  |> List.filter (fun set -> isFree set && not first.IsEmpty && isApart set)

              let several = List.filter isFree several

              if several.IsEmpty && others.IsEmpty then
                  skip "no set of this SDK leaves a name for the caller to set"

              match resolver ((live (quiet [ "base", here ])).Options()) with
              | Some name -> skip $"keyless: skipped, the {name} feature resolves the credential"
              | None -> ()

              let send (set: Props) (scheme: Props) (way: Props) (keys: Props list) =
                  unauthorized scheme [] (joined (keys @ [ byName (named set); way ]))

              let mutable beside = 0
              let mutable dropped = 0
              let mutable kept = 0

              for set in several do
                  for scheme in schemesOf set do
                      let rest = schemesOf set |> List.filter (same scheme >> not)
                      let keys = [ for other in rest -> credentialOf other [ "SETKEY01" ] ]

                      for way in ways scheme "CALLER01" do
                          let res = send set scheme way keys
                          equal [ "CALLER01" ] (carried scheme res.Wire)

                          for other in rest do
                              equal 1 (carried other res.Wire).Length

                          equal bare res.Said
                          beside <- beside + 1

              for set in others do
                  for scheme in first do
                      for way in ways scheme "CALLER01" do
                          equal [] (carried scheme (send set scheme way [ keysOf set ]).Wire)
                          dropped <- dropped + 1
                          equal [ "CALLER01" ] (carried scheme (send set scheme way []).Wire)
                          kept <- kept + 1

              let gone = $"went out beside {beside} credential(s), gave way to {dropped} other set(s)"
              printfn $"sets: the caller's credential {gone}, and went out for {kept} that sent none") ]
