// ProjectName SDK utility: makeOptions - a client's options: merged, checked, and
// read once into their table.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeOptions

open System
open System.Collections.Concurrent
open System.Reflection
open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk

/// The auth options that a scheme sets, by what follows `auth.` in each one's id.
let private schemeAuthKeys = [ "prefix"; "name" ]

/// The options that hold the caller's own names.
let private named = [ "headers"; "params"; "server.variable" ]

/// A credential is one by its record, wherever the model moves it.
let private secrets =
    SdkOption.entries |> List.filter (fun entry -> entry.Active && entry.Secret)

/// The options whose type the spec cannot default: lists and integers.
let private typed =
    SdkOption.entries
    |> List.filter (fun entry -> entry.Active && not (isNull entry.Default))

let private cleanValues = cleanDefaults ()

// ---- paths

/// An option's value in a map of options, by its id.
let private read (id: string) (options: Props) : obj =
    SdkOption.walk (SdkOption.path id) options

/// The same for an option that holds names, as the caller wrote it: a list of pairs
/// may repeat one.
let private readNames (id: string) (options: Props) : obj =
    (box options, (SdkOption.path id).Split '.')
    ||> Array.fold (fun node key -> held key (namesOf node))
    |> nameMap
    |> sentForm

/// Sets a value at a path, making the maps absent on the way. What stands on the
/// way and is not a map is left for validation to refuse.
let private place (path: string) (value: obj) (options: Props) : unit =
    let rec put (keys: string list) (map: Props) =
        match keys with
        | [] -> ()
        | [ key ] -> map[key] <- value
        | key :: rest ->
            if isNull (held key map) then
                map[key] <- Props()

            map[key] |> asProps |> Option.ofObj |> Option.iter (put rest)

    put (List.ofArray (path.Split '.')) options

/// A value as a caller passes it at a path, in the words of ts: `{ a: { b: value } }`.
let private passed (path: string) (value: string) : string =
    Array.foldBack (fun key inner -> "{ " + key + ": " + inner + " }") (path.Split '.') value

/// The values of one map over another, which changes: maps merge at every depth, and
/// anything else, a list among them, replaces what is beneath it.
let rec internal overlay (beneath: obj) (over: obj) : obj =
    match beneath, over with
    | _, null -> beneath
    | (:? Props as map), (:? Props as over) ->
        for kv in over do
            map[kv.Key] <- if isNull kv.Value then null else overlay (held kv.Key map) kv.Value

        map
    | _ -> over

// ---- what is asked before there is a table

let private untabled (options: Props) : Context =
    Context(mapOf [ "options", options ], null)

/// The secrets and station features supply the credential for each call, after the
/// constructor's check.
let internal secretsActive (options: Props) : bool =
    SdkOption.secretsActive (untabled options)

let private featureActive (name: string) (options: Props) : bool =
    isTrue (SdkOption.featureOption (untabled options) name "active")

// ---- clean

let private addSecrets (ctx: Context) (options: Props) : unit =
    for entry in secrets do
        cleanAddSensitive ctx (SdkOption.walk entry.Path options) true

/// Registers what stands under a sensitive name. A feature's name is no field's: one
/// called `secrets` does not make each of its options a secret. The test feature's
/// entity data holds no credential, and nor do rbac's rules, keyed by the names of
/// entities and operations, or the clean settings, wherever the model places them.
let private addSettings (ctx: Context) (options: Props) : unit =
    let block (name: string) (value: obj) : obj =
        match value with
        | :? Props as map ->
            mapOf
                [ for key, item in pairs map do
                      if "entity" <> key && not ("rbac" = name && "rules" = key) then
                          key, item ]
        | _ -> value

    let blocks =
        match held "feature" options with
        | :? Props as map -> [ for name, value in pairs map -> block name value ]
        | :? Items as list -> [ for value in list -> block (textOr "" (prop "name" value)) value ]
        | other -> [ other ]

    let settings =
        (options,
         [ "feature"
           "clean"
           for name, _ in pairs cleanValues do
               SdkOption.path ("clean." + name) ])
        ||> List.fold (fun map path -> SdkOption.without (List.ofArray (path.Split '.')) map)

    for value in box settings :: blocks do
        cleanAddSensitive ctx value false

// ---- the utility option

/// What the caller's own fetcher raised. The caller wrote that code, so the SDK's
/// error keeps it as its inner exception, uncleaned.
type internal CallerFetchException(inner: exn) =
    inherit Exception(inner.Message, inner)

/// The caller's exception, wherever the chain holds it, and only where its printed
/// form holds nothing that clean would mask: an inner exception reaches every log.
let rec internal callerCause (ctx: Context) (err: exn) : exn =
    match err with
    | null -> null
    | :? CallerFetchException ->
        let text = err.InnerException.ToString()
        if isText text (clean ctx text) then err.InnerException else null
    | _ -> callerCause ctx err.InnerException

/// A caller's fetcher gives either a map or any value.
let private fetcherOf (given: obj) : (Context -> string -> Props -> obj) option =
    let fetch: (Context -> string -> Props -> obj) option =
        match given with
        | :? (Context -> string -> Props -> obj) as fetch -> Some fetch
        | :? (Context -> string -> Props -> Props) as fetch -> Some(fun ctx url fetchdef -> fetch ctx url fetchdef)
        | :? Func<Context, string, Props, obj> as fetch ->
            Some(fun ctx url fetchdef -> fetch.Invoke(ctx, url, fetchdef))
        | _ -> None

    fetch
    |> Option.map (fun fetch ctx url fetchdef ->
        try
            fetch ctx url fetchdef
        with err when not (err :? ProjectNameError) ->
            raise (CallerFetchException err))

/// The functions that the utility option can replace, by the names it has for them.
let private replaceable: Map<string, PropertyInfo> =
    typeof<Utility>.GetProperties()
    |> Seq.filter (fun one -> one.CanWrite && "Custom" <> one.Name)
    |> Seq.map (fun one -> camel one.Name, one)
    |> Map.ofSeq

/// A function of the pipeline's name replaces it. Any other name is the caller's
/// own, and goes in Custom.
let private replaceUtility (refuse: string -> string -> exn) (utility: Utility) (name: string) (value: obj) : unit =
    match Map.tryFind (camel name) replaceable, fetcherOf value with
    | None, _ -> utility.Custom[name] <- value
    | _ when isNull value -> utility.Custom[name] <- value
    | Some one, Some fetch when "Fetcher" = one.Name -> utility.Fetcher <- fetch
    | Some one, _ when "Fetcher" <> one.Name && one.PropertyType.IsInstanceOfType value -> one.SetValue(utility, value)
    | Some _, _ ->
        let at = SdkOption.path "utility" + "." + name
        raise (refuse "options_invalid" $"the {at} option is not a function of the type that it replaces")

// ---- the set of schemes

/// The set that a client sends, and how it was chosen: by its name, by the values
/// that the options hold, or as the first.
[<NoEquality; NoComparison>]
type private Chosen = { Set: Props; By: string }

let private nameOf (node: Props) : string = textOr "" (held "name" node)

/// A scheme has what it sends with: the credential of every slot, or for a kind that
/// refreshes its token, the token or what refreshes it.
let private isMet (hasValue: string -> bool) (scheme: Props) : bool =
    let slot (name: string) = hasValue (SdkOption.slotId name scheme)

    match textOr "" (held "kind" scheme) with
    | "client" -> slot "token" || (slot "id" && slot "secret")
    | "refresh" -> slot "token" || slot "refresh"
    | _ -> asProps (held "slot" scheme) |> pairs |> List.forall (snd >> textOr null >> hasValue)

/// A set by its name, which joins its schemes' names by + in any order, else the set
/// that sends alone a declared scheme, or a kind that only one scheme has.
let private namedSet (refuse: string -> string -> exn) (sets: Props list) (name: string) : Props =
    let parts (name: string) =
        name.Split '+' |> Array.sortWith (fun one other -> String.CompareOrdinal(one, other))

    let schemes = sets |> List.collect SdkOption.setSchemes

    let kinded =
        schemes
        |> List.filter (held "kind" >> isText name)
        |> List.map nameOf
        |> List.distinct

    let holding (names: string list) =
        sets
        |> List.filter (SdkOption.setSchemes >> List.exists (fun one -> List.contains (nameOf one) names))
        |> List.map nameOf

    let alone (scheme: string) =
        sets
        |> List.tryFind (fun set ->
            match SdkOption.setSchemes set with
            | [ only ] -> scheme = nameOf only
            | _ -> false)

    let scheme =
        if schemes |> List.exists (fun one -> name = nameOf one) then Some name
        elif 1 = kinded.Length then Some kinded.Head
        else None

    match sets |> List.tryFind (fun set -> parts name = parts (nameOf set)), scheme with
    | Some set, _ -> set
    | None, Some scheme ->
        alone scheme
        |> Option.defaultWith (fun () ->
            let sending = holding [ scheme ] |> List.map (fun name -> "'" + name + "'")
            let which = if 1 = sending.Length then "the set" else "one of the sets"
            let listed = String.concat ", " sending
            raise (refuse "scheme_unknown" $"no set sends the auth scheme '{scheme}' alone: name {which} {listed}"))
    | None, None when 1 < kinded.Length ->
        let listed = holding kinded |> String.concat ", "
        raise (refuse "scheme_ambiguous" $"the API declares {kinded.Length} '{name}' schemes: name one of {listed}")
    | None, None ->
        let listed =
            match sets |> List.map nameOf |> List.filter ((<>) "") with
            | [] -> "none"
            | names -> String.concat ", " names

        raise (refuse "scheme_unknown" $"no auth scheme is named '{name}': the API declares {listed}")

/// The caller's set, else the one of the server in use, else the first whose every
/// scheme has what it sends with, else the first. None where auth is off.
let private authSet
    (refuse: string -> string -> exn)
    (config: Props)
    (given: Props)
    (options: Props)
    (beneath: Props)
    : Chosen option =
    let sets = mapsIn (held "sets" config)
    let servers = mapsIn (held "servers" config)

    let server =
        match read "server.name" given, read "base" given with
        | (:? string as name), _ -> servers |> List.tryFind (held "name" >> isText name)
        | _, Filled _ -> None
        | _ -> List.tryHead servers

    let name =
        match read "auth.scheme" given, server with
        | Filled name, _ -> name
        | _, Some server -> textOr null (held "set" server) |> orElse (fun () -> textOr "" (held "scheme" server))
        | _ -> ""

    let hasValue (id: string) =
        let value (options: Props) = if isNull id then null else read id options

        match value options |> orElse (fun () -> value beneath) with
        | Filled _ -> true
        | _ -> false

    if sets.IsEmpty || isFalse (read "auth.active" given) then
        None
    elif "" <> name then
        Some { Set = namedSet refuse sets name; By = "name" }
    else
        match sets |> List.tryFind (SdkOption.setSchemes >> List.forall (isMet hasValue)) with
        | Some set -> Some { Set = set; By = "met" }
        | None -> Some { Set = sets.Head; By = "first" }

/// A copy of the config's options, with a scheme's auth options in the place of the
/// primary's.
let private schemeAuth (beneath: Props) (auth: Props) : Props =
    (beneath, schemeAuthKeys)
    ||> List.fold (fun options key ->
        let path = SdkOption.path ("auth." + key)
        let options = copied (SdkOption.without (List.ofArray (path.Split '.')) options) :?> Props

        match held key auth with
        | null -> ()
        | value -> place path value options

        options)

/// The chosen set's exchange in the secrets feature's options, where the model has
/// the primary's. A key that is bound to an option of its own goes to that option.
/// Both are copies: every client starts from the one config.
let private setExchange (config: Props) (beneath: Props) (set: Props) : Props * Props =
    let scheme =
        SdkOption.setSchemes set
        |> List.tryFind (fun one -> held "exchange" one :? Props)
        |> Option.toObj

    let exchange = asProps (held "exchange" scheme)
    let feature = asProps (held "feature" config)
    let secrets = asProps (prop "secrets" feature)

    match held "options" secrets with
    | :? Props as options when not (isNull exchange) ->
        let block = SdkOption.featurePath "secrets" "exchange"

        let pathOf (key: string) =
            match (if "scope" = key then SdkOption.slotId key scheme else null) with
            | null -> SdkOption.featurePath "secrets" ("exchange." + key)
            | id -> SdkOption.path id

        let own, bound =
            pairs exchange |> List.partition (fun (key, _) -> block + "." + key = pathOf key)

        let beneath = copied beneath :?> Props

        for key, value in bound do
            place (pathOf key) (copied value) beneath

        let filled = shallow options
        filled["exchange"] <- overlay (copied (shallow (held "exchange" options))) (copied (mapOf own))

        let over (name: string) (value: Props) (map: Props) =
            let map = shallow map
            map[name] <- value
            map

        over "feature" (over "secrets" (over "options" filled secrets) feature) config, beneath
    | _ -> config, beneath

/// The chosen set's auth options and exchange go beneath the caller's, as the
/// primary's do. A set of several schemes places each where the API declares it.
let private withSet
    (refuse: string -> string -> exn)
    (given: Props)
    (options: Props)
    (config: Props)
    (beneath: Props)
    (set: Props)
    : Props * Props =
    let name = nameOf set

    let auth =
        match SdkOption.setSchemes set with
        | [ lone ] -> asProps (held "auth" lone)
        | _ ->
            let isSet (key: string) =
                match read ("auth." + key) given with
                | null -> false
                | value -> not (isText "" value)

            match List.tryFind isSet schemeAuthKeys with
            | Some key ->
                let at = SdkOption.path ("auth." + key)

                raise (
                    refuse
                        "set_placement"
                        ($"the auth set '{name}' places each of its schemes where the API declares it, "
                         + $"so it takes no {at} option")
                )
            | None -> ()

            let at = SdkOption.featurePath "secrets" "name"

            match SdkOption.walk at options with
            | Filled _ when not (isNull (propAt [ "feature"; "secrets" ] config)) ->
                raise (
                    refuse
                        "secrets_name"
                        ($"the auth set '{name}' asks the secrets feature for each of its credentials "
                         + $"by its option's id, so it takes no {at} option")
                )
            | _ -> ()

            Props()

    let beneath = if isNull auth then beneath else schemeAuth beneath auth
    setExchange config beneath set

// ---- features

/// The model's options for a feature go beneath the caller's, where the feature is
/// named or starts: its switch may be outside the feature map. Null where there are
/// none.
let private featureDefaults (config: Props) (options: Props) (beneath: Props) : obj =
    let feature = held "feature" options

    let starts (name: string) (defaults: Props) =
        let path = SdkOption.featurePath name "active"

        SdkOption.walk path options
        |> orElse (fun () -> SdkOption.walk path beneath)
        |> orElse (fun () -> held "active" defaults)
        |> isTrue

    if not (isNull feature || feature :? Props) then
        feature
    else
        let out = shallow feature

        for name, entry in pairs (asProps (held "feature" config)) do
            match prop "options" entry, held name out with
            | (:? Props as defaults), null when starts name defaults -> out[name] <- copied defaults
            | (:? Props as defaults), (:? Props as given) -> out[name] <- overlay (copied defaults) given
            | _ -> ()

        if isNull feature && 0 = out.Count then null else out

/// An active feature is one that this SDK generates, or one that an instance in
/// `extend` carries: the constructor can add no other.
let private checkFeatures (refuse: string -> string -> exn) (generated: string list) (options: Props) : unit =
    let extended =
        itemsIn (read "extend" options)
        |> List.choose (function
            | :? BaseFeature as feature -> Some(feature.GetName())
            | _ -> None)

    let isUnknown (name: string, block: obj) =
        isTrue (prop "active" block)
        && not (List.contains name generated || List.contains name extended)

    match asProps (held "feature" options) |> pairs |> List.filter isUnknown |> List.map fst with
    | [] -> ()
    | unknown ->
        let name = List.reduce (fun one other -> if String.CompareOrdinal(other, one) < 0 then other else one) unknown
        let listed = if generated.IsEmpty then "none" else String.concat ", " generated
        raise (refuse "feature_unknown" $"no feature is named '{name}': the SDK generates {listed}")

/// The order in which features are added: an explicit list's, then the other names,
/// sorted, with `test` first, since its transport is the base of the chain. A
/// station's goes right outside that one, inside every other: last, it would record
/// what the other wraps made of a request. A generated feature is placed too where
/// its switch is outside the feature map.
let private featureOrder (listed: string list) (generated: string list) (options: Props) : string list =
    let first = [ "test"; "station" ]
    let inMap = asProps (held "feature" options) |> pairs |> List.map fst

    let names =
        generated
        |> List.filter (fun name -> isTrue (read ("feature." + name + ".active") options))
        |> List.append inMap
        |> List.distinct
        |> List.filter (fun name -> not (List.contains name listed))
        |> List.sortWith (fun one other -> String.CompareOrdinal(one, other))

    listed
    @ (first |> List.filter (fun name -> List.contains name names))
    @ (names |> List.filter (fun name -> not (List.contains name first)))

// ---- validation

/// [`$NOF`, {min: 1}, ..., `$NIL`]: an absent value passes it and stays absent.
let private isOptional (spec: obj) : bool =
    match spec with
    | :? Items as list when 2 < list.Count ->
        match list[1] with
        | :? Props as count ->
            isText "`$NOF`" list[0]
            && isText "`$NIL`" list[list.Count - 1]
            && 1 = count.Count
            && 1 = toInt (held "min" count)
        | _ -> false
    | _ -> false

/// The optional names of a map spec that the options leave out. A map spec left with
/// no name validates as open, unless its `$CHILD` names every given key anyway.
let private unusedOptional (spec: obj) (given: obj) : string list =
    match spec, given |> orElse (fun () -> Props()) with
    | (:? Props as spec), (:? Props as given) ->
        let names = [ for key in spec.Keys do if not (key.Contains '$') then key ]

        let unused =
            names |> List.filter (fun key -> not (given.ContainsKey key) && isOptional spec[key])

        if unused.Length < names.Length || spec.ContainsKey "`$CHILD`" then unused else []
    | _ -> []

let private givenSpecs = ConcurrentDictionary<string list * string list, Props>()

/// The option spec without the optional entries that the options leave out, one for
/// each set of these: to validate their alternatives is most of a client's
/// construction.
let private givenOptspec (options: Props) : Props =
    let spec = SdkSchema.optspec
    let top = unusedOptional spec options
    let feature = unusedOptional (held "feature" spec) (held "feature" options)

    givenSpecs.GetOrAdd(
        (top, feature),
        fun (top, feature) ->
            let spec = copied spec :?> Props
            top |> List.iter (spec.Remove >> ignore)

            match held "feature" spec with
            | :? Props as block -> feature |> List.iter (block.Remove >> ignore)
            | _ -> ()

            spec
    )

// ---- servers

let private variable = Regex(@"\{([A-Za-z0-9_]+)\}", RegexOptions.CultureInvariant)

/// A server that the caller names gives the base URL, unless the caller gave one, and
/// its variables' defaults, beneath the caller's.
let private placeServer
    (refuse: string -> string -> exn)
    (config: Props)
    (given: Props)
    (variables: obj)
    (options: Props)
    : unit =
    match read "server.name" given with
    | :? string as name ->
        let servers = mapsIn (held "servers" config)

        match servers |> List.tryFind (held "name" >> isText name) with
        | None ->
            let listed =
                match servers with
                | [] -> "none"
                | servers -> servers |> List.map nameOf |> String.concat ", "

            raise (refuse "server_unknown" $"no server is named '{name}': the API declares {listed}")
        | Some server ->
            match read "base" given with
            | Filled _ -> ()
            | _ -> place (SdkOption.path "base") (held "url" server) options

            let defaults = copied (shallow (held "variables" server))
            place (SdkOption.path "server.variable") (overlay defaults variables) options
    | _ -> ()

/// A templated base URL takes each {name} from the server variables. An empty value
/// makes no working URL, so it fails construction, except in test mode, where it
/// becomes test-<name>.
let private fillBase (refuse: string -> string -> exn) (testmode: bool) (options: Props) : unit =
    let variables = asProps (read "server.variable" options)

    let fill (url: string) (name: string) : string =
        match held name variables with
        | Filled value -> value
        | _ when testmode -> "test-" + name
        | _ ->
            let words = passed (SdkOption.path "server.variable") ("{ " + name + ": '...' }")

            raise (
                refuse
                    "server_var_required"
                    ($"the server variable '{name}' is required: the API base URL is '{url}' — "
                     + $"pass {words} in the SDK options")
            )

    match read "base" options with
    | :? string as url when url.Contains '{' ->
        let filled = variable.Replace(url, (fun (found: Match) -> fill url found.Groups[1].Value))
        place (SdkOption.path "base") filled options
    | _ -> ()

// ---- credentials

/// Where the project requires its credential, a client is refused without the chosen
/// set's, unless auth is off, the client is in test mode, or a feature supplies it
/// later. With no set chosen, every one is named.
let private checkCredential
    (refuse: string -> string -> exn)
    (config: Props)
    (chosen: Chosen option)
    (options: Props)
    : unit =
    let credential (set: Props) =
        textsIn (held "credential" set) |> List.map SdkOption.path

    let isMissing (path: string) =
        match SdkOption.walk path options with
        | Filled _ -> false
        | _ -> true

    let needed =
        match chosen with
        | Some chosen -> credential chosen.Set
        | None -> textsIn (held "credential" config)

    match List.filter isMissing needed with
    | [] -> ()
    | _ when secretsActive options -> ()
    | missing ->
        let required =
            mapsIn (held "sets" config) |> List.map credential |> List.filter (List.isEmpty >> not)

        let ask =
            match chosen with
            | Some { By = "first" } when 1 < required.Length ->
                required
                |> List.map (List.map (fun path -> "`" + path + "`") >> String.concat " and ")
                |> String.concat ", or "
                |> (+) "set "
            | _ ->
                let plural = if 1 < missing.Length then "s" else ""
                "set the " + String.concat " and " missing + " option" + plural

        let active = SdkOption.path "auth.active"

        raise (
            refuse
                "auth_required"
                ($"the API requires a credential: {ask}, or, for a client that calls only endpoints "
                 + $"needing no credential, set {active} to false")
        )

/// A scheme that signs needs the hmac feature, where the project requires its
/// credential.
let private checkSigner
    (refuse: string -> string -> exn)
    (generated: string list)
    (set: Props)
    (options: Props)
    : unit =
    let signer =
        SdkOption.setSchemes set |> List.tryFind (held "kind" >> isText "hmac")

    match signer, textsIn (held "credential" set) with
    | Some scheme, _ :: _ when not (isTrue (read "feature.hmac.active" options)) ->
        let why =
            if List.contains "hmac" generated then
                "is not active: set " + SdkOption.featurePath "hmac" "active" + ", or"
            else
                "is not in this SDK:"

        let at = SdkOption.path "auth.scheme"

        raise (
            refuse
                "hmac_inactive"
                ($"the auth scheme '{nameOf scheme}' signs every request, and the hmac feature that signs "
                 + $"{why} choose another scheme with {at}")
        )
    | _ -> ()

// ---- the options

/// A feature list's position is the order in which its features are added. It is read
/// as the map it stands for, and the names come back.
let private placeListed (options: Props) : string list =
    match held "feature" options with
    | :? Items as list ->
        let entries =
            [ for entry in list do
                  match prop "name" entry with
                  | Filled name ->
                      let block = shallow entry
                      block.Remove "name" |> ignore
                      name, box block
                  | _ -> () ]

        options["feature"] <- mapOf entries
        List.map fst entries
    | _ -> []

/// A copy of the options that a caller gives, whose own maps are not written to.
let internal takenOptions (given: Props) : Props =
    try
        formed given |> keptCopy |> asProps
    with :? ArgumentException as err ->
        raise (ProjectNameError("options_invalid", $"options: {err.Message}", null))

let internal makeOptions (ctx: Context) : Props =
    let raw = ctx.Options |> orElse Props
    let given = formed raw :?> Props
    let options = takenOptions given

    for id in named do
        match readNames id raw with
        | null -> ()
        | names -> place (SdkOption.path id) names options

    let config = ctx.Config |> orElse Props
    let beneath = asProps (held "options" config) |> orElse Props

    // The registry stands before validation, so that the refusal of a mistyped
    // credential is clean too. A setting of another type than its default's is
    // refused there, and masks nothing meanwhile.
    let settings = shallow cleanValues

    for layer in [ beneath; options ] do
        for name, alt in pairs cleanValues do
            match read ("clean." + name) layer with
            | null -> ()
            | value when SdkOption.kindOf value = SdkOption.kindOf alt -> settings[name] <- value
            | _ -> ()

    let registry = makeCleanConfig settings
    let cleaner = Context(mapOf [ "cleancfg", registry ], null)
    addSettings cleaner options

    for layer in [ beneath; options ] do
        textsIn (read "clean.values" layer) |> List.iter (cleanAdd cleaner)

    let sdkname =
        match propAt [ "main"; "name" ] config with
        | Filled name -> name
        | _ -> "SDK"

    let refuse (code: string) (text: string) : exn =
        clean cleaner (ctx.MakeError(code, sdkname + ": " + text)) :?> exn

    let listed = placeListed options
    addSecrets cleaner options

    // Refused before validation: an option in a former form, at a former path, retired,
    // or one that no scheme of the SDK reads, with what to set now.
    SdkOption.refusedOption options
    |> Option.iter (fun refused -> raise (refuse refused.Code $"the {refused.At} option {refused.Text}"))

    // Either switch puts the client in test mode. The mock transport is on unless the
    // caller switched its feature off.
    let mock = SdkOption.featurePath "test" "active"

    if
        isTrue (read "test.active" options)
        && not (isNull (propAt [ "feature"; "test" ] config))
        && not (SdkOption.has mock options)
    then
        place mock true options

    let chosen = authSet refuse config given options beneath

    let config, beneath =
        match chosen with
        | Some chosen -> withSet refuse given options config beneath chosen.Set
        | None -> config, beneath

    match featureDefaults config options beneath with
    | null -> ()
    | feature -> options["feature"] <- feature

    if not (isNull ctx.Utility) then
        for name, value in pairs (asProps (read "utility" options)) do
            replaceUtility refuse ctx.Utility name value

    // A copy: every client starts from the one config. A header of the caller's
    // replaces the default of its name in any case.
    let defaults = copied beneath :?> Props

    match read "headers" defaults, read "headers" options with
    | (:? Props as headers), (:? Props as own) -> dropHeaders headers own.Keys
    | _ -> ()

    let options = overlay defaults options :?> Props

    for entry in typed do
        if not (SdkOption.has entry.Path options) then
            place entry.Path (copied entry.Default) options

    addSecrets cleaner options

    let options =
        try
            StructUtils.validate (options, givenOptspec options) :?> Props
        with err ->
            // The struct port quotes the value that it refuses.
            raise (clean cleaner (ctx.MakeError("options_invalid", err.Message)) :?> exn)

    let authoff = isFalse (read "auth.active" options)

    let testmode =
        isTrue (read "test.active" options) || isTrue (read "feature.test.active" options)

    // A feature's option is required only where that feature is active.
    let isUnset (entry: OptionEntry) =
        entry.Required
        && (match SdkOption.walk entry.Path options with
            | null -> true
            | value -> isText "" value)
        && (isNull entry.Feature || featureActive entry.Feature options)

    if not testmode then
        SdkOption.entries
        |> List.tryFind isUnset
        |> Option.iter (fun entry -> raise (refuse "option_required" $"the {entry.Path} option is required"))

    placeServer refuse config given (readNames "server.variable" raw) options
    fillBase refuse testmode options

    let generated =
        asProps (held "feature" config)
        |> pairs
        |> List.map fst
        |> List.sortWith (fun one other -> String.CompareOrdinal(one, other))

    checkFeatures refuse generated options

    if not (authoff || testmode) then
        checkCredential refuse config chosen options

    match chosen with
    | Some chosen when not authoff ->
        place (SdkOption.path "auth.scheme") (held "name" chosen.Set) options

        if not testmode then
            checkSigner refuse generated chosen.Set options
    | _ -> ()

    // Beside the options, not in them: a caller is given a copy of those. The config's
    // own defaults can carry a secret too.
    ctx.CleanCfg <- registry
    addSettings cleaner options

    // The caller's own variables, else the option's default, and never the base URL's.
    let own =
        readNames "server.variable" raw
        |> orElse (fun () -> read "server.variable" given)
        |> orElse (fun () ->
            match SdkOption.entry "server.variable" with
            | null -> null
            | entry when entry.Active -> entry.Default
            | _ -> null)

    let hasBase =
        match read "base" given with
        | Filled _ -> true
        | _ -> false

    // Last, once the options are final: each is read here, once, by its path.
    ctx.Optable <-
        SdkOption.makeTable
            options
            { FeatureOrder = featureOrder listed generated options
              TestMode = testmode
              Set =
                (match chosen with
                 | Some chosen when not authoff -> copied chosen.Set :?> Props
                 | _ -> null)
              AllowMethod = SdkOption.allowSet (read "allow.method" options)
              AllowOp = SdkOption.allowSet (read "allow.op" options)
              Server = mapOf [ "base", hasBase; "variable", copied own ] }

    options
