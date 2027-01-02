// ProjectName SDK test: options written at the generator's paths, where this
// SDK's project may set them elsewhere, require them, or retire them.

[<AutoOpen>]
module ProjectNameSdk.Test.Runner

open System
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Reflection
open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

/// The corpus that every target's tests run.
let testJson =
    Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "..", "SDKREL", ".sdk", "test", "test.json"))

let config: Props = SdkConfig.sharedConfig ()

/// Whether the client is generated with a feature.
let carries (feature: string) : bool = not (isNull (propAt [ "feature"; feature ] config))

let schemes: Props list = mapsIn (held "schemes" config)

let sets: Props list = mapsIn (held "sets" config)

let private options: (string * OptionEntry) list =
    [ for kv in SdkSchema.option -> kv.Key, kv.Value ]

let private keysOf (path: string) : string list = List.ofArray (path.Split '.')

let private isUnder (path: string) (name: string) : bool =
    name = path || name.StartsWith(path + ".", StringComparison.Ordinal)

// Each option that the model sets elsewhere than the generator, the deepest
// first: from where, to where.
let private moves (from: OptionEntry -> string) (into: OptionEntry -> string) : (string * string) list =
    options
    |> List.filter (fun (_, entry) -> not (isNull entry.Home))
    |> List.map (fun (_, entry) -> from entry, into entry)
    |> List.sortByDescending (fst >> keysOf >> List.length)

let private toPath = moves _.Home _.Path
let private toHome = moves _.Path _.Home

let private renamed (moves: (string * string) list) (path: string) : string =
    moves
    |> List.filter (fun (from, _) -> isUnder from path)
    |> List.sortByDescending (fst >> String.length)
    |> List.tryHead
    |> Option.map (fun (from, into) -> into + path.Substring from.Length)
    |> Option.defaultValue path

/// A scheme's options by slot, the credential's first.
let slotIds (scheme: Props) : string list =
    let order = [| "key"; "token"; "user"; "id"; "pass"; "secret" |]

    match held "slot" scheme with
    | :? Props as slots ->
        [ for kv in slots -> Array.IndexOf(order, kv.Key), textOf kv.Value ]
        |> List.sortBy fst
        |> List.map snd
    | _ -> []

/// A set's options, scheme by scheme: of a scheme that refreshes its token, the
/// token.
let setIds (set: Props) : string list =
    mapsIn (held "scheme" set)
    |> List.collect (fun scheme ->
        match held "kind" scheme with
        | :? string as kind when "client" = kind || "refresh" = kind -> [ textOf (propAt [ "slot"; "token" ] scheme) ]
        | _ -> slotIds scheme)
    |> List.filter ((<>) "")
    |> List.distinct

// The options that the first set binds.
let private bound =
    match sets with
    | set :: _ -> setIds set
    | [] -> schemes |> List.tryHead |> Option.map slotIds |> Option.defaultValue []

// Each option by its id, and each active one by each path it was set at. A
// former path that several list names the one that the first set binds, else the
// first.
let private byName: Dictionary<string, string * OptionEntry> =
    let named = Dictionary()

    for id, entry in options do
        named[id] <- (id, entry)

    for id, entry in options |> List.sortBy (fun (id, entry) -> not (List.contains id bound), entry.Slot) do
        for was in (if entry.Active then entry.Was else []) do
            match named.TryGetValue was with
            | true, (_, other) when other.Active -> ()
            | _ -> named[was] <- (id, entry)

    named

let private names = List.ofSeq byName.Keys

/// Where this SDK sets an option that a test names by its id, or by a path it was
/// set at. A name that no option has, beneath one that has, follows it.
let pathOf (name: string) : string =
    names
    |> List.filter (fun held -> isUnder held name)
    |> List.sortByDescending String.length
    |> List.tryHead
    |> Option.map (fun held -> (snd byName[held]).Path + name.Substring held.Length)
    |> Option.defaultWith (fun () -> renamed toPath name)

let homeOf (path: string) : string = renamed toHome path

// A feature's option by the key that its source reads, where no id or former path
// names it.
let private byKey: Map<string, string> =
    Map
        [ for id, entry in options do
              let key = "feature." + entry.Feature + "." + entry.Key

              if entry.Active && not (isNull entry.Feature) && not (byName.ContainsKey key) then
                  key, id ]

let rec private copy (value: obj) : obj =
    match value with
    | :? Props as map -> mapOf [ for kv in map -> kv.Key, copy kv.Value ]
    | _ -> value

/// A value taken out, with each map that it leaves empty.
let rec private take (keys: string list) (node: Props) : obj option =
    match keys with
    | [] -> None
    | [ key ] ->
        match node.TryGetValue key with
        | true, value ->
            node.Remove key |> ignore
            Some value
        | _ -> None
    | key :: rest ->
        match held key node with
        | :? Props as below ->
            let value = take rest below

            if value.IsSome && 0 = below.Count then
                node.Remove key |> ignore

            value
        | _ -> None

let over (beneath: Props) (above: Props) : Props =
    let map = shallow beneath

    for kv in above do
        map[kv.Key] <- kv.Value

    map

let rec private put (join: Props -> Props -> Props) (keys: string list) (value: obj) (node: Props) : unit =
    match keys with
    | [] -> ()
    | [ key ] ->
        node[key] <-
            match held key node, value with
            | (:? Props as here), (:? Props as given) -> box (join here given)
            | _ -> value
    | key :: rest ->
        let below =
            match held key node with
            | :? Props as below -> below
            | _ ->
                let below = Props()
                node[key] <- below
                below

        put join rest value below

/// Sets a value at a dotted path, merged with a map that is there.
let place (node: Props) (path: string) (value: obj) : unit = put over (keysOf path) value node

let private nameOf (item: obj) : string option =
    match item with
    | :? Props as item ->
        match held "name" item with
        | :? string as name -> Some name
        | _ -> None
    | _ -> None

let private named (name: string) (rest: obj) : obj =
    mapOf (("name", box name) :: [ for kv in shallow rest -> kv.Key, kv.Value ])

/// A copy of options, changed while a feature list is the map that it names.
let private changed (change: Props -> unit) (given: Props) : Props =
    if isNull given then
        null
    else
        let map = copy given :?> Props

        match held "feature" map with
        | :? Items as list ->
            map["feature"] <-
                mapOf
                    [ for item in list do
                          match nameOf item with
                          | Some name -> name, copy (SdkOption.without [ "name" ] (item :?> Props))
                          | None -> () ]

            change map
            let features = asProps (held "feature" map) |> orElse Props
            let listed = list |> Seq.choose nameOf |> List.ofSeq

            map["feature"] <-
                listOf
                    [ for item in list do
                          match nameOf item with
                          | Some name -> named name (held name features)
                          | None -> item
                      for kv in features do
                          if not (List.contains kv.Key listed) then
                              named kv.Key kv.Value ]
        | _ -> change map

        map

let private moved (moves: (string * string) list) (given: Props) : Props =
    if List.isEmpty moves then
        given
    else
        given
        |> changed (fun map ->
            for from, into in moves do
                match take (keysOf from) map with
                | Some value -> put (fun here given -> over given here) (keysOf into) value map
                | None -> ())

/// Options that a test writes at the generator's paths, at this SDK's, with
/// nothing added: for a test whose subject is an option left out.
let asGiven (given: Props) : Props = moved toPath given

/// Options that this SDK hands back, where the generator sets them.
let atHome (given: Props) : Props = moved toHome given

// Less each retired one that they only clear, which this SDK refuses in any form.
let private cleared (given: Props) : Props =
    match options |> List.filter (fun (_, entry) -> not (isNull entry.Retired)) with
    | [] -> given
    | retired ->
        given
        |> changed (fun map ->
            for _, entry in retired do
                let value = SdkOption.walk entry.Path map

                if isFalse value || isText "" value then
                    take (keysOf entry.Path) map |> ignore)

let private defaults = lazy (ProjectNameSDK.TestSDK().Options())

/// Whether a client of these options, at this SDK's paths, has a feature on.
let turnedOn (given: Props) (name: string) : bool =
    let path = pathOf ("feature." + name + ".active")

    match SdkOption.walk path given with
    | null -> isTrue (SdkOption.walk path defaults.Value)
    | value -> isTrue value

/// The set that a client of these options, at this SDK's paths, sends. A set is
/// chosen by the values that its schemes' slots hold too.
let setOf (given: Props) : Props option =
    let slots =
        [ for set in sets do
              for scheme in mapsIn (held "scheme" set) do
                  match held "slot" scheme with
                  | :? Props as slots -> for kv in slots -> textOf kv.Value
                  | _ -> () ]

    let scope = Props()

    for id in List.distinct ([ "auth.active"; "auth.scheme"; "server.name"; "base" ] @ slots) do
        if SdkOption.has (pathOf id) given then
            place scope (pathOf id) (SdkOption.walk (pathOf id) given)

    let name = SdkOption.walk (pathOf "auth.scheme") (ProjectNameSDK.TestSDK(pairs (Props()), pairs scope).Options())
    sets |> List.tryFind (fun set -> isText (textOf name) (held "name" set))

/// The scheme of a set of one.
let schemeOf (given: Props) : Props option =
    match setOf given |> Option.map (held "scheme" >> mapsIn) with
    | Some [ one ] -> schemes |> List.tryFind (fun scheme -> held "name" one = held "name" scheme)
    | _ -> None

let rec private isVacant (keys: string list) (node: obj) : bool =
    match keys, node with
    | key :: rest, (:? Props as map) ->
        match map.TryGetValue key with
        | true, below -> isVacant rest below
        | _ -> true
    | _ -> false

/// Options with the example of each required one that a live client lacks, but
/// those at the paths left out: a feature's where it is on, and a scheme's of the
/// set that their credential chooses.
let filled (left: string list) (given: Props) : Props =
    match options |> List.filter (fun (_, entry) -> not (isNull entry.Example)) with
    | [] -> given
    | asked ->
        orElse Props given
        |> changed (fun map ->
            let mocked =
                [ "test.active"; "feature.test.active" ]
                |> List.exists (fun id -> isTrue (SdkOption.walk (pathOf id) map))

            for id, entry in (if mocked then [] else asked) do
                if
                    not (List.contains entry.Path left)
                    && isVacant (keysOf entry.Path) map
                    && (isNull entry.Feature || turnedOn map entry.Feature)
                then
                    // A set may have no name.
                    let chosen =
                        match (if "auth.scheme" = id then setOf map else None) |> Option.map (held "name") with
                        | Some(Filled name) -> box name
                        | _ -> null

                    let value = copy (chosen |> orElse (fun () -> entry.Example))
                    put (fun here given -> over given here) (keysOf entry.Path) value map)

/// Options that a test writes at the generator's paths, at this SDK's, with each
/// that it requires.
let atPath (given: Props) : Props = asGiven given |> cleared |> filled []

/// A live client of options that a test writes at the generator's paths.
let client (given: (string * obj) list) : ProjectNameSDK =
    ProjectNameSDK(pairs (atPath (props given)))

/// A client in test mode, likewise.
let tester (given: (string * obj) list) : ProjectNameSDK =
    ProjectNameSDK.TestSDK([], pairs (atPath (props given)))

let settingPath (id: string) : string =
    match SdkOption.entry id with
    | null -> id
    | entry -> entry.Home |> orElse (fun () -> entry.Path)

/// The options that give a scheme these values by slot.
let credentialOf (scheme: Props) (values: obj list) : Props =
    let map = Props()

    for id, value in Seq.zip (slotIds scheme) values do
        place map (settingPath id) value

    map

/// The options that give the first set these values by slot, where it has as many.
let credential (values: obj list) : Props =
    let map = Props()

    for id, value in Seq.zip bound values do
        place map (settingPath id) value

    map

let private isOption (name: string) : bool = names |> List.exists (isUnder name)

// A corpus value in a former form, given in today's: true where it was one. A map
// that holds keys no option has replaced a scalar: a number sets each leaf, a text
// sets a list of its comma-separated parts, or a number, and null switches it off.
let private former (name: string) (value: obj) (into: string -> obj -> unit) : bool =
    let kind = SdkOption.kindOf value

    let scalar =
        match value with
        | :? Props as map -> map.Keys |> Seq.exists (fun key -> not (isOption (name + "." + key)))
        | _ -> true

    let found =
        options
        |> List.tryFind (fun (_, entry) ->
            scalar
            && not (isNull entry.Earlier)
            && kind = entry.Earlier.From
            && (name = entry.Earlier.At || pathOf name = entry.Earlier.At))

    match found with
    | None -> false
    | Some(id, entry) ->
        if "option_moved" = entry.Earlier.Code then
            into id value
        elif "null" = kind then
            into (name + ".active") false
        elif id <> name then
            for id, entry in options do
                if entry.Active && id.StartsWith(name + ".", StringComparison.Ordinal) then
                    into id value
        elif entry.Default :? Items then
            let options = StringSplitOptions.TrimEntries ||| StringSplitOptions.RemoveEmptyEntries
            into id (Items(Seq.map box ((textOf value).Split(',', options))))
        else
            into id (Double.Parse(textOf value, CultureInfo.InvariantCulture))

        true

/// The options that a corpus case writes, where this SDK sets them: by id or by a
/// former path, in today's form, less any that it does not take. A feature's
/// options in the list form of `feature` stay in its entry.
let translated (given: Props) : Props =
    let map = Props()

    let isAbove (name: string) =
        names |> List.exists (fun held -> held.StartsWith(name + ".", StringComparison.Ordinal))

    let rec visit (node: Props) (prefix: string) (into: string -> obj -> unit) : unit =
        for kv in node do
            let name = if "" = prefix then kv.Key else prefix + "." + kv.Key

            if not (former name kv.Value into) then
                match kv.Value with
                | :? Props as below when 0 < below.Count && isAbove name -> visit below name into
                | value ->
                    match byName.TryGetValue name with
                    | true, (_, entry) when not entry.Active -> ()
                    | _ -> into name value

    let at (name: string) = pathOf (byKey.TryFind name |> Option.defaultValue name)
    let given = given |> orElse Props

    match held "feature" given with
    | :? Items as list ->
        visit (SdkOption.without [ "feature" ] given) "" (fun name value -> place map (at name) value)

        let entry (item: obj) : obj =
            match nameOf item with
            | None -> item
            | Some name ->
                let entry = mapOf [ "name", name ]
                let own = pathOf "feature" + "." + name + "."

                visit (SdkOption.without [ "name" ] (item :?> Props)) ("feature." + name) (fun key value ->
                    let path = at key

                    if path.StartsWith(own, StringComparison.Ordinal) then
                        place entry (path.Substring own.Length) value
                    else
                        place map path value)

                entry

        place map (pathOf "feature") (Items(list |> Seq.map entry))
    | _ -> visit given "" (fun name value -> place map (at name) value)

    map

/// A client of options at this SDK's paths, with features of a test's own. Where this
/// SDK retires the option that takes them, each active one joins once the client is
/// built.
let private extended (given: Props) (features: BaseFeature list) : ProjectNameSDK =
    let map = given |> cleared |> filled [] |> orElse Props |> shallow
    let entry = SdkOption.entry "extend"

    if isNull entry || isNull entry.Retired then
        place map (pathOf "extend") (Items(features |> Seq.map box))
        ProjectNameSDK(pairs map)
    else
        let client = ProjectNameSDK(pairs map)

        for feature in features do
            if feature.Active then
                client.GetUtility().FeatureAdd (client.GetRootCtx()) feature

        client

/// The same of options that a test writes at the generator's paths.
let extendedClient (given: Props) (features: BaseFeature list) : ProjectNameSDK =
    extended (asGiven given) features

/// A message that names an option by a former name, renamed as this SDK sets it.
let renamedText (text: string) : string =
    names
    |> List.filter (fun name -> name <> fst byName[name] && Regex.IsMatch(name, "[A-Z.]"))
    |> List.sortByDescending String.length
    |> List.fold
        (fun text name ->
            let path = (snd byName[name]).Path.Replace("$", "$$")
            Regex.Replace(text, @"(?<![\w.$])" + Regex.Escape name + @"(?![\w$])", path))
        text

/// Whether a client of these options would sign.
let signs (given: Props) : bool =
    setOf given
    |> Option.map (held "scheme" >> mapsIn)
    |> Option.defaultValue []
    |> List.exists (held "kind" >> isText "hmac")

/// The kinds of scheme that place a credential, and those that send it as given.
let placing = [ "apikey"; "bearer"; "basic" ]
let raw = [ "apikey"; "bearer" ]

/// Options for a test of where the credential goes, which needs a scheme of one of
/// these kinds, sent alone. Those whose client would use another set, or that give
/// the credential at another such scheme's options, are pinned to the first such
/// scheme that places it where the primary does, each value at the option of its
/// slot. None where there is none.
let keyed (kinds: string list) (given: Props) : Props option =
    let kindIn (scheme: Props) = List.contains (textOf (held "kind" scheme)) kinds

    match setOf given with
    | None -> Some given
    | Some set ->
        let chosen = schemeOf given
        let isHeld (ids: string list) = ids |> List.exists (fun id -> SdkOption.has (pathOf id) given)
        let own = chosen |> Option.map slotIds |> Option.defaultWith (fun () -> setIds set)

        let other =
            if isHeld own then
                None
            else
                sets
                |> List.collect (held "scheme" >> mapsIn)
                |> List.tryFind (fun scheme -> kindIn scheme && isHeld (slotIds scheme))

        if chosen |> Option.exists kindIn && other.IsNone then
            Some given
        else
            let alone =
                [ for set in sets do
                      match mapsIn (held "scheme" set) with
                      | [ one ] -> held "name" one
                      | _ -> () ]

            let place' (scheme: Props) = propAt [ "auth"; "in" ] scheme |> textOr "header"

            schemes
            |> List.tryFind (fun scheme ->
                List.contains (held "name" scheme) alone
                && kindIn scheme
                && place' scheme = place' schemes.Head)
            |> Option.map (fun scheme ->
                let map = copy given :?> Props
                let from = other |> Option.map slotIds |> Option.defaultValue own
                let values = from |> List.map (fun id -> take (keysOf (pathOf id)) map)
                place map (pathOf "auth.scheme") (held "name" scheme)

                for id, value in Seq.zip (slotIds scheme) values do
                    value |> Option.iter (place map (pathOf id))

                map)

/// Why such a test is left out.
let unkeyed =
    "a client of these options signs or sends several credentials, and this SDK declares no scheme "
    + "placing one alone where its primary does"

let unraw =
    "this SDK declares no scheme sending a key as given where its primary places one"

/// The bag that prepareAuth puts a client's credential in, its name there, and the
/// lead-in of a cookie.
type Placed = { Bag: string; Name: string; Pair: string }

/// Where a client of this key puts it, or None where it places none.
let placedBy (client: ProjectNameSDK) (key: string) : Placed option =
    let ctx = client.GetUtility().MakeContext (Props()) (client.GetRootCtx())
    ctx.Spec <- Spec null
    client.GetUtility().PrepareAuth ctx |> ignore

    [ for bag, values in [ "headers", ctx.Spec.Headers; "query", ctx.Spec.Query ] do
          for kv in values do
              let text = textOf kv.Value

              { Bag = bag
                Name = kv.Key
                Pair =
                  if "cookie" = kv.Key && text.EndsWith key then
                      text.Substring(0, text.Length - key.Length)
                  else
                      "" } ]
    |> List.tryHead

/// Where this SDK carries the signer, a client that would sign has it on.
let private signed (given: Props) : Props =
    if not (carries "hmac" && signs given) then
        given
    else
        let map = copy given :?> Props
        place map (pathOf "feature.hmac.active") true
        map

/// A live client, with features of a test's own, whose credential it places alone
/// where this SDK places one, else one that signs where this SDK signs.
let keyedWith (features: BaseFeature list) (given: Props) : ProjectNameSDK =
    let options = asGiven given
    extended (keyed placing options |> Option.defaultWith (fun () -> signed options)) features

let keyedClient: Props -> ProjectNameSDK = keyedWith []

// What this SDK can be asked: its lists and loads, or its writes where it declares
// neither.
let private asked: (string * string * Props) list =
    let entities = asProps (held "entity" config) |> orElse Props

    let points (ops: string list) =
        [ for entity in Seq.sort entities.Keys do
              for op in ops do
                  for point in mapsIn (propAt [ entity; "op"; op; "points" ] entities) do
                      entity, op, point ]

    match points [ "list"; "load" ] with
    | [] -> points [ "remove"; "update"; "patch"; "create" ]
    | reads -> reads

let uncalled = "this SDK declares no operation to call"

let hasCalls = not (List.isEmpty asked)

/// What a call has to give an endpoint: each argument that it requires, by its
/// type, any other name that chooses the endpoint but one that the client sends,
/// and its action.
let neededArgs (point: Props) : (string * obj) list =
    let args (kind: string) = mapsIn (propAt [ "args"; kind ] point)
    let routed = List.collect args [ "query"; "header"; "cookie" ]

    let sample (arg: Props) : obj =
        match Regex.Replace(textOf (held "type" arg), "[^A-Z]", "") with
        | "INTEGER"
        | "NUMBER" -> 1
        | "BOOLEAN" -> true
        | _ -> "x01"

    mapOf
        [ for name in itemsIn (propAt [ "select"; "exist" ] point) do
              if not (routed |> List.exists (fun arg -> name = held "name" arg)) then
                  textOf name, box "x01"

          for arg in args "params" @ routed do
              if isTrue (held "reqd" arg) then
                  textOf (held "name" arg), sample arg

          match propAt [ "select"; "$action" ] point with
          | null -> ()
          | action -> "$action", action ]
    |> pairs

let private memberOf (entity: ProjectNameEntityBase) (op: string) : MethodInfo =
    entity.GetType().GetMethod(upper (op.Substring(0, 1)) + op.Substring 1)

/// An operation by its public member, as an application calls it, with a control.
let operateWith
    (ctrl: (string * obj) list)
    (entity: ProjectNameEntityBase)
    (op: string)
    (args: (string * obj) list)
    : obj =
    match memberOf entity op with
    | null -> failwith $"the {entity.GetName()} entity has no {op}"
    | call ->
        let given: obj = if "create" = op || "update" = op || "patch" = op then args else Some args
        call.Invoke(entity, BindingFlags.DoNotWrapExceptions, null, [| given; Some ctrl |], null)

let operate: ProjectNameEntityBase -> string -> (string * obj) list -> obj = operateWith []

/// A new entity by each of the client's accessors.
let entitiesOf (client: ProjectNameSDK) : ProjectNameEntityBase list =
    client.GetType().GetMethods()
    |> Seq.filter (fun call -> typeof<ProjectNameEntityBase>.IsAssignableFrom call.ReturnType)
    |> Seq.sortBy _.Name
    |> Seq.map (fun call -> call.Invoke(client, [| null |]) :?> ProjectNameEntityBase)
    |> List.ofSeq

/// The one with this name.
let entityOf (client: ProjectNameSDK) (name: string) : ProjectNameEntityBase option =
    entitiesOf client |> List.tryFind (fun entity -> name = entity.GetName())

/// The first that has this operation.
let entityWith (client: ProjectNameSDK) (op: string) : ProjectNameEntityBase option =
    entitiesOf client |> List.tryFind (fun entity -> not (isNull (memberOf entity op)))

/// The calls of a client that can reach the API, each with what its endpoint needs.
/// An operation that the config declares and no accessor answers is an error.
let calls (client: ProjectNameSDK) : (string * (unit -> obj)) list =
    [ for name, op, point in asked ->
          match entityOf client name with
          | None -> failwith $"no accessor of this client answers {name}.{op}"
          | Some entity ->
              let call () =
                  operate (entity.Make() :?> ProjectNameEntityBase) op (neededArgs point)

              name + "." + op, call ]
