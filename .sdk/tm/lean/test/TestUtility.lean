/- ProjectName SDK test utility: options a test writes where the generator
   sets them, moved to where this SDK's model sets them, and back. -/

import VoxgigStruct
import SdkJson
import SdkTypes
import SdkOption
import SdkUtility
import SdkFeature
import SdkRuntime
import SdkConfig
import SdkClient

open VoxgigStruct
open SdkTypes

namespace TestUtility

/-- An operation of an entity, and what one of its endpoints needs to be
    given. -/
structure Call where
  entity : String
  op : String
  given : Array (String × Value)

/-- Why a check that calls an operation skips. -/
def uncalledReason : String := "this SDK declares no operation to call"

def sampleArg (kind : String) : Value :=
  if kind == "`$INTEGER`" || kind == "`$NUMBER`" then .num 1.0
  else if kind == "`$BOOLEAN`" then .bool true
  else .str "x01"

/-- What a call has to give an endpoint: each argument it requires, by its
    type, any other name that chooses the endpoint but one the client sends,
    and its action. -/
def neededArgs (point : Value) : SIO (Array (String × Value)) := do
  let select ← SdkUtility.gp point "select"
  let mut routed : Array String := #[]
  let mut typed : Array (String × Value) := #[]
  for kind in #["params", "query", "header", "cookie"] do
    for arg in (← SdkUtility.argDefs point kind) do
      let name ← SdkUtility.gpS arg "name"
      if kind != "params" then routed := routed.push name
      if SdkUtility.truthy (← SdkUtility.gp arg "reqd") then
        typed := typed.push (name, sampleArg (← SdkUtility.gpS arg "type"))
  let mut out : Array (String × Value) := #[]
  for chosen in (← listItemsOf (← SdkUtility.gp select "exist")) do
    let name := SdkUtility.vs chosen
    if !(routed.contains name || typed.any (·.1 == name)) then out := out.push (name, .str "x01")
  let action ← match (← SdkUtility.gp select "$action") with
    | .str a => pure #[("$action", Value.str a)]
    | _ => pure #[]
  pure (out ++ typed ++ action)

/-- Every endpoint of these operations, each with the call that reaches it. -/
def endpoints (ops : Array String) : SIO (Array (Call × Value)) := do
  let entities ← SdkUtility.gp (← SdkJson.jsonRead SdkConfig.configJson) "entity"
  let mut out : Array (Call × Value) := #[]
  for entity in (← keysof entities) do
    let declared ← SdkUtility.gp (← SdkUtility.gp entities entity) "op"
    for op in ops do
      for point in (← listItemsOf (← SdkUtility.gp (← SdkUtility.gp declared op) "points")) do
        out := out.push ({ entity, op, given := ← neededArgs point }, point)
  pure out

/-- What this SDK can be asked: its lists and loads, or its writes where it
    declares neither. -/
def sdkCalls : SIO (Array Call) := do
  let reads ← endpoints #["list", "load"]
  let asked ← if reads.isEmpty then endpoints #["remove", "update", "patch", "create"] else pure reads
  pure (asked.map (·.1))

/-- Makes a call, under the caller's control map. -/
def runCall (client : Value) (call : Call) (ctrl : Value) : SIO Value := do
  let given ← newMap call.given
  match call.op with
  | "list" => SdkRuntime.opList client call.entity given ctrl
  | "load" => SdkRuntime.opLoad client call.entity given ctrl
  | "create" => SdkRuntime.opCreate client call.entity given ctrl
  | "update" => SdkRuntime.opUpdate client call.entity (← emptyMap) given ctrl
  | "patch" => SdkRuntime.opPatch client call.entity (← emptyMap) given ctrl
  | _ => SdkRuntime.opRemove client call.entity given ctrl

/-- A seed holding one record of what a call gives, which answers it. -/
def seedFor (call : Call) : SIO Value := do
  let key := ((call.given.find? (·.1 == "id")).map (SdkRuntime.idText ·.2)).getD "x01"
  let record ← newMap (call.given.filter (·.1 != "$action"))
  newMap #[("existing", ← newMap #[(call.entity, ← newMap #[(key, record)])])]

def depth (path : String) : Nat := (path.splitOn ".").length

def keysOf (path : String) : Array String := (path.splitOn ".").toArray

/-- Each option the model sets elsewhere than the generator, deepest first:
    from the generator's path to the model's, or back. -/
def moves (toPath : Bool) : Array (String × String) :=
  (SdkOption.entries.filterMap fun e => e.home.map fun home =>
    if toPath then (home, e.path) else (e.path, home)).qsort (fun a b => depth a.1 > depth b.1)

def toPathMoves : Array (String × String) := moves true

def toHomeMoves : Array (String × String) := moves false

def renamed (path : String) (ms : Array (String × String)) : String :=
  let hits := ms.filter fun m => path == m.1 || path.startsWith (m.1 ++ ".")
  let longest := hits.foldl (fun best m => match best with
    | some b => if m.1.length > b.1.length then some m else best
    | none => some m) none
  match longest with
  | some (src, dst) => dst ++ (path.drop src.length).toString
  | none => path

/-- Each option's id, and each path an active option was set at. -/
def allNames : Array String :=
  SdkOption.entries.map (·.id) ++ (SdkOption.entries.filter (·.active)).flatMap (·.was)

/-- An option by its id, else the active option set at that path before. A
    former path several options list names the one `bound` holds, else the
    first by slot. -/
def byName (name : String) (bound : Array String := #[]) : Option OptionEntry :=
  let own := SdkOption.entries.find? (·.id == name)
  if own.any (·.active) then own else
    let rank (e : OptionEntry) : Nat := if bound.contains e.id then 0 else 1
    let claimants := (SdkOption.entries.filter fun e => e.active && e.was.contains name).qsort
      fun a b => rank a < rank b || (rank a == rank b && a.slot < b.slot)
    match claimants[0]? with
    | some e => some e
    | none => own

/-- Where this SDK sets an option a test names by its id or by a path it was
    set at. A name no option has, beneath one that has, follows it. -/
def pathOfWith (bound : Array String) (name : String) : String :=
  let heads := allNames.filter fun n => name == n || name.startsWith (n ++ ".")
  let head := heads.foldl (fun best n => match best with
    | some b => if n.length > b.length then some n else best
    | none => some n) none
  match head.bind (byName · bound) with
  | some e => e.path ++ (name.drop head.get!.length).toString
  | none => renamed name toPathMoves

def pathOf (name : String) : String := pathOfWith #[] name

/-- Where the generator sets what this SDK's model sets at a path. -/
def homeOf (path : String) : String := renamed path toHomeMoves

/-- The value at a path, taken out of its map; a map the taking empties goes too. -/
def take (node : Value) (keys : Array String) : SIO Value := do
  let mut chain := #[node]
  for k in keys.pop do
    match (← getpropRaw chain.back! k) with
    | m@(.map _) => chain := chain.push m
    | _ => return .noval
  let holder := chain.back!
  let some last := keys.back? | return .noval
  if !((← mapEntriesOf holder).any (·.1 == last)) then return .noval
  let v ← getpropRaw holder last
  let _ ← delprop holder (.str last)
  for j in [0:chain.size - 1] do
    let i := chain.size - 1 - j
    if !(← mapEntriesOf chain[i]!).isEmpty then break
    let _ ← delprop chain[i - 1]! (.str keys[i - 1]!)
  pure v

/-- A value placed at a path, making maps on the way. A map meets a map
    already there, whose own keys win. -/
def put (node : Value) (keys : Array String) (v : Value) : SIO Unit := do
  let mut cur := node
  for k in keys.pop do
    match (← getpropRaw cur k) with
    | m@(.map _) => cur := m
    | _ =>
      let m ← emptyMap
      let _ ← setprop cur (.str k) m
      cur := m
  let some last := keys.back? | return
  match (← getpropRaw cur last), v with
  | old@(.map _), .map _ =>
    let merged ← newMap (← mapEntriesOf v)
    for (k, x) in (← mapEntriesOf old) do
      let _ ← setprop merged (.str k) x
    let _ ← setprop cur (.str last) merged
  | _, _ =>
    let _ ← setprop cur (.str last) v

def nameOf (item : Value) : SIO (Option String) := do
  match item with
  | .map _ =>
    match (← getpropRaw item "name") with
    | .str n => pure (some n)
    | _ => pure none
  | _ => pure none

/-- A copy of options, changed while a feature list is the map it names. -/
def changed (opts : Value) (change : Value → SIO Unit) : SIO Value := do
  let .map _ := opts | return opts
  let out ← clone opts
  let list ← match (← getpropRaw out "feature") with
    | l@(.list _) => pure (some (← listItemsOf l))
    | _ => pure none
  if let some items := list then
    let fmap ← emptyMap
    for item in items do
      if let some n := (← nameOf item) then
        let _ ← setprop fmap (.str n) (← newMap ((← mapEntriesOf item).filter (·.1 != "name")))
    let _ ← setprop out (.str "feature") fmap
  change out
  if let some items := list then
    let fmap ← getpropRaw out "feature"
    let mut back : Array Value := #[]
    let mut seen : Array String := #[]
    for item in items do
      match (← nameOf item) with
      | some n =>
        seen := seen.push n
        back := back.push (← newMap (#[("name", .str n)] ++ (← mapEntriesOf (← getpropRaw fmap n))))
      | none => back := back.push item
    for (n, x) in (← mapEntriesOf fmap) do
      if !seen.contains n then
        back := back.push (← newMap (#[("name", .str n)] ++ (← mapEntriesOf x)))
    let _ ← setprop out (.str "feature") (← newList back)
  pure out

/-- Deepest first, each value leaves the maps it emptied and merges into a
    map already at its new path. -/
def moved (opts : Value) (ms : Array (String × String)) : SIO Value := do
  if ms.isEmpty then return opts
  changed opts fun out => do
    for (src, dst) in ms do
      let v ← take out (keysOf src)
      if !(isNoval v) then put out (keysOf dst) v

/-- Options a test writes at the generator's paths, at this SDK's model paths. -/
def atPath (opts : Value) : SIO Value := moved opts toPathMoves

/-- Options this SDK holds, where the generator sets them. -/
def atHome (opts : Value) : SIO Value := moved opts toHomeMoves

/-- Options from pairs, each value at the dotted path its pair names. -/
def nested (pairs : Array (String × Value)) : SIO Value := do
  let out ← emptyMap
  for (path, v) in pairs do SdkOption.place out (keysOf path) v
  pure out

/-- A value at a dotted path, merged over a map already there unless it replaces it. -/
def placeAt (node : Value) (path : String) (v : Value) (replace : Bool := false) : SIO Unit := do
  let keys := keysOf path
  let mut cur := node
  for k in keys.pop do
    match (← getpropRaw cur k) with
    | m@(.map _) => cur := m
    | _ =>
      let m ← emptyMap
      let _ ← setprop cur (.str k) m
      cur := m
  let some last := keys.back? | return
  match (← getpropRaw cur last), v with
  | here@(.map _), .map _ =>
    if replace then let _ ← setprop cur (.str last) v
    else
      let merged ← newMap (← mapEntriesOf here)
      for (k, x) in (← mapEntriesOf v) do
        let _ ← setprop merged (.str k) x
      let _ ← setprop cur (.str last) merged
  | _, _ => let _ ← setprop cur (.str last) v

/-- The values a request carries under a header name, however it is spelled. -/
def valuesOf (headers : Value) (name : String) : SIO (Array String) := do
  pure ((← mapEntriesOf headers).filterMap fun (k, v) =>
    if k.toLower == name.toLower && !(isNullish v) then some (SdkUtility.vs v) else none)

/-- A header name in lower case, and with its first letter upper case. -/
def spellings (name : String) : Array String :=
  if name == "" then #[] else #[name.toLower, name.toLower.capitalize]

-- ---- where a credential travels ----

/-- A place and a name in it; the config omits the name where it is the
    default. -/
abbrev At := String × String

def authAt (auth : Value) : SIO At := do
  let place ← SdkUtility.gpS auth "in"
  let name ← SdkUtility.gpS auth "name"
  pure (if place == "" then "header" else place.toLower, if name == "" then "Authorization" else name)

def atOf (scheme : Value) : SIO At := do authAt (← SdkUtility.gp scheme "auth")

/-- The options that set a value under a name for every call: a header or a
    cookie, in each spelling of the header, or a parameter's default. -/
def ways (under : At) (value : String) : SIO (Array (String × Value)) := do
  let (place, name) := under
  if place == "query" then return #[("params", ← newMap #[(name, .str value)])]
  let (header, text) := if place == "cookie" then ("cookie", "theme=dark; " ++ name ++ "=" ++ value)
    else (name, value)
  (spellings header).mapM fun own => do pure ("headers", ← newMap #[(own, .str text)])

/-- What one request, its URL and its headers, carries under a name, where it
    is placed. -/
def carriesAt (wire : String × Value) (under : At) : SIO (Array String) := do
  let (url, headers) := wire
  let (place, name) := under
  if place == "header" then return ← valuesOf headers name
  let pairs ← if place == "cookie" then do
      pure ((← valuesOf headers "cookie").toList.flatMap (·.splitOn ";"))
    else do
      let query := (((url.splitOn "#").headD "").splitOn "?").drop 1
      pure (("?".intercalate query).splitOn "&")
  let decoded (text : String) : String := (SdkUtility.percentDecode text).getD text
  pure (pairs.toArray.filterMap fun pair => match pair.splitOn "=" with
    | key :: rest@(_ :: _) =>
      if decoded key.trimAscii.toString == name then some (decoded ("=".intercalate rest)) else none
    | _ => none)

/-- Whether a value that went out as a credential is one the cleaned copies
    mask. -/
def registered (client : Value) (value : String) : SIO Bool := do
  let cleaned ← SdkUtility.cleanWithCfg (← SdkUtility.gp client "cleancfg") (.str ("sent " ++ value))
  pure (((SdkUtility.vs cleaned).splitOn value).length < 2)

/-- A `list` over a point of its own, through every stage an operation takes,
    with its failure kept on the call's context rather than thrown. The
    operation declares a name as an argument, which its match gives or not,
    and a path parameter `key` where its path names one. -/
def operate (client : Value) (ctrl : Array (String × Value) := #[]) (named : Option At := none)
    (given : Array (String × Value) := #[]) (path : String := "probe") : SIO Value := do
  let ctrl ← newMap (#[("throw", .bool false)] ++ ctrl)
  let ctx ← SdkRuntime.opContext client "probe" "list" (← newMap given) (← emptyMap) ctrl
  let args ← emptyMap
  let declare (kind name : String) : SIO Unit := do
    SdkUtility.sp args kind (← newList #[← newMap #[("name", .str name), ("orig", .str name)]])
  if path.contains '{' then declare "params" "key"
  if let some (place, name) := named then declare place name
  let point ← newMap #[("kind", .str "http"), ("method", .str "GET"), ("orig", .str ("/" ++ path)),
    ("parts", ← newList #[.str path]), ("args", args), ("select", ← emptyMap),
    ("transform", ← newMap #[("req", .str "`reqdata`"), ("res", .str "`body`")])]
  SdkUtility.sp (← SdkUtility.gp ctx "out") "point" point
  let _ ← SdkRuntime.runOpStages client ctx (← IO.mkRef false)
  pure ctx

/-- The active feature that resolves the credential, in these options. -/
def resolver (opts : Value) : SIO (Option String) :=
  #["secrets", "station"].findM? fun name => do
    pure ((← SdkOption.walkKeys opts (keysOf (SdkOption.featurePath name "active"))) == .bool true)

-- ---- the features this SDK was generated with ----

/-- Whether this SDK was generated with the named feature: the constructor
    refuses an active feature its config's `feature` map does not hold. -/
def generates (name : String) : SIO Bool := do
  let feature ← getpropRaw (← SdkJson.jsonRead SdkConfig.configJson) "feature"
  let .map _ := feature | return false
  let .map _ := (← getpropRaw feature name) | return false
  return true

/-- The catalog's features this SDK was generated with, in catalog order. -/
def generatedNames : SIO (Array String) := SdkFeatures.featureNames.filterM generates

/-- True where this SDK was generated without one of the named features,
    once it has said that the cases `subject` names skip. -/
def without (names : Array String) (subject : String) : SIO Bool := do
  for n in names do
    unless (← generates n) do
      IO.println s!"skip - {subject}: this SDK was generated without the {n} feature"
      return true
  return false

/-- Runs `cases` where this SDK was generated with every named feature. -/
def whenGenerated (names : Array String) (subject : String) (cases : SIO Unit) : SIO Unit := do
  unless (← without names subject) do cases

-- ---- the schemes of this SDK, and the options each binds ----

/-- The slots a scheme binds, a key or user before a secret. -/
def slotOrder : Array String := #["key", "token", "user", "id", "pass", "secret"]

/-- A scheme's options by slot, the credential's slot first. -/
def slotIds (scheme : Value) : SIO (Array String) := do
  let slot ← match scheme with
    | .map _ => getpropRaw scheme "slot"
    | _ => pure .noval
  let .map _ := slot | return #[]
  let rank (k : String) : Nat := (slotOrder.findIdx? (· == k)).getD slotOrder.size
  let mut out : Array String := #[]
  for k in (← keysof slot).qsort (fun a b => rank a < rank b) do
    if let .str id := (← getpropRaw slot k) then out := out.push id
  pure out

def configSchemes : SIO (Array Value) := do
  match (← getpropRaw (← SdkJson.jsonRead SdkConfig.configJson) "schemes") with
  | l@(.list _) => listItemsOf l
  | _ => pure #[]

/-- The sets of schemes a client chooses between, in declared order. -/
def configSets : SIO (Array Value) := do
  match (← getpropRaw (← SdkJson.jsonRead SdkConfig.configJson) "sets") with
  | l@(.list _) => listItemsOf l
  | _ => pure #[]

def setSchemesOf (set : Value) : SIO (Array Value) := SdkOption.setSchemes set

/-- A set's options, scheme by scheme; of a scheme that refreshes its token, the token. -/
def setIds (set : Value) : SIO (Array String) := do
  let mut out : Array String := #[]
  for scheme in (← setSchemesOf set) do
    let kind := SdkUtility.vs (← getpropRaw scheme "kind")
    let each ← if kind == "client" || kind == "refresh" then do
        match (← getpropRaw (← getpropRaw scheme "slot") "token") with
        | .str id => pure #[id]
        | _ => pure #[]
      else slotIds scheme
    for id in each do
      if !out.contains id then out := out.push id
  pure out

/-- A set of one scheme, sending it alone and requiring nothing. -/
def loneSet (scheme : Value) : SIO Value := do
  newMap #[("name", ← getpropRaw scheme "name"), ("scheme", ← newList #[scheme]),
    ("option", ← newList ((← slotIds scheme).map Value.str)), ("credential", ← newList #[])]

/-- The first scheme of this SDK, which places every credential. -/
def firstScheme : SIO Value := do pure (((← configSchemes)[0]?).getD .noval)

/-- The options the first set binds. -/
def boundIds : SIO (Array String) := do
  match (← configSets)[0]? with
  | some first => setIds first
  | none => slotIds (← firstScheme)

/-- Where a test sets an option: where the generator sets it, else its path. -/
def settingPath (id : String) : String :=
  let e := SdkOption.entry id
  e.home.getD e.path

/-- Pairs giving a scheme (the first by default) `value` and `second` by
    slot, each where a test sets it. -/
def credentialPairs (scheme : Option Value) (value second : Value) :
    SIO (Array (String × Value)) := do
  let ids ← match scheme with
    | some s => slotIds s
    | none => boundIds
  let mut out : Array (String × Value) := #[]
  for i in [0:ids.size] do
    let v := if i == 0 then value else if i == 1 then second else .noval
    if !(isNoval v) then out := out.push (settingPath ids[i]!, v)
  pure out

/-- The pair switching auth off, where the generator sets it. -/
def authOff : String × Value := ("auth.active", .bool false)

/-- The options given, plus each option the config's credential list names
    that they leave out, set to `value`; where the generator sets them. -/
def withCredential (value : String) (opts : Array (String × Value)) :
    SIO (Array (String × Value)) := do
  let mut all := opts
  match (← getpropRaw (← SdkJson.jsonRead SdkConfig.configJson) "credential") with
  | l@(.list _) =>
    for n in (← listItemsOf l) do
      if let .str at' := n then
        let home := homeOf at'
        if !(all.any (·.1 == home)) then all := all.push (home, .str value)
  | _ => pure ()
  pure all

/-- The set a client of these options, at this SDK's paths, uses. A set is
    chosen by the values its schemes' slots hold too. -/
def setOf (opts : Value) : SIO Value := do
  let sets ← configSets
  let mut ids : Array String := #["auth.active", "auth.scheme", "server.name", "base"]
  for set in sets do
    for scheme in (← setSchemesOf set) do
      let slot ← getpropRaw scheme "slot"
      if let .map _ := slot then
        for k in (← keysof slot) do
          if let .str id := (← getpropRaw slot k) then
            if !ids.contains id then ids := ids.push id
  let scope ← emptyMap
  for id in ids do
    let keys := keysOf (pathOf id)
    let v ← SdkOption.walkKeys opts keys
    if !(isNoval v) then SdkOption.place scope keys v
  -- Options no client takes use no set; building the client says why.
  let held ← try (do Sdk.options (← Sdk.testSdk (← emptyMap) scope)) catch _ => pure Value.noval
  let name ← SdkOption.walkKeys held (keysOf (pathOf "auth.scheme"))
  for s in sets do
    if name != .noval && (← getpropRaw s "name") == name then return s
  pure .noval

/-- The scheme of a set of one a client of these options uses; none where the
    set sends several. -/
def schemeOf (opts : Value) : SIO Value := do
  let schemes ← setSchemesOf (← setOf opts)
  let #[lone] := schemes | return .noval
  let name ← getpropRaw lone "name"
  for s in (← configSchemes) do
    if (← getpropRaw s "name") == name then return s
  pure .noval

/-- Whether a client of these options would sign. -/
def signs (opts : Value) : SIO Bool := do
  (← setSchemesOf (← setOf opts)).anyM fun s => do pure ((← SdkUtility.gpS s "kind") == "hmac")

/-- The kinds of scheme that place a credential. -/
def placingKinds : Array String := #["apikey", "bearer", "basic"]

/-- A scheme's placement: a header, the query or a cookie. -/
def whereOf (scheme : Value) : SIO String := SdkOption.schemeIn scheme

/-- A test of where the credential goes needs a scheme of one of `kinds`,
    sent alone: options (at this SDK's paths) whose client would use another
    set, or that give the credential at another such scheme's options, are
    pinned to the first such scheme placing it where the primary does, each
    credential at the option of its slot; none where none. -/
def keyed (opts : Value) (kinds : Array String := placingKinds) : SIO (Option Value) := do
  let set ← setOf opts
  if isNoval set then return some (← clone opts)
  let chosen ← schemeOf opts
  let chosenKind ← if isNoval chosen then pure "" else SdkUtility.gpS chosen "kind"
  let held (ids : Array String) : SIO Bool :=
    ids.anyM fun id => do pure !(isNoval (← SdkOption.walkKeys opts (SdkOption.entry id).keys))
  let own ← if isNoval chosen then setIds set else slotIds chosen
  let sets ← configSets
  let mut every : Array Value := #[]
  for st in sets do every := every ++ (← setSchemesOf st)
  let given ← if (← held own) then pure #[] else
    every.filterM fun s => do
      pure (kinds.contains (← SdkUtility.gpS s "kind") && (← held (← slotIds s)))
  if !(isNoval chosen) && kinds.contains chosenKind && given.isEmpty then return some (← clone opts)
  let schemes ← configSchemes
  let mut alone : Array String := #[]
  for st in sets do
    if let #[one] := (← setSchemesOf st) then alone := alone.push (← SdkUtility.gpS one "name")
  let primary ← match schemes[0]? with
    | some s => whereOf s
    | none => pure "header"
  let mut target : Value := .noval
  for s in schemes do
    if isNoval target && alone.contains (← SdkUtility.gpS s "name") &&
        kinds.contains (← SdkUtility.gpS s "kind") && (← whereOf s) == primary then
      target := s
  if isNoval target then return none
  let out ← clone opts
  let source ← match given[0]? with
    | some g => slotIds g
    | none => pure own
  let dest ← slotIds target
  let values ← source.mapM fun id => take out (SdkOption.entry id).keys
  SdkOption.place out (keysOf (pathOf "auth.scheme")) (← getpropRaw target "name")
  for i in [0:values.size] do
    if !(isNoval values[i]!) && i < dest.size then
      SdkOption.place out (SdkOption.entry dest[i]!).keys values[i]!
  pure (some out)

/-- Why a test of where the credential goes skips: no scheme places one alone
    where the client signs or sends several. -/
def unkeyedReason : String :=
  "a client of these options signs or sends several credentials, and this SDK declares no scheme placing one alone where its primary does"

/-- Whether the project refuses a client of these options (at this SDK's
    paths) for want of the hmac feature, which this SDK lacks. -/
def refusedUnsigned (opts : Value) : SIO Bool := do
  let set ← setOf opts
  if isNoval set then return false
  let credential ← listItemsOf (← getpropRaw set "credential")
  let signing ← (← setSchemesOf set).anyM fun s => do pure ((← SdkUtility.gpS s "kind") == "hmac")
  pure (signing && !credential.isEmpty && !(← generates "hmac"))

/-- Options (at the generator's paths) whose client is refused so, pinned to
    a set placing a credential where one is declared; else as they are. -/
def unsignedHome (opts : Value) : SIO Value := do
  let placed ← atPath opts
  if !(← refusedUnsigned placed) then return opts
  match (← keyed placed) with
  | some pinned => atHome pinned
  | none => pure opts

-- ---- the options this SDK requires ----

def asked : Array OptionEntry := SdkOption.entries.filter (·.required)

/-- A plain value of the type the option spec gives an option, where it has
    one. A type that may be left out stands third in a list. -/
def typedOf (e : OptionEntry) : SIO Value := do
  let mut type ← SdkUtility.optSpec
  for key in e.keys do
    type ← getpropRaw type key
    let parts ← listItemsOf type
    if parts.size > 2 && parts[0]! == .str "`$NOF`" then type := parts[2]!
  match type with
  | .num _ => pure (.num 1.0)
  | .bool _ => pure (.bool false)
  | .map _ => emptyMap
  | .list _ => newList #[]
  | .str t =>
    if t == "`$NUMBER`" || t == "`$INTEGER`" then pure (.num 1.0)
    else if t == "`$BOOLEAN`" then pure (.bool false)
    else if t == "`$MAP`" then emptyMap
    else if t == "`$LIST`" then newList #[]
    else pure (if t == "`$STRING`" || !t.startsWith "`$" then .str "required" else .noval)
  | _ => pure .noval

/-- The value a test gives a required option: the model's example, else one
    of its type. -/
def sampleOf (e : OptionEntry) : SIO Value :=
  match e.sample with
  | some json => SdkJson.jsonRead json
  | none => typedOf e

/-- Whether a value put at these keys would replace none. -/
def vacant (opts : Value) (keys : Array String) : SIO Bool := do
  let mut node := opts
  for key in keys do
    let .map _ := node | return false
    node ← getpropRaw node key
    if isNoval node then return true
  pure false

initialize modelOn : IO.Ref (Option (Array String)) ← IO.mkRef none

/-- The features of required options that a client given nothing has on. -/
def modelFeatures : SIO (Array String) := do
  if let some names := (← modelOn.get) then return names
  let held ← Sdk.options (← Sdk.testSdk (← emptyMap) (← emptyMap))
  let names ← (asked.filterMap (·.feature)).filterM fun name => do
    pure ((← SdkOption.walkKeys held (keysOf (SdkOption.featurePath name "active"))) == .bool true)
  modelOn.set (some names)
  pure names

/-- Whether options at this SDK's paths, or its model, turn a feature on. -/
def turnedOn (opts : Value) (name : String) : SIO Bool := do
  let own ← SdkOption.walkKeys opts (keysOf (SdkOption.featurePath name "active"))
  if isNullish own then pure ((← modelFeatures).contains name) else pure (own == .bool true)

/-- Sets each required option a live client of these options lacks, where it
    has a value to give, but for the paths in `left`: a feature's only where
    they, or the model, turn the feature on, and for the scheme the set their
    own credential chooses. -/
def fill (out : Value) (left : Array String) : SIO Unit := do
  for id in #["test.active", "feature.test.active"] do
    if (← SdkOption.walkKeys out (keysOf (pathOf id))) == .bool true then return
  for e in asked do
    if left.contains e.path then continue
    if !(← vacant out e.keys) then continue
    if let some name := e.feature then
      if !(← turnedOn out name) then continue
    let chosen ← if e.id == "auth.scheme" then do SdkUtility.gpS (← setOf out) "name" else pure ""
    let v ← if chosen == "" then sampleOf e else pure (Value.str chosen)
    if !(isNoval v) then SdkOption.place out e.keys v

/-- Options at this SDK's paths, with what `fill` adds. -/
def filled (opts : Value) (left : Array String := #[]) : SIO Value := do
  if asked.isEmpty then return opts
  let given ← match opts with
    | .map _ => pure opts
    | _ => emptyMap
  changed given (fill · left)

/-- A live client's options, filled, with each variable that the address of
    this SDK's own server leaves open. Where one that is required still reads
    blank, here and in the model, the client is in test mode, which asks for
    none. -/
def withRequired (opts : Value) : SIO Value := do
  let given ← match opts with
    | .map _ => pure opts
    | _ => emptyMap
  changed given fun out => do
    fill out #[]
    let own ← getpropRaw (← SdkJson.jsonRead SdkConfig.configJson) "options"
    let blank (keys : Array String) : SIO Bool := #[out, own].allM fun node => do
      let v ← SdkOption.walkKeys node keys
      pure (isNullish v || v == .str "")
    let slot := (SdkOption.entry "server.variable").keys
    for name in (← keysof (← SdkOption.walkKeys own slot)) do
      if (← blank (slot.push name)) then SdkOption.place out (slot.push name) (.str "v1")
    for e in asked do
      let on ← match e.feature with
        | some name => turnedOn out name
        | none => pure true
      if on && (← blank e.keys) then
        SdkOption.place out (SdkOption.entry "test.active").keys (.bool true)

-- ---- a corpus case's options, in today's names and forms ----

/-- A feature's option by the key its source reads, where no id or former
    path names it. -/
def byKey (name : String) : Option String :=
  if (byName name).isSome then none else
    (SdkOption.entries.find? fun e => e.active &&
      match e.feature, e.key with
      | some f, some k => "feature." ++ f ++ "." ++ k == name
      | _, _ => false).map (·.id)

/-- A corpus value in a former form, given to `into` in today's; true where it
    was one. A map holding keys no option has replaced a scalar: a number
    sets each leaf; a string sets a list of its comma-separated parts, or a
    number; null switches it off. -/
def former (name : String) (value : Value) (into : String → Value → SIO Unit) : SIO Bool := do
  let kind := SdkOption.kindOf value
  let map ← if kind != "map" then pure true else do
    pure ((← keysof value).any fun key => !(allNames.any fun n =>
      n == name ++ "." ++ key || n.startsWith (name ++ "." ++ key ++ ".")))
  let at' := #[name, pathOf name]
  let found := SdkOption.entries.find? fun e => match e.earlier with
    | some ea => at'.contains ea.path && kind == ea.kind && map
    | none => false
  let some e := found | return false
  let some ea := e.earlier | return false
  if ea.code == "option_moved" then into e.id value
  else if kind == "null" then into (name ++ ".active") (.bool false)
  else if e.id != name then
    for o in SdkOption.entries do
      if o.active && o.id.startsWith (name ++ ".") then into o.id value
  else if (e.dflt.getD "").startsWith "[" then
    let parts := ((SdkUtility.vs value).splitOn ",").map (·.trimAscii.toString) |>.filter (· != "")
    into e.id (← newList (parts.toArray.map Value.str))
  else
    into e.id (match (SdkUtility.vs value).trimAscii.toString.toNat? with
      | some n => .num n.toFloat
      | none => .num (0.0 / 0.0))
  pure true

partial def visitOptions (node : Value) (pfx : String) (into : String → Value → SIO Unit) : SIO Unit := do
  for (key, value) in (← mapEntriesOf node) do
    let name := if pfx == "" then key else pfx ++ "." ++ key
    if isNoval value then continue
    if (← former name value into) then continue
    if SdkUtility.isMapV value && !(← keysof value).isEmpty &&
        allNames.any (·.startsWith (name ++ ".")) then
      visitOptions value name into
    else if (byName name).all (·.active) then into name value

/-- The options a corpus case writes, where this SDK sets them: by id or
    former path, in today's form, less any it does not take, a retired one
    among them. A feature's options in the list form of `feature` stay in its
    entry. -/
def translated (opts : Value) : SIO Value := do
  let out ← emptyMap
  let at' (name : String) : String := pathOf ((byKey name).getD name)
  let .map _ := opts | return out
  let feature ← getpropRaw opts "feature"
  let given ← match feature with
    | .list _ => newMap ((← mapEntriesOf opts).filter (·.1 != "feature"))
    | _ => pure opts
  visitOptions given "" fun name v => placeAt out (at' name) v
  if let .list _ := feature then
    let block := pathOf "feature" ++ "."
    let mut items : Array Value := #[]
    for item in (← listItemsOf feature) do
      match item with
      | .map _ =>
        match (← getpropRaw item "name") with
        | .str fname =>
          let entry ← newMap #[("name", .str fname)]
          let own := block ++ fname ++ "."
          let rest ← newMap ((← mapEntriesOf item).filter (·.1 != "name"))
          visitOptions rest ("feature." ++ fname) fun key v => do
            let path := at' key
            if path.startsWith own then placeAt entry (path.drop own.length).toString v
            else placeAt out path v
          items := items.push entry
        | _ => items := items.push item
      | _ => items := items.push item
    placeAt out (pathOf "feature") (← newList items) (replace := true)
  pure out

/-- The former names a message can quote: camel-cased or dotted, never a
    word, the longest first. -/
def quotedNames : Array String :=
  (allNames.filter fun n => (byName n).any (·.id != n) && n.any (fun c => c.isUpper || c == '.'))
    |>.qsort (fun a b => a.length > b.length)

/-- A message naming an option by a former name, renamed as this SDK sets it. -/
def renamedText (text : String) : String := Id.run do
  let word (c : Char) : Bool := c.isAlphanum || c == '_' || c == '$'
  let mut out := text
  for name in quotedNames do
    let some e := byName name | continue
    let cs := out.toList
    let ns := name.toList
    let mut acc : List Char := []
    let mut i := 0
    let mut prev : Option Char := none
    while i < cs.length do
      let rest := cs.drop i
      let after := rest.drop ns.length
      if rest.take ns.length == ns && prev.all (fun p => !(word p || p == '.')) &&
          after.head?.all (fun c => !(word c)) then
        acc := acc ++ e.path.toList
        prev := ns.getLast?
        i := i + ns.length
      else
        acc := acc ++ [cs[i]!]
        prev := some cs[i]!
        i := i + 1
    out := String.ofList acc
  return out

/-- The options that choose a base, a server or a set. In a client's own, one
    filled in could name what a test's config lacks; in that config's, it
    chooses nothing. -/
def choosing : Array String := #["base", "server.name", "auth.scheme"].map pathOf

/-- A config a test writes itself sets its options where the generator does;
    the SDK's own config sets them where its model does. -/
def configValueAtPath (config : Value) : SIO Value := do
  let options ← getpropRaw config "options"
  let picks := asked.filter fun e => choosing.contains e.path
  if picks.isEmpty && (toPathMoves.isEmpty || isNoval options) then return config
  let given ← match options with
    | .map _ => atPath options
    | _ => emptyMap
  let placed ← changed given fun out => do
    for e in picks do
      if (← vacant out e.keys) then SdkOption.place out e.keys (← sampleOf e)
  let out ← newMap (← mapEntriesOf config)
  let _ ← setprop out (.str "options") placed
  pure out

/-- What a client over a config is built from. -/
def ready (opts : Value) (configJson : String) : SIO (Value × String) := do
  let placed ← atPath opts
  if configJson == SdkConfig.configJson then return (← withRequired placed, configJson)
  let given ← filled placed choosing
  if asked.isEmpty && toPathMoves.isEmpty then return (given, configJson)
  pure (given, ← jsonEncode (← configValueAtPath (← SdkJson.jsonRead configJson)))

def mkClientWith (opts : Value) (configJson : String) (base : SdkFeature.Fetcher) : SIO Value := do
  let (given, config) ← ready opts configJson
  SdkRuntime.mkClientWith given config base

def mkClientV (opts : Value) (configJson : String) : SIO Value := do
  let (given, config) ← ready opts configJson
  SdkRuntime.mkClientV given config

def mkTestClientV (opts : Value) (configJson : String) (seed : Value) : SIO Value := do
  SdkRuntime.mkTestClientV (← atPath opts) (← ready opts configJson).2 seed

def testSdk (seed opts : Value) : SIO Value := do Sdk.testSdk seed (← atPath opts)

/-- Options resolved from a test's own, read back where the generator sets them. -/
def makeOptions (config opts : Value) : SIO Value := do
  atHome (← SdkUtility.makeOptions (← configValueAtPath config) (← filled (← atPath opts) choosing))

def makeOptionsCfg (config opts : Value) : SIO (Value × Value) := do
  let (out, cfg) ← SdkUtility.makeOptionsCfg (← configValueAtPath config)
    (← filled (← atPath opts) choosing)
  pure (← atHome out, cfg)

/-- Features of a test's own, each joining a built client after its own
    features, active, as the constructor would have added it. -/
def extendClient (client : Value) (features : Array SdkFeature.Feature) : SIO Value := do
  for f in features do
    let id ← SdkFeature.registerFeature f
    match (← getpropRaw client "features") with
    | .list lid => setListItems lid ((← listItems lid).push (.num id.toFloat))
    | _ => let _ ← setprop client (.str "features") (← newList #[.num id.toFloat])
    let fo ← match (← getpropRaw client "featureopts") with
      | m@(.map _) => pure m
      | _ => do
        let m ← emptyMap
        let _ ← setprop client (.str "featureopts") m
        pure m
    let _ ← setprop fo (.str f.name) (← newMap #[("active", .bool true)])
  pure client

/-- A live client over a transport of the test's own, with features of its
    own after the client's. -/
def extendedClient (opts : Value) (configJson : String) (base : SdkFeature.Fetcher)
    (features : Array SdkFeature.Feature) : SIO Value := do
  extendClient (← mkClientWith opts configJson base) features

end TestUtility
