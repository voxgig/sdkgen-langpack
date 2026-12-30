/- ProjectName SDK option accessor. Each client option is read once, at
   construction, at the path the model gives it, into the table the client
   carries; every read after that is a read of the table. -/

import VoxgigStruct
import SdkJson
import SdkTypes
import SdkSchema

open VoxgigStruct
open SdkTypes

namespace SdkOption

/-- Each option in slot order, then what make-options derives, in the slots after. -/
def entries : Array OptionEntry := SdkSchema.optionTable.qsort (fun a b => a.slot < b.slot)

def size : Int := (entries.size : Int)

def derivedFeatureorder : OptionEntry := { slot := size }
def derivedTestmode : OptionEntry := { slot := size + 1 }
def derivedSet : OptionEntry := { slot := size + 2 }
def derivedAllowmethod : OptionEntry := { slot := size + 3 }
def derivedAllowop : OptionEntry := { slot := size + 4 }

/-- An option's entry by id. One this SDK has no record of reads as unset. -/
def entry (id : String) : OptionEntry :=
  match entries.find? (·.id == id) with
  | some e => e
  | none => { id, path := id, keys := (id.splitOn ".").toArray }

/-- Where a caller sets an option, by its id. -/
def path (id : String) : String := (entry id).path

def featureEntry (name key : String) : Option OptionEntry :=
  entries.find? (fun e => e.feature == some name && e.key == some key)

/-- The value at a path through nested maps; a stored null stays null. -/
def walkKeys (node : Value) (keys : Array String) : SIO Value := do
  let mut cur := node
  for k in keys do
    match cur with
    | .map _ => cur ← getpropRaw cur k
    | _ => return .noval
  pure cur

def isSet (node : Value) (keys : Array String) : SIO Bool := do
  pure !(isNoval (← walkKeys node keys))

/-- Sets a value at a path, making the maps absent on the way. A value on the
    way that is not a map is left for validation to refuse. -/
def place (node : Value) (keys : Array String) (v : Value) : SIO Unit := do
  let some last := keys.back? | return
  let mut cur := node
  for k in keys.pop do
    match (← getpropRaw cur k) with
    | m@(.map _) => cur := m
    | .noval | .null =>
      let m ← emptyMap
      let _ ← setprop cur (.str k) m
      cur := m
    | _ => return
  let _ ← setprop cur (.str last) v

/-- An option's value at its path in a map, by its id. -/
def readIn (map : Value) (id : String) : SIO Value := walkKeys map (entry id).keys

/-- A value as a caller passes it at a path: `{ a: { b: value } }`. -/
def passed (at' value : String) : String :=
  (at'.splitOn ".").foldr (fun key inner => "{ " ++ key ++ ": " ++ inner ++ " }") value

/-- The names an allow option lists, upper-cased, as a map. -/
def allowSet (list : Value) : SIO Value := do
  let set ← emptyMap
  if let .list _ := list then
    for name in (← listItemsOf list) do
      if let .str n := name then
        let upper := n.trimAscii.toString.toUpper
        if upper != "" then
          let _ ← setprop set (.str upper) (.bool true)
  pure set

/-- An allow option as a refusal quotes it. -/
def allowText (list : Value) : SIO String := do
  match list with
  | .list _ => pure (",".intercalate ((← listItemsOf list).toList.map fun
      | .str n => n
      | _ => ""))
  | .str s => pure s
  | _ => pure ""

/-- An allow option's set at its path: none where the path is absent, which
    only a hand-built context has, and which allows all; a value on the path
    that is not a map, or an option that is not a list, allows nothing. -/
def allowAt (options : Value) (keys : Array String) : SIO Value := do
  let mut cur := options
  for k in keys do
    match cur with
    | .map _ => cur ← getpropRaw cur k
    | .noval => return .noval
    | _ => return ← emptyMap
  match cur with
  | .noval => pure .noval
  | _ => allowSet cur

def allows (set : Value) (item : String) : SIO Bool := do
  match set with
  | .noval => pure true
  | .map _ => pure (item != "" && (← getpropRaw set item.toUpper) == .bool true)
  | _ => pure false

/-- What an option that is off reads as: its default, parsed afresh. -/
def dfltOf (e : OptionEntry) : SIO Value := do
  match e.dflt with
  | some json => SdkJson.jsonRead json
  | none => pure .noval

/-- An option as make-options reads it from an options map, else the default
    it fills there. -/
def readOptions (options : Value) (e : OptionEntry) : SIO Value := do
  if e.slot == derivedAllowmethod.slot then allowAt options (entry "allow.method").keys
  else if e.slot == derivedAllowop.slot then allowAt options (entry "allow.op").keys
  else if !e.active then dfltOf e
  else
    let v ← walkKeys options e.keys
    if isNoval v then dfltOf e else pure v

def slotOf (table : Value) (n : Int) : SIO Value := do
  if n < 0 then return .noval
  pure (((← listItemsOf table)[n.toNat]?).getD .noval)

/-- A context built by hand has no table: its options map is read as
    make-options would read it, else its client's table, else its client's options. -/
def untabled (ctx : Value) (e : OptionEntry) : SIO Value := do
  let options ← getpropRaw ctx "options"
  if !(isNullish options) then return ← readOptions options e
  let client ← getpropRaw ctx "client"
  match (← getpropRaw client "optable") with
  | table@(.list _) => slotOf table e.slot
  | _ => readOptions (← getpropRaw client "options") e

/-- An entry's value, from the table the client or its context carries. -/
def entryValue (ctx : Value) (e : OptionEntry) : SIO Value := do
  if e.slot < 0 then return .noval
  match (← getpropRaw ctx "optable") with
  | table@(.list _) => slotOf table e.slot
  | _ => untabled ctx e

/-- An option's value, by its id. -/
def option (ctx : Value) (id : String) : SIO Value := entryValue ctx (entry id)

def configOption (ctx : Value) (id : String) : SIO Value := do
  readIn (← getpropRaw (← getpropRaw ctx "config") "options") id

/-- The option a caller sets at a path, as the config's `needs` names it. -/
def optionAt (ctx : Value) (at' : String) : SIO Value := do
  match entries.find? (fun e => e.active && e.path == at') with
  | some e => entryValue ctx e
  | none => pure .noval

/-- A feature's option by the key its source reads. -/
def featureOption (ctx : Value) (name key : String) : SIO Value := do
  match featureEntry name key with
  | some e => entryValue ctx e
  | none => walkKeys (← option ctx "feature") #[name, key]

def featurePath (name key : String) : String :=
  match featureEntry name key with
  | some e => e.path
  | none => path "feature" ++ "." ++ name ++ "." ++ key

/-- One predicate for the constructor's credential check and the mark a call
    carries: whether the secrets or station feature supplies the credential. -/
def secretsActive (ctx : Value) : SIO Bool := do
  #["secrets", "station"].anyM fun name => do
    pure ((← featureOption ctx name "active") == .bool true)

/-- A shallow copy of a map; anything else gives an empty one. -/
def copyMap (m : Value) : SIO Value := do
  let out ← emptyMap
  for (k, v) in (← mapEntriesOf m) do
    let _ ← setprop out (.str k) v
  pure out

/-- Removes the value at a path from a map, copying each map below it on the
    way, and a map left empty. -/
partial def dropCopied (node : Value) (keys : List String) : SIO Unit := do
  match keys with
  | [] => pure ()
  | [k] => let _ ← delprop node (.str k)
  | k :: rest =>
    match (← getpropRaw node k) with
    | next@(.map _) =>
      let mine ← copyMap next
      dropCopied mine rest
      if (← keysof mine).isEmpty then let _ ← delprop node (.str k)
      else let _ ← setprop node (.str k) mine
    | _ => pure ()

/-- Sets a value at a path in a map, copying each map below it on the way. -/
partial def placeCopied (node : Value) (keys : List String) (v : Value) : SIO Unit := do
  match keys with
  | [] => pure ()
  | [k] => let _ ← setprop node (.str k) v
  | k :: rest =>
    let mine ← copyMap (← getpropRaw node k)
    placeCopied mine rest v
    let _ ← setprop node (.str k) mine

/-- A feature's options by the keys its source reads, a dotted key nested,
    wherever a project sets them. -/
def featureOptions (ctx : Value) (name : String) : SIO Value := do
  let out ← copyMap (← walkKeys (← option ctx "feature") #[name])
  let own := entries.filter (·.feature == some name)
  let under := (entry "feature").keys.push name
  -- Every path a key replaces goes before any key is placed: a key may be another's path.
  for e in own do
    if let some key := e.key then
      if under.size < e.keys.size && e.keys.extract 0 under.size == under &&
          e.keys.extract under.size e.keys.size != (key.splitOn ".").toArray then
        dropCopied out (e.keys.extract under.size e.keys.size).toList
  for e in own do
    if let some key := e.key then
      let v ← entryValue ctx e
      if !(isNoval v) then placeCopied out (key.splitOn ".") v
  pure out

/-- Each option read once at its path, or its default where it is off, then the derived values. -/
def makeOptionTable (opts : Value) (featureorder : Array String) (testmode : Bool)
    (set allowmethod allowop : Value) : SIO Value := do
  let mut items : Array Value := #[]
  for e in entries do
    items := items.push (← if e.active then walkKeys opts e.keys else dfltOf e)
  let order ← newList (featureorder.map Value.str)
  newList (items ++ #[order, .bool testmode, set, allowmethod, allowop])

/-- Why a caller's options are refused before they are validated. -/
structure Refusal where
  code : String
  at' : String
  text : String

/-- A value's kind as the table's former forms name it. -/
def kindOf : Value → String
  | .null => "null"
  | .list _ => "list"
  | .map _ => "map"
  | .str _ => "string"
  | .num _ => "number"
  | .bool _ => "boolean"
  | _ => "other"

def depth (at' : String) : Nat := (at'.splitOn ".").length

/-- Where an option set at a former path is set now: each option that names it. -/
def movedTo (at' : String) : String :=
  " or ".intercalate ((entries.filter (fun e => e.active && e.was.contains at')).map (·.path)
    |>.qsort (· < ·)).toList

/-- A value of the kind an option's former form took. A map where the options
    now sit beneath the same path is the former form only with a key of its own. -/
def former (v : Value) (at' kind : String) : SIO Bool := do
  if kindOf v != kind then return false
  if kind != "map" then return true
  let below := entries.filterMap fun e =>
    if e.active && e.path.startsWith (at' ++ ".") then
      some (((e.path.drop (at'.length + 1)).toString.splitOn ".").headD "")
    else none
  let given ← keysof v
  pure (below.isEmpty || given.any (!below.contains ·))

/-- The refusal for the deepest path a caller set in a former form or path, at
    all where retired, or as a credential no scheme reads, the first by slot of
    paths as deep. A path an active option took over is refused as moved. -/
def refusedOption (opts : Value) : SIO (Option Refusal) := do
  let mut found : Option Refusal := none
  let deeper (acc : Option Refusal) (at' : String) : Bool :=
    match acc with
    | none => true
    | some r => depth r.at' < depth at'
  for e in entries do
    if let some ea := e.earlier then
      if deeper found ea.path then
        if (← former (← walkKeys opts (ea.path.splitOn ".").toArray) ea.path ea.kind) then
          found := some { code := ea.code, at' := ea.path, text := ea.text }
    if e.active then
      for was in e.was do
        if deeper found was && (← isSet opts (was.splitOn ".").toArray) then
          found := some { code := "option_moved", at' := was,
                          text := "has moved: set " ++ movedTo was ++ " instead" }
    if let some why := e.retired then
      if deeper found e.path && (← isSet opts e.keys) then
        found := some { code := "option_retired", at' := e.path, text := "is retired: " ++ why }
    if let some why := e.unused then
      for at' in #[e.path] ++ e.was do
        if movedTo at' == "" && deeper found at' && (← isSet opts (at'.splitOn ".").toArray) then
          found := some { code := "option_unused", at' := at', text := "is not used: " ++ why }
  return found

/-- The client's set whether or not auth is off: the API's first for a
    context built by hand. -/
def declaredSet (ctx : Value) : SIO Value := do
  match (← entryValue ctx derivedSet) with
  | s@(.map _) => pure s
  | _ =>
    match (← getpropRaw (← getpropRaw ctx "config") "sets") with
    | l@(.list _) => pure (((← listItemsOf l)[0]?).getD .noval)
    | _ => pure .noval

/-- The set a client authenticates with: none where auth is off. -/
def authSet (ctx : Value) : SIO Value := do
  if (← option ctx "auth.active") == .bool false then return .noval
  declaredSet ctx

def setSchemes (set : Value) : SIO (Array Value) := do
  let .map _ := set | return #[]
  match (← getpropRaw set "scheme") with
  | l@(.list _) => listItemsOf l
  | _ => pure #[]

/-- Unused here, kept for a project's own code: the declared record of the
    client's set's first scheme. -/
def declaredScheme (ctx : Value) : SIO Value := do
  let some first := (← setSchemes (← declaredSet ctx))[0]? | return .noval
  let name ← getpropRaw first "name"
  match (← getpropRaw (← getpropRaw ctx "config") "schemes") with
  | l@(.list _) =>
    pure ((← (← listItemsOf l).findM? fun s => do pure ((← getpropRaw s "name") == name)).getD first)
  | _ => pure first

def authScheme (ctx : Value) : SIO Value := do
  if (← option ctx "auth.active") == .bool false then return .noval
  declaredScheme ctx

/-- The slot carrying a kind's credential: Basic's `user`, a signing key's
    `id`, the token a kind that refreshes its token holds. -/
def credentialSlot : String → Option String
  | "apikey" => some "key"
  | "bearer" => some "token"
  | "basic" => some "user"
  | "hmac" => some "id"
  | "client" => some "token"
  | "refresh" => some "token"
  | _ => none

/-- The id of the option a slot of a scheme reads; the credential's slot by default. -/
def slotId (scheme : Value) (slot : Option String := none) : SIO (Option String) := do
  let .map _ := scheme | return none
  let kind ← getpropRaw scheme "kind"
  let named := match slot, kind with
    | some s, _ => some s
    | none, .str k => credentialSlot k
    | none, _ => none
  let some n := named | return none
  match (← getpropRaw (← getpropRaw scheme "slot") n) with
  | .str id => pure (some id)
  | _ => pure none

/-- The option a slot of a scheme reads. -/
def slotOption (ctx scheme : Value) (slot : Option String := none) : SIO Value := do
  match (← slotId scheme slot) with
  | some id => option ctx id
  | none => pure .noval

/-- A scheme's placement: a header, the query or a cookie. -/
def schemeIn (scheme : Value) : SIO String := do
  match (← getpropRaw (← getpropRaw scheme "auth") "in") with
  | .str w => pure (if w == "query" || w == "cookie" then w else "header")
  | _ => pure "header"

end SdkOption
