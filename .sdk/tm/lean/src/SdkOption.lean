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
def derivedScheme : OptionEntry := { slot := size + 2 }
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

/-- Sets a value at a path, making the maps on the way. -/
def place (node : Value) (keys : Array String) (v : Value) : SIO Unit := do
  let some last := keys.back? | return
  let mut cur := node
  for k in keys.pop do
    match (← getpropRaw cur k) with
    | m@(.map _) => cur := m
    | _ =>
      let m ← emptyMap
      let _ ← setprop cur (.str k) m
      cur := m
  let _ ← setprop cur (.str last) v

/-- An option's value at its path in a map, by its id. -/
def readIn (map : Value) (id : String) : SIO Value := walkKeys map (entry id).keys

/-- A value as a caller passes it at a path, spelled in Lean. -/
def passed (at' value : String) : String :=
  match (at'.splitOn ".").reverse with
  | [] => value
  | last :: outer => outer.foldl (fun inner key => "(\"" ++ key ++ "\", ← newMap #[" ++ inner ++ "])")
      ("(\"" ++ last ++ "\", " ++ value ++ ")")

/-- The names a comma-separated allow option lists, upper-cased, as a map. -/
def allowSet (list : Value) : SIO Value := do
  let set ← emptyMap
  if let .str names := list then
    for name in names.splitOn "," do
      let upper := name.trimAscii.toString.toUpper
      if upper != "" then
        let _ ← setprop set (.str upper) (.bool true)
  pure set

/-- An allow option's set at its path: none where the path is absent, which
    only a hand-built context has, and which allows all; a value on the path
    that is not a map, or an option that is not a string, allows nothing. -/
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

/-- An option as make-options reads it from an options map. -/
def readOptions (options : Value) (e : OptionEntry) : SIO Value := do
  if e.slot == derivedAllowmethod.slot then allowAt options (entry "allow.method").keys
  else if e.slot == derivedAllowop.slot then allowAt options (entry "allow.op").keys
  else if !e.active then dfltOf e
  else walkKeys options e.keys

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

/-- One predicate for the constructor's credential check and the mark a call carries. -/
def secretsActive (ctx : Value) : SIO Bool := do
  pure ((← featureOption ctx "secrets" "active") == .bool true)

/-- A feature's options in the shape its own model declares, wherever a project sets them. -/
def featureOptions (ctx : Value) (name : String) : SIO Value := do
  let out ← emptyMap
  for (k, v) in (← mapEntriesOf (← walkKeys (← option ctx "feature") #[name])) do
    let _ ← setprop out (.str k) v
  let own := entries.filter (·.feature == some name)
  let under := (entry "feature").keys.push name
  -- Every moved key goes before any is restored, since options may swap paths.
  for e in own do
    if let some key := e.key then
      if under.size < e.keys.size && e.keys.extract 0 under.size == under &&
          e.keys.extract under.size e.keys.size != #[key] then
        let _ ← delprop out (.str e.keys[under.size]!)
  for e in own do
    if let some key := e.key then
      let v ← entryValue ctx e
      if !(isNoval v) then
        let _ ← setprop out (.str key) v
  pure out

/-- Each option read once at its path, or its default where it is off, then the derived values. -/
def makeOptionTable (opts : Value) (featureorder : Array String) (testmode : Bool)
    (scheme allowmethod allowop : Value) : SIO Value := do
  let mut items : Array Value := #[]
  for e in entries do
    items := items.push (← if e.active then walkKeys opts e.keys else dfltOf e)
  let order ← newList (featureorder.map Value.str)
  newList (items ++ #[order, .bool testmode, scheme, allowmethod, allowop])

/-- Where a caller set a moved or retired option: the first, by slot. The
    flag is true where it moved. -/
def refusedOption (opts : Value) : SIO (Option (OptionEntry × String × Bool)) := do
  for e in entries do
    for was in e.was do
      if (← isSet opts (was.splitOn ".").toArray) then return some (e, was, true)
    if e.retired.isSome && (← isSet opts e.keys) then return some (e, e.path, false)
  return none

end SdkOption
