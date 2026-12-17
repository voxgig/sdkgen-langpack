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

namespace TestUtility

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

/-- Where this SDK's model sets what the generator sets at a path. -/
def pathOf (home : String) : String := renamed home toPathMoves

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

/-- Deepest first, each value leaves the maps it emptied and merges into a
    map already at its new path. A feature list is moved as the map it names. -/
def moved (opts : Value) (ms : Array (String × String)) : SIO Value := do
  if ms.isEmpty then return opts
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
  for (src, dst) in ms do
    let v ← take out (keysOf src)
    if !(isNoval v) then put out (keysOf dst) v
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

/-- Options a test writes at the generator's paths, at this SDK's model paths. -/
def atPath (opts : Value) : SIO Value := moved opts toPathMoves

/-- Options this SDK holds, where the generator sets them. -/
def atHome (opts : Value) : SIO Value := moved opts toHomeMoves

/-- Options from pairs, each value at the dotted path its pair names. -/
def nested (pairs : Array (String × Value)) : SIO Value := do
  let out ← emptyMap
  for (path, v) in pairs do SdkOption.place out (keysOf path) v
  pure out

/-- A config a test writes itself sets its options where the generator does;
    the SDK's own config sets them where its model does. -/
def configAtPath (configJson : String) : SIO String := do
  if configJson == SdkConfig.configJson || toPathMoves.isEmpty then return configJson
  let config ← SdkJson.jsonRead configJson
  let options ← getpropRaw config "options"
  if isNoval options then return configJson
  let _ ← setprop config (.str "options") (← atPath options)
  jsonEncode config

/-- A config value a test builds itself, its options moved as `configAtPath` moves them. -/
def configValueAtPath (config : Value) : SIO Value := do
  let options ← getpropRaw config "options"
  if toPathMoves.isEmpty || isNoval options then return config
  let out ← newMap (← mapEntriesOf config)
  let _ ← setprop out (.str "options") (← atPath options)
  pure out

def mkClientWith (opts : Value) (configJson : String) (base : SdkFeature.Fetcher) : SIO Value := do
  SdkRuntime.mkClientWith (← atPath opts) (← configAtPath configJson) base

def mkClientV (opts : Value) (configJson : String) : SIO Value := do
  SdkRuntime.mkClientV (← atPath opts) (← configAtPath configJson)

def mkTestClientV (opts : Value) (configJson : String) (seed : Value) : SIO Value := do
  SdkRuntime.mkTestClientV (← atPath opts) (← configAtPath configJson) seed

def testSdk (seed opts : Value) : SIO Value := do Sdk.testSdk seed (← atPath opts)

/-- Options resolved from a test's own, read back where the generator sets them. -/
def makeOptions (config opts : Value) : SIO Value := do
  atHome (← SdkUtility.makeOptions (← configValueAtPath config) (← atPath opts))

def makeOptionsCfg (config opts : Value) : SIO (Value × Value) := do
  let (out, cfg) ← SdkUtility.makeOptionsCfg (← configValueAtPath config) (← atPath opts)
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
