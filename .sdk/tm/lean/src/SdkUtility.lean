/- ProjectName SDK request-shaping utilities (the primary utility layer).

   These are the language-neutral pipeline utilities the shared test corpus
   (.sdk/test/test.json, section `primary`) exercises in every target. The
   context is a struct `Value` map: heap-backed and reference-stable, so the
   utilities mutate it in place exactly as the IORef/pointer-based donors do,
   and nested `ctx.spec` / `ctx.result` handles stay live across calls. -/

import VoxgigStruct
import SdkJson
import SdkSchema
import SdkOption

open VoxgigStruct

namespace SdkUtility

-- ---------------------------------------------------------------------------
-- Value helpers
-- ---------------------------------------------------------------------------

def gp (v : Value) (k : String) : SIO Value := getprop v (.str k) .noval

def sp (v : Value) (k : String) (x : Value) : SIO Unit := do
  let _ ← setprop v (.str k) x

def dp (v : Value) (k : String) : SIO Unit := do
  let _ ← delprop v (.str k)

def vs : Value → String
  | .str s => s
  | _ => ""

def isNov : Value → Bool
  | .noval => true
  | _ => false

def isMapV : Value → Bool
  | .map _ => true
  | _ => false

def truthy : Value → Bool
  | .bool b => b
  | _ => false

def gpS (v : Value) (k : String) : SIO String := do pure (vs (← gp v k))

/-- Field as a map, creating AND attaching an empty map when absent. -/
def gpMap (v : Value) (k : String) : SIO Value := do
  match (← gp v k) with
  | .map i => pure (.map i)
  | _ => do
    let m ← emptyMap
    sp v k m
    pure m

/-- Removes the headers of these lower-case names, however each is spelled. -/
def dropHeaders (headers : Value) (names : Array String) : SIO Unit := do
  if isMapV headers then
    for k in (← keysof headers) do
      if names.contains k.toLower then dp headers k

/-- A map view of a value (empty map when it is not a map); does not attach. -/
def asMap (v : Value) : SIO Value := do
  match v with
  | .map i => pure (.map i)
  | _ => emptyMap

/-- A node tree held as Lean data, off the heap. Each operation runs in a
    `scope`, which releases the nodes it made, so a feature that keeps a
    value from one operation to the next keeps it frozen. A function is
    frozen as absent, and a cycle is cut where it closes. -/
inductive Frozen where
  | leaf (v : Value)
  | list (xs : Array Frozen)
  | map (es : Array (String × Frozen))
  deriving Inhabited

partial def freezeIn (seen : Array Value) (v : Value) : SIO Frozen := do
  match v with
  | .list id =>
    if seen.contains v then return .leaf .noval
    pure (.list (← (← listItems id).mapM (freezeIn (seen.push v))))
  | .map id =>
    if seen.contains v then return .leaf .noval
    pure (.map (← (← mapEntries id).mapM fun (k, x) => do pure (k, ← freezeIn (seen.push v) x)))
  | .func _ => pure (.leaf .noval)
  | _ => pure (.leaf v)

def freeze (v : Value) : SIO Frozen := freezeIn #[] v

/-- A fresh node tree, made in the current scope. -/
partial def thaw : Frozen → SIO Value
  | .leaf v => pure v
  | .list xs => do newList (← xs.mapM thaw)
  | .map es => do newMap (← es.mapM fun (k, x) => do pure (k, ← thaw x))

/-- An SDK error value: a struct map tagged `__sdkerr__`. -/
def mkErr (code msg : String) : SIO Value :=
  newMap #[("__sdkerr__", .bool true), ("code", .str code), ("message", .str msg)]

/-- Whether an error says that the record doesn't exist. A GraphQL server says
so in its errors, under any status. -/
def errNotFound (err : Value) : SIO Bool := do
  let missing := match (← gp err "status") with
    | .num status => status == 404.0
    | _ => false
  pure (missing || (← gpS err "code") == "request_notfound")

def isErrV (v : Value) : SIO Bool := do
  match v with
  | .map _ => pure (truthy (← gp v "__sdkerr__"))
  | _ => pure false

/-- What `VOXGIG_GETONLY_GUARD` reads, for a test: lean cannot set its own
    environment, so `some` stands in for it. -/
initialize getOnlyOverride : IO.Ref (Option String) ← IO.mkRef none

/-- A GET-only live run refuses any other method before it is sent: the
    refusal's code and message, in plain IO, since a callback the secrets
    resolver keeps must not hold the struct context. The message names the
    path alone: the query can carry a credential. -/
def getOnlyRefused (url method : String) : IO (Option (String × String)) := do
  let override ← getOnlyOverride.get
  let env ← IO.getEnv "VOXGIG_GETONLY_GUARD"
  let guard := match override with
    | some v => some v
    | none => env
  let m := if method == "" then "GET" else method.toUpper
  if guard != some "TRUE" || m == "GET" then return none
  let rest := match url.splitOn "://" with
    | _ :: after :: more => String.ofList (("://".intercalate (after :: more)).toList.dropWhile
        (fun c => c != '/' && c != '?' && c != '#'))
    | _ => url
  let path := String.ofList (rest.toList.takeWhile (fun c => c != '?' && c != '#'))
  return some ("fetch_getonly_block",
    "[GET-ONLY GUARD] blocked " ++ m ++ " " ++ (if path == "" then "/" else path))

def getOnlyRefusal (url method : String) : SIO (Option Value) := do
  match ← getOnlyRefused url method with
  | some (code, msg) => return some (← mkErr code msg)
  | none => return none

-- ---------------------------------------------------------------------------
-- media
-- ---------------------------------------------------------------------------

/-- A header's value, whatever the case of its name. -/
def headerText (headers : Value) (name : String) : SIO String := do
  match headers with
  | .map _ =>
    for k in (← keysof headers) do
      if k.toLower == name then return (← jsString (← gp headers k))
    pure ""
  | _ => pure ""

def isTextMedia (t : String) : Bool :=
  let media := ((t.splitOn ";").headD "").trimAscii.toString.toLower
  media == "" || media.startsWith "text/" ||
    #["json", "xml", "html", "javascript", "ecmascript", "yaml", "urlencoded", "graphql"].any
      (fun w => (media.splitOn w).length > 1)

/-- A response whose body is bytes: by the model, or by the type it declares. -/
def isBinaryResponse (point : Value) (ctype : String) : SIO Bool := do
  pure (truthy (← gp (← gp point "response") "binary") || !isTextMedia ctype)

-- ---------------------------------------------------------------------------
-- clean: what leaves the pipeline is masked
--
-- Everything that leaves the pipeline passes through `clean`; inside it data
-- stays raw, so a hook can still read the header it must add to. See the
-- generator's docs/explanation/secret-redaction.md.
-- ---------------------------------------------------------------------------

def CLEAN_MAXDEPTH : Nat := 32

/-- The clean settings, by the key after `clean.` in each one's id. -/
def CLEAN : Array String := #["active", "keys", "values", "mask", "hint", "min"]

/-- The spec makeOptions validates a client's options against. -/
def optSpec : SIO Value := SdkJson.jsonRead SdkSchema.optSpecJson

initialize cleanDefaultsHeld : IO.Ref (Option Frozen) ← IO.mkRef none

/-- Each clean setting's default: the table's where the spec holds a type,
    else the spec's. Held off the heap, so no scope can release it. -/
def cleanDefaults : SIO Value := do
  if let some held := (← cleanDefaultsHeld.get) then return ← thaw held
  let spec ← optSpec
  let out ← emptyMap
  for key in CLEAN do
    let e := SdkOption.entry ("clean." ++ key)
    sp out key (← if e.dflt.isSome then SdkOption.dfltOf e
      else clone (← SdkOption.walkKeys spec e.keys))
  cleanDefaultsHeld.set (some (← freeze out))
  pure out

def normkey (k : String) : String :=
  String.ofList (k.toLower.toList.filter (fun c => c != '-' && c != '_'))

def trimS (s : String) : String := s.trimAscii.toString

/-- The strings a list option holds. -/
def splitvalues (v : Value) : SIO (Array String) := do
  match v with
  | .list id => pure ((← listItems id).filterMap (fun x => match x with | .str s => some s | _ => none))
  | _ => pure #[]

/-- The names a list of keys gives, each as a key is compared. -/
def splitkeys (v : Value) : SIO (Array String) := do
  pure (((← splitvalues v).map normkey).filter (· != ""))

def countOpt (v : Value) (dflt : Nat) : Nat :=
  match v with
  | .num n => if n >= 0.0 && n == Float.floor n then (fToInt n).toNat else dflt
  | _ => dflt

/-- The derived clean block is a map, so features can register into its
    `values` list after makeOptions; `keys` holds the normalised names. -/
def makeCleanConfig (cleanopts : Value) : SIO Value := do
  let opts ← asMap cleanopts
  let active := match (← gp opts "active") with | .bool false => false | _ => true
  let keys ← newList ((← splitkeys (← gp opts "keys")).map Value.str)
  let values ← emptyList
  let mask := match (← gp opts "mask") with | .str m => m | _ => "[redacted]"
  let hint := countOpt (← gp opts "hint") 0
  let mn := max 1 (countOpt (← gp opts "min") 4)
  newMap #[("active", .bool active), ("keys", keys), ("values", values),
           ("mask", .str mask), ("hint", .num hint.toFloat), ("min", .num mn.toFloat)]

/-- The registry a client holds beside its options, never in them; a value
    without one (a bare context) still masks by the schema defaults. -/
def cleanConfigOfClient (client : Value) : SIO Value := do
  let held ← gp client "cleancfg"
  match held with
  | .map _ => pure held
  | _ => do makeCleanConfig (← cleanDefaults)

/-- A context's own registry, else its client's. -/
def cleanConfig (ctx : Value) : SIO Value := do
  let held ← gp ctx "cleancfg"
  match held with
  | .map _ => pure held
  | _ => cleanConfigOfClient (← gp ctx "client")

def cfgStrings (cfg : Value) (k : String) : SIO (Array String) := do
  pure ((← listItemsOf (← gp cfg k)).filterMap (fun x => match x with | .str s => some s | _ => none))

def cfgNat (cfg : Value) (k : String) (d : Nat) : SIO Nat := do
  match (← gp cfg k) with
  | .num n => pure (fToInt n).toNat
  | _ => pure d

def base64Encode (s : String) : String := Id.run do
  let tbl := "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray
  let bytes := s.toUTF8
  let enc (n : Nat) : Char := tbl[n % 64]!
  let mut out := ""
  for t in [0 : bytes.size / 3] do
    let i := t * 3
    let n := (bytes[i]!.toNat <<< 16) ||| (bytes[i + 1]!.toNat <<< 8) ||| bytes[i + 2]!.toNat
    out := (((out.push (enc (n >>> 18))).push (enc (n >>> 12))).push (enc (n >>> 6))).push (enc n)
  let i := (bytes.size / 3) * 3
  let rem := bytes.size - i
  if rem == 2 then
    let n := (bytes[i]!.toNat <<< 16) ||| (bytes[i + 1]!.toNat <<< 8)
    out := (((out.push (enc (n >>> 18))).push (enc (n >>> 12))).push (enc (n >>> 6))).push '='
  else if rem == 1 then
    let n := bytes[i]!.toNat <<< 16
    out := (((out.push (enc (n >>> 18))).push (enc (n >>> 12))).push '=').push '='
  return out

def hexDigitVal (c : Char) : Option Nat :=
  if c.isDigit then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10)
  else if 'A' ≤ c && c ≤ 'F' then some (c.toNat - 'A'.toNat + 10)
  else none

partial def percentDecodeBytes : List Char → ByteArray → Option ByteArray
  | '%' :: a :: b :: rest, acc =>
    match hexDigitVal a, hexDigitVal b with
    | some x, some y => percentDecodeBytes rest (acc.push (x * 16 + y).toUInt8)
    | _, _ => none
  | '%' :: _, _ => none
  | c :: rest, acc => percentDecodeBytes rest (acc ++ c.toString.toUTF8)
  | [], acc => some acc

/-- The decoded form, as decodeURIComponent reads it: the escapes are UTF-8
    octets, and a malformed escape or sequence has no decoded form. -/
def percentDecode (s : String) : Option String :=
  (percentDecodeBytes s.toList ByteArray.empty).bind String.fromUTF8?

/-- The encoded forms a value travels in. -/
def cleanForms (value : String) : SIO (Array String) := do
  let pe ← match (← escurl (.str value)) with | .str s => pure s | _ => pure value
  let js := jsonEscapeStr value
  let jsIn := if js.length >= 2 then ((js.drop 1).dropEnd 1).toString else js
  let mut out : Array String := #[]
  for f in #[value, base64Encode value, pe, jsIn] do
    if f != "" && !out.contains f then out := out.push f
  pure out

def cleanAddCfg (cfg : Value) (value : Value) : SIO Unit := do
  let mn ← cfgNat cfg "min" 4
  match value with
  | .str s =>
    if s.length < mn then return ()
    match (← gp cfg "values") with
    | .list id =>
      let cur := (← listItems id).filterMap (fun x => match x with | .str t => some t | _ => none)
      let mut merged := cur
      let mut changed := false
      for f in (← cleanForms s) do
        if f.length >= mn && !merged.contains f then
          merged := merged.push f
          changed := true
      if changed then
        setListItems id ((merged.qsort (fun a b => a.length > b.length)).map Value.str)
    | _ => pure ()
  | _ => pure ()

def cleanAddClient (client : Value) (value : Value) : SIO Unit := do
  cleanAddCfg (← cleanConfigOfClient client) value

def cleanAdd (ctx : Value) (value : Value) : SIO Unit := do cleanAddCfg (← cleanConfig ctx) value

structure CleanRule where
  active : Bool
  mask : String
  hint : Nat
  keys : Array String
  values : Array String

def cleanRule (cfg : Value) : SIO CleanRule := do
  let active := match (← gp cfg "active") with | .bool false => false | _ => true
  let mask := match (← gp cfg "mask") with | .str m => m | _ => "[redacted]"
  pure { active := active, mask := mask, hint := ← cfgNat cfg "hint" 0,
         keys := ← cfgStrings cfg "keys", values := ← cfgStrings cfg "values" }

def maskValue (r : CleanRule) (v : String) : String :=
  if r.hint > 0 && v.length > 2 * r.hint then r.mask ++ v.drop (v.length - r.hint) else r.mask

def cleanStr (r : CleanRule) (text : String) : String := Id.run do
  let mut out := text
  for v in r.values do
    out := out.replace v (maskValue r v)
  return out

def sensitiveKey (keys : Array String) (key : Option String) : Bool :=
  match key with
  | some k => let nk := normkey k; keys.any (fun s => (nk.splitOn s).length > 1)
  | none => false

def cleanKey (ctx : Value) (key : String) : SIO Bool := do
  pure (sensitiveKey (← cfgStrings (← cleanConfig ctx) "keys") (some key))

/-- A registered value used as a property name is masked like any other
    string; names that mask alike take a counter, so none is lost. -/
def cleanName (r : CleanRule) (out : Array (String × Value)) (key : String) : String := Id.run do
  let name := cleanStr r key
  let taken := fun (n : String) => out.any (fun e => e.1 == n)
  if name == key || !taken name then return name
  -- One of out.size + 1 counters is always free.
  for i in [1 : out.size + 2] do
    let n := name ++ "#" ++ toString i
    if !taken n then return n
  return name

/-- A live body of this call that is bytes, and its type. A response read as
    text does not say how many bytes it was, so it is not sized. -/
structure BinaryBody where
  live : Array String
  type : Option String
  sized : Bool

/-- The request body of a point the model marks binary, and a response body
    that is bytes. A string shorter than the registry accepts is not told
    from ordinary text. -/
def binaryBodies (ctx cfg : Value) : SIO (Array BinaryBody) := do
  let mn ← cfgNat cfg "min" 4
  let live := fun (vals : Array Value) => vals.filterMap (fun v => match v with
    | .str s => if s.length >= mn then some s else none
    | _ => none)
  let known := fun (t : String) => if t == "" then none else some t
  let point ← gp ctx "point"
  let body ← gp point "body"
  let kind ← gpS body "kind"
  let specV ← gp ctx "spec"
  let specBody ← match specV with | .map _ => gp specV "body" | _ => pure .noval
  let mut bodies : Array BinaryBody := #[]
  if kind == "raw" && truthy (← gp body "binary") then
    let raw ← gp (← gp ctx "reqdata") "$body"
    bodies := bodies.push { live := live #[specBody, raw], type := known (← gpS body "media"),
                            sized := true }
  -- The body is a string here, so an encoded multipart body, and a form body
  -- that carries a file, are told by the point's kind.
  let files ← (← listItemsOf (← gp body "fields")).anyM (fun f => do pure (truthy (← gp f "binary")))
  if kind == "multipart" || (kind == "form" && files) then
    let sent ← match specV with | .map _ => gp specV "headers" | _ => pure .noval
    bodies := bodies.push { live := live #[specBody], type := known (← headerText sent "content-type"),
                            sized := true }
  let responseV ← gp ctx "response"
  if isMapV responseV then
    let ctype ← headerText (← gp responseV "headers") "content-type"
    if (← isBinaryResponse point ctype) then
      bodies := bodies.push { live := live #[← gp responseV "body"], type := known ctype,
                              sized := false }
  pure (bodies.filter (fun b => !b.live.isEmpty))

/-- Bytes are described, never copied: the kind, and the size and
    media type where they are known. A string is the only carrier here, and
    it is bytes only as a live body. -/
def describeBinary (bins : Array BinaryBody) (s : String) : SIO (Option Value) := do
  match bins.find? (fun b => b.live.contains s) with
  | some b =>
    let size : Array (String × Value) := if b.sized then #[("size", .num s.utf8ByteSize.toFloat)] else #[]
    let type : Array (String × Value) := match b.type with | some t => #[("type", .str t)] | none => #[]
    pure (some (← newMap (#[("binary$", .str "bytes")] ++ size ++ type)))
  | none => pure none

/-- A masked plain-data copy: functions dropped, cycles cut, and nothing
    shared with the live value, whose spec must stay raw. -/
partial def snapshot (r : CleanRule) (bins : Array BinaryBody) (key : Option String) (depth : Nat)
    (seen : Array Nat) (v : Value) : SIO Value := do
  let sensitive := sensitiveKey r.keys key
  match v with
  | .noval | .null => pure v
  | .str s =>
    if sensitive then pure (.str (maskValue r s))
    else match (← describeBinary bins s) with
      | some d => pure d
      | none => pure (.str (cleanStr r s))
  | .func _ => pure .noval
  | .list id =>
    if depth >= CLEAN_MAXDEPTH || seen.contains id then pure (.str "[circular]")
    else if sensitive then pure (.str r.mask)
    else do
      let mut out : Array Value := #[]
      for x in (← listItems id) do
        out := out.push (← snapshot r bins none (depth + 1) (seen.push id) x)
      newList out
  | .map id =>
    if depth >= CLEAN_MAXDEPTH || seen.contains id then pure (.str "[circular]")
    else if sensitive then pure (.str r.mask)
    else do
      let mut out : Array (String × Value) := #[]
      for (k, x) in (← mapEntries id) do
        match x with
        | .func _ => pure ()
        | _ =>
          let y ← snapshot r bins (some k) (depth + 1) (seen.push id) x
          out := out.push (cleanName r out k, y)
      newMap out
  | _ => pure (if sensitive then .str r.mask else v)

/-- Every scalar under a sensitive name, at any depth and of any shape: a
    credential mistyped as a map or a number is still a credential. -/
partial def cleanAddSensitiveCfg (cfg : Value) (v : Value) (under : Bool := false)
    (depth : Nat := 0) (seen : Array Nat := #[]) : SIO Unit := do
  if depth >= CLEAN_MAXDEPTH then return ()
  match v with
  | .str _ => if under then cleanAddCfg cfg v
  | .num n => if under then cleanAddCfg cfg (.str (numToString n))
  | .list id =>
    if !seen.contains id then
      for x in (← listItems id) do
        cleanAddSensitiveCfg cfg x under (depth + 1) (seen.push id)
  | .map id =>
    if !seen.contains id then
      let keys ← cfgStrings cfg "keys"
      for (k, x) in (← mapEntries id) do
        cleanAddSensitiveCfg cfg x (under || sensitiveKey keys (some k)) (depth + 1) (seen.push id)
  | _ => pure ()

def cleanAddSensitive (ctx : Value) (v : Value) : SIO Unit := do
  cleanAddSensitiveCfg (← cleanConfig ctx) v

/-- A shallow copy of a map without the named keys; the values are shared. -/
def withoutKeys (v : Value) (ks : Array String) : SIO Value := do
  match v with
  | .map id => newMap ((← mapEntries id).filter (fun e => !ks.contains e.1))
  | _ => pure v

def cleanWithCfg (cfg : Value) (v : Value) : SIO Value := do
  let r ← cleanRule cfg
  if r.active then snapshot r #[] none 0 #[] v else pure v

/-- Mask what is about to leave: a string has every registered value form
    replaced; a structure comes back as a masked copy, its bodies of bytes
    described. `active: false` returns the value untouched. -/
def clean (ctx : Value) (v : Value) : SIO Value := do
  let cfg ← cleanConfig ctx
  let r ← cleanRule cfg
  if !r.active then return v
  match v with
  | .str _ => snapshot r #[] none 0 #[] v
  | _ => snapshot r (← binaryBodies ctx cfg) none 0 #[] v

/-- The serialised context leaves the pipeline (a hook's dump, a log line),
    so it is cleaned; the live fields stay raw for the pipeline's own use. -/
def contextJson (ctx : Value) : SIO Value := do
  let record ← newMap #[("op", ← gp ctx "op"), ("spec", ← gp ctx "spec"),
                        ("result", ← gp ctx "result"), ("response", ← gp ctx "response"),
                        ("point", ← gp ctx "point")]
  clean ctx record

-- ---------------------------------------------------------------------------
-- Operation naming
-- ---------------------------------------------------------------------------

/-- The op-name convention, used only when the API definition names no
    method for the point.

    NO CATCH-ALL GET. The ts reference returns `methodMap[key]`, which is
    undefined for an op the map does not name — the request is then rejected
    rather than silently issued. A `| _ => "GET"` here turned every
    unrecognised op into a GET, which is both a divergence from the corpus
    (`primary/prepareMethod` case 6, opname "bad", expects no method) and the
    more dangerous of the two behaviours: a mistyped or unsupported op quietly
    fetched. "" is Lean's spelling of the same "no value"; the seven other
    targets that carried this bug answer it identically. -/
def opMethodOf : String → String
  | "create" => "POST"
  | "update" => "PUT"
  | "load"   => "GET"
  | "list"   => "GET"
  | "remove" => "DELETE"
  | "patch"  => "PATCH"
  | _        => ""

def opInputOf : String → String
  | "create" => "data"
  | "update" => "data"
  | "patch"  => "data"
  | _        => "match"

/-- The operation name: `ctx.opname`, falling back to `ctx.op.name`. -/
def opnameOf (ctx : Value) : SIO String := do
  let n ← gpS ctx "opname"
  if n != "" then pure n
  else do gpS (← gp ctx "op") "name"

-- ---------------------------------------------------------------------------
-- makeOptions / makeContext / operator / makeError / done
-- ---------------------------------------------------------------------------

/-- The over values on base, which it changes: maps merge at every depth, and
    anything else, a list among them, replaces what is beneath it. -/
partial def overlay (base over : Value) : SIO Value := do
  match base, over with
  | .map _, .map _ =>
    for k in (← keysof over) do
      sp base k (← overlay (← getpropRaw base k) (← getpropRaw over k))
    pure base
  | _, .noval => pure base
  | _, _ => pure over

/-- Whether a feature starts: its switch may sit outside the feature map. -/
def starts (name : String) (dflt : Value) (layers : Array Value) : SIO Bool := do
  let keys := ((SdkOption.featurePath name "active").splitOn ".").toArray
  for layer in layers do
    let on ← SdkOption.walkKeys layer keys
    if !(isNullish on) then return on == .bool true
  pure ((← gp dflt "active") == .bool true)

/-- The model's options for a feature sit beneath the caller's, for a feature
    the caller names or its model switches on. -/
def featureDefaults (cfgfeature : Value) (layers : Array Value) (feature : Value) : SIO Value := do
  if !(isNullish feature) && !(isMapV feature) then return feature
  let out ← SdkOption.copyMap feature
  for name in (← keysof cfgfeature) do
    let dflt ← getpropRaw (← gp cfgfeature name) "options"
    let given ← getpropRaw out name
    let usable ← if isNullish given then starts name dflt layers else pure (isMapV given)
    if isMapV dflt && usable then
      sp out name (← overlay (← clone dflt) given)
  if isNullish feature && (← keysof out).isEmpty then return feature
  pure out

/-- A copy of a map without the value at a path; what is off the path is shared. -/
partial def withoutPath (v : Value) (keys : List String) : SIO Value := do
  match keys, v with
  | k :: rest, .map id =>
    let es ← mapEntries id
    if !(es.any (·.1 == k)) then return v
    if rest.isEmpty then return ← newMap (es.filter (·.1 != k))
    let mut out : Array (String × Value) := #[]
    for (n, x) in es do
      out := out.push (n, ← if n == k then withoutPath x rest else pure x)
    newMap out
  | _, _ => pure v

/-- The keys directly under the feature map name features, not fields:
    `secrets` is a feature, and its settings are not secrets for sitting under
    its name. A feature's entity block holds seeded records and rbac's rules
    name entities and ops, never a credential, and the clean settings are
    skipped wherever the model places them. -/
def addSensitiveOptions (cfg opts : Value) : SIO Unit := do
  let fkeys := (SdkOption.entry "feature").keys
  let mut rest ← withoutPath opts fkeys.toList
  rest ← withoutPath rest ["clean"]
  for key in CLEAN do
    rest ← withoutPath rest (SdkOption.entry ("clean." ++ key)).keys.toList
  cleanAddSensitiveCfg cfg rest
  let settings (name : String) (v : Value) : SIO Unit := do
    cleanAddSensitiveCfg cfg (← withoutKeys v (#["entity"] ++ (if name == "rbac" then #["rules"] else #[])))
  match (← SdkOption.walkKeys opts fkeys) with
  | .map id => for (k, v) in (← mapEntries id) do settings k v
  | .list id => for v in (← listItems id) do settings (← gpS v "name") v
  | feature => cleanAddSensitiveCfg cfg feature

/-- A credential is one by its record, wherever the model moves it. -/
def addSecrets (cfg opts : Value) : SIO Unit := do
  for e in SdkOption.entries do
    if e.active && e.secret then
      cleanAddSensitiveCfg cfg (← SdkOption.walkKeys opts e.keys) (under := true)

/-- The SDK's name, as its construction errors begin. -/
def sdkLabel (config : Value) : SIO String := do
  let sdk ← gpS (← gp config "main") "name"
  pure (if sdk == "" then "SDK" else sdk)

/-- A copy of the config's options with the primary's auth options replaced
    by the scheme's, each at its option's path. -/
def schemeAuth (cfgopts auth : Value) : SIO Value := do
  let out ← clone cfgopts
  for key in #["prefix", "name"] do
    let keys := (SdkOption.entry ("auth." ++ key)).keys
    match (← getpropRaw auth key) with
    | .noval => do
      let some last := keys.back? | pure ()
      match (← SdkOption.walkKeys out keys.pop) with
      | parent@(.map _) => dp parent last
      | _ => pure ()
    | v => SdkOption.place out keys v
  pure out

def listOf (v : Value) : SIO (Array Value) := do
  match v with
  | .list _ => listItemsOf v
  | _ => pure #[]

/-- A scheme has what it sends with: every slot's credential, or for a kind
    that refreshes its token, the token or what refreshes it. -/
def schemeMet (value : Value → SIO Bool) (scheme : Value) : SIO Bool := do
  let slot ← gp scheme "slot"
  let at' (k : String) : SIO Bool := do
    if isMapV slot then value (← gp slot k) else pure false
  match (← gpS scheme "kind") with
  | "client" => pure ((← at' "token") || ((← at' "id") && (← at' "secret")))
  | "refresh" => pure ((← at' "token") || (← at' "refresh"))
  | _ =>
    if isMapV slot then (← keysof slot).allM fun k => do value (← gp slot k)
    else pure true

/-- A set by its name, its schemes' names joined by + in any order, else the
    set a declared scheme, or a kind only one scheme has, is sent alone in. -/
def namedSet (refuse : String → String → SIO Unit) (sets : Array Value) (name sdkname : String) :
    SIO Value := do
  let key (n : String) : String := "+".intercalate ((n.splitOn "+").toArray.qsort (· < ·)).toList
  let names ← sets.mapM (gpS · "name")
  if let some (found, _) := (sets.zip names).find? (fun (_, n) => key name == key n) then
    return found
  let held ← sets.mapM fun set => do
    (← SdkOption.setSchemes set).mapM fun s => do pure ((← gpS s "name"), (← gpS s "kind"))
  let schemes := held.flatten
  let kinded := (schemes.filter (·.2 == name)).foldl
    (fun acc (n, _) => if acc.contains n then acc else acc.push n) #[]
  let scheme := if schemes.any (·.1 == name) then some name
    else if kinded.size == 1 then kinded[0]? else none
  let holding (ns : Array String) : Array String :=
    ((names.zip held).filter fun (_, hs) => hs.any fun h => ns.contains h.1).map (·.1)
  match scheme with
  | some sc =>
    if let some (alone, _) := (sets.zip held).find? (fun (_, hs) => hs.map (·.1) == #[sc]) then
      return alone
    let sending := holding #[sc]
    refuse "scheme_unknown" (sdkname ++ ": no set sends the auth scheme '" ++ sc ++
      "' alone: name " ++ (if sending.size == 1 then "the set " else "one of the sets ") ++
      ", ".intercalate (sending.toList.map fun n => "'" ++ n ++ "'"))
    pure .noval
  | none =>
    if 1 < kinded.size then
      refuse "scheme_ambiguous" (sdkname ++ ": the API declares " ++ toString kinded.size ++
        " '" ++ name ++ "' schemes: name one of " ++ ", ".intercalate (holding kinded).toList)
    let declared := names.filter (· != "")
    refuse "scheme_unknown" (sdkname ++ ": no auth scheme is named '" ++ name ++
      "': the API declares " ++ (if declared.isEmpty then "none" else ", ".intercalate declared.toList))
    pure .noval

/-- The set the caller names, else the server in use's, else the first whose
    every credential has a value, else the first; with how it was chosen. -/
def chooseSet (refuse : String → String → SIO Unit) (config given opts cfgopts : Value)
    (sdkname : String) : SIO (Option (Value × String)) := do
  let sets ← listOf (← gp config "sets")
  let some first := sets[0]? | return none
  if (← SdkOption.readIn given "auth.active") == .bool false then return none
  let servers ← listOf (← gp config "servers")
  let named ← SdkOption.readIn given "server.name"
  let givenbase ← SdkOption.readIn given "base"
  let server ← match named with
    | .str n => servers.findM? fun s => do pure ((← gpS s "name") == n)
    | _ => pure (if vs givenbase == "" then servers[0]? else none)
  let asked := vs (← SdkOption.readIn given "auth.scheme")
  let fromServer ← match server with
    | some s => do
      match (← gp s "set") with
      | .str n => pure n
      | v => if isNullish v then gpS s "scheme" else pure ""
    | none => pure ""
  let name := if asked != "" then asked else fromServer
  if name != "" then return some ((← namedSet refuse sets name sdkname), "name")
  let value (idv : Value) : SIO Bool := do
    let .str oid := idv | return false
    let keys := (SdkOption.entry oid).keys
    let mine ← SdkOption.walkKeys opts keys
    let v ← if isNullish mine then SdkOption.walkKeys cfgopts keys else pure mine
    pure (match v with
      | .str s => s != ""
      | _ => false)
  let met ← sets.findM? fun set => do (← SdkOption.setSchemes set).allM (schemeMet value)
  pure (some (match met with
    | some s => (s, "met")
    | none => (first, "first")))

/-- The chosen set's exchange in the feature's options, where the model's hold
    the primary's. A key bound to an option of its own goes to that option. -/
def setExchange (config cfgopts set : Value) : SIO (Value × Value) := do
  let mut exchange : Value := .noval
  let mut bound : Value := .noval
  for scheme in (← SdkOption.setSchemes set) do
    let x ← gp scheme "exchange"
    if !isMapV exchange && isMapV x then
      exchange := x
      bound ← gp (← gp scheme "slot") "scope"
  let feature ← gp config "feature"
  let secrets ← if isMapV feature then gp feature "secrets" else pure .noval
  let fopts ← if isMapV secrets then gp secrets "options" else pure .noval
  if !isMapV exchange || !isMapV fopts then return (config, cfgopts)
  let block := SdkOption.featurePath "secrets" "exchange"
  let own ← emptyMap
  let placed ← clone cfgopts
  for k in (← keysof exchange) do
    let v ← clone (← gp exchange k)
    let at' := match k, bound with
      | "scope", .str id => SdkOption.path id
      | _, _ => SdkOption.featurePath "secrets" ("exchange." ++ k)
    if block ++ "." ++ k == at' then sp own k v
    else SdkOption.place placed (at'.splitOn ".").toArray v
  let beneath ← clone (← gp fopts "exchange")
  let beneathMap ← if isMapV beneath then pure beneath else emptyMap
  let options ← SdkOption.copyMap fopts
  sp options "exchange" (← overlay beneathMap own)
  let secrets' ← SdkOption.copyMap secrets
  sp secrets' "options" options
  let feature' ← SdkOption.copyMap feature
  sp feature' "secrets" secrets'
  let config' ← SdkOption.copyMap config
  sp config' "feature" feature'
  pure (config', placed)

/-- Each `{name}` in the text whose name holds no brace or slash. -/
partial def placeholders : List Char → List String
  | '{' :: rest =>
    let name := rest.takeWhile (fun c => c != '{' && c != '}' && c != '/')
    match rest.drop name.length with
    | '}' :: more =>
      if name.isEmpty then placeholders rest
      else ("{" ++ String.ofList name ++ "}") :: placeholders more
    | _ => placeholders rest
  | _ :: rest => placeholders rest
  | [] => []

/-- A URL's or a path's route, its query with the `?`, and its fragment with
    the `#`. -/
def partUrl (url : String) : String × String × String :=
  let chars := url.toList
  let before := chars.takeWhile (· != '#')
  let route := before.takeWhile (· != '?')
  (String.ofList route, String.ofList (before.drop route.length), String.ofList (chars.drop before.length))

/-- `[$NOF, {min: 1}, ..., $NIL]`: an absent value passes it and stays absent. -/
def optionalEntry (spec : Value) : SIO Bool := do
  let .list _ := spec | return false
  let xs ← listItemsOf spec
  let some count := xs[1]? | return false
  pure (xs[0]? == some (.str "`$NOF`") && xs.back? == some (.str "`$NIL`") && isMapV count &&
    (← keysof count) == #["min"] && (← gp count "min") == .num 1.0)

/-- The optional entries of a spec the options leave out. A map spec left
    with no named key validates as open, unless its `$CHILD` names every
    given key anyway. -/
def unusedOptional (spec given : Value) : SIO (Array String) := do
  if !isMapV spec then return #[]
  let names ← if isMapV given then keysof given else if isNullish given then pure #[] else return #[]
  let keys ← keysof spec
  let drop ← keys.filterM fun k => do
    pure (!(k.contains '$') && !names.contains k && (← optionalEntry (← getpropRaw spec k)))
  let named := keys.any fun k => !(k.contains '$') && !drop.contains k
  pure (if named || keys.contains "`$CHILD`" then drop else #[])

/-- The spec less the optional entries the options leave out: validating
    their alternatives is the bulk of a client's construction. -/
def givenOptspec (opts : Value) : SIO Value := do
  let spec ← optSpec
  let fspec ← getpropRaw spec "feature"
  for k in (← unusedOptional spec opts) do dp spec k
  for k in (← unusedOptional fspec (← getpropRaw opts "feature")) do dp fspec k
  pure spec

/-- A client's options, resolved, with the clean registry a client holds
    beside them, and the table every later read takes them from. -/
structure Resolved where
  opts : Value
  cleancfg : Value
  table : Value
  testmode : Bool

/-- The model's options beneath the caller's, each at its option's path, the
    caller's refused where an option moved, changed type or retired, then
    validated, and refused where what is set cannot work. A test client is
    in test mode whatever its options say. Neither the caller's options nor
    the model's are changed. -/
def resolveOptions (config options : Value) (mode : String := "live") : SIO Resolved := do
  let given ← asMap options
  let mut opts ← clone given
  let cfgopts0 ← clone (← asMap (← gp config "options"))
  let sdkname ← sdkLabel config
  -- Registered BEFORE validation, so refusing a mistyped credential is clean too.
  let dflts ← cleanDefaults
  let cleanopts ← clone dflts
  for layer in #[cfgopts0, opts] do
    for key in CLEAN do
      let v ← SdkOption.readIn layer ("clean." ++ key)
      if !(isNoval v) && SdkOption.kindOf v == SdkOption.kindOf (← gp dflts key) then
        sp cleanopts key (← clone v)
  let cleancfg ← makeCleanConfig cleanopts
  addSensitiveOptions cleancfg opts
  for v in (← splitvalues (← SdkOption.readIn cfgopts0 "clean.values")) ++
      (← splitvalues (← SdkOption.readIn opts "clean.values")) do
    cleanAddCfg cleancfg (.str v)
  -- An IO.Error holds a message alone, so the refusal's code names it here only.
  let refuse (_code msg : String) : SIO Unit := do
    throw (IO.userError (vs (← cleanWithCfg cleancfg (.str msg))))
  let fkeys := (SdkOption.entry "feature").keys
  -- A feature list names the map it is read as, and the order it gives.
  let mut featureorder : Array String := #[]
  if let .list lid := (← SdkOption.walkKeys opts fkeys) then
    let fmap ← emptyMap
    for item in (← listItems lid) do
      if let .str name := (← getpropRaw item "name") then
        sp fmap name (← withoutKeys item #["name"])
        featureorder := featureorder.push name
    SdkOption.place opts fkeys fmap
  addSecrets cleancfg opts
  -- Refused before validation: an option in a former form, at a former path,
  -- retired, or a credential no scheme reads, saying why.
  if let some r := (← SdkOption.refusedOption opts) then
    refuse r.code (sdkname ++ ": the " ++ r.at' ++ " option " ++ r.text)
  let cfgfeature ← gp config "feature"
  -- Either switch puts the client in test mode; the mock transport is on
  -- unless the caller switched the feature off itself.
  let testAt := (SdkOption.featurePath "test" "active").splitOn "." |>.toArray
  if (← SdkOption.readIn opts "test.active") == .bool true && !(isNoval (← gp cfgfeature "test")) &&
      !(← SdkOption.isSet opts testAt) then
    SdkOption.place opts testAt (.bool true)
  -- The chosen set's auth options and exchange sit beneath the caller's, as
  -- the primary's do. A set of several schemes places each where the API
  -- declares it.
  let chosen ← chooseSet refuse config given opts cfgopts0 sdkname
  let set := match chosen with
    | some (s, _) => s
    | none => .noval
  let mut config1 := config
  -- A header of the caller's replaces the default of its name in any case.
  dropHeaders (← SdkOption.readIn cfgopts0 "headers")
    ((← mapEntriesOf (← SdkOption.readIn given "headers")).map fun (k, _) => k.toLower)
  let mut cfgopts := cfgopts0
  if isMapV set then
    let schemes ← SdkOption.setSchemes set
    let setname ← gpS set "name"
    let lone := if schemes.size == 1 then schemes[0]? else none
    if lone.isNone then
      for key in #["prefix", "name"] do
        match (← SdkOption.readIn given ("auth." ++ key)) with
        | .noval | .null => pure ()
        | .str "" => pure ()
        | _ =>
          refuse "set_placement" (sdkname ++ ": the auth set '" ++ setname ++
            "' places each of its schemes where the API declares it, so it takes no " ++
            SdkOption.path ("auth." ++ key) ++ " option")
      if let .str named := (← SdkOption.walkKeys opts
          ((SdkOption.featurePath "secrets" "name").splitOn ".").toArray) then
        if named != "" && isMapV (← gp cfgfeature "secrets") then
          refuse "secrets_name" (sdkname ++ ": the auth set '" ++ setname ++
            "' asks the secrets feature for each of its credentials by its option's id, so it takes no " ++
            SdkOption.featurePath "secrets" "name" ++ " option")
    match lone with
    | none => cfgopts ← schemeAuth cfgopts0 (← emptyMap)
    | some one =>
      let auth ← gp one "auth"
      if isMapV auth then cfgopts ← schemeAuth cfgopts0 auth
    let (c, o) ← setExchange config cfgopts set
    config1 := c
    cfgopts := o
  let fdefaults ← featureDefaults (← gp config1 "feature") #[opts, cfgopts]
    (← SdkOption.walkKeys opts fkeys)
  if isMapV fdefaults then SdkOption.place opts fkeys fdefaults
  opts ← overlay cfgopts opts
  for e in SdkOption.entries do
    if e.active && e.dflt.isSome && !(← SdkOption.isSet opts e.keys) then
      SdkOption.place opts e.keys (← SdkOption.dfltOf e)
  addSecrets cleancfg opts
  opts ← (try validate opts (← givenOptspec opts)
    catch e => do
      refuse "options_invalid" (toString e)
      pure opts)
  let authoff := (← SdkOption.readIn opts "auth.active") == .bool false
  let testmode := mode == "test" || (← SdkOption.readIn opts "test.active") == .bool true ||
    (← SdkOption.readIn opts "feature.test.active") == .bool true
  if !testmode then
    for e in SdkOption.entries do
      if e.required then
        -- A feature's option is asked for only where that feature is on.
        let on ← match e.feature with
          | some name => do
            pure ((← SdkOption.readIn opts ("feature." ++ name ++ ".active")) == .bool true)
          | none => pure true
        let v ← SdkOption.walkKeys opts e.keys
        if on && (isNullish v || v == .str "") then
          refuse "option_required" (sdkname ++ ": the " ++ e.path ++ " option is required")
  -- A server named by the caller gives the base URL, unless the caller gave
  -- one, and its variables' defaults, beneath the caller's.
  let named ← SdkOption.readIn given "server.name"
  let mut variables ← SdkOption.readIn opts "server.variable"
  if let .str name := named then
    let servers ← listOf (← gp config "servers")
    match (← servers.findM? fun s => do pure ((← gpS s "name") == name)) with
    | none =>
      let declared ← servers.mapM (gpS · "name")
      refuse "server_unknown" (sdkname ++ ": no server is named '" ++ name ++
        "': the API declares " ++ (if servers.isEmpty then "none" else ", ".intercalate declared.toList))
    | some found =>
      if vs (← SdkOption.readIn given "base") == "" then
        SdkOption.place opts (SdkOption.entry "base").keys (← gp found "url")
      variables ← overlay (← clone (← asMap (← gp found "variables")))
        (← SdkOption.readIn given "server.variable")
      SdkOption.place opts (SdkOption.entry "server.variable").keys variables
  let base := vs (← SdkOption.readIn opts "base")
  if base.contains '{' then
    let mut url := base
    for ph in placeholders base.toList do
      let name := String.ofList (ph.toList.drop 1).dropLast
      if name.all (fun c => c.isAlphanum || c == '_') then
        let val ← if isMapV variables then gpS variables name else pure ""
        if val != "" then url := url.replace ph val
        else if testmode then url := url.replace ph ("test-" ++ name)
        else
          refuse "server_var_required" (sdkname ++ ": the server variable '" ++ name ++
            "' is required: the API base URL is '" ++ base ++ "' — pass " ++
            SdkOption.passed (SdkOption.path "server.variable") ("{ " ++ name ++ ": '...' }") ++
            " in the SDK options")
    SdkOption.place opts (SdkOption.entry "base").keys (.str url)
  -- An active feature is one this SDK generates or an extend instance carries.
  let generated := (← keysof cfgfeature).qsort (· < ·)
  let extended ← (← listOf (← SdkOption.readIn opts "extend")).mapM (gpS · "name")
  let fmap ← SdkOption.walkKeys opts fkeys
  let listed ← keysof fmap
  for n in listed.qsort (· < ·) do
    if (← SdkOption.walkKeys fmap #[n, "active"]) == .bool true && !generated.contains n &&
        !extended.contains n then
      refuse "feature_unknown" (sdkname ++ ": no feature is named '" ++ n ++
        "': the SDK generates " ++ (if generated.isEmpty then "none" else ", ".intercalate generated.toList))
  -- Where the project requires its credential, a client is refused without
  -- the chosen set's, unless auth is off, the client is in test mode, or the
  -- secrets or station feature supplies it later. With none chosen, every set
  -- is named.
  let required ← (← listOf (← gp config "sets")).filterM fun st => do
    pure !(← listOf (← gp st "credential")).isEmpty
  let credential ← if isMapV set then
      pure ((← splitvalues (← gp set "credential")).map SdkOption.path)
    else splitvalues (← gp config "credential")
  let mut missing : Array String := #[]
  for at' in credential do
    match (← SdkOption.walkKeys opts (at'.splitOn ".").toArray) with
    | .str v => if v == "" then missing := missing.push at'
    | _ => missing := missing.push at'
  let secrets ← SdkOption.secretsActive (← newMap #[("options", opts)])
  if !missing.isEmpty && !authoff && !testmode && !secrets then
    let eachSet ← required.mapM fun st => do
      pure (" and ".intercalate ((← splitvalues (← gp st "credential")).toList.map fun i =>
        "`" ++ SdkOption.path i ++ "`"))
    let firstOfMany : Bool := match chosen with
      | some (_, "first") => 1 < required.size
      | _ => false
    refuse "auth_required" (sdkname ++ ": the API requires a credential: " ++
      (if firstOfMany then "set " ++ ", or ".intercalate eachSet.toList
       else "set the " ++ " and ".intercalate missing.toList ++ " option" ++
         (if 1 < missing.size then "s" else "")) ++
      ", or, for a client that calls only endpoints needing no credential, set " ++
      SdkOption.path "auth.active" ++ " to false")
  if isMapV set && !authoff then
    SdkOption.place opts (SdkOption.entry "auth.scheme").keys (.str (← gpS set "name"))
    let signer ← (← SdkOption.setSchemes set).findM? fun sc => do pure ((← gpS sc "kind") == "hmac")
    if let some sc := signer then
      if !(← listOf (← gp set "credential")).isEmpty && !testmode &&
          (← SdkOption.readIn opts "feature.hmac.active") != .bool true then
        refuse "hmac_inactive" (sdkname ++ ": the auth scheme '" ++ (← gpS sc "name") ++
          "' signs every request, and the hmac feature that signs " ++
          (if generated.contains "hmac" then
            "is not active: set " ++ SdkOption.featurePath "hmac" "active" ++ ", or"
           else "is not in this SDK:") ++
          " choose another scheme with " ++ SdkOption.path "auth.scheme")
  -- Names an explicit list order leaves out follow it test-first, then
  -- sorted, so the outcome is deterministic and `test` is the base transport
  -- of a map. A feature this SDK generates is placed too where its switch
  -- sits outside the map.
  let mut names := listed
  for n in generated do
    if !listed.contains n && (← SdkOption.readIn opts ("feature." ++ n ++ ".active")) == .bool true then
      names := names.push n
  names := (names.filter (!featureorder.contains ·)).qsort (· < ·)
  if names.contains "test" then names := #["test"] ++ names.filter (· != "test")
  if names.contains "station" then
    let rest := names.filter (· != "station")
    let at' := ((rest.findIdx? (· == "test")).map (· + 1)).getD 0
    names := ((rest.extract 0 at').push "station") ++ rest.extract at' rest.size
  -- Again over the merged result: the config's own defaults can carry one.
  addSensitiveOptions cleancfg opts
  -- Last, once the options are final: each is read here, once, by its path.
  let held ← if isMapV set && !authoff then clone set else pure .noval
  let table ← SdkOption.makeOptionTable opts (featureorder ++ names) testmode held
    (← SdkOption.allowSet (← SdkOption.readIn opts "allow.method"))
    (← SdkOption.allowSet (← SdkOption.readIn opts "allow.op"))
  pure { opts, cleancfg, table, testmode }

def makeOptionsCfg (config options : Value) : SIO (Value × Value) := do
  let r ← resolveOptions config options
  pure (r.opts, r.cleancfg)

def makeOptions (config options : Value) : SIO Value := do
  pure (← resolveOptions config options).opts

def makeContext (ctxmap : Value) : SIO Value := do
  let ctx ← if isMapV ctxmap then pure ctxmap else emptyMap
  let opname ← opnameOf ctx
  let op ← gpMap ctx "op"
  if (← gpS op "name") == "" then sp op "name" (.str opname)
  if (← gpS op "input") == "" then sp op "input" (.str (opInputOf opname))
  pure ctx

/-- The Operation record (entity/name/input/points) as a plain map. -/
def operator (inv : Value) : SIO Value := do
  let ent ← gp inv "entity"
  let nm ← gp inv "name"
  let inp ← gp inv "input"
  let pts ← match (← gp inv "points") with
    | .list i => pure (Value.list i)
    | _ => emptyList
  newMap #[("entity", ent), ("name", nm), ("input", inp), ("points", pts)]

def sdkNameOf (ctx : Value) : SIO String := do
  let cfg ← gp ctx "config"
  gpS (← gp cfg "main") "name"

/-- "<Name>SDK: <opname>: <message>", with the neutral fallbacks. -/
def makeError (ctx : Value) (errv : Value) : SIO Value := do
  let nm ← sdkNameOf ctx
  let opn ← opnameOf ctx
  let opname := if opn == "" then "unknown operation" else opn
  let m1 ← match errv with
    | .map _ => gpS errv "message"
    | _ => pure ""
  let rerr ← gp (← gp ctx "result") "err"
  let m2 ← match rerr with
    | .map _ => gpS rerr "message"
    | _ => pure ""
  let msg := if m1 != "" then m1 else if m2 != "" then m2 else "unknown error"
  -- About to be thrown: the message is cleaned as it is built.
  let full ← clean ctx (.str (nm ++ "SDK: " ++ opname ++ ": " ++ msg))
  mkErr "sdk_error" (vs full)

/-- The explain record the caller asked for, finished off: sensitive keys
    removed, and the result's error dropped from it. The error is reported on
    its own, so leaving a copy inside the explained result means a caller
    reading the record cannot tell a failure it already handled from a fresh
    one. Mirrors ts's DoneUtility. -/
def doneExplain (ctx : Value) : SIO Unit := do
  let ctrl ← gp ctx "ctrl"
  match (← gp ctrl "explain") with
  | .map id => do
    let cfg ← cleanConfig ctx
    let r ← cleanRule cfg
    -- A copy even with clean off, masking nothing: the result pruned below
    -- is otherwise the live one, whose error failOp has still to read.
    let copy ← if r.active then snapshot r (← binaryBodies ctx cfg) none 0 #[] (.map id)
      else snapshot { r with keys := #[], values := #[] } #[] none 0 #[] (.map id)
    -- Written back in place: the caller may hold the record it passed.
    setMapEntries id (← mapEntriesOf copy)
    let res ← gp (.map id) "result"
    if isMapV res then dp res "err"
  | _ => pure ()

/-- Terminal step: the result payload, or the pipeline error. -/
def done (ctx : Value) : SIO (Value × Option Value) := do
  doneExplain ctx
  let res ← gp ctx "result"
  if truthy (← gp res "ok") then pure ((← gp res "resdata"), none)
  else do
    let e ← makeError ctx .noval
    pure (.noval, some e)

-- ---------------------------------------------------------------------------
-- param / prepare*
-- ---------------------------------------------------------------------------

/-- The client's params option for a parameter, under the model's name for
    it, else the API's. -/
def paramDefault (ctx : Value) (name orig : String) : SIO Value := do
  let params ← SdkOption.option ctx "params"
  let v ← gp params name
  if isNov v && orig != "" then gp params orig else pure v

/-- The value the call gives a point's parameter, under its name or the
    point's alias for it, else the client's default for a declared one. -/
def paramValue (ctx point : Value) (key : String) : SIO Value := do
  let mtch ← gp ctx "match"
  let reqmatch ← gp ctx "reqmatch"
  let dat ← gp ctx "data"
  let reqdata ← gp ctx "reqdata"
  let aliasV ← gp point "alias"
  let akey ← match aliasV with
    | .map _ => gpS aliasV key
    | _ => pure ""
  let v1 ← gp reqmatch key
  let v2 ← if isNov v1 then gp mtch key else pure v1
  let v3 ← if isNov v2 && akey != "" then gp reqmatch akey else pure v2
  let v4 ← if isNov v3 then gp reqdata key else pure v3
  let v5 ← if isNov v4 then gp dat key else pure v4
  let v6 ← if isNov v5 && akey != "" then do
      let a ← gp reqdata akey
      if isNov a then gp dat akey else pure a
    else pure v5
  if !(isNov v6) then return v6
  match (← gp (← gp point "args") "params") with
  | .list i =>
    for pd in (← listItems i) do
      if isMapV pd && (← gpS pd "name") == key then
        return (← paramDefault ctx key (← gpS pd "orig"))
    pure .noval
  | _ => pure .noval

/-- Resolve a parameter by name across reqmatch/match/reqdata/data, honouring
    the point's alias map (and recording the reverse alias on the spec). -/
def param (ctx : Value) (paramdef : Value) : SIO Value := do
  let point ← gp ctx "point"
  let specV ← gp ctx "spec"
  let key ← match paramdef with
    | .str s => pure s
    | _ => gpS paramdef "name"
  let aliasV ← gp point "alias"
  let akey ← match aliasV with
    | .map _ => gpS aliasV key
    | _ => pure ""
  if akey != "" && isNov (← gp (← gp ctx "reqmatch") key) && isNov (← gp (← gp ctx "match") key) then
    match specV with
    | .map _ => do
      let sa ← gpMap specV "alias"
      sp sa akey (.str key)
    | _ => pure ()
  paramValue ctx point key

/-- Path params declared by the point's args, resolved through `param`. -/
def prepareParams (ctx : Value) : SIO Value := do
  let point ← gp ctx "point"
  let args ← gp point "args"
  let out ← emptyMap
  match (← gp args "params") with
  | .list i =>
    for pd in (← listItems i) do
      let v ← param ctx pd
      if !(isNov v) then do
        let nm ← match pd with
          | .str s => pure s
          | _ => gpS pd "name"
        if nm != "" then sp out nm v
  | _ => pure ()
  pure out

def argDefs (point : Value) (kind : String) : SIO (Array Value) := do
  match (← gp (← gp point "args") kind) with
  | .list i => listItems i
  | _ => pure #[]

/-- A declared header, cookie or query argument of the point: the name it
    travels under, and the value the call passes in its match or data. -/
def callArgs (ctx : Value) (kind : String) : SIO (Array (String × String × Value)) := do
  let point ← gp ctx "point"
  let reqmatch ← gp ctx "reqmatch"
  let reqdata ← gp ctx "reqdata"
  let mut out : Array (String × String × Value) := #[]
  for ad in (← argDefs point kind) do
    let name ← gpS ad "name"
    if name != "" then
      let orig ← gpS ad "orig"
      let mv ← gp reqmatch name
      let val ← if isNov mv then gp reqdata name else pure mv
      out := out.push (name, (if orig == "" then name else orig), val)
  pure out

/-- Everything in reqmatch that is NOT a path, header or cookie argument becomes
    query, under its wire name, with the query arguments the call passes. -/
def prepareQuery (ctx : Value) : SIO Value := do
  let point ← gp ctx "point"
  let reqmatch ← asMap (← gp ctx "reqmatch")
  let argNames (kind : String) : SIO (Array String) := do
    (← argDefs point kind).mapM (fun d => gpS d "name")

  -- A path parameter travels in the path. The generated config lists them as
  -- args.params, which prepareParams reads; params is the older list of names.
  let params ← match (← gp point "params") with
    | .list i => do pure ((← listItems i).map vs)
    | _ => pure #[]
  let inpath := params ++ (← argNames "params")

  -- A query parameter travels under the name the definition gives it, its
  -- orig, which the model may have renamed for the caller.
  let wires ← (← argDefs point "query").mapM (fun d => do
    pure ((← gpS d "name"), (← gpS d "orig")))
  let declared := (wires.map (·.1)).filter (· != "")
  let wireOf (k : String) : String :=
    match wires.find? (fun (n, o) => n == k && o != "") with
    | some (_, o) => o
    | none => k

  -- A header or cookie argument travels in the headers, and a field the
  -- point's body declares in the body, unless a query parameter shares its name.
  let fields ← match (← gp point "fields") with
    | .list i => do pure ((← listItems i).filterMap fun | .str n => some n | _ => none)
    | _ => pure #[]
  let elsewhere := ((← argNames "header") ++ (← argNames "cookie") ++ fields).filter
    (fun n => !(declared.contains n))

  let out ← emptyMap
  for k in (← keysof reqmatch) do
    let v ← gp reqmatch k
    if !(isNov v) && k != "$action" && !(inpath.contains k) && !(elsewhere.contains k) then
      sp out (wireOf k) v

  -- A create or update passes its query arguments in its data, and the
  -- client's params option gives one the call does not.
  for (name, wire, val) in (← callArgs ctx "query") do
    if !(inpath.contains name) then
      let v ← if isNov val && isNov (← gp out wire) then paramDefault ctx name wire else pure val
      if !(isNov v) then sp out wire v
  pure out

/-- Assemble the path template from `point.parts`. This is `struct.join` with
the url flag — NOT a plain intercalate: empty segments are dropped (a doubled
slash changes the URL and 404s on strict routers) and there is no leading
slash, because makeUrl joins base/prefix/path/suffix with `joinurl`. -/
def preparePath (ctx : Value) : SIO String := do
  let point ← gp ctx "point"
  join (← gp point "parts") (sep := .str "/") (url := true)

/-- The API definition is authoritative: a POST-only or PATCH-based API
exposes `update` as POST or PATCH, not the PUT the op name implies. Only
fall back to the op-name convention when the point has no method. -/
def prepareMethod (ctx : Value) : SIO String := do
  let m ← gpS (← gp ctx "point") "method"
  if m != "" then pure m.toUpper
  else pure (opMethodOf (← opnameOf ctx))

def escurlS (s : String) : SIO String := do
  match (← escurl (.str s)) with
  | .str e => pure e
  | _ => pure s

def isJsonMedia (t : String) : Bool :=
  let media := (trimS ((t.splitOn ";").headD "")).toLower
  media == "application/json" || media == "text/json" || media.endsWith "+json"

/-- The declared JSON type alone, else every declared type in model order; nothing without a body. -/
def acceptOf (point : Value) : SIO (Option String) := do
  let res ← gp point "response"
  let media ← gpS res "media"
  let kind ← gpS res "kind"
  if media == "" then return none
  if kind == "json" then return some media
  let mut all : Array String := #[media]
  match (← gp res "alternatives") with
  | .list i =>
    for alt in (← listItems i) do
      let m ← gpS alt "media"
      if m != "" then all := all.push m
  | _ => pure ()
  return some (", ".intercalate all.toList)

def hasHeader (headers : Value) (name : String) : SIO Bool := do
  pure ((← keysof headers).any (fun k => k.toLower == name))

/-- A caller's accept wins. A declared request type replaces each JSON
    content-type, the SDK default, and leaves any other the caller set. -/
def mediaHeaders (point headers : Value) : SIO Value := do
  match (← acceptOf point) with
  | some a => if !(← hasHeader headers "accept") then sp headers "accept" (.str a)
  | none => pure ()
  let body ← gp point "body"
  let kind ← gpS body "kind"
  let media ← gpS body "media"
  if (kind == "raw" || kind == "json") && media != "" then
    for k in (← keysof headers) do
      if k.toLower == "content-type" && isJsonMedia (vs (← gp headers k)) then dp headers k
    if !(← hasHeader headers "content-type") then sp headers "content-type" (.str media)
  pure headers

/-- The text that goes out in a URL, a header or a cookie: a list or a map as
    its JSON text, unless it holds itself. -/
def wireText (val : Value) : SIO String := do
  if !(isnode val) then jsString val
  else if ← hasCycle val then stringify val
  else jsonEncode val

/-- The form style of a cookie parameter: a list repeats the name, a map sends
    its own keys, and every value is percent-encoded. -/
def cookiePair (wire : String) (val : Value) : SIO String := do
  let esc (v : Value) : SIO String := do escurlS (← wireText v)
  let pairs ← match val with
    | .list i => do (← listItems i).mapM (fun x => do pure (wire ++ "=" ++ (← esc x)))
    | .map _ => do (← keysof val).mapM (fun k => do
        pure ((← escurlS k) ++ "=" ++ (← esc (← gp val k))))
    | _ => do pure #[wire ++ "=" ++ (← esc val)]
  pure ("; ".intercalate pairs.toList)

/-- The caller's cookie pieces with the named cookies removed: a cookie is one
    `;`-delimited piece, whatever its value holds. -/
def cookieKeep (header : String) (names : Array String) : Array String :=
  ((header.splitOn ";").toArray.map trimS).filter
    (fun cookie => cookie != "" && !(names.contains (trimS ((cookie.splitOn "=").headD ""))))

/-- The cookies these headers send, however the header is spelled, less the
    named ones. -/
def sentCookies (headers : Value) (names : Array String) : SIO (Array String) := do
  let mut kept : Array String := #[]
  for (k, v) in (← mapEntriesOf headers) do
    if k.toLower == "cookie" then kept := kept ++ cookieKeep (vs v) names
  pure kept

def setCookies (headers : Value) (cookies : Array String) : SIO Unit := do
  dropHeaders headers #["cookie"]
  if !cookies.isEmpty then sp headers "cookie" (.str ("; ".intercalate cookies.toList))

/-- The simple style of a path or a header: a list's items, or a map's names
    and values in turn. -/
def simpleItems (val : Value) : SIO (Array String) := do
  let mut out : Array String := #[]
  match val with
  | .list _ =>
    for item in (← listItemsOf val) do
      if !(isNullish item) then out := out.push (← wireText item)
  | .map _ =>
    for name in (← keysof val) do
      let item ← getpropRaw val name
      if !(isNullish item) then out := (out.push name).push (← wireText item)
  | _ => if !(isNullish val) then out := out.push (← wireText val)
  pure out

def headerValue (name : String) (val : Value) : SIO String := do
  pure ((if name.toLower == "cookie" then "; " else ",").intercalate (← simpleItems val).toList)

/-- Headers as the text that goes out. A null stays, since it drops the
    client's header of its name. -/
def headerTexts (headers : Value) : SIO Value := do
  let out ← emptyMap
  for (name, val) in (← mapEntriesOf headers) do
    if isNullish val then sp out name val
    else sp out name (.str (← headerValue name val))
  pure out

/-- The headers a call passes itself. -/
def callHeaders (ctx : Value) : SIO Value := do
  let call ← gp (← gp ctx "ctrl") "headers"
  if isMapV call then headerTexts call else pure .noval

/-- A name after the place it is sent in. A header's has no case; a cookie's
    and a query parameter's have one. -/
def placed (place name : String) : String × String :=
  (place, if place == "header" then name.toLower else name)

def parted (pair : String) : String × String :=
  match pair.splitOn "=" with
  | name :: rest => (trimS name, trimS ("=".intercalate rest))
  | [] => ("", "")

def unescaped (text : String) : String := (percentDecode text).getD text

def pathQuery (path : String) : Array (String × String) :=
  let query := (partUrl path).2.1
  let pairs := (((query.drop 1).toString.splitOn "&").filter (· != "")).map parted
  (pairs.map fun (name, val) => (unescaped name, val)).toArray

def cookieNames (cookies : Array String) : Array (String × String) :=
  cookies.map fun cookie => placed "cookie" (parted cookie).1

def namesIn (headers query : Value) (path : String) : SIO (Array (String × String)) := do
  let held (bag : Value) : SIO (Array String) := do
    pure (((← mapEntriesOf bag).filter fun (_, v) => !(isNullish v)).map fun (k, _) => k)
  let asked := (← held query) ++ (pathQuery path).map fun (name, _) => name
  pure ((← held headers).map (placed "header") ++ cookieNames (← sentCookies headers #[])
    ++ asked.map (placed "query"))

/-- The names a call passes itself: in its headers, in the header and cookie
    arguments its operation declares, and in the query of its path. A query
    argument gives way to the client's credential: the types name it, so a call
    may pass a placeholder there. -/
def ownNames (ctx : Value) : SIO (Array (String × String)) := do
  let given (kind : String) : SIO (Array (String × String × Value)) := do
    pure ((← callArgs ctx kind).filter fun (_, _, val) => !(isNullish val))
  let mut cookies : Array String := #[]
  for (_, wire, val) in (← given "cookie") do
    cookies := cookies ++ cookieKeep (← cookiePair wire val) #[]
  let call ← callHeaders ctx
  let path ← gpS (← gp ctx "point") "orig"
  pure ((← given "header").map (fun (_, wire, _) => placed "header" wire)
    ++ cookieNames cookies ++ (← namesIn call .noval path))

/-- The names under which a request carries what the caller wrote. -/
def sentNames (specV : Value) : SIO (Array (String × String)) := do
  namesIn (← gp specV "headers") (← gp specV "query") (← gpS specV "path")

def prepareHeaders (ctx : Value) : SIO Value := do
  let own ← match (← SdkOption.option ctx "headers") with
    | .map i => headerTexts (.map i)
    | _ => newMap #[("content-type", .str "application/json")]
  -- A call's own headers replace the client's of the same name, whatever its
  -- case; one given as null is removed from the call.
  let call ← callHeaders ctx
  if isMapV call then
    cleanAddSensitive ctx (← newMap #[("headers", call)])
    for (name, val) in (← mapEntriesOf call) do
      dropHeaders own #[name.toLower]
      if !(isNullish val) then sp own name val
  let point ← gp ctx "point"
  let out ← mediaHeaders point own

  -- A header argument replaces a default of the same name, whatever its case.
  for (_, wire, val) in (← callArgs ctx "header") do
    if !(isNullish val) then
      let key := wire.toLower
      dropHeaders out #[key]
      sp out key (.str (← headerValue key val))

  -- A cookie argument travels in the cookie header, form serialized and
  -- percent-encoded, replacing a same-named cookie the caller's headers send.
  let sent := (← callArgs ctx "cookie").filter (fun (_, _, val) => !(isNullish val))
  if 0 < sent.size then
    let mut names : Array String := #[]
    for (_, wire, val) in sent do
      match val with
      | .map _ => for k in (← keysof val) do names := names.push (← escurlS k)
      | _ => names := names.push wire
    let mut cookies ← sentCookies out names
    for (_, wire, val) in sent do
      let pair ← cookiePair wire val
      if pair != "" then cookies := cookies.push pair
    setCookies out cookies

  -- One cookie header goes out, however often the caller spells its name.
  if 1 < ((← keysof out).filter fun k => k.toLower == "cookie").size then
    setCookies out (← sentCookies out #[])
  pure out

/-- The scheme the config declares first, which places every credential. -/
def primaryScheme (holder : Value) : SIO Value := do
  match (← getpropRaw (← gp holder "config") "schemes") with
  | l@(.list _) => pure (((← listItemsOf l)[0]?).getD .noval)
  | _ => pure .noval

/-- Where a credential travels (a header, the query or a cookie), under which
    name; a header name travels lower-cased. -/
def credentialPlace (place : String) (named : Value) : String × String :=
  let name := if vs named == "" then "Authorization" else vs named
  (place, if place == "header" then name.toLower else name)

/-- Where the primary scheme places the credential, under the name the API
    declares, as the scheme or the config's options give it. -/
def declaredPlace (holder : Value) : SIO (String × String) := do
  let primary ← primaryScheme holder
  let named ← match (← gp (← gp primary "auth") "name") with
    | .str n => if n == "" then SdkOption.configOption holder "auth.name" else pure (.str n)
    | _ => SdkOption.configOption holder "auth.name"
  pure (credentialPlace (← SdkOption.schemeIn primary) named)

/-- Sets the credential under a name. A cookie has no header of its own: the
    credential is one `name=value` piece of the cookie header, beside the
    caller's other cookies. -/
def placeCredential (specV : Value) (place name val : String) : SIO Unit := do
  if place == "query" then sp (← gpMap specV "query") name (.str val)
  else
    let headers ← gpMap specV "headers"
    if place == "cookie" then
      setCookies headers ((← sentCookies headers #[name]).push (name ++ "=" ++ val))
    else
      dropHeaders headers #[name.toLower]
      sp headers name (.str val)

/-- The API's first set: a config that declares none is an SDK configured
    with authentication off. -/
def firstSet (holder : Value) : SIO Value := do
  match (← getpropRaw (← gp holder "config") "sets") with
  | l@(.list _) => pure (((← listItemsOf l)[0]?).getD .noval)
  | _ => pure .noval

/-- Whether the config of a context or client declares a set, without which
    no credential is placed. -/
def authDeclared (holder : Value) : SIO Bool := do
  pure !(← SdkOption.setSchemes (← firstSet holder)).isEmpty

/-- prepareAuth's decision: a set the config declares, auth not switched off
    by the caller. -/
def authOn (holder : Value) : SIO Bool := do
  pure ((← authDeclared holder) && (← SdkOption.option holder "auth.active") != .bool false)

def valueStrings (v : Value) : SIO (Array String) := do
  match v with
  | .list i => pure ((← listItems i).filterMap fun | .str n => some n | _ => none)
  | _ => pure #[]

structure Placement where
  at' : String
  declared : String
  name : String
  pfx : String

/-- Where a scheme sends its credential, and under what name; a header name
    travels lower-cased. A set of one scheme takes the client's auth.name and
    auth.prefix options, beneath which make-options sets the scheme's own. -/
def schemePlacement (ctx scheme : Value) (lone : Bool) : SIO Placement := do
  let auth ← gp scheme "auth"
  let at' := match (← gp auth "in") with
    | .str w => if w.toLower == "query" || w.toLower == "cookie" then w.toLower else "header"
    | _ => "header"
  let fold (n : String) : String := if at' == "header" then n.toLower else n
  let declared := fold (match (← gp auth "name") with
    | .str n => if n == "" then "Authorization" else n
    | _ => "Authorization")
  let asked ← if lone then SdkOption.option ctx "auth.name" else pure .noval
  let pfx ← if lone then SdkOption.option ctx "auth.prefix" else gp auth "prefix"
  pure { at', declared, pfx := vs pfx,
         name := match asked with
           | .str n => if n == "" then declared else fold n
           | _ => declared }

/-- The names the schemes send a credential under, each after its place: the
    declared one and the client's own; a signature's header, which the hmac
    feature writes. -/
def schemeNames (ctx : Value) (schemes : Array Value) (lone : Bool) :
    SIO (Array (String × String)) := do
  let mut out : Array (String × String) := #[]
  for scheme in schemes do
    if (← gpS scheme "kind") == "hmac" then
      let header ← gpS (← gp scheme "hmac") "header"
      if header != "" then out := out.push (placed "header" header)
    else
      let p ← schemePlacement ctx scheme lone
      out := out ++ #[(p.at', p.declared), (p.at', p.name)]
  pure out

/-- The names these schemes and the client's own set send a credential under. -/
def namesWith (ctx : Value) (schemes : Array Value) : SIO (Array (String × String)) := do
  let set ← SdkOption.setSchemes (← SdkOption.declaredSet ctx)
  pure ((← schemeNames ctx schemes false) ++ (← schemeNames ctx set (set.size == 1)))

/-- The names any set of the API sends a credential under. -/
def credentialNames (ctx : Value) : SIO (Array (String × String)) := do
  let mut every : Array Value := #[]
  for set in (← listOf (← gp (← gp ctx "config") "sets")) do
    every := every ++ (← SdkOption.setSchemes set)
  namesWith ctx every

/-- What a scheme sends: the option its kind binds. The secrets feature places
    what it resolves at the transport, after this step. -/
def schemeCredential (ctx scheme : Value) (at' : String) : SIO (Option String) := do
  let cred := vs (← SdkOption.slotOption ctx scheme)
  if cred == "" then return none
  -- HTTP Basic joins the user and the password, base64-encoded; it is a
  -- header scheme, and the password may be empty (RFC 7617).
  if (← gpS scheme "kind") != "basic" || at' != "header" then return some cred
  let b64 := base64Encode (cred ++ ":" ++ vs (← SdkOption.slotOption ctx scheme (some "pass")))
  -- The joined, encoded pair is a wire form neither credential's own
  -- registration covers.
  cleanAdd ctx (.str b64)
  pure (some b64)

/-- Beside a credential of the client's, what the caller set under a scheme's
    name stays only where the call passes it or its scheme lacks a credential.
    Takes the rest out of the headers, and returns the query parameters that
    go. -/
def dropCaller (ctx headers : Value) (own : Array (String × String)) (lacking : Array Value) :
    SIO (Array String) := do
  let first ← SdkOption.setSchemes (← firstSet ctx)
  let set ← SdkOption.setSchemes (← SdkOption.declaredSet ctx)
  let kept := own ++ (← schemeNames ctx lacking (set.size == 1))
  let names := (← namesWith ctx first).filter fun n => !(kept.contains n)
  let sentIn (place : String) : Array String :=
    (names.filter fun (at', _) => at' == place).map fun (_, name) => name
  dropHeaders headers (sentIn "header")
  let cookies ← sentCookies headers (sentIn "cookie")
  if cookies.size < (← sentCookies headers #[]).size then setCookies headers cookies
  pure (sentIn "query")

def registerNamed (ctx : Value) (names : Array (String × String)) (name : String × String)
    (vals : Array Value) : SIO Unit := do
  if names.contains name then
    for v in vals do
      if !(isNullish v) then cleanAdd ctx (.str (← wireText v))

/-- Registers what the query of a URL or a path carries under a scheme's name. -/
def registerQuery (ctx : Value) (url : String) (params : Value := .noval) : SIO Unit := do
  let names ← credentialNames ctx
  for (name, val) in pathQuery url do
    let vals : Array Value ← if isMapV params && val.startsWith "{" && val.endsWith "}" then do
        pure #[← gp params ((val.drop 1).dropEnd 1).toString]
      else pure #[.str val, .str (unescaped val)]
    registerNamed ctx names (placed "query" name) vals

/-- A value the caller sends under a scheme's name is a credential: a redirect
    to another origin and a cleaned copy drop only what the registry knows. A
    parameter the call does not pass itself may yet give way to what the
    secrets feature resolves, so that feature registers those it leaves. -/
def registerCaller (ctx specV : Value) (own : Array (String × String)) : SIO Unit := do
  let names ← credentialNames ctx
  let headers ← gp specV "headers"
  for (k, v) in (← mapEntriesOf headers) do registerNamed ctx names (placed "header" k) #[v]
  for cookie in (← sentCookies headers #[]) do
    let (name, val) := parted cookie
    registerNamed ctx names (placed "cookie" name) #[.str val, .str (unescaped val)]
  let resolves := (← SdkOption.featureOption ctx "secrets" "active") == .bool true
  for (k, v) in (← mapEntriesOf (← gp specV "query")) do
    let name := placed "query" k
    if !resolves || own.contains name then registerNamed ctx names name #[v]
  registerQuery ctx (← gpS specV "path") (← gp specV "params")

/-- Whether the set's credential went onto this request, kept on the call's
    context for the error a 401 or 403 becomes, with the feature it needed
    and lacked. A scheme this step did not place counts as sent where what
    the caller set carries it, and with every one so carried there is no
    mark. None where the secrets or station feature places the credential,
    later and perhaps on another thread. -/
def credentialMark (ctx set : Value) (lacking : Array Value) (carried : Array (String × String))
    (feature : Option String) : SIO Unit := do
  if (← SdkOption.secretsActive ctx) then return
  let lone := (← SdkOption.setSchemes set).size == 1
  let missing ← lacking.filterM fun s => do pure !((← schemeNames ctx #[s] lone).any carried.contains)
  let out ← gp ctx "out"
  if missing.isEmpty then
    if lacking.isEmpty then sp out "credential" (← newMap #[("sent", .bool true)])
    return
  let needs := (← valueStrings (← gp set "option")).map SdkOption.path
  let mut theirs : Array String := #[]
  for s in missing do
    let slot ← gp s "slot"
    if isMapV slot then
      for k in (← keysof slot) do
        if let .str i := (← gp slot k) then theirs := theirs.push (SdkOption.path i)
  let mut unset : Array Value := #[]
  for need in needs do
    if theirs.contains need then
      match (← SdkOption.optionAt ctx need) with
      | .str v => if v == "" then unset := unset.push (.str need)
      | _ => unset := unset.push (.str need)
  let named : Array (String × Value) := match feature with
    | some f => #[("feature", .str f)]
    | none => #[]
  let mark ← newMap (#[("sent", .bool false),
      ("off", .bool ((← SdkOption.option ctx "auth.active") == .bool false)),
      ("needs", ← newList (needs.map Value.str)), ("unset", ← newList unset)] ++ named)
  sp out "credential" mark

/-- Each scheme of the client's set places its credential where the API
    declares it, behind its prefix; a set of one takes the client's
    auth.name and auth.prefix. -/
def prepareAuth (ctx : Value) : SIO (Value × Option Value) := do
  let specV ← gp ctx "spec"
  match specV with
  | .map _ => do
    let first ← SdkOption.setSchemes (← firstSet ctx)
    -- A config that declares no set is an SDK configured with
    -- authentication off: it places no credential and clears none.
    if first.isEmpty then return (specV, none)
    let set ← SdkOption.declaredSet ctx
    let schemes ← SdkOption.setSchemes set
    let lone := schemes.size == 1
    let off := (← SdkOption.option ctx "auth.active") == .bool false
    let headers ← gp specV "headers"
    let own ← ownNames ctx
    -- What a call passes itself under the scheme's name is its credential.
    let ownCarries (scheme : Value) : SIO Bool := do
      pure ((← schemeNames ctx #[scheme] lone).any own.contains)
    -- A client with auth switched off sends no credential, and is marked
    -- before its set is read.
    let mut marked := off
    let mut signed := false
    let mut sends : Array (Placement × String) := #[]
    let mut lacking : Array Value := #[]
    if off then lacking ← schemes.filterM fun s => do pure !(← ownCarries s)
    let mut feature : Option String := none
    for scheme in (if off then #[] else schemes) do
      let signs := (← gpS scheme "kind") == "hmac"
      -- The hmac feature writes the signature on each attempt, after this step.
      if signs && (← SdkOption.featureOption ctx "hmac" "active") == .bool true then
        signed := true
        continue
      marked := true
      if (← ownCarries scheme) then continue
      if signs then
        lacking := lacking.push scheme
        if feature.isNone then feature := some "hmac"
        continue
      let p ← schemePlacement ctx scheme lone
      match (← schemeCredential ctx scheme p.at') with
      | none =>
        lacking := lacking.push scheme
        -- The secrets feature refreshes a token where the caller holds none.
        if feature.isNone && (← gpS scheme "feature") == "secrets" then feature := some "secrets"
      | some c =>
        -- A raw credential (empty prefix, e.g. an apiKey scheme) goes in
        -- as-is; only a non-empty prefix (Bearer/Basic/OAuth) is space-joined.
        sends := sends.push (p, if p.at' == "header" && p.pfx != "" then p.pfx ++ " " ++ c else c)
    if signed || !sends.isEmpty then
      let query ← gp specV "query"
      for name in (← dropCaller ctx headers own lacking) do dp query name
    -- What the caller set carries, read before the credentials go in.
    registerCaller ctx specV own
    let carried ← sentNames specV
    for (p, value) in sends do placeCredential specV p.at' p.name value
    if marked then credentialMark ctx set lacking carried feature
    pure (specV, none)
  | _ => do
    let e ← mkErr "auth_no_spec" "Expected context spec property to be defined."
    pure (.noval, some e)

-- ---------------------------------------------------------------------------
-- transforms
-- ---------------------------------------------------------------------------

def omitKeys (v : Value) (names : Array String) : SIO Value := do
  match v with
  | .map _ =>
    let hit := (← keysof v).filter (fun k => names.contains k)
    if hit.isEmpty then pure v
    else
      let c ← clone v
      for k in hit do dp c k
      pure c
  | _ => pure v

def fieldArg (ctx : Value) (name : String) : SIO Bool := do
  let point ← gp ctx "point"
  for kind in #["header", "cookie", "query"] do
    for ad in (← argDefs point kind) do
      if (← gpS ad "name") == name then
        match (← gp ad "field") with
        | .bool true => return true
        | _ => pure ()
  pure false

/-- A header, cookie or query argument travels where prepareHeaders or
    prepareQuery sends it, and a `path` one in the URL, so the body is built
    from the request data without it, unless the point marks it as a field the
    body keeps. -/
def routedArgNames (ctx : Value) : SIO (Array String) := do
  let mut names : Array String := #[]
  for kind in #["header", "cookie", "query", "path"] do
    for (name, _, _) in (← callArgs ctx kind) do
      unless (← fieldArg ctx name) do names := names.push name
  pure names

/-- The path of a transform that is one plain path: it reads a value and shapes
    none, so its reader takes the value as it stands. -/
def formPath (form : Value) : Option String :=
  match form with
  | .str s =>
    let path := ((s.drop 1).dropEnd 1).toString
    if s.length > 2 && s.startsWith "`" && s.endsWith "`"
        && !path.any (fun c => c == '`' || c == '$') && !(path.splitOn ".").contains ""
      then some path else none
  | _ => none

def transformRequest (ctx : Value) : SIO Value := do
  let specV ← gp ctx "spec"
  match specV with
  | .map _ => sp specV "step" (.str "reqform")
  | _ => pure ()
  let point ← gp ctx "point"
  let reqdata ← omitKeys (← gp ctx "reqdata") (← routedArgNames ctx)
  let out ← match (← gp point "transform") with
    | .map i => do
      let reqform ← gp (.map i) "req"
      if isNov reqform then pure reqdata
      else do
        let input ← newMap #[("reqdata", reqdata)]
        match formPath reqform with
        -- A copy, since a step or a hook may write into the body.
        | some path => clone (← getpath input (.str path))
        | none => transform input reqform
    | _ => pure reqdata
  omitKeys out #["$action"]

/-- A server's event stream: text, and no record. A 204 or a 304 has no body. -/
def isEventStream (status : Float) (ctype : String) : Bool :=
  status < 400.0 && status != 204.0 && status != 304.0 &&
    (trimS ((ctype.splitOn ";").headD "")).toLower == "text/event-stream"

/-- Whether an operation takes an event stream where its model gives JSON. A
    list does not: a stream is no list of records. -/
def takesEvents (ctx : Value) : SIO Bool := do
  let opname ← opnameOf ctx
  let kind ← gpS (← gp (← gp ctx "point") "response") "kind"
  pure (opname != "" && opname != "list" && kind != "raw")

/-- A count of bytes: a whole number that a double holds exactly. -/
def byteCount : Value → Option Nat
  | .num n => if n >= 0.0 && n <= 9007199254740991.0 && n.floor == n then some n.toUInt64.toNat else none
  | _ => none

/-- The most bytes of an event stream that a call takes. -/
def maxBuffer (ctx : Value) : SIO Nat := do
  let e := SdkOption.entry "limit.buffer"
  match byteCount (← SdkOption.entryValue ctx e) with
  | some n => pure n
  | none => pure ((byteCount (← SdkOption.dfltOf e)).getD 16777216)

/-- The refusal of a text past the bound: by its stated length, else by its
    bytes. -/
def refuseLong (ctx : Value) (text : String) (headers : Value) : SIO (Option Value) := do
  let most ← maxBuffer ctx
  let stated := (trimS (← headerText headers "content-length")).toNat?.getD 0
  if stated <= most && text.utf8ByteSize <= most then return none
  let how := if most < stated then s!"of {stated} bytes exceeds" else "is longer than"
  pure (some (← mkErr "response_too_large"
    s!"response: body {how} {SdkOption.path "limit.buffer"} ({most} bytes)"))

/-- The text of an event stream that answers an operation. -/
def eventText (ctx : Value) : SIO (Option String) := do
  let resultV ← gp ctx "result"
  let status := jsNumber (← gp resultV "status")
  let ctype ← headerText (← gp resultV "headers") "content-type"
  match (← gp (← gp ctx "response") "body") with
  | .str text =>
    let read := isEventStream status ctype && (← takesEvents ctx) && !(← isErrV (← gp resultV "err"))
    pure (if read then some text else none)
  | _ => pure none

/-- An event stream as the record: the JSON value it is, else its text. -/
def eventBody (text : String) : SIO Value := do
  let value ← if SdkJson.jsonValid text then SdkJson.jsonRead text else pure .noval
  if isNullish value then newMap #[("$body", .str text)] else pure value

/-- Whether the record is an event stream's text, which no response transform
    reads. -/
def isEventRecord (ctx : Value) : SIO Bool := do
  match (← eventText ctx), (← gp (← gp (← gp ctx "result") "body") "$body") with
  | some _, .str _ => pure true
  | _, _ => pure false

def transformResponse (ctx : Value) : SIO Value := do
  let specV ← gp ctx "spec"
  match specV with
  | .map _ => sp specV "step" (.str "resform")
  | _ => pure ()
  let resultV ← gp ctx "result"
  match resultV with
  | .map _ => do
    if !(truthy (← gp resultV "ok")) then pure .noval
    else if (← isEventRecord ctx) then do
      let body ← gp resultV "body"
      sp resultV "resdata" body
      pure body
    else do
      let point ← gp ctx "point"
      match (← gp point "transform") with
      | .map i => do
        let resform ← gp (.map i) "res"
        if isNov resform then pure .noval
        else do
          let ok ← gp resultV "ok"
          let status ← gp resultV "status"
          let stt ← gp resultV "statusText"
          let hdr ← gp resultV "headers"
          let body ← gp resultV "body"
          let resdata ← gp resultV "resdata"
          let resmatch ← gp resultV "resmatch"
          let input ← newMap #[("ok", ok), ("status", status), ("statusText", stt),
                               ("headers", hdr), ("body", body),
                               ("resdata", resdata), ("resmatch", resmatch)]
          let out ← match formPath resform with
            | some path => getpath input (.str path)
            | none => transform input resform
          sp resultV "resdata" out
          pure out
      | _ => pure .noval
  | _ => pure .noval

/-- The text a transport sends for a body: a raw point's string as given,
    anything else as JSON with no white space outside its strings, a JSON
    point's string scalar included. The reference decides from the value
    alone and sends any string as given. -/
def bodyText (point body : Value) : SIO (Option String) := do
  let compact : SIO String := do jsonify body (← newMap #[("indent", .num 0.0)])
  match body with
  | .noval | .null => return none
  | .str s => if (← gpS (← gp point "body") "kind") == "raw" then return some s
              else return some (← compact)
  | _ => return some (← compact)

/-- A list, load or remove routed to a method with a body sends the match
    fields that body declares, never a path parameter, and never a header,
    cookie or query argument the body does not also declare as a field. -/
def matchBody (ctx : Value) (fields : Array Value) : SIO Value := do
  let point ← gp ctx "point"
  let mut routed : Array String := #[]
  if let .list i := (← gp point "params") then
    routed := routed ++ (← listItems i).map vs
  for ad in (← argDefs point "params") do
    routed := routed.push (← gpS ad "name")
  for kind in #["header", "cookie", "query"] do
    for ad in (← argDefs point kind) do
      if (← gp ad "field") != .bool true then routed := routed.push (← gpS ad "name")
  let reqmatch ← gp ctx "reqmatch"
  let body ← emptyMap
  for f in fields do
    if let .str name := f then
      let v ← gp reqmatch name
      if !(isNov v) && name != "$action" && !(routed.contains name) then sp body name v
  pure body

/-- The request body: a data-input operation's, a raw point's as given, else
    the match fields the point's body declares. Where the definition declares
    none, one goes out only if the call gives more than the operation's
    arguments. -/
def prepareBody (ctx : Value) : SIO Value := do
  let point ← gp ctx "point"
  let kind ← gpS (← gp point "body") "kind"
  let body : Value ← if opInputOf (← opnameOf ctx) != "data" then do
      let fields ← listItemsOf (← gp point "fields")
      if fields.isEmpty then pure .noval else matchBody ctx fields
    else if kind == "raw" then do gp (← gp ctx "reqdata") "$body"
    else transformRequest ctx
  let unused ← if kind == "none" then isempty body else pure false
  pure (if unused then .noval else body)

-- ---------------------------------------------------------------------------
-- graphql (transport)
--
-- GraphQL transport. API-INDEPENDENT: every GraphQL SDK this generator
-- produces uses this code unchanged. The API-specific part — which operations
-- exist and what each one's document is — is model data, computed once by
-- apidef and emitted into Config.
--
-- Two jobs:
--
--   graphqlBody   — build { query, variables } for a point, binding the op's
--                   arguments to the document's declared variables.
--
--   graphqlErrors — lift a GraphQL failure into an SDK error. GraphQL reports
--                   failures as a top-level `errors` array under HTTP 200, so
--                   the status-driven path in resultBasic never sees them.
-- ---------------------------------------------------------------------------

/-- Content type every GraphQL-over-HTTP request uses. -/
def graphqlContentType : String := "application/json"

private def hasSub (hay needle : String) : Bool :=
  1 < (hay.splitOn needle).length

/-- What a server calls an error's kind, less its separators, by the SDK's code. -/
def graphqlKinds : List (String × List String) :=
  [("request_notfound", ["NOTFOUND"]),
   ("request_auth", ["AUTH", "FORBIDDEN", "ACCESSDENIED", "INSUFFICIENTSCOPES"]),
   ("request_ratelimit", ["RATELIMIT", "TOOMANY", "THROTTLED"]),
   ("request_invalid", ["BADUSERINPUT", "VALIDATION", "INVALID"])]

/-- A server names the kind in `extensions.code`, in `extensions.type` or beside
the message in `type`; the first of them that says one listed above decides. -/
def graphqlErrorCode (gqlerr : Value) : SIO String := do
  let ext ← gp gqlerr "extensions"
  for kind in [← gpS ext "code", ← gpS ext "type", ← gpS gqlerr "type"] do
    let said := String.ofList (kind.toUpper.toList.filter (fun c => c.isUpper || c.isDigit))
    if let some (code, _) := graphqlKinds.find? (fun (_, names) => names.any (hasSub said)) then
      return code
  return "request_graphql"

/-- Build the request body for a GraphQL point.

Variables come from the op's own arguments: a named variable binds to the
like-named argument (`from`), and the input-object variable (empty `from`)
takes the rest of the request data — which is what makes a generated
create/update call look exactly like its REST equivalent. -/
def graphqlBody (ctx : Value) : SIO Value := do
  let gql ← gp (← gp ctx "point") "graphql"
  match gql with
  | .map _ => do
    -- reqmatch/reqdata hold the caller's arguments for THIS call; data/match
    -- hold the entity's current state. Which pair depends on whether the op
    -- takes match or data input. A named variable falls back to the current
    -- state, so updating a loaded entity with just {title} still binds the
    -- stored id the mutation requires.
    let datainput := opInputOf (← opnameOf ctx) == "data"
    let reqsrc ← asMap (← gp ctx (if datainput then "reqdata" else "reqmatch"))
    let datasrc ← asMap (← gp ctx (if datainput then "data" else "match"))
    let variables ← emptyMap
    let varlist ← match (← gp gql "vars") with
      | .list i => listItems i
      | _ => pure #[]
    let mut taken := #["$action"]
    for spec in varlist do taken := taken.push (← gpS spec "from")
    for spec in varlist do
      match spec with
      | .map _ => do
        let name ← gpS spec "name"
        -- `from` is a Lean keyword, so the binding cannot take the field's
        -- own name.
        let varFrom ← gpS spec "from"
        if name != "" then
          if varFrom == "" then do
            -- The input object IS the request body, less the action
            -- selector, an SDK-side point discriminator, and each name
            -- another variable takes.
            let body ← emptyMap
            for k in (← keysof reqsrc) do
              if !taken.contains k then sp body k (← gp reqsrc k)
            sp variables name body
          else do
            -- Only send variables the caller actually supplied: sending an
            -- explicit null would clear a field on many APIs.
            let v0 ← gp reqsrc varFrom
            let v ← if isNullish v0 then gp datasrc varFrom else pure v0
            if !(isNullish v) then sp variables name v
      | _ => pure ()
    newMap #[("query", ← gp gql "doc"), ("variables", variables)]
  | _ => pure .noval

/-- Inspect a decoded GraphQL response body and record a failure when the
server reported one. Returns true when an error was recorded.

Partial data (`data` alongside `errors`) is treated as failure: the REST
surface has no partial-success concept, and silently returning half an object
would be worse than failing. -/
def graphqlErrors (ctx : Value) : SIO Bool := do
  let resultV ← gp ctx "result"
  match resultV with
  | .map _ => do
    if (← gpS (← gp ctx "point") "kind") != "graphql" then pure false
    else
      let errors ← match (← gp (← gp resultV "body") "errors") with
        | .list i => listItems i
        | _ => pure #[]
      if errors.size == 0 then pure false
      else do
        let first := errors[0]!
        let m0 ← gpS first "message"
        let m1 := if m0 == "" then "graphql error" else m0
        let msg := if 1 < errors.size then
          m1 ++ " (+" ++ toString (errors.size - 1) ++ " more)" else m1
        let e ← mkErr (← graphqlErrorCode first) ("graphql: " ++ msg)
        sp resultV "err" e
        sp resultV "ok" (.bool false)
        pure true
  | _ => pure false

-- ---------------------------------------------------------------------------
-- result assembly
-- ---------------------------------------------------------------------------

/-- A 401 or 403 to a request the auth step marked as sent without a
    credential names the options the set takes that the client has not set
    and the feature it lacked, or says auth is switched off. No mark, no
    hint. -/
def credentialHint (ctx : Value) (status : Float) : SIO String := do
  let mark ← gp (← gp ctx "out") "credential"
  match mark with
  | .map _ =>
    let needs ← valueStrings (← gp mark "needs")
    let unset ← valueStrings (← gp mark "unset")
    if (status != 401.0 && status != 403.0) || (← gp mark "sent") != .bool false || needs.isEmpty then
      return ""
    if (← gp mark "off") == .bool true then return ": auth is switched off for this client"
    let named := match unset.back? with
      | some last => if 2 < unset.size then ", ".intercalate unset.pop.toList ++ " and " ++ last
        else " and ".intercalate unset.toList
      | none => ""
    let missing := (if unset.isEmpty then #[] else
        #["the " ++ named ++ (if 1 < unset.size then " options are" else " option is") ++ " not set"]) ++
      (match (← gp mark "feature") with
       | .str f => #["the " ++ f ++ " feature is not active"]
       | _ => #[])
    return (if missing.isEmpty then "" else
      ": " ++ (if 1 < unset.size then ", and " else " and ").intercalate missing.toList)
  | _ => pure ""

def resultBasic (ctx : Value) : SIO Unit := do
  let responseV ← gp ctx "response"
  let resultV ← gp ctx "result"
  match responseV, resultV with
  | .map _, .map _ => do
    let st ← gp responseV "status"
    let stt ← gp responseV "statusText"
    sp resultV "status" st
    sp resultV "statusText" stt
    let status := jsNumber st
    if status >= 400.0 then do
      let msg := "request: " ++ numToString status ++ ": " ++ vs stt ++ (← credentialHint ctx status)
      let prev ← gp resultV "err"
      let pm ← match prev with
        | .map _ => gpS prev "message"
        | _ => pure ""
      let full := if pm != "" then pm ++ ": " ++ msg else msg
      let e ← mkErr "request_status" full
      sp resultV "err" e
    else do
      let rerr ← gp responseV "err"
      if (← isErrV rerr) then sp resultV "err" rerr
  | _, _ => pure ()

/-- Response headers land on the result with lower-cased keys. -/
def resultHeaders (ctx : Value) : SIO Unit := do
  let resultV ← gp ctx "result"
  match resultV with
  | .map _ => do
    let out ← emptyMap
    let responseV ← gp ctx "response"
    match responseV with
    | .map _ => do
      match (← gp responseV "headers") with
      | .map i =>
        for k in (← keysof (.map i)) do
          let v ← gp (.map i) k
          sp out k.toLower v
      | _ => pure ()
    | _ => pure ()
    sp resultV "headers" out
  | _ => pure ()

def cleanText (ctx : Value) (s : String) : SIO String := do
  match (← clean ctx (.str s)) with
  | .str c => pure c
  | _ => pure s

/-- Whitespace runs as one space, trimmed. -/
def flattenSpace (s : String) : String := Id.run do
  let mut out := ""
  let mut space := false
  for c in s.toList do
    if c.isWhitespace then
      space := !out.isEmpty
    else
      if space then
        out := out.push ' '
        space := false
      out := out.push c
  return out

/-- Cleaned whole: a secret the bound would split could leave its prefix. -/
def bodyPreview (ctx : Value) (text : Value) : SIO String := do
  let flat ← cleanText ctx (flattenSpace (← jsString text))
  let cs := flat.toList
  pure (if cs.length > 160 then String.ofList (cs.take 160) ++ "..." else flat)

/-- A body that is not JSON. An HTTP failure keeps its own error, with the
    response described; otherwise the code tells a wrong content type from
    malformed JSON. -/
def unreadableBody (ctx : Value) (status : Float) (headers text sent failed : Value) :
    SIO Value := do
  let ctype ← headerText headers "content-type"
  let agent ← cleanText ctx (← headerText sent "user-agent")
  -- Only text is quoted: bytes are a file's, by the model or by their type.
  let bytes ← isBinaryResponse (← gp ctx "point") ctype
  let preview ← match text with
    | .noval => pure ""
    | .null => pure ""
    | _ => if bytes then pure "" else do pure (", body: " ++ (← bodyPreview ctx text))
  let detail := "HTTP " ++ numToString status ++ ", content-type " ++
    (if ctype == "" then "none" else ctype) ++ ", user-agent " ++
    (if agent == "" then "transport default" else agent) ++ preview
  if (← isErrV failed) then
    let m ← gpS failed "message"
    sp failed "message" (.str (m ++ " (" ++ detail ++ ")"))
    pure failed
  else if ctype == "" || (ctype.toLower.splitOn "json").length > 1 then
    mkErr "response_json_invalid" ("response: body is not valid JSON (" ++ detail ++ ")")
  else
    mkErr "response_content_type" ("response: expected JSON, got " ++ ctype ++ " (" ++ detail ++ ")")

def resultBody (ctx : Value) : SIO Unit := do
  let responseV ← gp ctx "response"
  let resultV ← gp ctx "result"
  match responseV, resultV with
  | .map _, .map _ => do
    let body ← gp responseV "body"
    if let some text := (← eventText ctx) then
      match (← refuseLong ctx text (← gp resultV "headers")) with
      | some e => sp resultV "err" e
      | none => sp resultV "body" (← eventBody text)
    else if truthy (← gp responseV "unreadable") then
      let specV ← gp ctx "spec"
      let sent ← match specV with
        | .map _ => gp specV "headers"
        | _ => pure .noval
      let e ← unreadableBody ctx (jsNumber (← gp resultV "status")) (← gp resultV "headers")
        body sent (← gp resultV "err")
      sp resultV "err" e
    else if !(isNov body) then sp resultV "body" body
  | _, _ => pure ()

-- ---------------------------------------------------------------------------
-- spec / url / request / response
-- ---------------------------------------------------------------------------

def makeSpec (ctx : Value) : SIO (Value × Option Value) := do
  let base := vs (← SdkOption.option ctx "base")
  let pfx := vs (← SdkOption.option ctx "path.prefix")
  let suffix := vs (← SdkOption.option ctx "path.suffix")
  let point ← gp ctx "point"
  let parts ← match (← gp point "parts") with
    | .list i => pure (Value.list i)
    | _ => emptyList
  let aliasm ← emptyMap
  let spec ← newMap #[("base", .str base), ("prefix", .str pfx),
                      ("suffix", .str suffix), ("parts", parts),
                      ("alias", aliasm), ("step", .str "start")]
  sp ctx "spec" spec
  let method ← prepareMethod ctx
  sp spec "method" (.str method)
  -- Only an absent set, which a hand-built context alone has, allows all.
  if !(← SdkOption.allows (← SdkOption.entryValue ctx SdkOption.derivedAllowmethod) method) then
    let allowm ← SdkOption.allowText (← SdkOption.option ctx "allow.method")
    let e ← mkErr "spec_method_allow"
      s!"Method \"{method}\" not allowed by SDK option {SdkOption.path "allow.method"} value: \"{allowm}\""
    return (.noval, some e)
  sp spec "path" (.str (← preparePath ctx))
  sp spec "params" (← prepareParams ctx)
  sp spec "query" (← prepareQuery ctx)
  let headers ← prepareHeaders ctx
  sp spec "headers" headers
  if (← gpS point "kind") == "graphql" then do
    -- GraphQL addresses one endpoint: no path parts, no query string, and the
    -- body carries the operation. prepareBody is skipped deliberately — it
    -- only emits a body for data-input ops, whereas every GraphQL op posts
    -- one, including load/list/remove.
    sp spec "body" (← graphqlBody ctx)
    sp spec "path" (.str "")
    -- prepareQuery already copied the op's match arguments into the query
    -- string. Those same values are bound as operation variables, so leaving
    -- them would send /graphql?id=i1.
    sp spec "query" (← emptyMap)
    sp headers "content-type" (.str graphqlContentType)
  else do
    let body ← prepareBody ctx
    if !(isNov body) then sp spec "body" body
  let explain ← gp (← gp ctx "ctrl") "explain"
  if isMapV explain then sp explain "spec" spec
  -- Whatever prepareAuth sets in the query, under whichever name, is a
  -- credential, and so is what the caller sends under a scheme's name.
  let before ← mapEntriesOf (← gp spec "query")
  let out ← prepareAuth ctx
  let after ← mapEntriesOf (← gp spec "query")
  let names ← credentialNames ctx
  let changed (e : String × Value) : Bool := match before.find? (·.1 == e.1) with
    | some old => !(old.2 == e.2)
    | none => true
  let authq := after.filter (fun e => changed e || names.contains (placed "query" e.1))
  sp spec "authquery" (← newList (authq.map (fun e => Value.str e.1)))
  pure out

def queryDelimiter : String → String
  | "spaceDelimited" => "%20"
  | "pipeDelimited" => "%7C"
  | "tabDelimited" => "%09"
  | _ => ","

/-- Whether a value is a list that holds no list or map. -/
def isFlat (val : Value) : SIO Bool := do
  match val with
  | .list i => pure (!((← listItems i).any fun item => isnode item))
  | _ => pure false

/-- A value as the pairs that brackets send: a map's under each name, a list's
    under [] where every item is plain, else under its position. A null sends
    nothing, nor does a function, and a value that holds itself stays one. -/
partial def deepPairs (name : String) (val : Value) : SIO (Array (String × Value)) := do
  if isNullish val || isfunc val then return #[]
  if !(isnode val) || (← hasCycle val) then return #[(name, val)]
  let flat ← isFlat val
  let mut held ← mapEntriesOf val
  for item in (← listItemsOf val) do
    held := held.push (if flat then "" else toString held.size, item)
  let mut out : Array (String × Value) := #[]
  for (place, item) in held do
    out := out ++ (← deepPairs (name ++ "[" ++ place ++ "]") item)
  pure out

/-- What a name of a deepObject's map holds: a list of plain values is one text,
    with commas, and a null an empty one. -/
def deepHeld (val : Value) : SIO Value := do
  if isNullish val then return .str ""
  if !(← isFlat val) then return val
  let texts ← simpleItems val
  pure (if texts.isEmpty then .noval else .str (",".intercalate texts.toList))

/-- A query value as its parameter's style and explode send it, where OpenAPI's
    default is form and exploded. An empty list or map sends nothing. -/
def queryPairs (point : Value) (key : String) (val : Value) : SIO (Array String) := do
  let esc (v : Value) : SIO String := do
    match v with
    | .null | .noval => pure ""
    | _ => escurlS (← wireText v)
  let entries : Option (Array (Option String × Value)) ← match val with
    | .list i => do
      let items ← listItems i
      pure (some (items.map fun v => ((none : Option String), v)))
    | .map _ => do
      let mut out : Array (Option String × Value) := #[]
      for k in (← keysof val) do
        out := out.push (some k, (← gp val k))
      pure (some out)
    | _ => pure none
  match entries with
  | none => pure #[(← escurlS key) ++ "=" ++ (← esc val)]
  | some es => do
    let defs ← argDefs point "query"
    let mut arg : Value := .noval
    for field in #["orig", "name"] do
      for d in defs do
        if isNov arg && isMapV d && (← gpS d field) == key then arg := d
    let styleV ← gp arg "style"
    let explodeV ← gp arg "explode"
    let style := match styleV with | .str s => s | _ => "form"
    let explode := match explodeV with | .bool b => b | _ => style == "form"
    let mut pairs : Array String := #[]
    if style == "deepObject" then
      let mut held : Array (String × Value) := #[]
      if isMapV val then
        for (k, v) in es do
          held := held ++ (← deepPairs (key ++ "[" ++ k.getD "" ++ "]") (← deepHeld v))
      else held ← deepPairs key val
      for (name, v) in held do
        pairs := pairs.push ((← escurlS name) ++ "=" ++ (← esc v))
      return pairs
    let mut parts : Array String := #[]
    for (k, v) in es do
      let name := k.getD key
      let ev ← esc v
      if explode then
        pairs := pairs.push ((← escurlS name) ++ "=" ++ ev)
      else
        if let some n := k then
          parts := parts.push (← escurlS n)
        parts := parts.push ev
    if !parts.isEmpty then
      pairs := pairs.push ((← escurlS key) ++ "=" ++ (queryDelimiter style).intercalate parts.toList)
    pure pairs

/-- An origin with nothing after its host. -/
def hostAlone (url : String) : Bool :=
  match url.splitOn "://" with
  | scheme :: rest@(_ :: _) =>
    scheme != "" && !(("://".intercalate rest).toList.any fun c => c == '/' || c == '?' || c == '#')
  | _ => false

/-- base/prefix/path/suffix joined, `{param}` substituted, query appended. -/
def makeUrl (ctx : Value) : SIO (Value × Option Value) := do
  let specV ← gp ctx "spec"
  match specV with
  | .map _ => do
    let base ← gpS specV "base"
    let pfx ← gpS specV "prefix"
    let path ← gpS specV "path"
    let suffix ← gpS specV "suffix"
    let followed := truthy (← gp specV "followed")
    let (route, pathq, pathf) := partUrl path
    let mut tail := pathq ++ pathf
    -- joinurl merges a // that a path's own query or a followed link holds,
    -- and where the base has no origin, a path that starts with // names a host.
    let mut url ← if followed then
        let lead := (route.toList.takeWhile (· == '/')).length
        pure (base ++ "/" ++ String.ofList (route.toList.drop (if base == "" then lead else min 1 lead)))
      else joinurl (← newList #[.str base, .str pfx, .str route, .str suffix])
    -- A route that ends in a slash keeps it. A followed link keeps its own
    -- ending, whatever the route's. A host with no path takes one.
    let point ← gp ctx "point"
    let orig ← if followed then pure "" else gpS point "orig"
    if ((partUrl orig).1.endsWith "/" || route.endsWith "/") && suffix == "" && !url.endsWith "/" then
      url := url ++ "/"
    if hostAlone url then url := url ++ "/"
    let resmatch ← emptyMap
    let params ← gp specV "params"
    for k in (← keysof params) do
      let v ← gp params k
      let sent ← (← simpleItems v).mapM escurlS
      if !sent.isEmpty then do
        let text := ",".intercalate sent.toList
        let place := "{" ++ k ++ "}"
        -- A whole . or .. in the route is a dot segment, which moves the request to another one.
        if (text == "." || text == "..") && (url.splitOn place).length > 1 then
          let e ← mkErr "url_param_invalid"
            ("URL path parameter " ++ k ++ " cannot be \"" ++ text ++ "\".")
          return (.str "", some e)
        sp resmatch k v
        url := url.replace place text
        tail := tail.replace place text
    -- A placeholder left in the route would send the request to the wrong route.
    -- The base's own placeholders are server variables, resolved with the options.
    let base' := (base.toList.reverse.dropWhile (· == '/')).reverse
    let chars := url.toList
    let unbased := if base'.isPrefixOf chars then chars.drop base'.length else chars
    let unfilled := placeholders (unbased ++ tail.toList)
    if !unfilled.isEmpty then
      let e ← mkErr "url_param_missing"
        ("URL path has no value for " ++ ", ".intercalate unfilled ++ ".")
      return (.str "", some e)
    let query ← gp specV "query"
    -- Sent with the request, never recorded as the entity's match.
    let authq := (← listItemsOf (← gp specV "authquery")).map vs
    let (_, own, fragment) := partUrl tail
    url := url ++ own
    let mut qsep := if own == "" then "?"
      else if own.endsWith "?" || own.endsWith "&" then "" else "&"
    for k in (← keysof query) do
      let v ← gp query k
      if !(isNov v) then do
        if !(authq.contains k) then sp resmatch k v
        -- A followed link's names go out as it holds them, declared or not.
        for pair in (← queryPairs (if followed then .noval else point) k v) do
          url := url ++ qsep ++ pair
          qsep := "&"
    let resultV ← gp ctx "result"
    match resultV with
    | .map _ => sp resultV "resmatch" resmatch
    | _ => pure ()
    pure (.str (url ++ fragment), none)
  | _ => do
    let e ← mkErr "url_no_spec" "Expected context spec property to be defined."
    pure (.str "", some e)

/-- Prepare the transport call: the response/result carriers must exist. -/
def makeRequest (ctx : Value) : SIO (Value × Option Value) := do
  let specV ← gp ctx "spec"
  match specV with
  | .map _ => sp specV "step" (.str "request")
  | _ => pure ()
  let _ ← gpMap ctx "response"
  let _ ← gpMap ctx "result"
  pure ((← gp ctx "response"), none)

/-- The initial result carrier the pipeline fills in. -/
def makeResult (ctx : Value) : SIO Value := do
  let resmatch ← emptyMap
  let res ← newMap #[("ok", .bool false), ("status", .num (-1.0)),
                     ("statusText", .str ""), ("resmatch", resmatch)]
  sp ctx "result" res
  pure res

/-- How many path segments a point has, and whether its path ends in a
    parameter. A record route ends in the record's identifier (/boards/{id});
    a cross-reference that also returns the entity ends in the relationship's
    name (/posts/{id}/author). That, then fewest segments, is what tells the
    entity's own route from a cross-reference. The same rule runs at
    generation time, in helpers/opShape.ts — both sides must move together. -/
def pointShape (pt : Value) : SIO (Nat × Bool) := do
  match (← gp pt "parts") with
  | .list i =>
    let items ← listItems i
    if items.size == 0 then pure (0, false)
    else pure (items.size, (vs items[items.size - 1]!).startsWith "{")
  | _ => pure (0, false)

/-- The names of a point's path parameters, from its args.params. -/
def pointParamNames (point : Value) : SIO (Array String) := do
  let mut out : Array String := #[]
  match (← gp (← gp point "args") "params") with
  | .list i =>
    for pd in (← listItems i) do
      let nm ← match pd with
        | .str s => pure s
        | _ => gpS pd "name"
      if nm != "" then out := out.push nm
  | _ => pure ()
  pure out

/-- How many of a point's path parameters the call's own argument names,
    under the parameter's name or the point's alias for it. -/
def namedParams (reqsel point : Value) (pnames : Array String) : SIO Int := do
  let aliasV ← gp point "alias"
  let mut count : Int := 0
  for nm in pnames do
    let akey ← match aliasV with
      | .map _ => gpS aliasV nm
      | _ => pure ""
    if !(isNov (← gp reqsel nm)) || (akey != "" && !(isNov (← gp reqsel akey))) then
      count := count + 1
  pure count

/-- The entity's own route among `points`: the one ending in a parameter,
    then the one with the fewest segments; the first of equals. -/
def ownPoint (points : Array Value) : SIO Value := do
  let mut best := points[0]!
  for cand in points do
    let (candLen, candTerm) ← pointShape cand
    let (bestLen, bestTerm) ← pointShape best
    if (if candTerm != bestTerm then candTerm else candLen < bestLen) then
      best := cand
  pure best

/-- The parameter name a path part holds, where the part is a whole
    placeholder. -/
def placeholderName (part : String) : Option String :=
  match part.toList with
  | '{' :: rest =>
    match rest.reverse with
    | '}' :: inner =>
      if inner.isEmpty || inner.any (fun c => c == '{' || c == '}' || c == '/') then none
      else some (String.ofList inner.reverse)
    | _ => none
  | _ => none

/-- The path parameters of a point that neither the call nor the entity gives
    a value for, looked up as prepareParams looks them up. -/
def unfilledParams (ctx point : Value) : SIO (Array String) := do
  let mut missing : Array String := #[]
  match (← gp point "parts") with
  | .list i =>
    for part in (← listItems i) do
      if let some name := placeholderName (vs part) then
        if isNov (← paramValue ctx point name) then missing := missing.push name
  | _ => pure ()
  pure missing

/-- Whether the call or its entity holds a select.exist key of a point: one of
    the point's path parameters wherever param would find it, any other key in
    the call's argument or the entity's selector. -/
def pointPresent (ctx reqsel statesel point : Value) (key : String) : SIO Bool := do
  if (← pointParamNames point).contains key then
    pure !(isNov (← paramValue ctx point key))
  else
    pure (!(isNov (← gp reqsel key)) || !(isNov (← gp statesel key)))

/-- Whether the call gives what another point asks for beyond all this one
    does. -/
def pointOutdone (ctx reqsel point : Value) : SIO Bool := do
  match (← gp (← gp point "select") "unless") with
  | .list i =>
    (← listItems i).anyM fun names => do
      match names with
      | .list j => (← listItems j).allM fun key => pointPresent ctx reqsel .noval point (vs key)
      | _ => pure false
  | _ => pure false

/-- The fields the points' select.exist lists that neither the call nor the
    entity holds, each named once. -/
def absentFields (ctx reqsel statesel : Value) (points : Array Value) : SIO (Array String) := do
  let mut missing : Array String := #[]
  for cand in points do
    match (← gp (← gp cand "select") "exist") with
    | .list i =>
      for ek in (← listItems i) do
        let k := vs ek
        if !(← pointPresent ctx reqsel statesel cand k) && !missing.contains k then
          missing := missing.push k
    | _ => pure ()
  pure missing

/-- The custom action a call names: `$action` in its own request argument. -/
def opAction (ctx : Value) : SIO String := do
  let op ← gp ctx "op"
  let req ← gp ctx (if (← gpS op "input") == "data" then "reqdata" else "reqmatch")
  match (← gp req "$action") with
  | .str a => pure a
  | _ => pure ""

/-- The keys an operation is looked up by, most specific first:
    `<entity>.<op>:<action>`, `<entity>.<op>`, `<op>`, `*`. -/
def opKeys (ctx : Value) : SIO (Array String) := do
  let op ← gp ctx "op"
  let name0 ← gpS op "name"
  let name := if name0 == "" then "_" else name0
  let entity ← gpS op "entity"
  let base := (if entity == "" then "_" else entity) ++ "." ++ name
  let action ← opAction ctx
  pure (if action == "" then #[base, name, "*"] else #[base ++ ":" ++ action, base, name, "*"])

/-- The name a call is filed under: its first key, with the action cleaned as
    the field `action` of a record, so a key name masks it as a value would. -/
def opFileKey (ctx : Value) : SIO String := do
  let action ← opAction ctx
  let keys ← opKeys ctx
  if action == "" then return keys[0]!
  let cleaned ← gp (← clean ctx (← newMap #[("action", .str action)])) "action"
  pure (keys[1]! ++ ":" ++ (match cleaned with | .str c => c | _ => action))

/-- Select the endpoint for this operation: the single point if the call's
    `$action` agrees with its own, else the one whose `select.exist` keys are
    all present, whose `$action` agrees and whose path the call names most
    closely, else the entity's own route among the points without an action
    that the call can fill. An op `options.allow.op` does not name is refused
    before any endpoint is resolved, and a call no endpoint can serve is
    refused, naming what it lacks. -/
def makePoint (ctx : Value) : SIO Value := do
  let op ← gp ctx "op"
  let opname ← gpS op "name"
  let allowed ← SdkOption.entryValue ctx SdkOption.derivedAllowop
  if !(← (← opKeys ctx).anyM (fun key => SdkOption.allows allowed key)) then
    let allowv ← SdkOption.allowText (← SdkOption.option ctx "allow.op")
    let action ← opAction ctx
    let named := if action == "" then opname else opname ++ ":" ++ action
    return (← mkErr "point_op_allow"
      s!"Operation \"{named}\" not allowed by SDK option {SdkOption.path "allow.op"} value: \"{allowv}\"")
  let input0 ← gpS op "input"
  let input := if input0 == "" then "match" else input0
  -- The call's own arguments, then the entity's current state. `$action` is
  -- only ever an argument, so it is read from the first alone.
  let reqsel ← gp ctx ("req" ++ input)
  let statesel ← gp ctx input
  let action ← gp reqsel "$action"
  let pts ← match (← gp op "points") with
    | .list i => listItems i
    | _ => pure #[]
  -- A lone point still needs the call's action to agree with its own; the
  -- selection below refuses a mismatch either way.
  let loneAction ← if pts.size == 1 then do gp (← gp pts[0]! "select") "$action"
    else pure .noval
  if pts.size == 0 then
    return (← mkErr "point_no_points"
      s!"Operation \"{opname}\" has no endpoint definitions.")
  if pts.size == 1 && loneAction == action then do
    sp ctx "point" (pts[0]!)
    return pts[0]!
  -- Of the points the call satisfies, the one whose path it names most
  -- closely; the first of equals.
  let mut chosen : Value := .noval
  let mut bestScore : Int := -1
  for pt in pts do
    let sel ← gp pt "select"
    let mut ok := true
    match (← gp sel "exist") with
    | .list i =>
      for ek in (← listItems i) do
        if !(← pointPresent ctx reqsel statesel pt (vs ek)) then ok := false
    | _ => pure ()
    if ok && ((← gp sel "$action") == action) && !(← pointOutdone ctx reqsel pt) then
      let score ← namedParams reqsel pt (← pointParamNames pt)
      if bestScore < score then
        chosen := pt
        bestScore := score
  if isNov chosen then
    if !(isNov action) then
      let mut acting : Array Value := #[]
      for cand in pts do
        if (← gp (← gp cand "select") "$action") == action then acting := acting.push cand
      if acting.size == 0 then
        return (← mkErr "point_action_invalid"
          s!"Operation \"{opname}\" action \"{← jsString action}\" is not valid.")
      let missing := ", ".intercalate (← absentFields ctx reqsel statesel acting).toList
      return (← mkErr "point_no_match"
        (s!"Operation \"{opname}\" action \"{← jsString action}\" has no endpoint whose " ++
          s!"required fields are all given (missing: {missing})."))
    -- A call without an action falls back to a point without one, as
    -- generation does, and only to a route the call can fill.
    let mut plain : Array Value := #[]
    for cand in pts do
      if isNov (← gp (← gp cand "select") "$action") then plain := plain.push cand
    if plain.size == 0 then
      return (← mkErr "point_action_required"
        s!"Operation \"{opname}\" has only action endpoints; pass $action to choose one.")
    let mut fillable : Array Value := #[]
    for cand in plain do
      if (← unfilledParams ctx cand).size == 0 then fillable := fillable.push cand
    if fillable.size == 0 then
      let missing := ", ".intercalate (← unfilledParams ctx (← ownPoint plain)).toList
      return (← mkErr "point_no_match"
        (s!"Operation \"{opname}\" has no endpoint whose path parameters are all " ++
          s!"given (missing: {missing})."))
    chosen ← ownPoint fillable
  sp ctx "point" chosen
  pure chosen

/-- A server may refuse a content type without a body. None does for a GET or a
    HEAD, which keep the client's, and a call that passes a type itself keeps it. -/
def dropUnusedType (ctx specV : Value) : SIO Unit := do
  if isNullish (← gp specV "body") && !(#["GET", "HEAD"].contains (← gpS specV "method")) then
    if !((← ownNames ctx).contains (placed "header" "content-type")) then
      dropHeaders (← gp specV "headers") #["content-type"]

/-- The transport payload: method, headers and (for data ops) the body. -/
def makeFetchDef (ctx : Value) : SIO Value := do
  let specV ← gp ctx "spec"
  dropUnusedType ctx specV
  let method ← gpS specV "method"
  let headers ← asMap (← gp specV "headers")
  let out ← newMap #[("method", .str method), ("headers", headers)]
  let body ← gp specV "body"
  if !(isNov body) then sp out "body" body
  pure out

/-- The transport step. In test mode the client answers from its own store, so
    this is only reached for live calls; the concrete send is injected by the
    runtime (SdkRuntime.curlFetch) to keep this layer transport-agnostic. -/
def fetcher (ctx : Value) (url : String) (fetchdef : Value) : SIO Value := do
  let out ← emptyMap
  sp out "url" (.str url)
  sp out "fetchdef" fetchdef
  sp ctx "fetch" out
  pure out

-- ---------------------------------------------------------------------------
-- features
-- ---------------------------------------------------------------------------

/-- The client's ordered feature list. -/
def featureList (client : Value) : SIO Value := do
  match (← gp client "features") with
  | .list i => pure (Value.list i)
  | _ => do
    let l ← emptyList
    sp client "features" l
    pure l

/-- Add a feature, honouring `__before__` / `__after__` / `__replace__`
    placement against the named feature (append by default). -/
def featureAdd (client : Value) (feat : Value) : SIO Unit := do
  let feats ← featureList client
  let items ← match feats with
    | .list i => listItems i
    | _ => pure #[]
  let nm ← gpS feat "name"
  let before ← gpS feat "__before__"
  let after ← gpS feat "__after__"
  let replace ← gpS feat "__replace__"
  let mut out : Array Value := #[]
  let mut placed := false
  for f in items do
    let fn ← gpS f "name"
    if replace != "" && fn == replace then
      out := out.push feat
      placed := true
    else if before != "" && fn == before then
      out := out.push feat
      out := out.push f
      placed := true
    else if after != "" && fn == after then
      out := out.push f
      out := out.push feat
      placed := true
    else if fn == nm then
      out := out.push feat
      placed := true
    else
      out := out.push f
  if !placed then out := out.push feat
  sp client "features" (← newList out)

/-- Initialise every active feature (idempotent: marks `inited`). -/
def featureInit (client : Value) (ctx : Value) : SIO Unit := do
  let feats ← featureList client
  match feats with
  | .list i =>
    for f in (← listItems i) do
      if truthy (← gp f "active") && !(truthy (← gp f "inited")) then do
        sp f "inited" (.bool true)
        sp f "ctx" ctx
  | _ => pure ()

/-- Dispatch a pipeline stage to every active feature that defines the hook. -/
def featureHook (client : Value) (stage : String) (ctx : Value) : SIO Unit := do
  let feats ← featureList client
  match feats with
  | .list i =>
    for f in (← listItems i) do
      if truthy (← gp f "active") then do
        let hooks ← gp f "hooks"
        let h ← gp hooks stage
        match h with
        | .func fid => do
          let inj ← getDummyInj
          let _ ← callFunc fid inj ctx stage ctx
          pure ()
        | _ => pure ()
  | _ => pure ()

/-- Fold the transport response into the result (basic/headers/body/resform). -/
def makeResponse (ctx : Value) : SIO (Value × Option Value) := do
  let specV ← gp ctx "spec"
  let responseV ← gp ctx "response"
  let resultV ← gp ctx "result"
  match specV, responseV, resultV with
  | .map _, .map _, .map _ => do
    sp specV "step" (.str "response")
    resultBasic ctx
    resultHeaders ctx
    resultBody ctx
    -- GraphQL reports failures as a top-level `errors` array under HTTP 200,
    -- so resultBasic's status check never sees them. Lift them here, before
    -- the response transform tries to unwrap data that is not there.
    let _ ← graphqlErrors ctx
    let _ ← transformResponse ctx
    let errv ← gp resultV "err"
    if !(← isErrV errv) then sp resultV "ok" (.bool true)
    pure (responseV, none)
  | _, _, _ => pure (.noval, none)

end SdkUtility
