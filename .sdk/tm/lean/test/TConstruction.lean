/- ProjectName SDK construction test.

   A client built with no credential, outside test mode, as this SDK's config
   describes it: created, with its one request carrying none, unless the
   project requires the credential, when construction is refused. -/

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import SdkFeatures
import SdkClient

open VoxgigStruct

initialize npass : IO.Ref Nat ← IO.mkRef 0
initialize nfail : IO.Ref Nat ← IO.mkRef 0

def gp := SdkUtility.gp
def gpS := SdkUtility.gpS

def ensure (cond : Bool) (msg : String) : SIO Unit := do
  unless cond do throw (IO.userError msg)

def hasSub (hay needle : String) : Bool := 1 < (hay.splitOn needle).length

def names (v : Value) : SIO (Array String) := do
  match v with
  | .list i => pure ((← listItems i).filterMap fun | .str n => some n | _ => none)
  | _ => pure #[]

-- A base of its own, so no server variable is needed.
def keylessBase : String := "https://keyless.example.test"

def answer (status : Float) (text : String) : SIO (Value × Option Value) := do
  let resp ← newMap #[("status", .num status), ("statusText", .str text),
    ("body", ← emptyMap), ("headers", ← newMap #[("content-type", .str "application/json")])]
  pure (resp, none)

/-- A `list` over a point of its own, through every stage an operation takes,
    with its failure kept on the call's context rather than thrown. -/
def listCall (client : Value) : SIO Value := do
  let ctrl ← newMap #[("throw", .bool false)]
  let ctx ← SdkRuntime.opContext client "keyless" "list" (← emptyMap) (← emptyMap) ctrl
  let point ← SdkJson.jsonRead r#"{"kind": "http", "method": "GET", "parts": ["keyless"],
    "args": {}, "select": {}, "transform": {"req": "`reqdata`", "res": "`body`"}}"#
  SdkUtility.sp (← gp ctx "out") "point" point
  let _ ← SdkRuntime.runOpStages client ctx (← IO.mkRef false)
  pure ctx

def keyless (config : Value) (credential : Array String) : SIO Unit := do
  let calls ← IO.mkRef (#[] : Array (String × Value))
  let stub : SdkFeature.Fetcher := fun _ u f => do
    calls.modify (·.push (u, f))
    answer 200.0 "OK"
  let opts ← newMap #[("base", .str keylessBase)]

  if !credential.isEmpty then
    let msg ← try
        let _ ← SdkRuntime.mkClientWith opts SdkConfig.configJson stub
        pure ""
      catch e => pure (toString e)
    ensure (msg != "") "a client with no credential was created"
    for n in credential do ensure (hasSub msg n) s!"{n}: {msg}"
    ensure (hasSub msg "(\"auth\", .null)") msg
    ensure ((← calls.get).isEmpty) "a request was sent"
    IO.println ("keyless: refused without " ++ ", ".intercalate credential.toList)
    return

  let client ← SdkRuntime.mkClientWith opts SdkConfig.configJson stub
  let result ← gp (← listCall client) "result"
  ensure (SdkUtility.truthy (← gp result "ok"))
    s!"the request failed: {← gpS (← gp result "err") "message"}"
  let sent ← calls.get
  ensure (1 == sent.size) s!"requests: {sent.size}"
  let (url, fd) := sent[0]!
  let auth ← gp (← gp config "options") "auth"
  let given ← gpS auth "name"
  let place := match (← gpS auth "in").toLower with
    | "" => "header"
    | p => p
  let headers ← gp fd "headers"
  let mut seen : Array (String × String) := #[]
  if SdkUtility.isMapV headers then
    for k in (← keysof headers) do
      match (← gp headers k) with
      | .str v => seen := seen.push (k.toLower, v)
      | _ => pure ()
  let shown := s!"{url} {seen}"
  let named := if "header" == place && given != "" then #[given.toLower] else #[]
  for h in #["authorization", "cookie"] ++ named do
    ensure (!(seen.any (·.1 == h))) s!"{h} was sent: {shown}"
  let scheme (v : String) := ((v.toLower.splitOn " ").headD "")
  ensure (!(seen.any fun (_, v) => scheme v == "basic" || scheme v == "bearer"))
    s!"a credential header was sent: {shown}"
  if "query" == place && given != "" then
    ensure (!(hasSub url ("?" ++ given ++ "=")) && !(hasSub url ("&" ++ given ++ "=")))
      s!"the credential parameter was sent: {shown}"
  IO.println "keyless: sent 1 request, no credential"

def run (name : String) (act : SIO Unit) : SIO Unit := do
  try
    act
    npass.modify (· + 1)
  catch e =>
    nfail.modify (· + 1)
    IO.println s!"FAIL - {name}: {e}"

def main : IO UInt32 := do
  let sctx ← mkCtx
  let go : SIO Unit := do
    let config ← SdkJson.jsonRead SdkConfig.configJson
    let credential ← names (← gp config "credential")
    let mut keyed := false
    for n in #["apikey", "secret"] do
      if (← gpS (← gp config "options") n) != "" then keyed := true
    if keyed then
      IO.println "keyless: skipped, this SDK's config sets a credential"
    else
      run "keyless" (keyless config credential)
  go.run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println ""
  IO.println s!"construction: PASS {p}  FAIL {f}"
  if f > 0 then return 1 else return 0
