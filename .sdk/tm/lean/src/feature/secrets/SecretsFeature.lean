/- ProjectName SDK secrets feature: the API credential through a vendored
   @voxgig/sekreto provider chain, and the access-token exchange some APIs
   require on top of it. The lean port of tm/go/feature/secrets_feature.go -
   same contract, seam for seam, in this target's idiom.

   The options the client's set binds keep exactly their meaning: explicit
   credentials given in code. This feature makes them ONE SOURCE among several
   rather than the only one: when active, each credential is resolved through
   a sekreto chain in which the explicit options (when set) are the FIRST
   provider - a store named `options`, holding each value under its record's
   own name - so an explicit value always wins, by sekreto's own first-hit
   rule rather than by special-case logic.
   The chain is asked once for each record the set reads.

   WHERE THE SEAM IS. lean has ONE wire path: every entity operation crosses
   `SdkRuntime.runOp`, which builds the request and hands it to the client's
   fetcher chain (there is no raw direct()/graphql() client method - graphql
   is a point kind inside the pipeline). So this feature wraps the transport
   (`setFetcher`), exactly as go does, and resolves THERE: the wrapper is the
   sole writer of each chain-resolved credential (prepareAuth wrote them from
   the set's options; the wrapper rewrites each from the resolved value with
   the same construction, and none where auth is switched off), and nothing
   is ever written back into the shared options map.

   MISS vs ERROR (sekreto's invariant): a provider MISS falls through - the
   op proceeds, unauthenticated if nothing else supplies a credential. A
   provider ERROR must FAIL the op: a broken vault never degrades into an
   unauthenticated request. The wrapper REFUSES TO SEND while the chain
   could not be built (a construction failure, or a malformed `providers`
   entry - never dropped, never shortened) and while the last resolution
   stands failed. Fail-closed at the one seam every request must pass, and
   WRAPPED BEFORE BUILT, so an init failure is closed rather than open.

   EXCHANGE: what the chain resolves is then a REFRESH token, which refreshes a
   short-lived ACCESS token from `exchange.path` (relative to options.base),
   or from `exchange.url` when that names the token endpoint itself. Under
   `exchange.grant: 'client_credentials'` the chain resolves `client.id` and
   `client.secret` instead, and the refresh is the OAuth client credentials
   grant: a form body carrying `client.scope`, the pair as HTTP Basic. The
   access token is what every request carries; a response status in
   `exchange.statuses` (401) refreshes it and retries the same request once,
   and a token given with `expires_in` is refreshed again a minute before it
   expires. The refresh goes through the client's base transport, beneath
   every wrapper, so the GET-only guard holds and its refusal is the
   operation's error; it is bounded at 30 seconds and follows no redirect
   unless `exchange.redirect` is 'same-origin'. Test mode refreshes nothing and
   answers with the deterministic `"test-" ++ exchange.response`.

   Concurrency is far simpler than go's: SIO is single-threaded, so the
   mutex, the shared in-flight resolution and the shared refresh collapse
   to plain IO.Refs. -/

import VoxgigStruct
import SdkJson
import SdkUtility
import SdkFeature
import Sekreto
-- #SecretsPluginImports

open VoxgigStruct
open SdkFeature

namespace SecretsFeature

def gp := SdkUtility.gp
def sp := SdkUtility.sp
def gpS := SdkUtility.gpS

/-- The plugin DEFINITIONS the model selected for this feature - the
    `def: lean:` entries of the active plugin groups, filled by Main_lean
    (Config_go's core.FeaturePlugins, one language over). Upstream sekreto's
    contract since the registry was retired: a kind not passed in `plugins`
    is unknown to this Sekreto, so the model's choice of plugin groups IS
    the SDK's provider vocabulary. Empty when no group is on: the four
    built-in kinds (env, memory, dotenv, file) are always there. -/
def featurePlugins : List Plugin.Definition := [
  -- #SecretsPluginDefs
  ]

/-- The values given in code, each under its record's own name: two records
    that meet as environment names keep a value each. -/
def givenKind : String := "options"

def givenPlugin (given : Sekreto.Pairs String) : Plugin.Definition :=
  Sekreto.providerplugin givenKind fun _ =>
    pure { lookup := fun name => pure (Sekreto.Pairs.find? given name), describe := givenKind }

/-- The exchange, normalised once at init. -/
structure Exchange where
  grant : String
  path : String
  url : String
  method : String
  request : String
  response : String
  scope : String
  statuses : Array Float
  retries : Nat
  redirect : String

def GRANT_CLIENT : String := "client_credentials"

-- An env store holds these as CLIENT_ID and CLIENT_SECRET.
def CLIENT_ID : String := "client.id"
def CLIENT_SECRET : String := "client.secret"

/-- The refresh's own bound, in milliseconds: the timeout feature's wrapper is
    above it. -/
def EXCHANGE_TIMEOUT : Float := 30000.0

def REDIRECT_MAX : Nat := 5

/-- A 307 or 308 that stays on the exchange's own origin: where to ask
    again. A 301, 302 or 303 would drop the token from the request. -/
def moved (url cur : String) (res : Value) : SIO (Option String) := do
  let st := match (← gp res "status") with
    | .num n => n
    | _ => 0.0
  if st != 307.0 && st != 308.0 then return none
  let loc := SdkUtility.vs (← headerCI (← gp res "headers") "location")
  if loc == "" then return none
  let next := resolveLink loc cur
  let full := if hasScheme next then next else originOf cur ++ next
  return (if urlOrigin full == urlOrigin url then some full else none)

/-- When a refreshed token is renewed, on the `nowMs` clock: a minute early, as
    sekreto renews its own tokens, and never within a second of the refresh.
    0, never, when the response gives no `expires_in`. -/
def expiry (expires : Value) : SIO Float := do
  let secs := match expires with
    | .num n => n
    | .str s => (s.trimAscii.toString.toNat?.map Nat.toFloat).getD 0.0
    | _ => 0.0
  if !(secs > 0.0) then return 0.0
  let early := secs - 60.0
  return (← nowMs) + (if early < 1.0 then 1.0 else early) * 1000.0

/-- The refresh token an answer gives in place of the one sent, by the name that
    one had, else `refresh_token`. An exchange can also send a key or a password,
    which it is asked with again whatever the answer holds. -/
def reissued (x : Exchange) (answer : Value) : SIO (Option String) := do
  if (x.request.toLower.splitOn "refresh").length < 2 then return none
  for name in [x.request, "refresh_token"] do
    let next ← if name == x.response then pure "" else gpS answer name
    if next != "" then return some next
  return none

/-- A value as the form codec writes it: that codec ships only with a model
    whose points send a form body, and the grant is chosen at run time. -/
def formPart (value : String) : String := Id.run do
  let bytes := value.toUTF8
  let mut out := ""
  for i in [0 : bytes.size] do
    let b := bytes[i]!
    let c := Char.ofNat b.toNat
    if c.isAlphanum || c == '*' || c == '-' || c == '.' || c == '_' then
      out := out.push c
    else if b == 32 then
      out := out.push '+'
    else
      let h := (String.ofList (Nat.toDigits 16 b.toNat)).toUpper
      out := out ++ "%" ++ (if h.length < 2 then "0" ++ h else h)
  return out

-- ---------------------------------------------------------------------------
-- option readers
-- ---------------------------------------------------------------------------

def optBool (opts : Value) (k : String) (d : Bool) : SIO Bool := do
  match (← gp opts k) with
  | .bool b => pure b
  | _ => pure d

def optNumList (opts : Value) (k : String) (d : Array Float) : SIO (Array Float) := do
  match (← gp opts k) with
  | .list i =>
    let its ← listItems i
    let nums := its.filterMap (fun v => match v with | .num n => some n | _ => none)
    pure (if nums.isEmpty then d else nums)
  | _ => pure d

/-- `s` without its trailing `/`s, and without its leading ones: the base
    and the token path are joined with exactly one. -/
partial def trimEndSlashes (s : String) : String :=
  if s.endsWith "/" then trimEndSlashes (Sekreto.dropsuffix s "/") else s

partial def trimStartSlashes (s : String) : String :=
  if s.startsWith "/" then trimStartSlashes (s.drop 1).toString else s

/-- A value, for a refusal message. Never a credential: this is only ever
    applied to a `providers` entry that is NOT a spec. -/
def render (v : Value) : SIO String := do
  match v with
  | .str s => pure s
  | .num n => pure (toString n)
  | .bool b => pure (toString b)
  | .null => pure "null"
  | .noval => pure "undefined"
  | _ => jsonify v

/-- A `providers` entry, as sekreto's declarative ProviderSpec: every field
    the spec knows, read by its own name. Unknown keys are ignored, as every
    port's `specof` ignores them. -/
def specOfValue (v : Value) : SIO Sekreto.ProviderSpec := do
  let f := fun (k : String) => gpS v k
  let valuesV ← gp v "values"
  let mut values : Sekreto.Pairs String := []
  match valuesV with
  | .map _ =>
    for k in (← keysof valuesV) do
      values := values ++ [(k, SdkUtility.vs (← gp valuesV k))]
  | _ => pure ()
  let kv ← match (← gp v "kv") with
    | .num n => pure (some (fToInt n).toNat)
    | _ => pure none
  let authV ← gp v "auth"
  let auth ← match authV with
    | .map _ => pure (some ({
        method := ← gpS authV "method", mount := ← gpS authV "mount",
        role := ← gpS authV "role", jwt := ← gpS authV "jwt",
        jwtfile := ← gpS authV "jwtfile", roleid := ← gpS authV "roleid",
        secretid := ← gpS authV "secretid" } : Sekreto.AuthSpec))
    | _ => pure none
  pure {
    kind := ← f "kind", name := ← f "name", «prefix» := ← f "prefix",
    file := ← f "file", values := values, dir := ← f "dir",
    addr := ← f "addr", token := ← f "token", mount := ← f "mount",
    kv := kv, vaultnamespace := ← f "vaultnamespace", auth := auth,
    command := ← f "command", profile := ← f "profile", backend := ← f "backend",
    reason := ← f "reason", «namespace» := ← f "namespace", home := ← f "home",
    region := ← f "region", keyid := ← f "keyid", secret := ← f "secret",
    session := ← f "session", project := ← f "project", vault := ← f "vault",
    tenant := ← f "tenant", clientid := ← f "clientid",
    clientsecret := ← f "clientsecret", loginaddr := ← f "loginaddr",
    imdsaddr := ← f "imdsaddr", metadataaddr := ← f "metadataaddr",
    apiversion := ← f "apiversion", config := ← f "config",
    environment := ← f "environment", path := ← f "path" }

/-- The wording every port's Sekreto constructor uses for a `providers`
    entry that is neither a provider nor a spec (a bare kind name, a null,
    a number). lean's Options.providers is a typed list, so there is
    nothing to push such an entry through - the feature refuses with the
    library's own message here, the way go does. -/
def NOTAPROVIDER : String := "sekreto: not a provider or a provider spec: "

/-- The error a refusal carries, with sekreto's own message. -/
def refusal (msg : String) : SIO Value := SdkUtility.mkErr "secrets_refused" msg

/-- The URL with the credential's pair in its query, as makeUrl writes one,
    holding the token in place of what stood there, or with no token no pair. -/
def requery (url name : String) (token : Option String) : SIO String := do
  let key ← SdkUtility.escurlS name
  let (base, query, fragment) := SdkUtility.partUrl url
  let pairs := if query.length < 2 then [] else (query.drop 1).toString.splitOn "&"
  let named (p : String) : Bool := (p.splitOn "=").headD "" == key
  if token.isNone && !(pairs.any named) then return url
  let mut mine : List String := []
  if let some t := token then mine := [key ++ "=" ++ (← SdkUtility.escurlS t)]
  let before := pairs.takeWhile (!named ·)
  let after := (pairs.filter (!named ·)).drop before.length
  let written := before ++ mine ++ after
  pure (base ++ (if written.isEmpty then "" else "?" ++ "&".intercalate written) ++ fragment)

/-- Rewrite THIS request's credential for a scheme from the resolved token as
    prepareAuth builds it, so the two cannot drift: in the header, query or
    cookie the scheme places it in, as the Basic pair with `pass`, behind its
    prefix; with auth off it touches nothing. A set of one scheme takes the
    client's auth.name and auth.prefix, a set of several its declared ones.
    Returns the URL, whose query may now hold it. -/
def reauth (ctx fetchdef scheme : Value) (lone : Bool) (pass url token : String) : SIO String := do
  let headers ← gp fetchdef "headers"
  if !(← SdkUtility.authOn ctx) then return url
  let p ← SdkUtility.schemePlacement ctx scheme lone
  if p.at' == "query" then return ← requery url p.name (some token)
  if !SdkUtility.isMapV headers then return url
  if p.at' == "cookie" then
    let cookies ← SdkUtility.sentCookies headers #[p.name]
    SdkUtility.setCookies headers (cookies.push (p.name ++ "=" ++ token))
    return url
  let value ← if (← gpS scheme "kind") == "basic" then do
      let pair := SdkUtility.base64Encode (token ++ ":" ++ pass)
      SdkUtility.cleanAdd ctx (.str pair)
      pure pair
    else pure token
  SdkUtility.dropHeaders headers #[p.name.toLower]
  sp headers p.name (.str (if p.pfx != "" then p.pfx ++ " " ++ value else value))
  pure url

/-- An option of the client by its record's id; "" where it is not a string. -/
def idString (client : Value) : Option String → SIO String
  | some oid => do pure (SdkUtility.vs (← SdkOption.option client oid))
  | none => pure ""

/-- Whether a scheme refreshes its token through this feature. -/
def refreshesToken (scheme : Value) : SIO Bool := do
  pure (SdkUtility.isMapV scheme && (← gpS scheme "feature") == "secrets")

/-- A record of the scheme the exchange refreshes for: none where it refreshes
    none. -/
def refresherSlot (target : Value) (key : String) : SIO (Option String) := do
  if !(← refreshesToken target) then return none
  match (← gp (← gp target "slot") key) with
  | .str s => pure (some s)
  | _ => pure none

/-- Where the caller sets a record, else the feature's own option. -/
def recordPath (mid : Option String) (key : String) : String :=
  match mid with
  | some oid =>
    if SdkOption.entries.any (·.id == oid) then SdkOption.path oid
    else SdkOption.featurePath "secrets" key
  | none => SdkOption.featurePath "secrets" key

/-- What the chain resolved for a record, by its id. -/
def heldFor (held : Array (String × Option String)) : Option String → Option String
  | some oid => (held.find? (·.1 == oid)).bind (·.2)
  | none => none

/-- Is this response's status one the exchange treats as "token spent"? -/
def spent (x : Exchange) (res : Value) : SIO Bool := do
  match (← gp res "status") with
  | .num st => pure (x.statuses.contains st)
  | _ => pure false

-- ---------------------------------------------------------------------------
-- the feature
-- ---------------------------------------------------------------------------

/-- The constructor `SdkFeatures.makeFeature` calls for `"secrets"`. All state
    is per client, in the refs this closes over. -/
def secretsFeature : SIO Feature := do
  -- The init-failure gate: a construction failure or a malformed
  -- `providers` entry. While set, the transport REFUSES to send.
  let initerrR ← IO.mkRef (none : Option String)
  let sekR ← IO.mkRef (none : Option Sekreto)
  -- The RESOLVED credential, held here and injected per request - never
  -- written into the options map (go's structural rule, kept for parity).
  let credR ← IO.mkRef ""
  -- A settled SUCCESS stands while caching is on; a failure or a miss never
  -- settles, so a transient outage cannot poison the client.
  let settledR ← IO.mkRef false
  -- The refresh token the chain gave last, and the one to send next, which an
  -- answer can replace.
  let storedR ← IO.mkRef ""
  let refreshR ← IO.mkRef ""
  -- The client's own credentials, under the client credentials grant.
  let clientidR ← IO.mkRef ""
  let clientsecretR ← IO.mkRef ""
  -- When the refreshed token is renewed, on the `nowMs` clock; 0 for never.
  let renewatR ← IO.mkRef (0.0 : Float)
  let exchangeR ← IO.mkRef (none : Option Exchange)
  let nameR ← IO.mkRef ""
  let cacheR ← IO.mkRef true
  -- A vault provider's own request meets the GET-only guard too. sekreto
  -- raises the refusal as an IO.Error, which carries only a message, so the
  -- guard's error is kept here, as its code and message, and the lookup
  -- answers with it. Not as a node: the guard may run in one operation's
  -- scope and the lookup read it after that scope has closed.
  let guardR ← IO.mkRef (none : Option (String × String))
  -- The client's set, each scheme placed where prepareAuth places it. A
  -- refreshed token goes to the scheme that refreshes its token, else to the
  -- set's first that sends a credential.
  let schemesR ← IO.mkRef (#[] : Array Value)
  let targetR ← IO.mkRef Value.noval
  let loneR ← IO.mkRef true
  let tokenidR ← IO.mkRef (none : Option String)
  -- Each record the chain is asked for, by id, with the name it is asked by;
  -- those a scheme sends as its credential; and what the chain resolved.
  let namesR ← IO.mkRef (#[] : Array (String × String))
  let sendsR ← IO.mkRef (#[] : Array String)
  let heldR ← IO.mkRef (#[] : Array (String × Option String))
  let refreshnameR ← IO.mkRef ""
  let clientnamesR ← IO.mkRef (CLIENT_ID, CLIENT_SECRET)

  -- Observable state, in the client's `track.secrets` bucket like every
  -- other lean feature: how many tokens were refreshed, and the init failure
  -- (a message). Never a credential.
  let bucket (client : Value) : SIO Value :=
    trackBucket client "secrets" (newMap #[("refreshes", .num 0.0)])

  -- What the chain resolved for a record, else the option.
  let heldString (client : Value) (mid : Option String) : SIO String := do
    match heldFor (← heldR.get) mid with
    | some v => pure v
    | none => idString client mid

  -- A scheme's credential, placed as prepareAuth places it.
  let placeAs (ctx scheme fetchdef : Value) (url token : String) : SIO String := do
    let pass ← heldString (← clientOf ctx) (← SdkOption.slotId scheme (some "pass"))
    reauth ctx fetchdef scheme (← loneR.get) pass url token

  -- RFC 6749 §2.3.1: each half form-encoded before the pair is joined.
  let clientpair (client : Value) : SIO String := do
    let pair := SdkUtility.base64Encode
      (formPart (← clientidR.get) ++ ":" ++ formPart (← clientsecretR.get))
    SdkUtility.cleanAddClient client (.str pair)
    pure pair

  let refreshNow (client : Value) : SIO (Except Value String) := do
    match ← exchangeR.get with
    | none => pure (.error (← refusal "secrets: exchange is not active"))
    | some x =>
      -- TEST MODE REFRESHES NOTHING: no request leaves the process, and the
      -- suite needs no token endpoint. A deterministic, obviously-fake
      -- token instead.
      if (← gpS client "mode") != "live" then
        let token := "test-" ++ x.response
        credR.set token
        SdkUtility.cleanAddClient client (.str token)
        bumpNum (← bucket client) "refreshes" 1.0
        return .ok token
      let grant := x.grant == GRANT_CLIENT
      let refresh ← refreshR.get
      -- Each named by the option the caller sets it with.
      let target ← targetR.get
      if grant then
        let (idName, secName) ← clientnamesR.get
        let held := [(← clientidR.get, idName, recordPath (← refresherSlot target "id") "exchange.clientid"),
                     (← clientsecretR.get, secName,
                       recordPath (← refresherSlot target "secret") "exchange.clientsecret")]
        for (value, name, at') in held do
          if value == "" then
            return .error (← refusal ("secrets: no client credentials: the provider chain has no '" ++
              name ++ "', and " ++ at' ++ " is unset"))
      else if refresh == "" then
        let rn ← refreshnameR.get
        let nm ← nameR.get
        return .error (← refusal ("secrets: no refresh token: the provider chain has no '" ++
          rn ++ (if nm != "" && nm != rn then "' or '" ++ nm else "") ++ "', and " ++
          recordPath (← refresherSlot target "refresh") "exchange.refresh" ++ " is unset"))
      let userBase := SdkUtility.vs (← SdkOption.option client "base")
      let base ← if userBase != "" then pure userBase
                 else do pure (SdkUtility.vs (← SdkOption.configOption client "base"))
      let url := if x.url != "" then x.url
        else trimEndSlashes base ++ "/" ++ trimStartSlashes x.path
      let send ← getBaseFetcher client
      -- A raw point: the transport sends a text body as it is, and a map as
      -- JSON.
      let sendctx ← newMap #[("client", client),
        ("point", ← newMap #[("body", ← newMap #[("kind", .str "raw")])])]
      let headers ← if grant then do
          let pair ← clientpair client
          newMap #[("content-type", .str "application/x-www-form-urlencoded"),
            ("authorization", .str ("Basic " ++ pair))]
        else newMap #[("content-type", .str "application/json")]
      -- The refresh token goes in a map the transport serialises, never
      -- concatenated: one carrying a quote or a backslash arrives as that
      -- value.
      let body ← if grant then
          pure (Value.str ("grant_type=" ++ GRANT_CLIENT ++
            (if x.scope == "" then "" else "&scope=" ++ formPart x.scope)))
        else do newMap #[(x.request, .str refresh)]
      let fetchdef ← newMap #[("method", .str x.method), ("headers", headers), ("body", body),
        -- Never followed by the client: a redirect would carry the token on.
        ("redirect", .str "manual"),
        ("timeout", .num EXCHANGE_TIMEOUT)]
      bumpNum (← bucket client) "refreshes" 1.0
      let mut out ← send sendctx url fetchdef
      -- By option alone, and only while the exchange stays on its own origin.
      let mut cur := url
      if x.redirect == "same-origin" then
        for _ in [0:REDIRECT_MAX] do
          if out.2.isSome then break
          match (← moved url cur out.1) with
          | none => break
          | some next =>
            cur := next
            out ← send sendctx cur fetchdef
      if let some e := out.2 then return .error e
      let status := match (← gp out.1 "status") with
        | .num n => n
        | _ => 0.0
      if status < 200.0 || status >= 300.0 then
        return .error (← refusal ("secrets: token exchange failed: " ++ numToString status ++
          " from " ++ url))
      let parsed ← match (← gp out.1 "body") with
        | .str t => try SdkJson.jsonRead t catch _ => pure .noval
        | other => pure other
      let token ← gpS parsed x.response
      if token == "" then
        return .error (← refusal ("secrets: token exchange returned no '" ++ x.response ++
          "' field from " ++ url))
      SdkUtility.cleanAddClient client (.str token)
      -- The endpoint may refuse the token sent from now on, or revoke both.
      if let some next := (← if grant then pure none else reissued x parsed) then
        SdkUtility.cleanAddClient client (.str next)
        if (← refreshR.get) == refresh then refreshR.set next
      credR.set token
      renewatR.set (← expiry (← gp parsed "expires_in"))
      return .ok token

  -- The value or a miss, or the provider's own error: the guard's, where it
  -- refused a provider's request. Every value this feature resolves is a
  -- secret the SDK handles: registered so no diagnostic can carry it.
  let lookup (client : Value) (sek : Sekreto) (name : String)
      : SIO (Except Value (Option String)) := do
    guardR.set none
    let found : Except String (Option String) ← try (do pure (Except.ok (← sek.tryget name)))
      catch e => pure (Except.error (Sekreto.why e))
    match found with
    | .ok f =>
      if let some v := f then SdkUtility.cleanAddClient client (.str v)
      pure (.ok f)
    | .error msg =>
      match ← guardR.get with
      | some (code, gmsg) => pure (.error (← SdkUtility.mkErr code gmsg))
      | none => pure (.error (← refusal msg))

  -- A starting access token is used before one is refreshed: if it is stale
  -- the API answers 401 and the transport wrapper refreshes it. The
  -- resolution settles only where every credential the set sends was found.
  let hold (client : Value) (hit : Bool) : SIO (Option Value) := do
    if (← credR.get) == "" then
      let given ← idString client (← tokenidR.get)
      if given != "" then
        credR.set given
      else
        match ← refreshNow client with
        | .ok _ => pure ()
        | .error e => return some e
    settledR.set hit
    return none

  -- One resolution. A provider ERROR answers `some error` and the
  -- transport refuses with it; a MISS answers `none` and the op proceeds.
  let resolveonce (client : Value) (sek : Sekreto) : SIO (Option Value) := do
    -- Each record the set reads, once; a credential each scheme sends
    -- decides the hit.
    let sends ← sendsR.get
    let mut hit := true
    for (oid, nm) in (← namesR.get) do
      match ← lookup client sek nm with
      | .error e => return some e
      | .ok found =>
        heldR.modify fun h => (h.filter (·.1 != oid)).push (oid, found)
        if sends.contains oid && found.isNone then hit := false
    let exchange ← exchangeR.get
    match exchange with
    | some x =>
      if x.grant == GRANT_CLIENT then
        let (idName, secName) ← clientnamesR.get
        match ← lookup client sek idName with
        | .error e => return some e
        | .ok id => clientidR.set (id.getD "")
        match ← lookup client sek secName with
        | .error e => return some e
        | .ok secret => clientsecretR.set (secret.getD "")
        return ← hold client hit
      -- Exchanging: the chain resolves the REFRESH token, by its record's id,
      -- else by the credential's name. A miss is not fatal: an explicit
      -- credential may be a usable access token. A chain that answers as before
      -- leaves the token an exchange gave in place of it.
      let rn ← refreshnameR.get
      let nm ← nameR.get
      let mut found ← lookup client sek rn
      if let .ok none := found then
        if nm != "" && nm != rn then found ← lookup client sek nm
      match found with
      | .error e => return some e
      | .ok f =>
        let stored := f.getD ""
        if stored != (← storedR.get) then
          storedR.set stored
          refreshR.set stored
        hold client hit
    | none =>
      -- An UNCACHED miss after an earlier hit is a revocation: the chain now
      -- says no provider has the secret, so the resolved value must not keep
      -- going out on the wire. (An explicit credential OPTION is never lost
      -- here - it seats FIRST in the chain as the options store, so the chain
      -- HITS while one is set.) A miss is asked again, as a failure is.
      credR.set ((heldFor (← heldR.get) (← tokenidR.get)).getD "")
      settledR.set hit
      return none

  -- A failed renewal leaves the token held for the API to judge, as a
  -- failed refresh on a refusal does.
  let renew (client : Value) : SIO Unit := do
    let due ← renewatR.get
    if due == 0.0 || (← nowMs) < due then return ()
    let _ ← refreshNow client

  let resolve (client : Value) : SIO (Option Value) := do
    match ← sekR.get with
    | none => return none
    | some sek =>
      -- Where prepareAuth places nothing the chain is not asked for anything.
      if !(← SdkUtility.authOn client) then return none
      if !((← cacheR.get) && (← settledR.get)) then
        if let some e := (← resolveonce client sek) then return some e
      renew client
      return none

  -- Refresh the token and try the request again when the API says the current
  -- one is spent. The retry rewrites the credential where the scheme places
  -- it: IN PLACE on the request's headers, or in the URL sent again.
  let withrefresh (x : Exchange) (ctx : Value) (u : String) (f : Value)
      (inner : Fetcher) : SIO (Value × Option Value) := do
    -- An unauthenticated request's refusal is not an expired token, and a
    -- retry would send the credential that auth off withholds.
    if !(← SdkUtility.authOn ctx) then return ← inner ctx u f
    let client ← clientOf ctx
    let mut attempt := 0
    let mut sendTo := u
    -- The credential each attempt went out with, captured before it left:
    -- it is what tells a stale refusal apart from a fresh one.
    let mut used ← credR.get
    let mut out ← inner ctx sendTo f
    while attempt < x.retries do
      if out.2.isSome || !(← spent x out.1) then break
      -- Another request may have refreshed a token while this one was in
      -- flight: use what is current before refreshing.
      let current ← credR.get
      let mut token := ""
      if current != "" && current != used then
        token := current
      else
        match ← refreshNow client with
        | .ok refreshed => token := refreshed
        | .error _ =>
          -- The refresh failed: answer with the API's own refusal rather
          -- than this one - the caller asked for data, and the refusal is
          -- the more useful of the two.
          return out
      sendTo ← placeAs ctx (← targetR.get) f sendTo token
      used := token
      out ← inner ctx sendTo f
      attempt := attempt + 1
    pure out

  -- Whether what a call passes itself holds a scheme's credential.
  let owns (ctx scheme : Value) (own : Array (String × String)) : SIO Bool := do
    if !SdkUtility.isMapV scheme then return false
    pure ((← SdkUtility.schemeNames ctx #[scheme] (← loneR.get)).any own.contains)

  -- Writes what the chain resolved where prepareAuth places each scheme's
  -- credential, over what the caller set under a scheme's name and beside
  -- the call's own. The hmac feature reads a signing scheme's records itself.
  let place (ctx : Value) (own : Array (String × String)) (u : String) (f : Value) : SIO String := do
    let signing := (← SdkOption.featureOption ctx "hmac" "active") == .bool true
    let cred ← credR.get
    let held ← heldR.get
    let targetName ← gpS (← targetR.get) "name"
    let mut sends : Array (Value × String) := #[]
    let mut lacking : Array Value := #[]
    for scheme in (← schemesR.get) do
      let signs := (← gpS scheme "kind") == "hmac"
      if (signs && signing) || (← owns ctx scheme own) then continue
      let isTarget := (← gpS scheme "name") == targetName
      let sid ← SdkOption.slotId scheme
      let token := if signs then "" else if isTarget then cred else (heldFor held sid).getD ""
      if token == "" then lacking := lacking.push scheme
      else sends := sends.push (scheme, token)
    if sends.isEmpty || !(← SdkUtility.authOn ctx) then return u
    let mut sendTo := u
    for name in (← SdkUtility.dropCaller ctx (← gp f "headers") own lacking) do
      sendTo ← requery sendTo name none
    for (scheme, token) in sends do sendTo ← placeAs ctx scheme f sendTo token
    pure sendTo

  -- The wrapper: fail-closed at the ONE seam every wire path crosses.
  let transport (ctx : Value) (u : String) (f : Value) (inner : Fetcher)
      : SIO (Value × Option Value) := do
    match ← initerrR.get with
    | some msg => pure (.noval, some (← refusal msg))
    | none =>
      let client ← clientOf ctx
      let own ← SdkUtility.ownNames ctx
      let owned ← owns ctx (← targetR.get) own
      -- A call that passes the client's one credential itself needs none
      -- resolved or refreshed.
      if owned && (← loneR.get) then
        SdkUtility.registerQuery ctx u
        return ← inner ctx u f
      match ← resolve client with
      | some e => pure (.noval, some e)
      | none =>
        let sendTo ← place ctx own u f
        SdkUtility.registerQuery ctx sendTo
        match ← exchangeR.get with
        | none => inner ctx sendTo f
        | some x =>
          -- A refusal of the call's own credential is not one of an expired token.
          if owned then inner ctx sendTo f else withrefresh x ctx sendTo f inner

  pure { name := "secrets", version := "0.1.0"
       , init := fun ctx opts => do
           if !(← optActive opts) then return ()
           let client ← clientOf ctx

           let schemes ← SdkOption.setSchemes (← SdkOption.declaredSet client)
           let refreshed ← schemes.findM? refreshesToken
           let sending ← schemes.findM? fun sc => do pure ((← gpS sc "kind") != "hmac")
           let target := (refreshed.orElse fun _ => sending).getD .noval
           let lone := schemes.size == 1
           let tokenid ← SdkOption.slotId target
           schemesR.set schemes
           targetR.set target
           loneR.set lone
           tokenidR.set tokenid
           -- The provider chain is asked for each credential by its option's
           -- id, or for the one of a set of one scheme by the name the caller
           -- gives, with auth on or off. An API with none names none.
           let namedS ← optStr opts "name" ""
           let named := if namedS == "" then none else some namedS
           let nameOf (scheme : Value) (oid : String) : SIO String := do
             match named with
             | some n => if lone && some oid == (← SdkOption.slotId scheme) then pure n else pure oid
             | none => pure oid
           let secretname ← match tokenid with
             | some tid => if SdkUtility.isMapV target then nameOf target tid else pure (named.getD "")
             | none => pure (named.getD "")
           nameR.set secretname
           -- A refresh token is asked for by its record's id, else the credential's name.
           let refreshid ← refresherSlot target "refresh"
           refreshnameR.set (match refreshid, named with
             | some rid, some n => if lone then n else rid
             | some rid, none => rid
             | none, _ => secretname)
           cacheR.set (← optBool opts "cache" true)

           -- The exchange, normalised once. `none` when off, so every later
           -- decision is a match on it.
           let xopts ← gp opts "exchange"
           let xactive ← match xopts with
             | .map _ => optActive xopts
             | _ => pure false
           -- A set with no scheme to place a refreshed token refreshes none.
           if xactive && SdkUtility.isMapV target then
             exchangeR.set (some {
               grant := if (← gpS xopts "grant") == GRANT_CLIENT then GRANT_CLIENT
                 else "refresh_token",
               path := ← optStr xopts "path" "auth/token",
               url := ← optStr xopts "url" "",
               method := ← optStr xopts "method" "POST",
               request := ← optStr xopts "request" "refresh_token",
               response := ← optStr xopts "response" "access_token",
               scope := ← optStr xopts "scope" "",
               statuses := ← optNumList xopts "statuses" #[401.0],
               retries := (← optInt xopts "retries" 1).toNat,
               redirect := if (← gpS xopts "redirect") == "same-origin" then "same-origin"
                 else "refuse" })

           -- The explicit values, first in the chain. A scheme that refreshes
           -- its token is asked for that token alone, and with the exchange on,
           -- the seat belongs to what refreshes it.
           let exchange ← exchangeR.get
           let targetName ← gpS target "name"
           let mut seats : List (String × String) := []
           for scheme in schemes do
             if exchange.isSome && (← gpS scheme "name") == targetName then continue
             let sid ← SdkOption.slotId scheme
             let ids ← if (← refreshesToken scheme) then pure sid.toList else do
               let slot ← gp scheme "slot"
               if SdkUtility.isMapV slot then
                 pure ((← (← keysof slot).mapM (gp slot ·)).toList.filterMap fun
                   | .str i => some i
                   | _ => none)
               else pure []
             for oid in ids do
               if (← namesR.get).any (·.1 == oid) then continue
               let nm ← nameOf scheme oid
               namesR.modify (·.push (oid, nm))
               if some oid == sid then sendsR.modify (·.push oid)
               seats := seats ++ [(nm, ← idString client (some oid))]
           -- The exchange reads the records of the scheme it refreshes for,
           -- where the set has one, else the feature's own options.
           match exchange with
           | none => pure ()
           | some x =>
             if x.grant == GRANT_CLIENT then
               let sid ← refresherSlot target "id"
               let ssec ← refresherSlot target "secret"
               let names := (sid.getD CLIENT_ID, ssec.getD CLIENT_SECRET)
               clientnamesR.set names
               let cid ← match sid with
                 | some _ => idString client sid
                 | none => gpS xopts "clientid"
               let csec ← match ssec with
                 | some _ => idString client ssec
                 | none => gpS xopts "clientsecret"
               if let some sc := (← refresherSlot target "scope") then
                 exchangeR.set (some { x with scope := ← idString client (some sc) })
               seats := seats ++ [(names.1, cid), (names.2, csec)]
             else
               let srefresh ← refresherSlot target "refresh"
               let rt ← match srefresh with
                 | some _ => idString client srefresh
                 | none => gpS xopts "refresh"
               seats := seats ++ [(← refreshnameR.get, rt)]
           let mut given : Sekreto.Pairs String := []
           for (seat, value) in seats do
             if value != "" then
               SdkUtility.cleanAddClient client (.str value)
               if seat != "" then given := Sekreto.Pairs.put given seat value
           let mut specs : List Sekreto.ProviderSpec := []
           if !given.isEmpty then
             specs := [{ kind := givenKind }]

           -- The configured chain. Every entry must be a spec map: lean's
           -- Value cannot carry a live Provider (a closure), so ts's
           -- "provider objects accepted verbatim" has no lean form; a
           -- custom kind is a plugin definition instead. ANYTHING that is
           -- not a map - a bare kind name, a null, a number - is REFUSED
           -- with sekreto's own wording, never dropped: a dropped entry
           -- shortens the chain, and a shortened chain sends ordinary
           -- unauthenticated requests, the exact fail-open the gate
           -- exists to prevent.
           match (← gp opts "providers") with
           | .list i =>
             for p in (← listItems i) do
               match p with
               | .map _ => specs := specs ++ [← specOfValue p]
               | other => initerrR.set (some (NOTAPROVIDER ++ (← render other)))
           | .noval => pure ()
           | other => initerrR.set (some (NOTAPROVIDER ++ (← render other)))

           -- WRAP FIRST. The gate below reads the refs at request time, so
           -- the order is not load-bearing for a single-threaded runtime -
           -- but it is the rule every port follows, and it is what makes
           -- an init failure fail CLOSED rather than leave the transport
           -- unwrapped.
           let inner ← getFetcher client
           setFetcher client fun c u f => transport c u f inner

           -- BUILD SECOND. Eager, and it may refuse - an unknown kind, an
           -- unusable store name - in which case the gate refuses every
           -- request with the constructor's own message. Construction
           -- contacts nothing; the first network call is the first lookup.
           if (← initerrR.get).isNone then
             -- sekreto parks this in module-global state, which marks all it
             -- reaches as shared between threads. Reaching the struct
             -- context, it would make every later allocation copy the heap.
             let refuse : Sekreto.Refuse := fun method url => do
               match ← SdkUtility.getOnlyRefused url method with
               | some (code, msg) =>
                 guardR.set (some (code, msg))
                 pure (some (IO.userError msg))
               | none => pure none
             let built ← try (do
                 pure (Except.ok (← Sekreto.sekreto {
                   providers := specs, plugins := givenPlugin given :: featurePlugins,
                   cache := ← cacheR.get, refuse := some refuse })))
               catch e => pure (Except.error (Sekreto.why e))
             match built with
             | .ok s => sekR.set (some s)
             | .error msg => initerrR.set (some msg)

           match ← initerrR.get with
           | some m => sp (← bucket client) "initerr" (.str m)
           | none => pure ()
       }

end SecretsFeature
