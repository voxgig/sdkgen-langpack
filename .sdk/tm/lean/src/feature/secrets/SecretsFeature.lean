/- ProjectName SDK secrets feature: the API credential through a vendored
   @voxgig/sekreto provider chain, and the access-token exchange some APIs
   require on top of it. The lean port of tm/go/feature/secrets_feature.go -
   same contract, seam for seam, in this target's idiom.

   The option the API's scheme binds keeps exactly its meaning: an explicit
   credential given in code. This feature makes it ONE SOURCE among several
   rather than the only one: when active, the credential is resolved through
   a sekreto chain in which the explicit option (when set) is the FIRST
   provider - a `memory` store named `options` - so an explicit value always
   wins, by sekreto's own first-hit rule rather than by special-case logic.

   WHERE THE SEAM IS. lean has ONE wire path: every entity operation crosses
   `SdkRuntime.runOp`, which builds the request and hands it to the client's
   fetcher chain (there is no raw direct()/graphql() client method - graphql
   is a point kind inside the pipeline). So this feature wraps the transport
   (`setFetcher`), exactly as go does, and resolves THERE: the wrapper is the
   sole writer of the credential for a chain-resolved one (prepareAuth wrote
   it from the scheme's option; the wrapper rewrites it from the resolved
   value with the same construction, and none where auth is switched off),
   and nothing is ever written back into the shared options map.

   MISS vs ERROR (sekreto's invariant): a provider MISS falls through - the
   op proceeds, unauthenticated if nothing else supplies a credential. A
   provider ERROR must FAIL the op: a broken vault never degrades into an
   unauthenticated request. The wrapper REFUSES TO SEND while the chain
   could not be built (a construction failure, or a malformed `providers`
   entry - never dropped, never shortened) and while the last resolution
   stands failed. Fail-closed at the one seam every request must pass, and
   WRAPPED BEFORE BUILT, so an init failure is closed rather than open.

   EXCHANGE: what the chain resolves is then a REFRESH token, which buys a
   short-lived ACCESS token from `exchange.path` (relative to options.base),
   or from `exchange.url` when that names the token endpoint itself. Under
   `exchange.grant: 'client_credentials'` the chain resolves `client.id` and
   `client.secret` instead, and the purchase is the OAuth client credentials
   grant: a form body carrying `client.scope`, the pair as HTTP Basic. The
   access token is what every request carries; a response status in
   `exchange.statuses` (401) buys another and retries the same request once,
   and a token bought with `expires_in` is bought again a minute before it
   expires. The purchase goes through the client's base transport, beneath
   every wrapper, so the GET-only guard holds and its refusal is the
   operation's error; it is bounded at 30 seconds and follows no redirect
   unless `exchange.redirect` is 'same-origin'. Test mode buys nothing and
   answers with the deterministic `"test-" ++ exchange.response`.

   Concurrency is far simpler than go's: SIO is single-threaded, so the
   mutex, the shared in-flight resolution and the shared purchase collapse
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

/-- The purchase's own bound, in seconds: the timeout feature's wrapper is
    above it. -/
def EXCHANGE_TIMEOUT : Float := 30.0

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

/-- When a bought token is renewed, on the `nowMs` clock: a minute early, as
    sekreto renews its own tokens, and never within a second of the purchase.
    0, never, when the response gives no `expires_in`. -/
def expiry (expires : Value) : SIO Float := do
  let secs := match expires with
    | .num n => n
    | .str s => (s.trimAscii.toString.toNat?.map Nat.toFloat).getD 0.0
    | _ => 0.0
  if !(secs > 0.0) then return 0.0
  let early := secs - 60.0
  return (← nowMs) + (if early < 1.0 then 1.0 else early) * 1000.0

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
    holding the token in place of the one the API refused. -/
def requery (url name token : String) : SIO String := do
  let key ← SdkUtility.escurlS name
  let pair := key ++ "=" ++ (← SdkUtility.escurlS token)
  let (path, pairs) := match url.splitOn "?" with
    | path :: rest@(_ :: _) => (path, ("?".intercalate rest).splitOn "&")
    | _ => (url, [])
  let named (p : String) : Bool := (p.splitOn "=").headD "" == key
  let before := pairs.takeWhile (!named ·)
  let after := (pairs.filter (!named ·)).drop before.length
  pure (path ++ "?" ++ "&".intercalate (before ++ [pair] ++ after))

/-- Rewrite THIS request's credential from the resolved token as prepareAuth
    builds it, so the two cannot drift: in the header, query or cookie the
    scheme places it in, as the Basic pair, behind `auth.prefix`, and not at
    all where auth is off. Returns the URL, whose query may now hold it. -/
def reauth (ctx fetchdef : Value) (url token : String) : SIO String := do
  let headers ← gp fetchdef "headers"
  if !(← SdkUtility.authOn ctx) then
    if SdkUtility.isMapV headers then SdkUtility.dp headers "authorization"
    return url
  let (place, declared) ← SdkUtility.declaredPlace ctx
  let named ← SdkUtility.clientName ctx place declared
  if place == "query" then return ← requery url named token
  if !SdkUtility.isMapV headers then return url
  if place == "cookie" then
    SdkUtility.setCookie headers named (some token)
    return url
  let scheme ← SdkOption.authScheme ctx
  -- Under Basic the token is the user half: prepareAuth's pair.
  let value ← if (← gpS scheme "kind") == "basic" then do
      let pair := SdkUtility.base64Encode (token ++ ":" ++
        SdkUtility.vs (← SdkOption.slotOption ctx scheme (some "pass")))
      SdkUtility.cleanAdd ctx (.str pair)
      pure pair
    else pure token
  let pfx := SdkUtility.vs (← SdkOption.option ctx "auth.prefix")
  sp headers named.toLower (.str (if pfx != "" then pfx ++ " " ++ value else value))
  pure url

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
  let refreshR ← IO.mkRef ""
  -- The client's own credentials, under the client credentials grant.
  let clientidR ← IO.mkRef ""
  let clientsecretR ← IO.mkRef ""
  -- When the bought token is renewed, on the `nowMs` clock; 0 for never.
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

  -- Observable state, in the client's `track.secrets` bucket like every
  -- other lean feature: how many tokens were bought, and the init failure
  -- (a message). Never a credential.
  let bucket (client : Value) : SIO Value :=
    trackBucket client "secrets" (newMap #[("purchases", .num 0.0)])

  -- RFC 6749 §2.3.1: each half form-encoded before the pair is joined.
  let clientpair (client : Value) : SIO String := do
    let pair := SdkUtility.base64Encode
      (formPart (← clientidR.get) ++ ":" ++ formPart (← clientsecretR.get))
    SdkUtility.cleanAddClient client (.str pair)
    pure pair

  let buy (client : Value) : SIO (Except Value String) := do
    match ← exchangeR.get with
    | none => pure (.error (← refusal "secrets: exchange is not active"))
    | some x =>
      -- TEST MODE BUYS NOTHING: no request leaves the process, and the
      -- suite needs no token endpoint. A deterministic, obviously-fake
      -- token instead.
      if (← gpS client "mode") != "live" then
        let token := "test-" ++ x.response
        credR.set token
        SdkUtility.cleanAddClient client (.str token)
        bumpNum (← bucket client) "purchases" 1.0
        return .ok token
      let grant := x.grant == GRANT_CLIENT
      if grant then
        let held := [(← clientidR.get, CLIENT_ID, "exchange.clientid"),
                     (← clientsecretR.get, CLIENT_SECRET, "exchange.clientsecret")]
        for (value, name, key) in held do
          if value == "" then
            return .error (← refusal ("secrets: no client credentials: the provider chain has no '" ++
              name ++ "', and " ++ SdkOption.featurePath "secrets" key ++ " is unset"))
      else if (← refreshR.get) == "" then
        return .error (← refusal ("secrets: no refresh token: the provider chain has no '" ++
          (← nameR.get) ++ "', and " ++ SdkOption.featurePath "secrets" "exchange.refresh" ++
          " is unset"))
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
        else do newMap #[(x.request, .str (← refreshR.get))]
      let fetchdef ← newMap #[("method", .str x.method), ("headers", headers), ("body", body),
        -- Never followed by the client: a redirect would carry the token on.
        ("redirect", .str "manual"),
        ("timeout", .num EXCHANGE_TIMEOUT)]
      bumpNum (← bucket client) "purchases" 1.0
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
      credR.set token
      SdkUtility.cleanAddClient client (.str token)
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

  -- A starting access token is spent before one is bought: if it is stale
  -- the API answers 401 and the transport wrapper buys another.
  let hold (client : Value) : SIO (Option Value) := do
    if (← credR.get) == "" then
      let given := SdkUtility.vs (← SdkOption.slotOption client (← SdkOption.authScheme client))
      if given != "" then
        credR.set given
      else
        match ← buy client with
        | .ok _ => pure ()
        | .error e => return some e
    settledR.set true
    return none

  -- One resolution. A provider ERROR answers `some error` and the
  -- transport refuses with it; a MISS answers `none` and the op proceeds.
  let resolveonce (client : Value) (sek : Sekreto) : SIO (Option Value) := do
    let exchange ← exchangeR.get
    if let some x := exchange then
      if x.grant == GRANT_CLIENT then
        match ← lookup client sek CLIENT_ID with
        | .error e => return some e
        | .ok id => clientidR.set (id.getD "")
        match ← lookup client sek CLIENT_SECRET with
        | .error e => return some e
        | .ok secret => clientsecretR.set (secret.getD "")
        return ← hold client
    match ← lookup client sek (← nameR.get) with
    | .error e => return some e
    | .ok found =>
      match exchange with
      | none =>
        -- An UNCACHED miss after an earlier hit is a revocation: the
        -- chain now says no provider has the secret, so the resolved
        -- value must not keep going out on the wire. (An explicit
        -- credential OPTION is never lost here - it seats FIRST in the
        -- chain as a memory provider, so the chain HITS while one is set.)
        -- A miss is asked again, as a failure is.
        credR.set (found.getD "")
        settledR.set found.isSome
        return none
      | some _ =>
        -- Exchanging: the chain resolved the REFRESH token. A miss is
        -- not fatal here - an explicit credential may already hold a usable
        -- access token, and the API is what gets to say whether it does.
        refreshR.set (found.getD "")
        hold client

  -- A failed renewal leaves the token held for the API to judge, as a
  -- failed purchase on a refusal does.
  let renew (client : Value) : SIO Unit := do
    let due ← renewatR.get
    if due == 0.0 || (← nowMs) < due then return ()
    let _ ← buy client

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

  -- Buy a token and try the request again when the API says the current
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
    let mut out ← inner ctx sendTo f
    -- The credential each attempt went out with, captured before it left:
    -- it is what tells a stale refusal apart from a fresh one.
    let mut used ← credR.get
    while attempt < x.retries do
      if out.2.isSome || !(← spent x out.1) then break
      -- Another request may have bought a token while this one was in
      -- flight: spend what is current before buying.
      let current ← credR.get
      let mut token := ""
      if current != "" && current != used then
        token := current
      else
        match ← buy client with
        | .ok bought => token := bought
        | .error _ =>
          -- The purchase failed: answer with the API's own refusal rather
          -- than this one - the caller asked for data, and the refusal is
          -- the more useful of the two.
          return out
      sendTo ← reauth ctx f sendTo token
      used := token
      out ← inner ctx sendTo f
      attempt := attempt + 1
    pure out

  -- The wrapper: fail-closed at the ONE seam every wire path crosses.
  let transport (ctx : Value) (u : String) (f : Value) (inner : Fetcher)
      : SIO (Value × Option Value) := do
    match ← initerrR.get with
    | some msg => pure (.noval, some (← refusal msg))
    | none =>
      let client ← clientOf ctx
      match ← resolve client with
      | some e => pure (.noval, some e)
      | none =>
        let cred ← credR.get
        let sendTo ← if cred != "" then reauth ctx f u cred else pure u
        match ← exchangeR.get with
        | none => inner ctx sendTo f
        | some x => withrefresh x ctx sendTo f inner

  pure { name := "secrets", version := "0.1.0"
       , init := fun ctx opts => do
           if !(← optActive opts) then return ()
           let client ← clientOf ctx

           -- The provider chain is asked for the credential by its option's id, which
           -- the declared scheme names with auth on or off. An API with none names none.
           let named ← optStr opts "name" ""
           let bound ← SdkOption.slotId (← SdkOption.declaredScheme client)
           let name := if named != "" then named else bound.getD ""
           nameR.set name
           cacheR.set (← optBool opts "cache" true)

           -- The exchange, normalised once. `none` when off, so every later
           -- decision is a match on it.
           let xopts ← gp opts "exchange"
           let xactive ← match xopts with
             | .map _ => optActive xopts
             | _ => pure false
           if xactive then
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

           -- The explicit values are the FIRST store in the chain. WHICH
           -- options they are depends on the exchange: without one the
           -- secret IS the credential the transport sends, so the scheme's;
           -- under the refresh grant the secret is a REFRESH token and the
           -- scheme's credential a starting access token, so `refresh`;
           -- under the client credentials grant, the client's id and secret.
           let mut seats : List (String × String) := []
           match ← exchangeR.get with
           | none => seats := [(name, SdkUtility.vs
               (← SdkOption.slotOption client (← SdkOption.authScheme client)))]
           | some x =>
             if x.grant == GRANT_CLIENT then
               seats := [(CLIENT_ID, ← gpS xopts "clientid"),
                         (CLIENT_SECRET, ← gpS xopts "clientsecret")]
             else
               seats := [(name, ← gpS xopts "refresh")]
           let mut given : Sekreto.Pairs String := []
           for (seat, value) in seats do
             if value != "" then
               SdkUtility.cleanAddClient client (.str value)
               if seat != "" then
                 match Sekreto.envkey seat with
                 | .ok key => given := given ++ [(key, value)]
                 | .error msg => initerrR.set (some msg)
           let mut specs : List Sekreto.ProviderSpec := []
           if !given.isEmpty then
             specs := [{ kind := "memory", name := "options", values := given }]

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
                   providers := specs, plugins := featurePlugins,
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
