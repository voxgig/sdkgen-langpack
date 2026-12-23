/- ProjectName SDK call test: whole calls, on a config and over a transport of
   this suite's own, so every SDK runs every case. -/

import VoxgigStruct
import SdkUtility
import SdkFeature
import SdkFeatures
import SdkRuntime
import TestUtility

open VoxgigStruct

initialize npass : IO.Ref Nat ← IO.mkRef 0
initialize nfail : IO.Ref Nat ← IO.mkRef 0

def check (cond : Bool) (msg : String) : SIO Unit := do
  (if cond then npass else nfail).modify (· + 1)
  IO.println s!"{if cond then "ok   -" else "FAIL -"} {msg}"

/-- A client whose config holds one entity with one operation, its point given
    as JSON, and this SDK's features, over the transport given. -/
def clientOver (base : SdkFeature.Fetcher) (action point : String)
    (options : Array (String × Value)) : SIO Value := do
  let config ← SdkJson.jsonRead <|
    "{\"main\": {\"name\": \"Call\"}, \"options\": {\"base\": \"http://api.test\"}, " ++
    "\"entity\": {\"zzmoon\": {\"name\": \"zzmoon\", \"op\": {\"" ++ action ++ "\": {\"name\": \"" ++
    action ++ "\", \"points\": [" ++ point ++ "]}}}}}"
  SdkUtility.sp config "feature" (← SdkUtility.gp (← SdkJson.jsonRead SdkConfig.configJson) "feature")
  TestUtility.mkClientWith (← TestUtility.nested options) (← jsonEncode config) base

def emptyList200 : SIO (Value × Option Value) := do
  pure (← newMap #[("status", .num 200.0), ("statusText", .str "OK"),
    ("body", ← emptyList), ("headers", ← emptyMap)], none)

def moonPoint : String :=
  "{\"method\": \"GET\", \"orig\": \"/moon\", \"parts\": [\"moon\"], \"args\": {}}"

def followedLinkCases : SIO Unit := do
  -- The requests of a walk after its first, where the server answers with
  -- these links in turn.
  let walk (base : String) (links : Array String) : SIO (Array String) := do
    let sent ← IO.mkRef #[]
    let client ← clientOver (action := "list") (point := moonPoint)
      (options := #[("base", .str base), ("feature.paging.active", .bool true)]) fun _ url _ => do
        let headers := match links[(← sent.get).size]? with
          | some link => #[("link", Value.str s!"<{link}>; rel=\"next\"")]
          | none => #[]
        sent.modify (·.push url)
        let (res, err) ← emptyList200
        SdkUtility.sp res "headers" (← newMap headers)
        pure (res, err)
    let ctrl ← emptyMap
    for _ in #[""] ++ links do
      let _ ← SdkRuntime.opList client "zzmoon" (← emptyMap) ctrl
    pure ((← sent.get).toList.drop 1).toArray
  for (base, links, want, msg) in [
      ("http://api.test", #["/v1//items?page=2", "more/?page=3"],
        #["http://api.test/v1//items?page=2", "http://api.test/v1//more/?page=3"],
        "is sent as the server wrote it"),
      ("http://api.test", #["/.//other.test/items?page=2"],
        #["http://api.test//other.test/items?page=2"], "that starts with two slashes stays on the host"),
      ("/api", #["/.//other.test/items?page=2"], #["/other.test/items?page=2"],
        "names no host where the base has none")] do
    let sent ← walk base links
    check (sent == want) s!"a followed link {msg} ({sent})"

/-- Sends one live request to port 1 of this machine under these proxy options,
    given as JSON, in the environment this process was started with. Nothing
    listens on the ports used, so curl's error names the one it went to. -/
def proxyProbe (options : String) : SIO Unit := do
  let feature ← newMap #[("proxy", ← SdkJson.jsonRead options)]
  let client ← clientOver SdkRuntime.liveFetcher "list" moonPoint
    #[("base", .str "http://127.0.0.1:1"), ("feature", feature)]
  let out ← try (do stringify (← SdkRuntime.opList client "zzmoon" (← emptyMap) (← emptyMap)))
    catch e => pure (toString e)
  IO.println out

def proxyCases : SIO Unit := do
  let names := #["HTTPS_PROXY", "https_proxy", "HTTP_PROXY", "http_proxy", "ALL_PROXY", "all_proxy",
    "NO_PROXY", "no_proxy"]
  -- The port that a request went to: 1 the server's, 2 the environment's
  -- proxy's, 3 the option's.
  let port (env : List (String × String)) (options : String) : SIO String := do
    let out ← IO.Process.output {
      cmd := (← IO.appPath).toString
      args := #["proxy-probe", "{\"active\": true, " ++ options ++ "}"]
      env := names.map fun name => (name, env.lookup name) }
    match out.stdout.splitOn "127.0.0.1 port " with
    | _ :: rest :: _ => pure (String.ofList (rest.toList.takeWhile Char.isDigit))
    | _ => pure (out.stdout ++ out.stderr)
  let ownProxy := "\"url\": \"http://127.0.0.1:3\""
  let upper := ("HTTP_PROXY", "http://127.0.0.1:2")
  let lower := ("http_proxy", "http://127.0.0.1:2")
  let unset := "\"url\": \"\", \"bypass\": []"
  for (env, options, want, msg) in [
      ([upper, ("no_proxy", "other.test")], unset ++ ", \"env\": true", "2",
        "env reads the proxy from the environment"),
      ([upper, ("NO_PROXY", "other.test, 127.0.0.1")], unset ++ ", \"env\": true", "1",
        "and the hosts that bypass it"),
      ([upper], ownProxy ++ ", \"env\": true", "3", "a url that is set wins over the environment"),
      ([lower, ("NO_PROXY", "127.0.0.1")], "\"bypass\": [\"other.test\"], \"env\": true", "2",
        "and so does a bypass that is set"),
      ([lower], "\"bypass\": [\"127.0.0.1\"], \"env\": true", "1",
        "a host that bypass names is reached directly, whatever curl reads"),
      ([("NO_PROXY", "127.0.0.1")], ownProxy, "3",
        "and any other through the proxy, whatever curl reads"),
      ([upper], unset, "1", "an empty url is no proxy")] do
    let got ← port env options
    check (got == want) s!"{msg} ({got})"
  for (host, named) in [("api.test", true), ("test", true), (".test", true), ("*", true),
      ("pi.test", false), ("other.test", false)] do
    check (SdkFeatures.namesHost #["none.test", host] "http://api.test:80/moon" == named)
      s!"bypass {host} {if named then "names" else "does not name"} api.test"

def main (args : List String) : IO UInt32 := do
  let sctx ← mkCtx
  if let ["proxy-probe", options] := args then
    (proxyProbe options).run sctx
    return 0
  (TestUtility.whenGenerated #["paging"] "a followed link" followedLinkCases).run sctx
  (TestUtility.whenGenerated #["proxy"] "the proxy" proxyCases).run sctx
  let p ← npass.get
  let f ← nfail.get
  IO.println s!"\ncall: PASS {p}  FAIL {f}"
  return if f > 0 then 1 else 0
