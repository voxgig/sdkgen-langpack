-- How construction treats a client's options, as this SDK's config describes
-- them: a client built outside test mode with none of its credential, or only
-- part of it where the project requires it, is refused; otherwise it is
-- created, and its one request carries what it was given. An option at a key
-- it has left, in a form it had, retired, or a credential no scheme reads is
-- refused before anything else, naming the deepest such key. A write into the
-- options a caller can reach changes no request.

{-# LANGUAGE PatternSynonyms #-}
module TConstruction (tests) where

import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Char (isDigit, toLower, toUpper)
import Data.IORef
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)

import VoxgigStruct (Value (..), pattern Str, clone, deepEqual, emptyList, emptyMap, isNoval, keysof, listItems, mkList, stringify, vint)
import SdkTypes
import SdkHelpers
import SdkRuntime (base64Encode, cleanUtil, options, makeContextImpl, makeOptionsUtil, makeRequestUtil, makeResponseUtil, makeSpecUtil)
import SdkOption (featurePath, kindOf, optionEntries, optionEntry, optionPath, placeAt, splitPath, walkKeys)
import qualified SdkClient as C
import qualified SdkFeatures as F
import SdkConfig (makeConfig)
import Testutil

-- A base of its own, so the client takes the first scheme, not a server's.
keylessBase :: String
keylessBase = "https://keyless.example.test"

type Sent = IORef [(String, [(String, String)])]

-- The options the first scheme reads its credential from.
bound :: [String]
bound = take 2 boundIds

strNames :: Value -> IO [String]
strNames v = case v of
  VList _ -> do xs <- listItems v; pure [s | Str s <- xs]
  _ -> pure []

ensure :: Bool -> String -> IO ()
ensure ok msg = unless ok (ioError (userError msg))

-- Options holding a value at each of these paths.
holding :: [String] -> Value -> IO Value
holding paths value = do
  out <- emptyMap
  forM_ paths $ \path -> place out path value False
  pure out

-- These options with auth switched off, at the path this SDK sets it.
offWith :: Value -> IO Value
offWith opts = do
  out <- case opts of VMap _ -> clone opts; _ -> emptyMap
  place out (pathOf "auth.active") (VBool False) False
  pure out

off :: IO Value
off = offWith VNoval

pairsOf :: Value -> IO [(String, Value)]
pairsOf m = do ks <- keysof m; mapM (\k -> (,) k <$> getp m k) ks

-- Options switching the secrets feature on or off.
secretsSwitch :: Bool -> IO Value
secretsSwitch on = do
  active <- jo [("active", VBool on)]
  secrets <- jo [("secrets", active)]
  jo [("feature", secrets)]

-- An option's value in the config, at the path the model gives it.
configAt :: Value -> String -> IO Value
configAt cfg oid = do
  opts <- getp cfg "options"
  walkKeys opts (splitPath (optionPath oid))

-- A list the first scheme gives, else the config's.
schemeNames :: Value -> Value -> String -> IO [String]
schemeNames first cfg key = do
  v <- case first of VMap _ -> getp first key; _ -> pure VNoval
  case v of
    VList _ -> strNames v
    _ -> strNames =<< getp cfg key

-- The first scheme's placement, else the config's.
authOf :: Value -> Value -> IO Value
authOf first cfg = do
  v <- case first of VMap _ -> getp first "auth"; _ -> pure VNoval
  case v of
    VMap _ -> pure v
    _ -> do
      a <- configAt cfg "auth"
      case a of VMap _ -> pure a; _ -> emptyMap

-- Where a placement puts the credential, and under which name.
whereOf, givenOf :: Value -> IO String
whereOf auth = case auth of
  VMap _ -> do
    v <- getp auth "in"
    pure (case v of Str s | not (null s) -> map toLower s; _ -> "header")
  _ -> pure "header"
givenOf auth = case auth of
  VMap _ -> do v <- getp auth "name"; pure (case v of Str s -> s; _ -> "")
  _ -> pure ""

-- A live client's options at their paths. Where the model requires an option
-- they leave unset, the client is in test mode, which exempts it.
live :: Value -> IO Value
live opts = do
  placed <- atPath opts
  unset <- or <$> forM [e | e <- optionEntries, oeRequired e] (\e -> do
    v <- walkKeys placed (oeKeys e)
    pure (case v of VNoval -> True; VNull -> True; Str "" -> True; _ -> False))
  when unset (placeAt placed (oeKeys (optionEntry "test.active")) (VBool True))
  pure placed

-- A config of its own: a credential required, two servers, one templated.
probeConfig :: IO Value
probeConfig = do
  mainV <- jo [("name", Str "Probe")]
  secrets <- emptyMap
  test <- emptyMap
  feature <- jo [("secrets", secrets), ("test", test)]
  region <- jo [("region", Str "eu")]
  server <- jo [("variable", region)]
  options <- atPath =<< jo [("base", Str "https://{region}.api.example.test"), ("server", server)]
  variables <- jo [("region", Str "eu")]
  production <- jo [ ("name", Str "production"), ("url", Str "https://{region}.api.example.test")
                   , ("variables", variables) ]
  sandbox <- jo [("name", Str "sandbox"), ("url", Str "https://sandbox.example.test")]
  servers <- mkList [production, sandbox]
  credential <- mkList [Str (optionPath oid) | oid <- bound]
  jo [ ("main", mainV), ("feature", feature), ("options", options)
     , ("servers", servers), ("credential", credential) ]

-- What make-options returns for options at this SDK's paths, under that config.
made :: Value -> IO Value
made opts = do
  cl <- C.testSdk VNoval VNoval
  root <- readIORef (clRootctx cl)
  ctx <- makeContextImpl (defaultCtxSpec { csClient = Just cl, csUtility = Just (clUtility cl) }) root
  writeIORef (cConfig ctx) =<< probeConfig
  writeIORef (cOptions ctx) opts
  makeOptionsUtil ctx

-- The same for options a test writes where the generator sets them.
construct :: Value -> IO Value
construct opts = atHome =<< made =<< atPath opts

-- The refusal's code and message, or Nothing where nothing was refused. An
-- error other than the SDK's own fails the test.
thrown :: IO a -> IO (Maybe (String, String))
thrown act = do
  r <- try (() <$ act) :: IO (Either SomeException ())
  case r of
    Right () -> pure Nothing
    Left e -> case fromException e of
      Just (SdkException v) -> do code <- errCode v; msg <- errMsg v; pure (Just (code, msg))
      Nothing -> ioError (userError ("not the SDK's own error: " ++ show e))

refused :: Value -> String -> [String] -> IO ()
refused opts code wording = do
  shown <- stringify opts
  r <- thrown (construct opts)
  case r of
    Nothing -> ioError (userError ("construction was not refused: " ++ shown))
    Just (got, msg) -> do
      ensure (code == got) (got ++ ": " ++ msg)
      forM_ wording $ \w -> ensure (w `isInfixOf` msg) (w ++ ": " ++ msg)

answer :: Int -> String -> IO Value
answer status text = do
  hm <- jo [("content-type", Str "application/json")]
  jo [ ("status", vint status), ("statusText", Str text), ("headers", hm)
     , ("body", Str "{}"), ("json", VFunc (\_ _ _ _ -> emptyMap)) ]

-- The url and the headers, by lower-cased name, a transport was given.
transported :: Value -> IO (String, [(String, String)])
transported args = do
  xs <- listItems args
  let (url, fd) = case xs of (Str u : d : _) -> (u, d); _ -> ("", VNoval)
  hv <- case fd of VMap _ -> getp fd "headers"; _ -> pure VNoval
  hs <- case hv of
    VMap _ -> do
      ks <- keysof hv
      concat <$> forM ks (\k -> do
        v <- getp hv k
        pure (case v of Str s -> [(map toLower k, s)]; _ -> []))
    _ -> pure []
  pure (url, hs)

-- Options as a caller sets them: a base, a transport keeping what it was
-- given, and the extra options' keys.
optionsWith :: Sent -> Value -> IO Value
optionsWith sent extra = do
  let fetch = VFunc (\_ args _ _ -> do
        req <- transported args
        modifyIORef sent (++ [req])
        answer 200 "OK")
  sys <- jo [("fetch", fetch)]
  opts <- jo [("base", Str keylessBase), ("system", sys)]
  case extra of
    VMap _ -> pairsOf extra >>= mapM_ (uncurry (setp opts))
    _ -> pure ()
  pure opts

oneRequest :: Sent -> Value -> IO (String, [(String, String)])
oneRequest sent opts = do
  cl <- newSdkAt opts
  fa <- jo [("path", Str "/keyless"), ("method", Str "GET")]
  res <- F.direct cl fa
  okv <- getp res "ok"
  errv <- getp res "err"
  emsg <- case errv of VMap _ -> errMsg errv; _ -> pure (vstring errv)
  ensure (isTrueV okv) ("the request failed: " ++ emsg)
  reqs <- readIORef sent
  ensure (1 == length reqs) ("requests: " ++ show (length reqs))
  pure (head reqs)

-- What one request of a client of these options carried.
sentWith :: Value -> IO (String, [(String, String)])
sentWith given = do
  sent <- newIORef []
  cl <- C.newSdk =<< atPath =<< optionsWith sent given
  res <- F.direct cl =<< jo [("path", Str "/probe"), ("method", Str "GET")]
  okv <- getp res "ok"
  ensure (isTrueV okv) "the request failed"
  reqs <- readIORef sent
  case reqs of
    (first : _) -> pure first
    [] -> ioError (userError "no request was sent")

queryParam :: String -> String -> Maybe String
queryParam name url = case break (== '?') url of
  (_, '?' : q) -> lookup name
    [(k, drop 1 v) | p <- words (map (\ch -> if '&' == ch then ' ' else ch) q), let (k, v) = break (== '=') p]
  _ -> Nothing

carriesNone :: Value -> (String, [(String, String)]) -> IO ()
carriesNone auth (url, hs) = do
  at <- whereOf auth
  given <- givenOf auth
  let seen = show (url, hs)
      scheme v = takeWhile (/= ' ') (map toLower v)
  forM_ (["authorization", "cookie"] ++ [map toLower given | "header" == at, not (null given)])
    (\h -> ensure (isNothing (lookup h hs)) (h ++ " was sent: " ++ seen))
  ensure (not (any (\(_, v) -> scheme v `elem` ["basic", "bearer"]) hs))
    ("a credential header was sent: " ++ seen)
  when ("query" == at && not (null given)) $
    ensure (isNothing (queryParam given url)) ("the credential parameter was sent: " ++ seen)

-- Where the scheme puts the credential, and what went there.
carried :: Value -> (String, [(String, String)]) -> IO String
carried auth (url, hs) = do
  at <- whereOf auth
  given <- givenOf auth
  pure $ if "query" == at
    then maybe "" (\v -> given ++ "=" ++ v ++ " in the query") (queryParam given url)
    else
      let name = if "cookie" == at then "cookie"
                 else if null given then "authorization" else map toLower given
      in maybe "" (\v -> name ++ ": " ++ v) (lookup name hs)

tests :: Counters -> IO ()
tests c = do
  cfg <- makeConfig
  first <- firstScheme
  required <- schemeNames first cfg "credential"
  needs <- schemeNames first cfg "needs"
  auth <- authOf first cfg
  -- Whether the config itself sets a credential the first scheme reads.
  configured <- or <$> forM (take 1 boundIds) (\oid -> do
    v <- configAt cfg oid
    pure (case v of Str s -> not (null s); _ -> False))
  kind <- case first of VMap _ -> vstring <$> getp first "kind"; _ -> pure ""
  let signs = "hmac" == kind
      signsWhy = "the first scheme signs, which the hmac feature does"
      keyedWhy = "this SDK's config sets a credential"
      keylessly name act
        | signs = skipTest c name signsWhy
        | configured = skipTest c name keyedWhy
        | otherwise = runAction c name act
  if null bound
    then skipTest c "construction.no_credential" "this SDK declares no scheme, so no credential is required"
    else runAction c "construction.no_credential" noCredential
  runAction c "construction.exemptions" exemptions
  runAction c "construction.names_a_server" namesServer
  runAction c "construction.server_variable" serverVariable
  runAction c "construction.invalid_option" invalidOption
  runAction c "construction.feature_unknown" featureUnknown
  keylessly "construction.keyless" (keyless auth required)
  if configured
    then skipTest c "construction.keyless_auth_off" keyedWhy
    else runAction c "construction.keyless_auth_off" (keylessOff auth)
  if configured || length required < 2
    then skipTest c "construction.partly_set" "the scheme requires fewer than two options"
    else runAction c "construction.partly_set" (partlySet required)
  if configured || null bound
    then skipTest c "construction.keyed" "this SDK's config sets a credential or no scheme reads one"
    else runAction c "construction.keyed" (keyedClient auth required)
  keylessly "construction.keyless_401" (keyless401 auth required needs)
  runAction c "construction.moved" movedTest
  runAction c "construction.retyped" retypedTest
  runAction c "construction.retired" retiredTest
  if null unusedCases && null unusedTaken
    then skipTest c "construction.unused" "this SDK reads every credential its table holds"
    else runAction c "construction.unused" unusedTest
  runAction c "construction.deepest" deepestTest
  unsetRequired <- filterM (\e -> do
      v <- configAt cfg (oeId e)
      pure (case v of VNoval -> True; VNull -> True; Str "" -> True; _ -> False))
    [e | e <- optionEntries, oeRequired e]
  if null unsetRequired
    then skipTest c "construction.required" "this SDK requires no option its config leaves unset"
    else runAction c "construction.required" (requiredTest cfg unsetRequired)
  runAction c "construction.test_active" testActiveTest
  runAction c "construction.list_replaces" listTest
  runAction c "construction.map_expected" mapTest
  schemes <- configSchemes
  placing <- filterM (\s -> (`elem` placingKinds) . vstring <$> getp s "kind") schemes
  if null placing
    then skipTest c "construction.scheme_credential" "this SDK declares no scheme that places a credential"
    else runAction c "construction.scheme_credential" (schemeTest placing)
  runAction c "construction.option_writes" optionWrites
  runAction c "construction.call_headers" (callHeadersTest auth)

noCredential :: IO ()
noCredential = do
  let credential = map optionPath bound
  none <- emptyMap
  refused none "auth_required"
    [ "set the " ++ intercalate " and " credential ++ " option"
    , "set " ++ pathOf "auth.active" ++ " to false" ]
  when (1 < length bound) $ do
    let lastOne = "the " ++ last credential ++ " option"
    partial <- holding (init credential) (Str "k1")
    refused partial "auth_required" [lastOne]
    blank <- holding (init credential) (Str "k1")
    place blank (last credential) (Str "") False
    refused blank "auth_required" [lastOne]
  refused' <- secretsSwitch False
  refused refused' "auth_required" []

exemptions :: IO ()
exemptions = do
  cred <- credentialOf Nothing (Str "k1") (Str "s1")
  authoff <- off
  testOn <- jo [("active", VBool True)]
  testMode <- jo [("test", testOn)]
  featureOn <- jo [("active", VBool True)]
  featureTest <- jo [("test", featureOn)]
  featureMode <- jo [("feature", featureTest)]
  secrets <- secretsSwitch True
  forM_ [cred, authoff, testMode, featureMode, secrets] (\opts -> () <$ construct opts)

namesServer :: IO ()
namesServer = do
  let server pairs = do s <- jo pairs; pure ("server", s)
      expect pairs want = do
        opts <- offWith =<< jo pairs
        shown <- stringify opts
        out <- construct opts
        base <- getp out "base"
        ensure (want == vstring base) (shown ++ ": " ++ vstring base)
  sandbox <- server [("name", Str "sandbox")]
  expect [sandbox] "https://sandbox.example.test"
  production <- server [("name", Str "production")]
  expect [production] "https://eu.api.example.test"
  sandbox' <- server [("name", Str "sandbox")]
  expect [sandbox', ("base", Str "http://localhost:9000")] "http://localhost:9000"
  expect [] "https://eu.api.example.test"
  us <- jo [("region", Str "us")]
  variable <- server [("variable", us)]
  expect [variable] "https://us.api.example.test"
  prod <- server [("name", Str "prod")]
  refused' <- offWith =<< jo [prod]
  refused refused' "server_unknown" ["'prod'", "production, sandbox"]
  prod' <- server [("name", Str "prod")]
  testOn <- jo [("active", VBool True)]
  inTest <- offWith =<< jo [prod', ("test", testOn)]
  refused inTest "server_unknown" []

serverVariable :: IO ()
serverVariable = do
  let blank = do
        region <- jo [("region", Str "")]
        variable <- jo [("variable", region)]
        pure ("server", variable)
  given <- blank
  opts <- offWith =<< jo [given]
  refused opts "server_var_required"
    [ "the server variable 'region' is required"
    , "https://{region}.api.example.test"
    , "pass { server: { variable: { region: '...' } } } in the SDK options" ]
  given' <- blank
  testOn <- jo [("active", VBool True)]
  out <- construct =<< jo [given', ("test", testOn)]
  base <- getp out "base"
  ensure ("https://test-region.api.example.test" == vstring base) (vstring base)

invalidOption :: IO ()
invalidOption = do
  zz <- jo [("zz", Str "ZZVALUE1")]
  opts <- offWith =<< jo [("base", zz)]
  refused opts "options_invalid" ["base", "ZZVALUE1"]
  -- The value is a credential where the SDK takes one, else a value to clean.
  keys <- credentialPairs Nothing (Str "ZZSECRET1") (Str "s1")
  secret <- if not (null keys) then pure keys else do
    values <- mkList [Str "ZZSECRET1"]
    clean <- jo [("values", values)]
    pure [("clean", clean)]
  zz' <- jo [("zz", Str "ZZSECRET1")]
  r <- thrown (construct =<< jo (secret ++ [("base", zz')]))
  case r of
    Nothing -> ioError (userError "an invalid base was taken")
    Just (code, msg) -> do
      ensure ("options_invalid" == code) (code ++ ": " ++ msg)
      ensure (not ("ZZSECRET1" `isInfixOf` msg)) msg

featureUnknown :: IO ()
featureUnknown = do
  let on = jo [("active", VBool True)]
      features pairs = do f <- jo pairs; pure ("feature", f)
  nosuch <- on
  given <- features [("nosuch", nosuch)]
  refused' <- offWith =<< jo [given]
  refused refused' "feature_unknown" ["no feature is named 'nosuch'", "the SDK generates secrets, test"]
  item <- jo [("active", VBool True), ("name", Str "nosuch")]
  listed <- mkList [item]
  asList <- offWith =<< jo [("feature", listed)]
  refused asList "feature_unknown" ["'nosuch'"]
  nosuch' <- on
  secrets <- on
  withSecrets <- jo . (: []) =<< features [("nosuch", nosuch'), ("secrets", secrets)]
  refused withSecrets "feature_unknown" ["'nosuch'"]
  values <- mkList [Str "nosuch"]
  clean <- jo [("values", values)]
  nosuch'' <- on
  cleaned <- features [("nosuch", nosuch'')]
  masked <- offWith =<< jo [("clean", clean), cleaned]
  refused masked "feature_unknown" ["no feature is named '[redacted]'"]
  inactive <- jo [("active", VBool False)]
  _ <- construct =<< offWith =<< jo . (: []) =<< features [("nosuch", inactive)]
  bare <- emptyMap
  _ <- construct =<< offWith =<< jo . (: []) =<< features [("nosuch", bare)]
  carrier <- jo [("name", Str "nosuch")]
  extend <- mkList [carrier]
  nosuch''' <- on
  carriedOpts <- offWith =<< jo . (: [("extend", extend)]) =<< features [("nosuch", nosuch''')]
  case oeRetired (optionEntry "extend") of
    Nothing -> () <$ construct carriedOpts
    Just _ -> refused carriedOpts "option_retired" ["the extend option is retired"]

keyless :: Value -> [String] -> IO ()
keyless auth required = do
  sent <- newIORef []
  opts <- optionsWith sent VNoval
  if not (null required)
    then do
      r <- thrown (newSdkAt opts)
      case r of
        Nothing -> ioError (userError "a client with no credential was created")
        Just (code, msg) -> do
          ensure ("auth_required" == code) (code ++ ": " ++ msg)
          forM_ required (\n -> ensure (n `isInfixOf` msg) (n ++ ": " ++ msg))
          ensure (("set " ++ pathOf "auth.active" ++ " to false") `isInfixOf` msg) msg
      count <- length <$> readIORef sent
      ensure (0 == count) "a request was sent"
      putStrLn ("keyless: refused without " ++ intercalate ", " required)
    else do
      carriesNone auth =<< oneRequest sent opts
      putStrLn "keyless: sent 1 request, no credential"

keylessOff :: Value -> IO ()
keylessOff auth = do
  sent <- newIORef []
  authoff <- authOff
  opts <- optionsWith sent =<< jo [("auth", authoff)]
  carriesNone auth =<< oneRequest sent opts
  putStrLn "keyless: with auth off, sent 1 request, no credential"

partlySet :: [String] -> IO ()
partlySet required = forM_ required $ \missing -> do
  sent <- newIORef []
  let given = filter (/= missing) required
  opts <- optionsWith sent =<< holding given (Str "k1")
  r <- thrown (newSdkAt opts)
  case r of
    Nothing -> ioError (userError ("a client without " ++ missing ++ " was created"))
    Just (code, msg) -> do
      ensure ("auth_required" == code) (code ++ ": " ++ msg)
      ensure (("set the " ++ missing ++ " option,") `isInfixOf` msg) msg
  count <- length <$> readIORef sent
  ensure (0 == count) "a request was sent"
  putStrLn ("keyless: refused without " ++ missing ++ ", given " ++ intercalate ", " given)

keyedClient :: Value -> [String] -> IO ()
keyedClient auth required = do
  sent <- newIORef []
  let set = if null required then map optionPath (take 1 bound) else required
      second = case bound of (_ : s : _) -> Just (optionPath s); _ -> Nothing
  placed <- withRequired =<< atPath =<< optionsWith sent VNoval
  forM_ set $ \name -> place placed name (Str (if Just name == second then "s1" else "k1")) False
  cl <- C.newSdk placed
  res <- F.direct cl =<< jo [("path", Str "/keyless"), ("method", Str "GET")]
  okv <- getp res "ok"
  ensure (isTrueV okv) "the request failed"
  reqs <- readIORef sent
  ensure (1 == length reqs) ("requests: " ++ show (length reqs))
  what <- carried auth (head reqs)
  ensure (not (null what)) ("no credential was sent: " ++ show (head reqs))
  putStrLn ("keyed: " ++ intercalate ", " set ++ " set, sent 1 request with " ++ what)

-- The keyless client's request answered 401, through the steps an operation
-- takes from its point to its response: the error names the options the
-- scheme takes that the client has not set, and only those. With auth
-- switched off it says that, and with a credential it reads as it always has.
keyless401 :: Value -> [String] -> [String] -> IO ()
keyless401 auth required needs = do
  lastSent <- newIORef ([] :: [(String, String)])
  let respond pairs = do
        let fetch = VFunc (\_ args _ _ -> do
              (_, hs) <- transported args
              writeIORef lastSent hs
              answer 401 "Unauthorized")
        sys <- jo [("fetch", fetch)]
        placed <- withRequired =<< atPath =<< jo [("base", Str keylessBase), ("system", sys)]
        forM_ pairs $ \(path, v) -> place placed path v False
        cl <- C.newSdk placed
        root <- readIORef (clRootctx cl)
        ctx <- makeContextImpl (defaultCtxSpec { csOpname = Just "list", csClient = Just cl
                                               , csUtility = Just (clUtility cl) }) root
        params <- emptyList
        args <- jo [("params", params)]
        plist <- emptyList
        alias <- emptyMap
        transform <- emptyMap
        parts <- emptyList
        point <- jo [ ("parts", parts), ("args", args), ("params", plist)
                    , ("alias", alias), ("transform", transform) ]
        writeIORef (cPoint ctx) point
        forM_ [makeSpecUtil, makeRequestUtil, makeResponseUtil] $ \step -> do
          (_, merr) <- step ctx
          case merr of Just e -> throwIO (SdkException e); Nothing -> pure ()
        result <- readIORef (cResult ctx)
        err <- getp result "err"
        code <- errCode err
        msg <- errMsg err
        st <- getp result "status"
        ensure ("request_status" == code) (code ++ ": " ++ msg)
        ensure (401 == toInt st) ("status: " ++ show (toInt st))
        pure msg
      bare = "request: 401: Unauthorized"
      unset ns = ": the " ++ intercalate " and " ns
        ++ (if 1 < length ns then " options are" else " option is") ++ " not set"
      expect got want = ensure (got == want) ("expected: " ++ want ++ "\n  actual:   " ++ got)
      authoff = [(pathOf "auth.active", VBool False)]
      k1 names = [(n, Str "k1") | n <- names]

  when (null required) $ do
    got <- respond []
    expect got (if null needs then bare else bare ++ unset needs)
    putStrLn ("keyless: 401 names " ++ (if null needs then "no option" else intercalate " and " needs))
    when (1 < length needs) $ do
      let set = drop 1 needs
      partly <- respond (k1 set)
      expect partly (bare ++ unset (take 1 needs))
      putStrLn ("keyless: 401 with " ++ intercalate " and " set ++ " set names " ++ head needs)
  unless (null needs) $ do
    got <- respond authoff
    expect got (bare ++ ": auth is switched off for this client")
    putStrLn "keyless: 401 with auth off says so"
  keys <- if not (null needs) then pure (k1 needs)
    else pairsOf =<< atPath =<< credentialOf Nothing (Str "k1") VNoval
  keyedGot <- respond keys
  expect keyedGot bare
  putStrLn ("keyless: 401 with a credential reads " ++ keyedGot)

  -- The caller's own header under the scheme's name, its first letter upper
  -- case: where it went out, the refusal names no option. The config omits
  -- the name where it is the default.
  when (null required) $ do
    at <- whereOf auth
    named <- case auth of VMap _ -> getp auth "name"; _ -> pure VNoval
    let lower = map toLower (case named of
          Str s -> s
          _ -> if null needs then "" else "authorization")
    if "header" /= at || null lower
      then putStrLn "keyless: 401 with the caller's own header: none, the scheme places no header"
      else do
        let own = toUpper (head lower) : tail lower
        outcomes <- forM [[], authoff] $ \switched -> do
          hm <- jo [(own, Str "OWN01")]
          said <- respond ((pathOf "headers", hm) : switched)
          hs <- readIORef lastSent
          if Just "OWN01" == lookup lower hs
            then do
              ensure (said == bare) (own ++ " went out, yet the refusal reads: " ++ said)
              pure (1, 1, 0)
            else do
              ensure (null needs || (bare ++ ": ") `isPrefixOf` said) said
              pure (0, 0, 1 :: Int)
        let total f = sum (map f outcomes)
            removed = total (\(_, _, r) -> r)
        putStrLn ("keyless: 401 with the caller's own header: sent " ++ show (total (\(a, _, _) -> a))
          ++ ", bare " ++ show (total (\(_, b, _) -> b))
          ++ (if 0 < removed then ", removed " ++ show removed else ""))

-- A case a constructor refuses before it validates anything: the options,
-- the code, the key it names and the words after it.
data Case = Case { kOpts :: IO Value, kCode :: String, kAt :: String, kText :: String }

movedCases :: [Case]
movedCases =
  [ Case (holding [was] (Str "sample")) "option_moved" was
      ("has moved: set " ++ intercalate " or " (sort paths) ++ " instead")
  | (was, paths) <- Map.toAscList taken ]
  where taken = Map.fromListWith (flip (++)) [(was, [oePath e]) | e <- optionEntries, oeActive e, was <- oeWas e]

-- The form a value had, as the option's record writes it.
literal :: String -> Value
literal text
  | "null" == text = VNull
  | not (null digits) && all isDigit digits = vint (read text)
  | quoted = Str (init (drop 1 text))
  | otherwise = Str text
  where
    digits = case text of ('-' : rest) -> rest; _ -> text
    quoted = case text of (q : _ : _) -> q `elem` "'\"" ; _ -> False

sample :: String -> IO Value
sample from = case from of
  "string" -> pure (Str "prod")
  "map" -> jo [("region", Str "eu")]
  _ -> pure VNull

splitOnText :: String -> String -> [String]
splitOnText sep = go ""
  where
    go acc [] = [reverse acc]
    go acc s@(ch : rest)
      | sep `isPrefixOf` s = reverse acc : go "" (drop (length sep) s)
      | otherwise = go (ch : acc) rest

earlierCases :: [Case]
earlierCases =
  [ Case (holding [eaAt ea] =<< value) (eaCode ea) (eaAt ea) (eaText ea)
  | e <- optionEntries, oeActive e, Just ea <- [oeEarlier e]
  , let value = if "option_retyped" == eaCode ea
                  then pure (literal (last (splitOnText " in place of " (eaText ea))))
                  else sample (eaFrom ea) ]

retiredCases :: [Case]
retiredCases =
  [ Case (holding [oePath e] (VBool True)) "option_retired" (oePath e) ("is retired: " ++ why)
  | e <- optionEntries, Just why <- [oeRetired e] ]

-- A credential no scheme reads, at its path or at a former path that only
-- such options list, the first of them in the table giving the reason.
unusedCases :: [Case]
unusedCases = reverse (snd (foldl step ([], []) (sortOn oeSlot optionEntries)))
  where
    listed = [was | e <- optionEntries, oeActive e, was <- oeWas e]
    step acc e = case oeUnused e of
      Nothing -> acc
      Just why -> foldl (\(seen, out) at ->
          if at `elem` listed || at `elem` seen then (seen, out)
          else (at : seen, Case (holding [at] (Str "sample")) "option_unused" at ("is not used: " ++ why) : out))
        acc (oePath e : oeWas e)

-- A path an active option lists is refused as moved, though an unused
-- option sits at it.
unusedTaken :: [Case]
unusedTaken = [k | e <- optionEntries, isJust (oeUnused e), Just k <- [Map.lookup (oePath e) movedAt]]
  where movedAt = Map.fromList [(kAt k, k) | k <- movedCases]

refusedAs :: Value -> IO (String, String)
refusedAs opts = maybe ("", "") id <$> thrown (made opts)

checkCases :: [Case] -> IO ()
checkCases cases = do
  failed <- fmap concat $ forM cases $ \k -> do
    opts <- kOpts k
    shown <- stringify opts
    (code, msg) <- refusedAs opts
    let wording = ": the " ++ kAt k ++ " option " ++ kText k
    pure [ shown ++ ": wanted " ++ kCode k ++ " ending " ++ wording ++ ", got " ++ code ++ ": " ++ msg
         | kCode k /= code || not (wording `isSuffixOf` msg) ]
  ensure (null failed) (intercalate "\n" failed)

movedTest :: IO ()
movedTest = do
  let cases = movedCases ++ filter (("option_moved" ==) . kCode) earlierCases
  ensure (not (null cases)) "this SDK's table moves no option"
  checkCases cases
  let twice = length (filter ((" or " `isInfixOf`) . kText) cases)
  putStrLn ("moved: refused " ++ show (length cases) ++ " key(s), " ++ show twice
    ++ " naming more than one option")

retypedTest :: IO ()
retypedTest = do
  let cases = filter (("option_retyped" ==) . kCode) earlierCases
  ensure (not (null cases)) "this SDK's table retypes no option"
  forms <- forM cases $ \k -> do opts <- kOpts k; kindOf <$> walkKeys opts (splitPath (kAt k))
  ensure (all (`elem` forms) ["string", "null"]) (show forms)
  checkCases cases
  putStrLn ("retyped: refused " ++ show (length cases) ++ " value(s)")

retiredTest :: IO ()
retiredTest = do
  ensure (not (null retiredCases)) "this SDK's table retires no option"
  checkCases retiredCases
  putStrLn ("retired: refused " ++ show (length retiredCases) ++ " option(s)")

unusedTest :: IO ()
unusedTest = do
  checkCases (unusedCases ++ unusedTaken)
  putStrLn ("unused: refused " ++ show (length unusedCases) ++ " key(s), " ++ show (length unusedTaken)
    ++ " an active option took over")

-- Given several keys it refuses, the constructor names the deepest, and of
-- keys as deep, the first in the option table.
deepestTest :: IO ()
deepestTest = do
  let movedAt = Map.fromList [(kAt k, k) | k <- movedCases]
      retiredAt = Map.fromList [(kAt k, k) | k <- retiredCases]
      ending k = ": the " ++ kAt k ++ " option " ++ kText k
  ensure (Map.member "prefix" movedAt && Map.member "suffix" movedAt && Map.member "auth.basic" retiredAt)
    (show (Map.keys movedAt ++ Map.keys retiredAt))
  basic <- jo [("basic", VBool True)]
  (code, msg) <- refusedAs =<< jo [("prefix", Str "x"), ("auth", basic)]
  ensure ("option_retired" == code && ending (retiredAt Map.! "auth.basic") `isSuffixOf` msg) msg
  let slot = Map.fromList (concat
        [ [(oePath e, oeSlot e) | isJust (oeRetired e)] ++ [(was, oeSlot e) | oeActive e, was <- oeWas e]
        | e <- optionEntries ])
      slotOf k = Map.findWithDefault 0 (kAt k) slot
      -- A shallow key early in the table and a deeper one after it: the first
      -- in the table alone would name the shallow one.
      cases = sortOn slotOf (movedCases ++ retiredCases)
  shallow <- case [k | k <- cases, '.' `notElem` kAt k] of
    (k : _) -> pure k
    [] -> ioError (userError (show (map kAt cases)))
  deep <- case [ k | k <- cases, '.' `elem` kAt k, slotOf k > slotOf shallow
               , takeWhile (/= '.') (kAt k) /= kAt shallow ] of
    (k : _) -> pure k
    [] -> ioError (userError (show (map kAt cases)))
  both <- kOpts shallow
  deeper <- kOpts deep
  pairsOf deeper >>= mapM_ (uncurry (setp both))
  (code2, msg2) <- refusedAs both
  ensure (kCode deep == code2 && ending deep `isSuffixOf` msg2) msg2
  let firstOne = if slot Map.! "prefix" < slot Map.! "suffix" then "prefix" else "suffix"
  (code3, msg3) <- refusedAs =<< jo [("suffix", Str "y"), ("prefix", Str "x")]
  ensure ("option_moved" == code3 && ending (movedAt Map.! firstOne) `isSuffixOf` msg3) msg3

requiredTest :: Value -> [OptionEntry] -> IO ()
requiredTest cfg unset = do
  nameV <- getpathS cfg "main.name"
  let sdkname = case nameV of Str s | not (null s) -> s; _ -> "SDK"
  r <- thrown (C.newSdk =<< atPath =<< offWith =<< jo [("base", Str keylessBase)])
  case r of
    Nothing -> ioError (userError "a client without a required option was created")
    Just (code, msg) -> do
      ensure ("option_required" == code) (code ++ ": " ++ msg)
      let want = sdkname ++ ": the " ++ oePath (head unset) ++ " option is required"
      ensure (want == msg) ("expected: " ++ want ++ "\n  actual:   " ++ msg)
  inTest <- thrown (C.newSdk =<< live =<< offWith =<< jo [("base", Str keylessBase)])
  ensure (isNothing inTest) ("a test client was refused: " ++ show inTest)
  _ <- C.testSdk VNoval VNoval
  putStrLn ("required: refused " ++ show (length unset) ++ " option(s) left unset")

testActiveTest :: IO ()
testActiveTest = do
  let testOn = do on <- jo [("active", VBool True)]; atPath =<< jo [("test", on)]
  out <- made =<< testOn
  a <- walkKeys out (oeKeys (optionEntry "test.active"))
  ensure (isTrueV a) "test.active was not kept"
  b <- walkKeys out (splitPath (featurePath "test" "active"))
  ensure (isTrueV b) "the test feature was not switched on"
  cl <- C.newSdk =<< testOn
  held <- options cl
  on <- walkKeys held (splitPath (featurePath "test" "active"))
  ensure (isTrueV on) "the client's test feature is off"
  mode <- readIORef (clMode cl)
  ensure ("test" == mode) ("mode: " ++ mode)

listTest :: IO ()
listTest = do
  let entry = optionEntry "clean.keys"
  dflt <- case oeDefault entry of
    Just d@(CVList xs) | 1 < length xs -> strNames =<< buildCV d
    _ -> ioError (userError "clean.keys has no default of several keys")
  keys <- mkList [Str "zzkey"]
  clean <- jo [("keys", keys)]
  given <- strNames =<< flip walkKeys (oeKeys entry) =<< made =<< atPath =<< offWith =<< jo [("clean", clean)]
  ensure (["zzkey"] == given) (show given)
  kept <- strNames =<< flip walkKeys (oeKeys entry) =<< made =<< atPath =<< off
  ensure (dflt == kept) (show kept)

-- Each map an option with a default sits in: an empty one is filled, and a
-- value of another kind is refused, never replaced by the defaults. So is one
-- in place of the feature map that test mode switches the mock on in.
mapTest :: IO ()
mapTest = do
  let typed = [e | e <- optionEntries, oeActive e, isJust (oeDefault e)]
      maps = sort (nub [ intercalate "." (take i keys)
                       | e <- typed, let keys = splitPath (oePath e), i <- [1 .. length keys - 1] ])
  ensure (not (null maps)) "this SDK's table has no option with a default inside a map"
  forM_ maps $ \path -> do
    given <- holding [path] =<< emptyMap
    place given (pathOf "auth.active") (VBool False) False
    out <- made given
    forM_ [e | e <- typed, (path ++ ".") `isPrefixOf` oePath e] $ \e -> do
      want <- maybe (pure VNoval) buildCV (oeDefault e)
      got <- walkKeys out (oeKeys e)
      same <- deepEqual want got
      shown <- stringify got
      ensure same (oePath e ++ ": " ++ shown)
  let testmode opts = do place opts (oePath (optionEntry "test.active")) (VBool True) False; pure opts
  given <- sequence [holding [path] v | path <- maps, v <- [vint 123, Str "x"]]
  feature <- sequence [ testmode =<< holding [path] (vint 5)
                      | path <- [oePath (optionEntry "feature"), pathOf "feature.test"] ]
  let cases = given ++ feature
  forM_ cases $ \opts -> do
    shown <- stringify opts
    r <- thrown (made opts)
    case r of
      Nothing -> ioError (userError ("not refused: " ++ shown))
      Just (code, msg) -> ensure ("options_invalid" == code) (shown ++ ": " ++ code ++ ": " ++ msg)
  putStrLn ("construction: refused " ++ show (length cases) ++ " value(s) given where a map is expected")

-- Each scheme of this SDK reads its credential from the options its kind
-- binds, wherever this SDK sets them, and switching auth off sends none.
schemeTest :: [Value] -> IO ()
schemeTest schemes = forM_ schemes $ \scheme -> do
  keys <- credentialOf (Just scheme) (Str "ZZKEY01") (Str "ZZPASS01")
  names <- keysof keys
  ensure (not (null names)) "a scheme binds no option"
  given <- clone keys
  name <- getp scheme "name"
  case name of
    Str n | not (null n) -> setp given "auth" =<< jo [("scheme", Str n)]
    _ -> pure ()
  wire <- sentWith given
  let seen = show wire
  kind <- vstring <$> getp scheme "kind"
  if "basic" == kind
    then do
      let pair = base64Encode "ZZKEY01:ZZPASS01"
      ensure (any ((pair `isInfixOf`) . snd) (snd wire)) seen
    else ensure ("ZZKEY01" `isInfixOf` seen) seen
  offWire <- show <$> (sentWith =<< offWith keys)
  ensure (not ("ZZKEY01" `isInfixOf` offWire) && not ("ZZPASS01" `isInfixOf` offWire)) offWire
  putStrLn ("credential: " ++ kind ++ " through " ++ intercalate ", " names ++ ", none with auth off")

-- What a caller can write into: the client's options and its root context's,
-- at any depth, or a new map in their place. None of it reaches a request or
-- options.
optionWrites :: IO ()
optionWrites = do
  sent <- newIORef []
  let fetch = VFunc (\_ args _ _ -> do
        req <- transported args
        modifyIORef sent (++ [req])
        answer 200 "OK")
      before = "http://before.example.test"
      after = "http://after.example.test"
      rootOf cl = readIORef (clRootctx cl) >>= maybe (ioError (userError "options: a client has no root context")) pure
      holders =
        [ ("the client's options", \cl -> pure (clOptions cl))
        , ("the root context's options", \cl -> cOptions <$> rootOf cl) ]
      writes =
        [ ("a header added inside the headers map", Just (pathOf "headers" ++ ".x-written", "written"))
        , ("base replaced", Just (pathOf "base", after))
        , ("a new map assigned", Nothing) ]
      text v = case v of Str s -> s; _ -> ""
  forM_ holders $ \(holder, holdingRef) -> forM_ writes $ \(write, at) -> do
    let label = "options: " ++ holder ++ ", " ++ write
    kept <- jo [("x-kept", Str "kept")]
    sys <- jo [("fetch", fetch)]
    authoff <- authOff
    cl <- newSdkAt =<< jo [("auth", authoff), ("base", Str before), ("headers", kept), ("system", sys)]
    ref <- holdingRef cl
    case at of
      Just (path, value) -> do
        held <- readIORef ref
        placeAt held (splitPath path) (Str value)
        now <- walkKeys held (splitPath path)
        ensure (value == text now) (label ++ ": not written in place")
      Nothing -> do
        hw <- jo [("x-written", Str "written")]
        writeIORef ref =<< atPath =<< jo [("base", Str after), ("headers", hw)]
    writeIORef sent []
    res <- F.direct cl =<< jo [("path", Str "/written"), ("method", Str "GET")]
    okv <- getp res "ok"
    ensure (isTrueV okv) (label ++ ": the request failed")
    reqs <- readIORef sent
    (url, headers) <- case reqs of
      (first : _) -> pure first
      [] -> ioError (userError (label ++ ": no request was sent"))
    ensure (url == before ++ "/written") (label ++ ": the request went to " ++ url)
    ensure (Just "kept" == lookup "x-kept" headers) (label ++ ": the header built with was not sent")
    ensure (isNothing (lookup "x-written" headers)) (label ++ ": a header written in was sent")
    read' <- atHome =<< options cl
    base <- getp read' "base"
    ensure (before == text base) (label ++ ": options reads the base " ++ text base)
    hs <- getp read' "headers"
    written <- case hs of VMap _ -> getp hs "x-written"; _ -> pure VNoval
    ensure (isNoval written) (label ++ ": options reads a header written in")
  putStrLn "options: 3 writes into the client's options and 3 into the root context's, no request changed"

-- A call's own headers, in its control, reach that call alone: a name in any
-- case replaces the client's, null removes one, and a credential is masked.
-- Where the scheme places its credential in a header, a call's own goes in
-- its place.
callHeadersTest :: Value -> IO ()
callHeadersTest auth = do
  sent <- newIORef ([] :: [String])
  let fetch = VFunc (\_ args _ _ -> do
        (_, hs) <- transported args
        modifyIORef sent (++ [unwords (sort [k ++ "=" ++ v | (k, v) <- hs, "x-probe-" `isPrefixOf` k])])
        answer 200 "OK")
      call client given = do
        fa <- jo [("path", Str "/probe"), ("method", Str "GET")]
        forM_ given $ \headers -> setp fa "ctrl" =<< jo [("headers", headers)]
        res <- F.direct client fa
        okv <- getp res "ok"
        ensure (isTrueV okv) "the probe request failed"
  sys <- jo [("fetch", fetch)]
  probes <- jo [("x-probe-a", Str "1"), ("x-probe-b", Str "2")]
  cl <- C.newSdk =<< live =<< offWith =<< jo [("base", Str keylessBase), ("headers", probes), ("system", sys)]
  let token = "call-token-k3v8"
  call cl . Just =<< jo [("X-Probe-A", Str "9"), ("x-probe-b", VNull), ("x-probe-c", Str "3")]
  call cl Nothing
  call cl . Just =<< jo [("Authorization", Str ("Bearer " ++ token))]
  got <- readIORef sent
  ensure (3 == length got) ("requests: " ++ show got)
  ensure ("x-probe-a=9 x-probe-c=3" == head got) (head got)
  ensure ("x-probe-a=1 x-probe-b=2" == got !! 1) (got !! 1)
  root <- readIORef (clRootctx cl) >>= maybe (ioError (userError "a client has no root context")) pure
  seen <- vstring <$> cleanUtil root (Str ("sent Bearer " ++ token))
  ensure (not (token `isInfixOf` seen)) ("a call's credential header is masked: " ++ seen)
  at <- whereOf auth
  if "header" /= at || null bound
    then putStrLn "construction: no scheme sends a credential header, so a call's own goes unpinned"
    else do
      creds <- credentialPairs Nothing (Str "client-key-q7") (Str "client-pass-q7")
      named <- jo [("name", Str "x-probe-key")]
      secrets <- secretsSwitch False
      feature <- getp secrets "feature"
      sys' <- jo [("fetch", fetch)]
      opts <- live =<< jo ([("base", Str keylessBase)] ++ creds
        ++ [("auth", named), ("feature", feature), ("system", sys')])
      writeIORef sent []
      keyedCl <- C.newSdk opts
      call keyedCl . Just =<< jo [("X-Probe-Key", Str "call-key-w2")]
      got' <- readIORef sent
      ensure (["x-probe-key=call-key-w2"] == got') (show got')
