-- How construction treats a client's options, as this SDK's config describes
-- them: a client built outside test mode with none of its credential, or only
-- part of it where the project requires it, is refused; otherwise it is
-- created, and its one request carries what it was given. An option at a key
-- it has left, in a form it had, retired, or a credential no scheme reads is
-- refused before anything else, naming the deepest such key. A write into the
-- options a caller can reach changes no request.

{-# LANGUAGE PatternSynonyms #-}
module TConstruction (tests) where

import Control.Exception (SomeException, fromException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Char (isDigit, toLower)
import Data.IORef
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)

import VoxgigStruct (Value (..), pattern Str, clone, deepEqual, emptyMap, isNoval, isNullish, keysof, listItems, mkList, stringify, vint)
import SdkTypes
import SdkHelpers
import SdkRuntime (base64Encode, cleanUtil, options, makeContextImpl, makeOptionsUtil)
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

-- Options switching a feature on or off.
featureSwitch :: String -> Bool -> IO Value
featureSwitch name on = do
  active <- jo [("active", VBool on)]
  feature <- jo [(name, active)]
  jo [("feature", feature)]

secretsSwitch :: Bool -> IO Value
secretsSwitch = featureSwitch "secrets"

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

-- The first of the servers the tests declare, by the name this SDK's own has
-- where it requires one.
firstServer :: IO String
firstServer = maybe (pure "production") (fmap vstring . buildCV) (oeExample (optionEntry "server.name"))

-- A config of its own: a credential required, two servers, one templated.
probeConfig :: IO Value
probeConfig = do
  named <- firstServer
  mainV <- jo [("name", Str "Probe")]
  secrets <- emptyMap
  test <- emptyMap
  feature <- jo [("secrets", secrets), ("test", test)]
  region <- jo [("region", Str "eu")]
  server <- jo [("variable", region)]
  options <- filled [] =<< atPath =<< jo
    [("base", Str "https://{region}.api.example.test"), ("server", server)]
  variables <- jo [("region", Str "eu")]
  production <- jo [ ("name", Str named), ("url", Str "https://{region}.api.example.test")
                   , ("variables", variables) ]
  sandbox <- jo [("name", Str "sandbox"), ("url", Str "https://sandbox.example.test")]
  servers <- mkList [production, sandbox]
  credential <- mkList [Str (optionPath oid) | oid <- bound]
  jo [ ("main", mainV), ("feature", feature), ("options", options)
     , ("servers", servers), ("credential", credential) ]

-- The same with station generated beside secrets.
stationConfig :: IO Value
stationConfig = do
  cfg <- probeConfig
  feature <- getp cfg "feature"
  setp feature "station" =<< emptyMap
  pure cfg

-- What make-options returns for options at this SDK's paths, under that config.
made :: Value -> IO Value
made = madeUnder probeConfig

madeUnder :: IO Value -> Value -> IO Value
madeUnder config opts = do
  cl <- C.testSdk VNoval VNoval
  root <- readIORef (clRootctx cl)
  ctx <- makeContextImpl (defaultCtxSpec { csClient = Just cl, csUtility = Just (clUtility cl) }) root
  writeIORef (cConfig ctx) =<< config
  writeIORef (cOptions ctx) opts
  makeOptionsUtil ctx

-- The same for options a test writes where the generator sets them. A base or
-- a scheme filled in here would replace the config's.
construct :: Value -> IO Value
construct opts = atHome =<< made =<< filled [pathOf "base", pathOf "auth.scheme"] =<< atPath opts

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
refused = refusedWith construct

refusedWith :: (Value -> IO Value) -> Value -> String -> [String] -> IO ()
refusedWith build opts code wording = do
  shown <- stringify opts
  r <- thrown (build opts)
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

-- What a transport was given: the URL, and the headers as they are, each
-- spelling of a name an entry of its own.
type Wire = (String, Value)

wireOf :: Value -> IO Wire
wireOf args = do
  xs <- listItems args
  let (url, fd) = case xs of (Str u : d : _) -> (u, d); _ -> ("", VNoval)
  hv <- case fd of VMap _ -> getp fd "headers"; _ -> pure VNoval
  (,) url <$> (case hv of VMap _ -> clone hv; _ -> emptyMap)

showWire :: Wire -> IO String
showWire (url, headers) = ((url ++ " ") ++) <$> stringify headers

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
  cl <- newSdkAt =<< optionsWith sent given
  res <- F.direct cl =<< jo [("path", Str "/probe"), ("method", Str "GET")]
  okv <- getp res "ok"
  ensure (isTrueV okv) "the request failed"
  reqs <- readIORef sent
  case reqs of
    (first : _) -> pure first
    [] -> ioError (userError "no request was sent")

-- What one direct call of a client of these options sent, given these beside
-- its path.
directly :: Value -> [(String, Value)] -> IO (Client, Wire)
directly given args = do
  seen <- newIORef []
  sys <- jo [("fetch", VFunc (\_ xs _ _ -> do
    wire <- wireOf xs
    modifyIORef seen (++ [wire])
    answer 200 "OK"))]
  opts <- case given of VMap _ -> clone given; _ -> emptyMap
  setp opts "base" (Str keylessBase)
  setp opts "system" sys
  cl <- newSdkAt opts
  fa <- jo [("path", Str "/probe"), ("method", Str "GET")]
  forM_ args (uncurry (setp fa))
  res <- F.direct cl fa
  okv <- getp res "ok"
  ensure (isTrueV okv) "the request failed"
  sent <- readIORef seen
  case sent of
    [wire] -> pure (cl, wire)
    _ -> ioError (userError ("requests: " ++ show (length sent)))

-- Why a config that starts a feature resolving the credential leaves the
-- keyless tests nothing to prove.
resolvedWhy :: IO (Maybe String)
resolvedWhy = do
  cl <- C.newSdk =<< withRequired =<< atPath =<< offWith =<< jo [("base", Str keylessBase)]
  found <- resolver =<< options cl
  pure ((\name -> "keyless: skipped, the " ++ name ++ " feature resolves the credential") <$> found)

-- Where each scheme that places a credential puts it: a signer signs.
placersOf :: [Value] -> IO [At]
placersOf schemes = mapM atOf =<< filterM (fmap (("hmac" /=) . vstring) . (`getp` "kind")) schemes

alike :: At -> At -> Bool
alike one two = fold one == fold two
  where fold (at, name) = (at, if "header" == at then map toLower name else name)

-- Which of these places a set sends a credential at: of those alike, the last.
sending :: [At] -> [Int]
sending places = [i | (i, at) <- zip [0 ..] places, not (any (alike at) (drop (1 + i) places))]

-- Which of these places are alike to no other.
unshared :: [At] -> [Int]
unshared places = [i | i <- sending places, not (any (alike (places !! i)) (take i places))]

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
  sets <- configSets
  let firstSet = case sets of (s : _) -> s; [] -> VNoval
  -- What the first set is refused without, the options that set it, and its
  -- schemes, by path.
  firstSchemes <- if isNoval firstSet then pure [first | not (isNoval first)] else setSchemesOf firstSet
  required <- if isNoval firstSet then schemeNames first cfg "credential"
    else map optionPath <$> (strNames =<< getp firstSet "credential")
  needs <- if isNoval firstSet then schemeNames first cfg "needs"
    else map optionPath <$> (strNames =<< getp firstSet "option")
  auth <- authOf (case firstSchemes of (s : _) -> s; [] -> VNoval) cfg
  placing <- if isNoval firstSet then pure [auth] else
    mapM (\s -> do a <- getp s "auth"; case a of VMap _ -> pure a; _ -> emptyMap)
      =<< filterM (\s -> ("hmac" /=) . vstring <$> getp s "kind") firstSchemes
  -- Whether the config itself sets a credential the first scheme reads.
  configured <- or <$> forM (take 1 boundIds) (\oid -> do
    v <- configAt cfg oid
    pure (case v of Str s -> not (null s); _ -> False))
  signs <- or <$> mapM (\s -> ("hmac" ==) . vstring <$> getp s "kind") firstSchemes
  firstName <- if isNoval firstSet then pure "" else setName firstSet
  firstReady <- if isNoval firstSet then pure True else buildable firstSet
  declared <- placersOf firstSchemes
  why <- resolvedWhy
  let lone = 1 >= length firstSchemes
      signsWhy = "the first scheme signs, which the hmac feature does"
      keyedWhy = "this SDK's config sets a credential"
      keylessly name act
        | signs = skipTest c name signsWhy
        | Just reason <- why = skipTest c name reason
        | configured = skipTest c name keyedWhy
        | otherwise = runAction c name act
  if null bound
    then skipTest c "construction.no_credential" "this SDK declares no scheme, so no credential is required"
    else runAction c "construction.no_credential" noCredential
  runAction c "construction.exemptions" exemptions
  if null bound
    then skipTest c "construction.station" "this SDK declares no scheme, so no credential is required"
    else runAction c "construction.station" stationExempts
  runAction c "construction.names_a_server" namesServer
  runAction c "construction.server_variable" serverVariable
  runAction c "construction.invalid_option" invalidOption
  runAction c "construction.beside_unset" besideUnset
  runAction c "construction.feature_unknown" featureUnknown
  runAction c "construction.feature_settings" featureSettings
  keylessly "construction.keyless" (keyless placing required)
  if configured
    then skipTest c "construction.keyless_auth_off" keyedWhy
    else runAction c "construction.keyless_auth_off" (keylessOff auth)
  case why of
    _ | configured || length required < 2 ->
      skipTest c "construction.partly_set" "the scheme requires fewer than two options"
    Just reason -> skipTest c "construction.partly_set" reason
    Nothing -> runAction c "construction.partly_set" (partlySet firstName required)
  if configured || null bound
    then skipTest c "construction.keyed" "this SDK's config sets a credential or no scheme reads one"
    else if signs then skipTest c "construction.keyed" signsWhy
    else runAction c "construction.keyed" (keyedClient auth required)
  keylessly "construction.keyless_401" (keyless401 firstSchemes auth required needs)
  runAction c "construction.moved" movedTest
  runAction c "construction.retyped" retypedTest
  runAction c "construction.retired" retiredTest
  if null unusedCases && null unusedTaken
    then skipTest c "construction.unused" "this SDK reads every credential its table holds"
    else runAction c "construction.unused" unusedTest
  runAction c "construction.deepest" deepestTest
  if null asked
    then skipTest c "construction.required" "this SDK requires no option"
    else runAction c "construction.required" requiredTest
  runAction c "construction.test_active" testActiveTest
  runAction c "construction.list_replaces" listTest
  runAction c "construction.map_expected" mapTest
  alone <- concat <$> mapM (\s -> (\ss -> case ss of [one] -> [one]; _ -> []) <$> setSchemesOf s) sets
  placingAlone <- filterM (\s -> (`elem` placingKinds) . vstring <$> getp s "kind") alone
  if null placingAlone
    then skipTest c "construction.scheme_credential" "this SDK declares no scheme placing a credential that a set sends alone"
    else runAction c "construction.scheme_credential" (schemeTest placingAlone)
  runAction c "construction.option_writes" optionWrites
  runAction c "construction.call_headers" (callHeadersTest auth lone firstReady)
  case declared of
    [at] | lone && not configured -> maybe
      (runAction c "construction.renamed" (renamedPlace at required))
      (skipTest c "construction.renamed") why
    _ -> skipTest c "construction.renamed" "the first set of this SDK places no one credential a client could rename"
  defaults <- (\v -> case v of VMap _ -> keysof v; _ -> pure []) =<< configAt cfg "headers"
  if null defaults
    then skipTest c "construction.default_headers" "this SDK sends no header by default"
    else runAction c "construction.default_headers" (defaultHeaders defaults)
  runAction c "construction.call_passes" (callPasses lone (take 1 declared))
  setTests c sets firstSet declared why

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

-- Station places the credential at the transport, as secrets does.
stationExempts :: IO ()
stationExempts = do
  on <- filled [] =<< atPath =<< featureSwitch "station" True
  sleeping <- filled [] =<< atPath =<< featureSwitch "station" False
  _ <- madeUnder stationConfig on
  r <- thrown (madeUnder stationConfig sleeping)
  ensure (Just "auth_required" == (fst <$> r)) (show r)
  switchedOff <- featureSwitch "station" False
  refused switchedOff "auth_required" []
  switchedOn <- featureSwitch "station" True
  refused switchedOn "feature_unknown" ["no feature is named 'station'"]
  found <- mapM resolver [on, sleeping]
  ensure ([Just "station", Nothing] == found) (show found)

namesServer :: IO ()
namesServer = do
  named <- firstServer
  let server pairs = do s <- jo pairs; pure ("server", s)
      expect pairs want = do
        opts <- offWith =<< jo pairs
        shown <- stringify opts
        out <- construct opts
        base <- getp out "base"
        ensure (want == vstring base) (shown ++ ": " ++ vstring base)
  sandbox <- server [("name", Str "sandbox")]
  expect [sandbox] "https://sandbox.example.test"
  production <- server [("name", Str named)]
  expect [production] "https://eu.api.example.test"
  sandbox' <- server [("name", Str "sandbox")]
  expect [sandbox', ("base", Str "http://localhost:9000")] "http://localhost:9000"
  expect [] "https://eu.api.example.test"
  us <- jo [("region", Str "us")]
  variable <- server [("variable", us)]
  expect [variable] "https://us.api.example.test"
  prod <- server [("name", Str "prod")]
  refused' <- offWith =<< jo [prod]
  refused refused' "server_unknown" ["'prod'", named ++ ", sandbox"]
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

-- An option is checked beside the ones left unset, whose slots are left open.
-- One set to null is unset too, which an option the project requires may not be.
besideUnset :: IO ()
besideUnset = do
  let entry = optionEntry "limit.buffer"
      keys = oeKeys entry
      refusal = if oeRequired entry then Just "option_required" else Nothing
      outcome at v = do
        opts <- off
        placeAt opts at v
        thrown (made opts)
  unset <- outcome keys VNull
  ensure (refusal == (fst <$> unset)) (show unset)
  given <- outcome keys (VNum 5)
  ensure (isNothing given) (show given)
  forM_ [(keys, [optionPath "limit.buffer"]), (init keys ++ ["stray"], ["Unexpected keys", "stray"])] $
    \(at, wording) -> do
      r <- outcome at (Str "x")
      ensure (maybe False (\(code, msg) -> "options_invalid" == code && all (`isInfixOf` msg) wording) r) (show r)

-- A feature that starts has the settings the model gives it, whether its
-- switch alone is given or the model starts it, and wherever this SDK sets the
-- switch.
featureSettings :: IO ()
featureSettings = do
  cfgfeature <- flip getp "feature" =<< makeConfig
  names <- keysof cfgfeature
  held <- newIORef (0 :: Int)
  let switch name = pathOf ("feature." ++ name ++ ".active")
  forM_ (Nothing : map Just names) $ \on -> do
    given <- offWith =<< atPath =<< jo [("base", Str keylessBase)]
    forM_ on $ \name -> place given (switch name) (VBool True) False
    opts <- filled [] given
    out <- madeUnder makeConfig =<< clone opts
    started <- filterM (fmap isTrueV . walkKeys out . splitPath . switch) names
    forM_ started $ \name -> do
      settings <- flip getp "options" =<< getp cfgfeature name
      keys <- filter (/= "active") <$> keysof settings
      forM_ keys $ \key -> do
        let path = splitPath (pathOf "feature") ++ [name, key]
        mine <- walkKeys opts path
        when (isNullish mine) $ do
          want <- getp settings key
          sameAs (intercalate "." path) want =<< walkKeys out path
          modifyIORef' held (+ 1)
  count <- readIORef held
  putStrLn ("features: a client held " ++ show count ++ " setting(s) of the model")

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

keyless :: [Value] -> [String] -> IO ()
keyless placing required = do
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
      req <- oneRequest sent opts
      forM_ placing (`carriesNone` req)
      putStrLn "keyless: sent 1 request, no credential"

keylessOff :: Value -> IO ()
keylessOff auth = do
  sent <- newIORef []
  authoff <- authOff
  opts <- optionsWith sent =<< jo [("auth", authoff)]
  carriesNone auth =<< oneRequest sent opts
  putStrLn "keyless: with auth off, sent 1 request, no credential"

-- The first set named, so that the refusal names only its options.
partlySet :: String -> [String] -> IO ()
partlySet name required = forM_ required $ \missing -> do
  sent <- newIORef []
  let given = filter (/= missing) required
      named v = if null name then pure v else naming v name []
  opts <- optionsWith sent =<< named =<< holding given (Str "k1")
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

-- What an unauthorized answer says where these schemes lack these options, and
-- the feature that would place a credential for one of them.
unsetSaid :: [Value] -> [String] -> IO String
unsetSaid schemes names = do
  lacking <- filterM (fmap (any ((`elem` names) . optionPath)) . slotIds) schemes
  features <- mapM (`getp` "feature") lacking
  let many = 1 < length names
      listed = if many then intercalate ", " (init names) ++ " and " ++ last names else concat names
      inactive = case [f | Str f <- features] of
        (f : _) -> (if many then ", and" else " and") ++ " the " ++ f ++ " feature is not active"
        [] -> ""
  pure (": the " ++ listed ++ (if many then " options are" else " option is") ++ " not set" ++ inactive)

-- The keyless client's request answered 401, through the steps an operation
-- takes from its point to its response: the error names the options the
-- scheme takes that the client has not set, and only those. With auth
-- switched off it says that, and with a credential it reads as it always has.
keyless401 :: [Value] -> Value -> [String] -> [String] -> IO ()
keyless401 schemes auth required needs = do
  authoff <- pairsOf =<< off
  let respond pairs = (\(_, _, said) -> said) <$> answer401 pairs Nothing []
      bare = "request: 401: Unauthorized"
      expect got want = ensure (got == want) ("expected: " ++ want ++ "\n  actual:   " ++ got)
      k1 names = pairsOf =<< holding names (Str "k1")

  when (null required) $ do
    got <- respond []
    expect got . (bare ++) =<< if null needs then pure "" else unsetSaid schemes needs
    putStrLn ("keyless: 401 names " ++ (if null needs then "no option" else intercalate " and " needs))
    when (1 < length needs) $ do
      let set = drop 1 needs
      partly <- respond =<< k1 set
      expect partly . (bare ++) =<< unsetSaid schemes (take 1 needs)
      putStrLn ("keyless: 401 with " ++ intercalate " and " set ++ " set names " ++ head needs)
  unless (null needs) $ do
    got <- respond authoff
    expect got (bare ++ ": auth is switched off for this client")
    putStrLn "keyless: 401 with auth off says so"
  keys <- if not (null needs) then k1 needs else credentialPairs Nothing (Str "k1") VNoval
  keyedGot <- respond keys
  expect keyedGot bare
  putStrLn ("keyless: 401 with a credential reads " ++ keyedGot)

  -- What the caller sets under the scheme's name goes out where the client
  -- places no credential and gives way to the one it places, once either way,
  -- and the refusal names no option. A set of several schemes has no one name.
  when (null required) $ do
    declares <- not . null <$> givenOf auth
    under <- authAt auth
    if 1 < length schemes || (not declares && null needs)
      then putStrLn "keyless: 401 with the caller's own credential: none, the first set has no one name"
      else do
        own <- ways under "OWN01"
        let beside = [("no credential", [], False), ("auth off", authoff, False), ("a credential", keys, True)]
        outcomes <- forM [(way, one) | way <- own, one <- beside] $ \(way, (what, pairs, held)) -> do
          (_, wire, said) <- answer401 (way : pairs) (Just under) []
          values <- carriesAt wire under
          seen <- ((what ++ ": ") ++) <$> showWire wire
          ensure (if held then 1 == length values && not (any ("OWN01" `isInfixOf`) values)
            else ["OWN01"] == values) seen
          ensure (said == bare) (seen ++ ", yet the refusal reads: " ++ said)
          pure held
        let replaced = length (filter id outcomes)
        putStrLn ("keyless: 401 with the caller's own " ++ fst under ++ ": sent "
          ++ show (length outcomes - replaced) ++ ", replaced " ++ show replaced ++ ", bare "
          ++ show (length outcomes))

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

-- A client outside test mode has to set a required option, and one of a
-- feature only while the feature is on, by the caller or by the model.
requiredTest :: IO ()
requiredTest = do
  counts <- newIORef (0 :: Int, 0 :: Int)
  let at name = pathOf ("feature." ++ name ++ ".active")
      inside name = pathOf "feature" ++ "." ++ name ++ "."
      given names testmode = do
        opts <- atPath =<< offWith =<< jo [("base", Str keylessBase)]
        forM_ (map at names ++ [oePath (optionEntry "test.active") | testmode]) $ \path ->
          place opts path (VBool True) False
        pure opts
      -- The config as a model that turns the feature on leaves it.
      switched name = do
        cfg <- clone =<< makeConfig
        place cfg (if inside name `isPrefixOf` at name
          then "feature." ++ name ++ ".options." ++ drop (length (inside name)) (at name)
          else "options." ++ at name) (VBool True) False
        pure cfg
      names = nub [f | e <- asked, Just f <- [oeFeature e], "test" /= f]
  -- A test client is refused for none, and shows which start with no value.
  held <- madeUnder makeConfig =<< given names True
  unset <- filterM (\e -> do
    v <- walkKeys held (oeKeys e)
    pure (case v of VNoval -> True; VNull -> True; Str "" -> True; _ -> False)) asked
  started <- madeUnder makeConfig =<< given [] True
  own <- filterM (\name -> isTrueV <$> walkKeys started (splitPath (at name))) names
  let judge opts on config = do
        (code, msg) <- maybe ("", "") id <$> thrown (madeUnder config opts)
        case [e | e <- unset, maybe True (`elem` on) (oeFeature e)] of
          [] -> do
            ensure (null code) (code ++ ": " ++ msg)
            modifyIORef counts (\(refusals, built) -> (refusals, built + 1))
          (e : _) -> do
            ensure ("option_required" == code && (": the " ++ oePath e ++ " option is required") `isSuffixOf` msg)
              (code ++ ": " ++ msg)
            modifyIORef counts (\(refusals, built) -> (refusals + 1, built))
  bare <- given [] False
  judge bare own makeConfig
  forM_ names $ \name -> do
    let others = filter (/= name) own
    on <- given [name] False
    sleeping <- given [] False
    place sleeping (at name) (VBool False) False
    judge on (name : others) makeConfig
    judge bare (name : others) (switched name)
    judge sleeping others makeConfig
    judge sleeping others (switched name)
    when (inside name ++ "active" == at name) $ do
      item <- jo [("name", Str name), ("active", VBool True)]
      listed <- given [] False
      list <- mkList [item]
      place listed (pathOf "feature") list True
      judge listed (name : others) makeConfig
  (refusals, built) <- readIORef counts
  putStrLn ("required: refused " ++ show refusals ++ " client(s), created " ++ show built
    ++ " with its feature off")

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
callHeadersTest :: Value -> Bool -> Bool -> IO ()
callHeadersTest auth lone ready = do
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
  cl <- newSdkAt =<< offWith =<< jo [("base", Str keylessBase), ("headers", probes), ("system", sys)]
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
    else if not lone
    then putStrLn "construction: the first set sends several schemes, so a call's own credential header goes unpinned"
    else if not ready
    then putStrLn "construction: a client of the first set is refused without the hmac feature, so a call's own credential header goes unpinned"
    else do
      creds <- credentialPairs Nothing (Str "client-key-q7") (Str "client-pass-q7")
      named <- jo [("name", Str "x-probe-key")]
      secrets <- secretsSwitch False
      feature <- getp secrets "feature"
      sys' <- jo [("fetch", fetch)]
      writeIORef sent []
      keyedCl <- newSdkAt =<< jo ([("base", Str keylessBase)] ++ creds
        ++ [("auth", named), ("feature", feature), ("system", sys')])
      call keyedCl . Just =<< jo [("X-Probe-Key", Str "call-key-w2")]
      got' <- readIORef sent
      ensure (["x-probe-key=call-key-w2"] == got') (show got')

-- auth.name moves the credential of a set of one scheme. What the caller sets
-- under either name goes out where the client places none, and is a value to
-- clean; both names give way to a credential the client places.
renamedPlace :: At -> [String] -> IO ()
renamedPlace declared@(at, _) required = do
  let named = (at, "X-App-Id")
      authed more = (,) "auth" <$> jo (("name", Str (snd named)) : more)
  outcomes <- fmap concat $ forM [declared, named] $ \under -> do
    own <- ways under "RENAMED01"
    forM own $ \way -> do
      without <- forM ([("active", VBool False)] : [[] | null required]) $ \more -> do
        auth <- authed more
        (cl, wire, _) <- answer401 [way, auth] (Just under) []
        values <- carriesAt wire under
        seen <- showWire wire
        ensure (["RENAMED01"] == values) seen
        kept <- registered cl "RENAMED01"
        ensure kept ("went out unregistered: " ++ seen)
      keys <- credentialPairs Nothing (Str "KEYED01") (Str "KEYED02")
      auth <- authed []
      (_, wire, _) <- answer401 (way : auth : keys) (Just under) []
      placed <- carriesAt wire named
      seen <- showWire wire
      ensure (not ("RENAMED01" `isInfixOf` seen) && 1 == length placed) ("beside the credential: " ++ seen)
      pure (length without)
  putStrLn ("renamed: the caller's " ++ at ++ " went out " ++ show (sum outcomes) ++ " time(s) and gave way "
    ++ show (length outcomes) ++ " time(s)")

-- A client's header replaces the default of the same name, so one goes out.
defaultHeaders :: [String] -> IO ()
defaultHeaders names = forM_ names $ \name -> forM_ (spellings name) $ \own -> do
  headers <- jo [(own, Str "CLIENT01")]
  (_, (_, given)) <- flip directly [] =<< offWith =<< jo [("headers", headers)]
  values <- valuesOf given own
  ensure (["CLIENT01"] == values) (own ++ ": " ++ show values)

-- What a call passes under a name, itself or as its operation's header or
-- cookie argument, goes out in place of the client's and of the credential,
-- and the call is not changed. A query argument gives way to a credential.
callPasses :: Bool -> [At] -> IO ()
callPasses lone declared = do
  let clear = jo =<< credentialPairs Nothing (Str "KEYED01") (Str "KEYED02")
      cases = [(("header", "x-probe-a"), off, False)] ++ [(at, off, False) | at <- declared]
        ++ [(at, clear, True) | at <- declared, lone]
  outcomes <- fmap concat $ forM cases $ \(under@(at, name), given, held) -> do
    client <- ways under "CLIENT01"
    query <- jo [(name, Str "CALL01")]
    calls <- if "query" == at
      then pure [("query", query), ("path", Str ("/probe?" ++ name ++ "=CALL01"))]
      else reverse <$> ways under "CALL01"
    forM (zip calls (cycle client)) $ \(call, (key, theirs)) -> do
      opts <- quietly =<< given
      setp opts key theirs
      passed <- stringify (snd call)
      (cl, wire) <- directly opts [call]
      values <- carriesAt wire under
      seen <- showWire wire
      ensure (["CALL01"] == values) (passed ++ ": " ++ seen)
      after <- stringify (snd call)
      ensure (passed == after) ("the call was changed: " ++ after)
      kept <- registered cl "CALL01"
      ensure (kept || under `notElem` declared) ("went out unregistered: " ++ seen)
      pairs <- pairsOf opts
      (other, argued, _) <- answer401 pairs (Just under) [(name, Str "CALL01")]
      sent <- carriesAt argued under
      left <- registered other "CALL01"
      let gives = held && "query" == at
      ensure (if gives then 1 == length sent && all ("KEYED01" `isInfixOf`) sent && not left else ["CALL01"] == sent)
        (name ++ " as an argument: " ++ show (sent, left))
      pure gives
  let gave = length (filter id outcomes)
  putStrLn ("call: what a call passed went out " ++ show (2 * length outcomes - gave) ++ " time(s) and gave way "
    ++ show gave ++ " time(s)")

-- The options a client of this SDK's own config makes, where the generator
-- sets each. A base of its own leaves the set to the caller and the values.
chose :: Value -> IO Value
chose given = do
  cl <- C.testSdk VNoval VNoval
  root <- readIORef (clRootctx cl)
  ctx <- makeContextImpl (defaultCtxSpec { csClient = Just cl, csUtility = Just (clUtility cl) }) root
  writeIORef (cConfig ctx) =<< makeConfig
  opts <- case given of VMap _ -> clone given; _ -> emptyMap
  setp opts "base" (Str keylessBase)
  writeIORef (cOptions ctx) =<< filled [] =<< atPath opts
  atHome =<< makeOptionsUtil ctx

refusedBy :: Value -> String -> [String] -> IO ()
refusedBy = refusedWith chose

choseSet :: Value -> IO String
choseSet opts = vstring <$> (flip walkKeys ["auth", "scheme"] =<< chose opts)

setName :: Value -> IO String
setName set = vstring <$> getp set "name"

setCredential :: Value -> IO [String]
setCredential set = strNames =<< getp set "credential"

setSchemeNames :: Value -> IO [String]
setSchemeNames set = mapM (\s -> vstring <$> getp s "name") =<< setSchemesOf set

setSigns :: Value -> IO Bool
setSigns set = or <$> (mapM (\s -> ("hmac" ==) . vstring <$> getp s "kind") =<< setSchemesOf set)

carries :: String -> IO Bool
carries name = do
  feature <- flip getp "feature" =<< makeConfig
  case feature of
    VMap _ -> not . isNoval <$> getp feature name
    _ -> pure False

-- These options naming a set, with more of the auth option's keys.
naming :: Value -> String -> [(String, Value)] -> IO Value
naming opts name more = do
  out <- case opts of VMap _ -> clone opts; _ -> emptyMap
  setp out "auth" =<< jo (("scheme", Str name) : more)
  pure out

-- A value for each option a set's schemes read, and the signer on where the
-- set signs and this SDK carries it.
keysOf :: Value -> IO Value
keysOf set = do
  keys <- flip holding (Str "v1") . map optionPath =<< setIds set
  signing <- setSigns set
  hmac <- carries "hmac"
  when (signing && hmac) $ place keys (pathOf "feature.hmac.active") (VBool True) False
  pure keys

-- The options with the secrets and station features off, where this SDK
-- carries them: a model that switches one on exempts every client from the
-- refusal.
quietly :: Value -> IO Value
quietly opts = do
  out <- case opts of VMap _ -> clone opts; _ -> emptyMap
  forM_ ["secrets", "station"] $ \name -> do
    here <- carries name
    when here $ place out (pathOf ("feature." ++ name ++ ".active")) (VBool False) False
  pure out

-- Whether a client of a set can be built outside test mode.
buildable :: Value -> IO Bool
buildable set = do
  signing <- setSigns set
  hmac <- carries "hmac"
  credential <- setCredential set
  pure (not signing || hmac || null credential)

-- A request the server refuses as unauthorized, for a client of these
-- options: the client, what it sent, and the message. Its operation declares
-- the name as an argument, which the match gives or not.
answer401 :: [(String, Value)] -> Maybe At -> [(String, Value)] -> IO (Client, Wire, String)
answer401 given named match = do
  sent <- newIORef ("", VNoval)
  sys <- jo [("fetch", VFunc (\_ args _ _ -> do
    writeIORef sent =<< wireOf args
    answer 401 "Unauthorized"))]
  cl <- newSdkAt =<< jo ([("base", Str keylessBase), ("system", sys)] ++ given)
  result <- readIORef . cResult =<< operate cl named match
  err <- getp result "err"
  code <- errCode err
  msg <- errMsg err
  st <- getp result "status"
  ensure ("request_status" == code) (code ++ ": " ++ msg)
  ensure (401 == toInt st) ("status: " ++ show (toInt st) ++ ": " ++ msg)
  wire <- readIORef sent
  pure (cl, wire, msg)

setTests :: Counters -> [Value] -> Value -> [At] -> Maybe String -> IO ()
setTests c sets firstSet declared why = do
  named <- filterM (\s -> (&&) . not . null <$> setName s <*> buildable s) sets
  if null named
    then skipTest c "construction.sets_named" "this SDK declares no named set"
    else runAction c "construction.sets_named" (namesSet sets named)
  usable <- filterM buildable sets
  if length sets < 2 || length usable < 2
    then skipTest c "construction.sets_chosen" "this SDK declares one set"
    else runAction c "construction.sets_chosen" (chosenSet sets usable firstSet)
  required <- filterM (fmap (not . null) . setCredential) sets
  firstName <- if isNoval firstSet then pure "" else setName firstSet
  firstRequired <- if isNoval firstSet then pure [] else setCredential firstSet
  if null required || null firstRequired
    then skipTest c "construction.sets_refused" "this SDK's project requires no credential of its first set"
    else runAction c "construction.sets_refused" (refusesSets required firstSet)
  several <- filterM (\s -> (&&) . (1 <) . length <$> setSchemesOf s <*> buildable s) sets
  if null several
    then skipTest c "construction.sets_placement" "every set of this SDK holds one scheme"
    else runAction c "construction.sets_placement" (severalPlaced several)
  placing <- filterM (\s -> all (`elem` placingKinds) <$>
      (mapM (fmap vstring . (`getp` "kind")) =<< setSchemesOf s)) sets
  joined <- filterM (fmap ((1 <) . length) . setSchemesOf) placing
  if null joined
    then skipTest c "construction.sets_places" "this SDK declares no set of several schemes that each place a credential"
    else runAction c "construction.sets_places" (placesEach joined)
  unrequired <- filterM (fmap null . setCredential) placing
  together <- filterM (\s -> do
      places <- mapM atOf =<< setSchemesOf s
      pure (1 < length places && not (null (unshared places)))) unrequired
  apart <- filterM (\s -> do
      name <- setName s
      theirs <- placersOf =<< setSchemesOf s
      pure (name /= firstName && not (null declared) && not (or [alike a b | a <- theirs, b <- declared]))) unrequired
  case why of
    _ | null together && null apart ->
      skipTest c "construction.sets_caller" "no set of this SDK leaves a name for the caller to set"
    Just reason -> skipTest c "construction.sets_caller" reason
    Nothing -> runAction c "construction.sets_caller" (callerBeside together apart declared)
  needing <- filterM (\s -> do
      fs <- mapM (`getp` "feature") =<< setSchemesOf s
      n <- setName s
      pure (not (null n) && any (not . isNoval) fs)) sets
  if null needing
    then skipTest c "construction.sets_feature" "no set of this SDK needs a feature"
    else runAction c "construction.sets_feature" (featureNamed needing)

-- A set is named by its schemes' declared names joined by +, in any order; a
-- set of one scheme by that name, or by a kind no other scheme has. A name no
-- set sends alone, an unknown name and a shared kind are refused, listing the
-- sets.
namesSet :: [Value] -> [Value] -> IO ()
namesSet sets named = do
  every <- concat <$> mapM setSchemesOf sets
  pairs <- mapM (\s -> (,) <$> (vstring <$> getp s "name") <*> (vstring <$> getp s "kind")) every
  let schemes = foldl (\acc (n, k) -> if n `elem` map fst acc then acc else acc ++ [(n, k)]) [] pairs
      names = map fst schemes
      kinds = map snd schemes
  bykind <- fmap sum $ forM named $ \set -> do
    sname <- setName set
    snames <- setSchemeNames set
    forM_ [sname, intercalate "+" (reverse snames)] $ \name -> do
      got <- choseSet =<< (\k -> naming k name []) =<< keysOf set
      ensure (sname == got) (name ++ ": " ++ got)
    kind <- vstring <$> (flip getp "kind" . head =<< setSchemesOf set)
    if 1 == length snames && 1 == length (filter (== kind) kinds) && kind `notElem` names
      then do
        got <- choseSet =<< (\k -> naming k kind []) =<< keysOf set
        ensure (sname == got) (kind ++ ": " ++ got)
        pure (1 :: Int)
      else pure 0
  setNames <- mapM setName sets
  none <- emptyMap
  zz <- naming none "zznoset" []
  refusedBy zz "scheme_unknown" ["'zznoset'", intercalate ", " setNames]
  alone <- concat <$> mapM (\s -> (\ns -> case ns of [one] -> [one]; _ -> []) <$> setSchemeNames s) sets
  inner <- case [n | n <- names, n `notElem` alone] of
    (n : _) -> do
      holders <- filterM (fmap (n `elem`) . setSchemeNames) sets
      holder <- setName (head holders)
      opts <- naming none n []
      refusedBy opts "scheme_unknown" ["'" ++ n ++ "'", holder]
      pure 1
    [] -> pure 0
  shared <- case [k | k <- kinds, 1 < length (filter (== k) kinds), k `notElem` names] of
    (k : _) -> do
      opts <- naming none k []
      refusedBy opts "scheme_ambiguous" ["'" ++ k ++ "'"]
      pure 1
    [] -> pure (0 :: Int)
  putStrLn ("sets: named " ++ show (length named) ++ " set(s), " ++ show bykind ++ " by kind, refused "
    ++ show (1 + inner + shared) ++ " name(s)")

-- With none named, the server in use names the set; else the first set whose
-- every option has a value; else the first, sent with what it has.
chosenSet :: [Value] -> [Value] -> Value -> IO ()
chosenSet sets usable firstSet = do
  ids <- mapM setIds sets
  met <- fmap sum $ forM usable $ \set -> do
    given <- setIds set
    sname <- setName set
    let expected = head [s | (s, sids) <- zip sets ids, all (`elem` given) sids]
    ename <- setName expected
    got <- choseSet =<< keysOf set
    ensure (ename == got) (sname ++ ": " ++ got)
    pure (if ename == sname then 1 else 0 :: Int)
  testOn <- jo [("active", VBool True)]
  inTest <- choseSet =<< jo [("test", testOn)]
  firstName <- setName firstSet
  ensure (firstName == inTest) ("in test mode: " ++ inTest)
  servers <- flip getp "servers" =<< makeConfig
  listed <- case servers of VList _ -> listItems servers; _ -> pure []
  byserver <- fmap sum $ forM listed $ \server -> do
    sset <- getp server "set"
    sname <- vstring <$> getp server "name"
    found <- filterM (\s -> (vstring sset ==) <$> setName s) sets
    case (sset, found) of
      (Str _, set : _) -> do
        ok' <- buildable set
        if not ok' then pure 0 else do
          keys <- keysOf set
          setp keys "server" =<< jo [("name", Str sname)]
          got <- choseSet keys
          want <- setName set
          ensure (want == got) (sname ++ ": " ++ got)
          pure (1 :: Int)
      _ -> pure 0
  putStrLn ("sets: chose " ++ show met ++ " of " ++ show (length usable) ++ " set(s) by their values, "
    ++ show byserver ++ " by the server")

-- Where the project requires its credential, a client no set of which it can
-- send is refused, naming every set that needs one, sets by or and options by
-- and; a set the caller names is refused without its own options, by path.
refusesSets :: [Value] -> Value -> IO ()
refusesSets required firstSet = do
  paths <- mapM (fmap (map optionPath) . setCredential) required
  firstPaths <- map optionPath <$> setCredential firstSet
  let words' = if 1 < length required
        then "set " ++ intercalate ", or " [intercalate " and " ["`" ++ p ++ "`" | p <- ps] | ps <- paths]
        else "set the " ++ intercalate " and " firstPaths ++ " option"
  none <- quietly VNoval
  refusedBy none "auth_required" [words', "set " ++ pathOf "auth.active" ++ " to false"]
  named <- fmap sum $ forM required $ \set -> do
    sname <- setName set
    ok' <- buildable set
    if null sname || not ok' then pure 0 else do
      cred <- map optionPath <$> setCredential set
      bare <- (\k -> naming k sname []) =<< quietly VNoval
      refusedBy bare "auth_required" ["set the " ++ intercalate " and " cred ++ " option"]
      _ <- chose =<< (\k -> naming k sname []) =<< quietly =<< keysOf set
      pure (1 :: Int)
  putStrLn ("sets: refused naming " ++ show (length required) ++ " set(s), and " ++ show named
    ++ " named set(s) without their own options")

-- auth.name and auth.prefix place the credential of a set of one scheme; a
-- set of several places each where the API declares it, and refuses either.
severalPlaced :: [Value] -> IO ()
severalPlaced several = do
  forM_ several $ \set -> do
    sname <- setName set
    forM_ ["name", "prefix"] $ \key -> do
      opts <- (\k -> naming k sname [(key, Str "zz")]) =<< keysOf set
      refusedBy opts "set_placement" ["'" ++ sname ++ "'", pathOf ("auth." ++ key)]
  putStrLn ("sets: refused auth.name and auth.prefix for " ++ show (length several)
    ++ " set(s) of several schemes")

-- What a scheme sends for a value: under its prefix in a header.
formed :: Value -> String -> IO String
formed scheme value = do
  (at, _) <- atOf scheme
  prefix <- vstring <$> getpathS scheme "auth.prefix"
  pure (if "header" == at && not (null prefix) then prefix ++ " " ++ value else value)

-- With no feature placing it, each scheme of a set of several sends its own
-- options where the API declares it, whether the set is named or chosen by its
-- values. Of schemes that share a place the last one's credential is there.
placesEach :: [Value] -> IO ()
placesEach joined = do
  placed <- fmap concat $ forM joined $ \set -> do
    sname <- setName set
    schemes <- setSchemesOf set
    places <- mapM atOf schemes
    let key i n = "ZZSET" ++ show (i :: Int) ++ show (n :: Int)
    keys <- emptyMap
    forM_ (zip [0 ..] schemes) $ \(i, scheme) -> do
      ids <- slotIds scheme
      forM_ (zip [0 ..] ids) $ \(n, oid) -> place keys (optionPath oid) (Str (key i n)) False
    named <- clone keys
    place named (pathOf "auth.scheme") (Str sname) False
    chosen <- choseSet keys
    fmap concat $ forM (named : [keys | sname == chosen]) $ \given -> do
      (_, wire) <- (`directly` []) =<< quietly given
      seen <- showWire wire
      forM (sending places) $ \i -> do
        let scheme = schemes !! i
        kind <- vstring <$> getp scheme "kind"
        want <- formed scheme (if "basic" == kind then base64Encode (key i 0 ++ ":" ++ key i 1) else key i 0)
        got <- carriesAt wire (places !! i)
        ensure ([want] == got) (sname ++ ", " ++ snd (places !! i) ++ ": " ++ seen)
  putStrLn ("sets: placed " ++ show (length placed) ++ " credential(s) of " ++ show (length joined)
    ++ " set(s) of several schemes, each where its scheme declares it")

-- In a set of several, what the caller sets stands in for the one scheme it
-- names and goes out beside the credentials of the others. Under the first set's
-- name it gives way to another set, and goes out where that one sends nothing.
callerBeside :: [Value] -> [Value] -> [At] -> IO ()
callerBeside together apart declared = do
  let send set under way ids = do
        name <- setName set
        pairs <- pairsOf =<< (\k -> naming k name []) =<< holding (map optionPath ids) (Str "SETKEY01")
        (_, wire, said) <- answer401 (way : pairs) (Just under) []
        values <- carriesAt wire under
        shown <- showWire wire
        pure (name ++ ", " ++ snd under ++ ": " ++ shown ++ ": " ++ said, said, values, wire)
  beside <- fmap concat $ forM together $ \set -> do
    schemes <- setSchemesOf set
    places <- mapM atOf schemes
    fmap concat $ forM (unshared places) $ \i -> do
      let under = places !! i
          others = [at | (j, at) <- zip [0 ..] places, i /= j]
      ids <- concat <$> mapM slotIds [s | (j, s) <- zip [0 ..] schemes, i /= j]
      own <- ways under "CALLER01"
      forM own $ \way -> do
        (seen, said, values, wire) <- send set under way ids
        ensure (["CALLER01"] == values && "request: 401: Unauthorized" == said) seen
        placed <- mapM (carriesAt wire) others
        ensure (all ((1 ==) . length) placed) (seen ++ ", beside " ++ show placed)
  dropped <- fmap concat $ forM apart $ \set -> do
    ids <- setIds set
    fmap concat $ forM declared $ \under -> do
      own <- ways under "CALLER01"
      forM own $ \way -> do
        (gave, _, none, _) <- send set under way ids
        ensure (null none) gave
        (kept, _, values, _) <- send set under way []
        ensure (["CALLER01"] == values) kept
  putStrLn ("sets: the caller's credential went out beside " ++ show (length beside)
    ++ " credential(s), gave way to " ++ show (length dropped) ++ " other set(s), and went out for "
    ++ show (length dropped) ++ " that sent none")

-- A set whose scheme needs a feature that is off, the signer or the secrets
-- feature that refreshes a token the caller does not hold, constructs where the
-- project does not require its credential, and an unauthorized answer names
-- it. What the caller sets under the scheme's name goes out in its place.
featureNamed :: [Value] -> IO ()
featureNamed needing = do
  counts <- forM needing $ \set -> do
    signing <- setSigns set
    keys <- if signing then flip holding (Str "v1") . map optionPath =<< setIds set else emptyMap
    schemes <- setSchemesOf set
    features <- concat <$> mapM (\s -> (\f -> [vstring f | Str _ <- [f]]) <$> getp s "feature") schemes
    forM_ features $ \f -> do
      here <- carries f
      when here $ place keys (pathOf ("feature." ++ f ++ ".active")) (VBool False) False
    sname <- setName set
    opts <- naming keys sname []
    credential <- setCredential set
    if not (null credential)
      then do
        refusedBy opts (if signing then "hmac_inactive" else "auth_required") []
        pure (0, 1, 0)
      else do
        pairs <- pairsOf opts
        (_, _, said) <- answer401 pairs Nothing []
        forM_ features $ \f ->
          ensure (("the " ++ f ++ " feature is not active") `isInfixOf` said) said
        places <- case schemes of
          [scheme] | signing -> do
                       header <- (\format -> getStrD format "header" "") =<< getp scheme "hmac"
                       pure [("header", header) | not (null header)]
                   | otherwise -> (: []) <$> atOf scheme
          _ -> pure []
        stood <- fmap concat $ forM places $ \under -> do
          own <- ways under "CALLER01"
          forM own $ \way -> do
            (_, wire, told) <- answer401 (way : pairs) (Just under) []
            values <- carriesAt wire under
            ensure ("request: 401: Unauthorized" == told && ["CALLER01"] == values)
              (sname ++ ", " ++ snd under ++ ": " ++ show values ++ ": " ++ told)
        pure (1 :: Int, 0 :: Int, length stood)
  let total f = show (sum (map f counts))
  putStrLn ("features: " ++ total (\(n, _, _) -> n) ++ " set(s) constructed with a feature off and a "
    ++ "401 named it, " ++ total (\(_, n, _) -> n) ++ " refused, the caller's credential sent for one on "
    ++ total (\(_, _, n) -> n) ++ " request(s)")
