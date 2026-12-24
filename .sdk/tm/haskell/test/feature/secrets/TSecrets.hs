-- Secrets feature tests, over the vendored @voxgig/sekreto port.
--
-- Every fail-closed case drives a LIVE client whose base transport is a
-- counting stub (`system.fetch`), so "sent" is a fact about the wire, and
-- matches the refusal on sekreto's own message. Each has a CONTROL leg: the
-- same construction with a working provider reaches the wire once, carrying
-- the credential, so a zero means refused and not unwired.
--
-- Under test/feature/secrets/, which an SDK without the feature does not ship.

{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE PatternSynonyms #-}

module TSecrets (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Char (chr, digitToInt, isHexDigit, isSpace, toUpper)
import Data.IORef
import Data.List (dropWhileEnd, intercalate, isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, isJust, isNothing)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removeFile)
import System.Environment (setEnv, unsetEnv)
import System.IO.Unsafe (unsafePerformIO)

import VoxgigStruct (Value (..), pattern Str, clone, emptyList, emptyMap, keysof, listItems)
import SdkTypes
import SdkHelpers
import SdkRuntime (base64Encode, cleanUtil, options, lowerS)
import SdkOption (optionPath, splitPath, walkKeys)
import qualified SdkClient as C
import qualified SdkConfig as Cfg
import qualified SdkFeatures as F
import Testutil

import Defs (Definition (..))
import Providers (ProviderSpec (..), emptyspec)
import qualified Sekreto as K
import qualified SecretsFeature

-- ----- the scheme these clients use -----

-- Where the API's scheme signs, each client is pinned to one placing a key:
-- the options of no client, so pinned, Nothing where no scheme can be.
data Scheme = Scheme
  { sPinned :: Maybe Value
  , sValue  :: Value
  , sId     :: String
  , sSecond :: Maybe String
  , sIn     :: String
  , sName   :: String
  , sPrefix :: String
  }

-- The scheme, the option it reads its credential from, and where the
-- credential travels: under the default client's auth.name, a header's
-- lower-cased.
{-# NOINLINE scheme #-}
scheme :: Scheme
scheme = unsafePerformIO $ do
  none <- emptyMap
  pinned <- keyed none placingKinds
  sv <- maybe (pure VNoval) schemeOf pinned
  ids <- slotIds sv
  inV <- case sv of VMap _ -> getpathS sv "auth.in"; _ -> pure VNoval
  let at = case inV of Str s | not (null s) -> s; _ -> "header"
  sdkopts <- maybe emptyMap clone pinned
  testopts <- emptyMap
  held <- atHome =<< options =<< C.testSdk testopts sdkopts
  auth <- getp held "auth"
  nameV <- case auth of VMap _ -> getp auth "name"; _ -> pure VNoval
  prefixV <- case auth of VMap _ -> getp auth "prefix"; _ -> pure VNoval
  pure Scheme
    { sPinned = pinned, sValue = sv
    , sId = case ids of (i : _) -> i; [] -> "apikey"
    , sSecond = case ids of (_ : s : _) -> Just s; _ -> Nothing
    , sIn = at
    , sName = case nameV of
        Str n | not (null n) -> if "header" == at then lowerS n else n
        _ -> "authorization"
    , sPrefix = case prefixV of Str p | "header" == at -> p; _ -> "" }

-- The name a store finds the credential under.
credKey :: String
credKey = map (toUpper . (\ch -> if '.' == ch then '_' else ch)) (sId scheme)

-- The credential at its options, for the scheme these clients use.
cred :: Value -> Value -> IO [(String, Value)]
cred value second = credentialPairs (Just (sValue scheme)) value second

-- Options at this SDK's paths, pinned where the client would sign.
pin :: Value -> IO Value
pin opts = do
  placed <- atPath opts
  fromMaybe placed <$> keyed placed placingKinds

keyedSdk :: Value -> IO Client
keyedSdk opts = C.newSdk =<< withRequired =<< pin opts

-- ----- the wire -----

data Wire = Wire
  { wSent    :: IORef Int
  , wAuth    :: IORef [Maybe String]
  , wHeaders :: IORef [Value]
  , wUrls    :: IORef [String]
  , wStatus  :: IORef Int
  , wNext    :: IORef (Maybe Int)
  }

mkWire :: Int -> Maybe Int -> IO Wire
mkWire st next =
  Wire <$> newIORef 0 <*> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef st <*> newIORef next

-- The credential a request carries where the scheme places it. A request
-- carrying it more than once reads as every copy, joined, so one still
-- holding the refused credential fails.
placedIn :: String -> Value -> IO (Maybe String)
placedIn url hs = do
  let header name = case hs of
        VMap _ -> do v <- getp hs name; pure (case v of Str s -> Just s; _ -> Nothing)
        _ -> pure Nothing
  found <- case sIn scheme of
    "query" -> pure
      [ pctDecode (drop 1 v) | pair <- splitOn '&' (drop 1 (dropWhile (/= '?') url))
      , let (k, v) = break (== '=') pair, pctDecode k == sName scheme ]
    "cookie" -> do
      cookie <- header "cookie"
      pure [ drop 1 v | piece <- splitOn ';' (fromMaybe "" cookie)
           , let (k, v) = break (== '=') (trim piece), not (null k), not (null v), k == sName scheme ]
    _ -> maybe [] (: []) <$> header (sName scheme)
  pure (if null found then Nothing else Just (intercalate ", " found))
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace

splitOn :: Char -> String -> [String]
splitOn sep text = case break (== sep) text of
  (part, []) -> [part]
  (part, _ : rest) -> part : splitOn sep rest

pctDecode :: String -> String
pctDecode text = case text of
  ('%' : a : b : rest) | isHexDigit a && isHexDigit b -> chr (16 * digitToInt a + digitToInt b) : pctDecode rest
  (ch : rest) -> ch : pctDecode rest
  [] -> []

reply :: Int -> Value -> [(String, Value)] -> IO Value
reply st body headers = do
  hs <- jo headers
  jo [ ("status", VNum (fromIntegral st)), ("statusText", Str (if st < 400 then "OK" else "ERR"))
     , ("headers", hs), ("body", Str "not-used"), ("json", jsonThunk body) ]

wireFetch :: Wire -> String -> Value -> IO Value
wireFetch w u fd = do
  modifyIORef' (wSent w) (+ 1)
  hs <- getp fd "headers"
  a <- placedIn u hs
  modifyIORef' (wAuth w) (++ [a])
  hc <- case hs of VMap _ -> clone hs; _ -> emptyMap
  modifyIORef' (wHeaders w) (++ [hc])
  modifyIORef' (wUrls w) (++ [u])
  st <- readIORef (wStatus w)
  readIORef (wNext w) >>= mapM_ (writeIORef (wStatus w))
  body <- emptyList
  reply st body []

lastAuth :: Wire -> IO (Maybe String)
lastAuth w = do a <- readIORef (wAuth w); pure (if null a then Nothing else last a)

onwire :: Wire -> IO String
onwire w = do
  a <- readIORef (wAuth w)
  pure (unwords [maybe "auth=<none>" ("auth=" ++) x | x <- a])

-- The form prepareAuth writes, from the default client's auth: under Basic the
-- token is the key half of the encoded pair, and a prefix is space-joined.
-- The query and the cookie take the key as it is.
data CredForm = CredForm { cfPrefix :: String, cfBasic :: Bool }

credForm :: IO CredForm
credForm = do
  kind <- case sValue scheme of VMap _ -> vstring <$> getp (sValue scheme) "kind"; _ -> pure ""
  pure CredForm { cfPrefix = sPrefix scheme, cfBasic = "basic" == kind }

credentialIs :: CredForm -> Maybe String -> String -> Bool
credentialIs cf h token = credentialWith cf h token ""

credentialWith :: CredForm -> Maybe String -> String -> String -> Bool
credentialWith cf h token secret = h == Just (if null (cfPrefix cf) then value else cfPrefix cf ++ " " ++ value)
  where value = if cfBasic cf then base64Encode (token ++ ":" ++ secret) else token

-- The value these options give the scheme's second slot.
secretOf :: [(String, Value)] -> IO String
secretOf opts = case sSecond scheme of
  Nothing -> pure ""
  Just sid -> do
    m <- jo opts
    v <- walkKeys m (splitPath sid)
    pure (case v of Str s -> s; _ -> "")

hasText :: String -> String -> Bool
hasText hay needle = needle `isInfixOf` hay

-- ----- the token endpoint -----

data Endpoint = Endpoint
  { epBought    :: IORef [(String, String, String)]
  , epFetchdefs :: IORef [Value]
  , epSeq       :: IORef Int
  , epStatus    :: IORef Int
  , epRedirect  :: IORef (Maybe (Int, String))
  , epExpires   :: IORef (Maybe Double)
  , epOkFor     :: IORef (Maybe Int)
  , epPrefix    :: IORef String
  }

mkEndpoint :: IO Endpoint
mkEndpoint = Endpoint <$> newIORef [] <*> newIORef [] <*> newIORef 0 <*> newIORef 200
  <*> newIORef Nothing <*> newIORef Nothing <*> newIORef Nothing <*> newIORef "AT"

resetEndpoint :: Endpoint -> IO ()
resetEndpoint ep = do
  writeIORef (epBought ep) []
  writeIORef (epFetchdefs ep) []
  writeIORef (epSeq ep) 0
  writeIORef (epStatus ep) 200
  writeIORef (epRedirect ep) Nothing
  writeIORef (epExpires ep) Nothing
  writeIORef (epOkFor ep) Nothing
  writeIORef (epPrefix ep) "AT"

endpointFetch :: Endpoint -> String -> Value -> IO Value
endpointFetch ep u fd = do
  b <- getp fd "body"
  m <- getStrD fd "method" ""
  modifyIORef' (epBought ep) (++ [(m, u, case b of Str s -> s; _ -> "")])
  modifyIORef' (epFetchdefs ep) (++ [fd])
  rd <- readIORef (epRedirect ep)
  ok <- readIORef (epOkFor ep)
  n0 <- readIORef (epSeq ep)
  case (rd, ok) of
    (Just (st, loc), _) | "/auth/token" `isSuffixOf` u -> do e <- emptyMap; reply st e [("Location", Str loc)]
    (_, Just k) | k <= n0 -> do e <- emptyMap; reply 500 e []
    _ -> do
      writeIORef (epSeq ep) (n0 + 1)
      pfx <- readIORef (epPrefix ep)
      body <- jo [("access_token", Str (pfx ++ show (n0 + 1)))]
      readIORef (epExpires ep) >>= mapM_ (setp body "expires_in" . VNum)
      st <- readIORef (epStatus ep)
      reply st body []

boughtUrls :: Endpoint -> IO [String]
boughtUrls ep = map (\(_, u, _) -> u) <$> readIORef (epBought ep)

-- ----- clients -----

fetchOf :: (String -> Value -> IO Value) -> Value
fetchOf f = VFunc (\_ args _ _ -> do
  its <- case args of VList _ -> listItems args; _ -> pure []
  case its of
    (Str u : fd : _) -> f u fd
    _ -> pure VNoval)

withFetch :: (String -> Value -> IO Value) -> Value -> IO Client
withFetch f opts = do
  sys <- jo [("fetch", fetchOf f)]
  setp opts "system" sys
  keyedSdk opts

liveClient :: Wire -> Value -> IO Client
liveClient w = withFetch (wireFetch w)

endpointClient :: Endpoint -> Wire -> Value -> IO Client
endpointClient ep w = withFetch (\u fd ->
  if "/auth/token" `isInfixOf` u then endpointFetch ep u fd else wireFetch w u fd)

clientOf :: Endpoint -> Int -> IO Value -> IO Client
clientOf ep st mk = do w <- mkWire st Nothing; endpointClient ep w =<< mk

optsWith :: [(String, Value)] -> Value -> IO Value
optsWith top secrets = do
  o <- jo top
  case secrets of
    VMap _ -> do f <- jo [("secrets", secrets)]; setp o "feature" f
    _ -> pure ()
  pure o

secretsOpts :: [Value] -> [(String, Value)] -> IO Value
secretsOpts providers extra = do
  ps <- ja providers
  jo ([("active", VBool True), ("providers", ps)] ++ extra)

memoryOf :: [(String, Value)] -> String -> IO Value
memoryOf values name = do
  vs <- jo values
  jo [("kind", Str "memory"), ("name", Str name), ("values", vs)]

xActive :: [(String, Value)] -> IO Value
xActive extra = jo (("active", VBool True) : extra)

-- The first entity whose list op takes no path parameter.
findListEntity :: IO (Maybe String)
findListEntity = do
  cfg <- Cfg.makeConfig
  ents <- getp cfg "entity"
  names <- case ents of VMap _ -> keysof ents; _ -> pure []
  found <- forM names $ \n -> do
    e <- getp ents n
    lst <- getpathS e "op.list"
    case lst of
      VMap _ -> do
        pts <- getp lst "points"
        its <- case pts of VList _ -> listItems pts; _ -> pure []
        counts <- forM its $ \pt -> do
          ps <- getpathS pt "args.params"
          case ps of VList _ -> length <$> listItems ps; _ -> pure 0
        pure [n | all (0 ==) counts]
      _ -> pure []
  pure (case concat found of (n : _) -> Just n; [] -> Nothing)

-- Run a list op: the error when it refused, Nothing when it went.
attempt :: Client -> String -> IO (Maybe String)
attempt cl ent = do
  r <- try (do e <- F.makeEntity cl ent VNoval; m <- emptyMap; o <- emptyMap; _ <- eList e m o; pure ())
  case r of
    Right () -> pure Nothing
    Left (ex :: SomeException) -> Just <$> failureText ex

purchases :: Client -> IO Double
purchases cl = do
  b <- trackGet cl "secrets"
  v <- case b of VMap _ -> getp b "purchases"; _ -> pure VNoval
  pure (case v of VNum n -> n; _ -> 0)

installed :: Client -> String -> IO Bool
installed cl name = any ((name ==) . fName) <$> readIORef (clFeatures cl)

cleaned :: Client -> String -> IO String
cleaned cl s = do
  mroot <- readIORef (clRootctx cl)
  case mroot of
    Just root -> vstring <$> cleanUtil root (Str s)
    Nothing -> pure s

optionsText :: Client -> IO String
optionsText cl = options cl >>= jsonifyCompact

scratch :: String
scratch = ".hsbuild/tsecrets"

writeSecret :: String -> String -> IO ()
writeSecret key value = do
  createDirectoryIfMissing True scratch
  writeFile (scratch ++ "/" ++ key) value

dropSecret :: String -> IO ()
dropSecret key = do
  let p = scratch ++ "/" ++ key
  d <- doesDirectoryExist p
  f <- doesFileExist p
  when d (removeDirectoryRecursive p)
  when f (removeFile p)

fileSpec :: IO Value
fileSpec = jo [("kind", Str "file"), ("name", Str "disk"), ("dir", Str scratch)]

getonly :: IO a -> IO a
getonly act = do
  setEnv "VOXGIG_GETONLY_GUARD" "TRUE"
  r <- try act
  unsetEnv "VOXGIG_GETONLY_GUARD"
  either (\(e :: SomeException) -> ioError (userError (show e))) pure r

-- ----- the cases -----

-- Read from the config, never from a probe: an SDK whose config declares no
-- auth places no credential, and the auth-on cases assert on the one it
-- places.
noAuth :: IO Bool
noAuth = do
  cfg <- Cfg.makeConfig
  a <- getpathS cfg ("options." ++ optionPath "auth")
  pure (case a of VNoval -> True; VNull -> True; _ -> False)

tests :: Counters -> IO ()
tests c = do
  ment <- findListEntity
  noauth <- noAuth
  case ment of
    Nothing -> check c "secrets: no entity with a parameterless list op to drive" False
    Just ent -> do
      if noauth
        then putStrLn "skip: secrets with auth on (this SDK's config declares no auth, so it places no credential)"
        else if isNothing (sPinned scheme)
        then putStrLn ("skip: secrets with auth on (" ++ unkeyedReason ++ ")")
        else do
          chainCases c ent
          exchangeCases c ent
          exchangeTransportCases c ent
          expiryCases c ent
          urlCases c ent
          placementCases c ent
          grantCases c ent
          bareCases c ent
      authOffCases c ent noauth

chainCases :: Counters -> String -> IO ()
chainCases c ent = do
  cf <- credForm
  do
    w <- mkWire 200 Nothing
    top <- withCredential "PLAINKEY01" =<< cred (Str "PLAINKEY01") VNoval
    secret <- secretOf top
    cl <- liveClient w =<< optsWith top VNoval
    _ <- attempt cl ent
    n <- readIORef (wSent w); a <- lastAuth w
    check c "inactive: the credential option behaves exactly as before" (1 == n && credentialWith cf a "PLAINKEY01" secret)

  do
    w <- mkWire 200 Nothing
    listed <- case sValue scheme of VMap _ -> getp (sValue scheme) "credential"; _ -> pure VNoval
    required <- case listed of VList _ -> not . null <$> listItems listed; _ -> pure False
    r <- try (liveClient w =<< optsWith [] VNoval) :: IO (Either SdkException Client)
    case r of
      Left (SdkException e) -> do
        code <- errCode e
        check c "inactive: no credential where it is required means no client"
          (required && "auth_required" == code)
      Right cl -> do
        _ <- attempt cl ent
        n <- readIORef (wSent w); a <- lastAuth w
        check c "inactive: no credential option means no credential placed" (not required && 1 == n && isNothing a)

  do
    w <- mkWire 200 Nothing
    off <- jo [("active", VBool False)]
    top <- withCredential "PLAINKEY01" =<< cred (Str "PLAINKEY01") VNoval
    secret <- secretOf top
    cl <- liveClient w =<< optsWith top off
    _ <- attempt cl ent
    i <- installed cl "secrets"; a <- lastAuth w
    check c "inactive: a declared-off feature is not installed and touches nothing" (not i && credentialWith cf a "PLAINKEY01" secret)

  explicit <- cred (Str "explicit") VNoval
  blank <- cred (Str "") VNoval
  authoff <- (\v -> [("auth", v)]) <$> authOff
  let chain = do m <- memoryOf [(credKey, Str "from-chain")] "vault"; secretsOpts [m] []
      viaChain label top expect = do
        w <- mkWire 200 Nothing
        cl <- liveClient w =<< optsWith top =<< chain
        _ <- attempt cl ent
        n <- readIORef (wSent w); a <- lastAuth w
        check c label (1 == n && maybe (isNothing a) (credentialIs cf a) expect)
  viaChain "active: the credential option still wins over the chain" explicit (Just "explicit")
  viaChain "active: an OMITTED credential defers to the chain" [] (Just "from-chain")
  viaChain "active: an explicitly EMPTY credential also defers to the chain" blank (Just "from-chain")
  viaChain "active: auth switched off suppresses the credential, chain or no chain" authoff Nothing
  viaChain "active: auth switched off suppresses an EXPLICIT credential too" (authoff ++ explicit) Nothing

  do
    w <- mkWire 200 Nothing
    cl <- liveClient w =<< optsWith [] =<< flip secretsOpts [] . (: []) =<< memoryOf [] "vault"
    err <- attempt cl ent
    n <- readIORef (wSent w); a <- lastAuth w
    check c "active: a miss everywhere leaves the header off, and the op proceeds" (isNothing err && 1 == n && isNothing a)

  do
    w <- mkWire 200 Nothing
    m <- memoryOf [("CUSTOM_KEY", Str "named01")] "vault"
    cl <- liveClient w =<< optsWith [] =<< secretsOpts [m] [("name", Str "custom.key")]
    _ <- attempt cl ent
    a <- lastAuth w
    check c "active: secret name is configurable" (credentialIs cf a "named01")

  -- A dotenv store pointed at a directory cannot answer: an ERROR, never a miss.
  broken <- jo [("kind", Str "dotenv"), ("name", Str "broken"), ("file", Str ".")]
  working <- memoryOf [(credKey, Str "RAWKEY01")] "working"
  let control label = do
        cw <- mkWire 200 Nothing
        cerr <- runWith (liveClient cw) =<< optsWith [] =<< secretsOpts [working] []
        n <- readIORef (wSent cw); a <- lastAuth cw
        check c label (isNothing cerr && 1 == n && credentialIs cf a "RAWKEY01")
      runWith mk x = mk x >>= \cl -> attempt cl ent
      refused label providers needle = do
        w <- mkWire 200 Nothing
        cl <- liveClient w =<< optsWith [] =<< secretsOpts providers []
        i <- installed cl "secrets"
        err <- attempt cl ent
        n <- readIORef (wSent w); seen <- onwire w
        check c (label ++ " (went out: " ++ seen ++ ")") (0 == n)
        check c (label ++ ": the feature stays installed") i
        check c (label ++ ": the refusal is sekreto's own, got " ++ show err) (maybe False (`hasText` needle) err)

  control "control: a working provider reaches the transport exactly once, carrying the credential"
  refused "active: a provider ERROR fails the op rather than sending" [broken] "sekreto: dotenv provider cannot read"
  control "control: the construction-failure case can observe a request"
  unknown <- jo [("kind", Str "nosuchkind")]
  refused "active: an unbuildable chain REFUSES rather than sending" [unknown] "sekreto: unknown provider kind: nosuchkind"
  control "control: the malformed-entry case can observe a request"
  refused "active: a malformed providers entry REFUSES, it is never dropped" [Str "hashicorp", working]
    "sekreto: not a provider or a provider spec: hashicorp"

  do
    dropSecret credKey
    createDirectoryIfMissing True (scratch ++ "/" ++ credKey)
    w <- mkWire 200 Nothing
    cl <- liveClient w =<< optsWith [] =<< secretsOpts [] [] `withProviders` [fileSpec]
    first <- attempt cl ent
    dropSecret credKey
    writeSecret credKey "RECOVERED01"
    second <- attempt cl ent
    n <- readIORef (wSent w); a <- lastAuth w
    check c "active: a provider recovers after a transient failure"
      (isJust first && isNothing second && 1 == n && credentialIs cf a "RECOVERED01")
    dropSecret credKey

  do
    dropSecret credKey
    writeSecret credKey "one"
    w <- mkWire 200 Nothing
    fs <- fileSpec
    cl <- liveClient w =<< optsWith [] =<< secretsOpts [fs] [("cache", VBool False)]
    _ <- attempt cl ent
    a1 <- lastAuth w
    writeSecret credKey "two"
    _ <- attempt cl ent
    a2 <- lastAuth w
    dropSecret credKey
    e3 <- attempt cl ent
    a3 <- lastAuth w
    n <- readIORef (wSent w)
    check c "active: cache false asks the chain on every resolve" (credentialIs cf a1 "one" && credentialIs cf a2 "two")
    check c "active: cache false, a miss after a hit retracts the credential" (isNothing e3 && 3 == n && isNothing a3)

  do
    dropSecret credKey
    writeSecret credKey "one"
    w <- mkWire 200 Nothing
    fs <- fileSpec
    cl <- liveClient w =<< optsWith [] =<< secretsOpts [fs] []
    _ <- attempt cl ent
    writeSecret credKey "two"
    _ <- attempt cl ent
    a <- lastAuth w
    check c "active: cache true keeps the first answer" (credentialIs cf a "one")
    dropSecret credKey

  -- With its definition passed, a selected kind is known; without it, the
  -- same spec is refused with the message that names the fix.
  case SecretsFeature.featurePlugins of
    [] -> putStrLn "skip - a selected plugin kind is in the SDK vocabulary (no plugin group selected)"
    (first : _) -> do
      let spec = emptyspec
            { speckind = dName first, specaddr = "https://vault.invalid:8200", spectoken = "t"
            , specproject = "p", specvault = "v", specregion = "eu-west-1", speckeyid = "k"
            , specsecret = "s", speccommand = "nosuchcommand", specclientid = "c"
            , specclientsecret = "cs", spectenant = "t" }
      known <- try (K.sekreto K.emptyoptions { K.optproviders = [spec], K.optplugins = SecretsFeature.featurePlugins } >> pure ()) :: IO (Either SomeException ())
      unknown' <- try (K.sekreto K.emptyoptions { K.optproviders = [spec] } >> pure ()) :: IO (Either SomeException ())
      check c ("active: a selected plugin kind (" ++ dName first ++ ") is in the SDK vocabulary")
        (case (known, unknown') of
          (Right _, Left e) -> hasText (show e) "is a sekreto plugin, not built in"
          _ -> False)

  -- A vault provider's own login, a POST of sekreto's, meets the guard too.
  if not (any (("hashicorp" ==) . dName) SecretsFeature.featurePlugins)
    then putStrLn "skip - a GET-only run refuses a vault provider's login (no vault plugin group)"
    else do
      creds <- jo [("method", Str "approle"), ("roleid", Str "ROLE01"), ("secretid", Str "SECRET01")]
      vault <- jo [("kind", Str "hashicorp"), ("addr", Str "http://127.0.0.1:9"), ("auth", creds)]
      err <- getonly (do
        cl <- keyedSdk =<< optsWith [("base", Str "http://127.0.0.1:9")] =<< secretsOpts [vault] []
        attempt cl ent)
      check c ("active: a GET-only run refuses a vault provider's login with the guard's own error ("
          ++ show err ++ ")")
        (maybe False (\t -> "fetch_getonly_block: " `isPrefixOf` t
          && t `hasText` "[GET-ONLY GUARD] blocked POST /v1/auth/approle/login") err)
  where
    withProviders mk providers = do
      ps <- sequence providers
      o <- mk
      l <- ja ps
      setp o "providers" l
      pure o

refreshOpts :: String -> [(String, Value)] -> [(String, Value)] -> IO Value
refreshOpts base top xextra = do
  chain <- memoryOf [("REFRESH_TOKEN", Str "r1")] "vault"
  x <- xActive xextra
  optsWith (("base", Str base) : top) =<< secretsOpts [chain] [("name", Str "refresh_token"), ("exchange", x)]

exchangeCases :: Counters -> String -> IO ()
exchangeCases c ent = do
  cf <- credForm
  ep <- mkEndpoint
  let base = "http://api.test"

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    err <- runWith (endpointClient ep w) =<< refreshOpts "http://api.test/v1/" [] []
    b <- readIORef (epBought ep); a <- lastAuth w
    check c "exchange: the refresh token buys an access token, and the request carries it"
      (isNothing err && 1 == length b && credentialIs cf a "AT1")
    check c ("exchange: the purchase POSTs the refresh token to exchange.path under the base (got " ++ show b ++ ")")
      (case b of [(m, u, body)] -> "POST" == m && "http://api.test/v1/auth/token" == u && hasText body "\"refresh_token\":\"r1\""; _ -> False)

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    _ <- runWith (endpointClient ep w) =<< refreshOpts base [("refresh", Str "r-explicit")] []
    b <- readIORef (epBought ep)
    check c "exchange: an explicit refresh option wins over the chain"
      (case b of [(_, _, body)] -> hasText body "r-explicit"; _ -> False)

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    cl <- endpointClient ep w =<< refreshOpts base [] []
    forM_ [1 :: Int .. 3] (const (attempt cl ent))
    b <- readIORef (epBought ep); n <- readIORef (wSent w)
    check c "exchange: one purchase serves many requests" (1 == length b && 3 == n)

  do
    resetEndpoint ep
    w <- mkWire 401 (Just 200)
    cl <- endpointClient ep w =<< refreshOpts base [] []
    err <- attempt cl ent
    auths <- readIORef (wAuth w); n <- readIORef (wSent w); b <- readIORef (epBought ep)
    check c "exchange: a 401 buys another token and retries the SAME request with it"
      (isNothing err && 2 == n && 2 == length b && 2 == length auths
        && credentialIs cf (head auths) "AT1" && credentialIs cf (auths !! 1) "AT2")
    p <- purchases cl
    check c "exchange: purchases are counted in track.secrets" (2 == p)

  let sentBought label wst wnext xextra n nb = do
        resetEndpoint ep
        w <- mkWire wst wnext
        _ <- runWith (endpointClient ep w) =<< refreshOpts base [] xextra
        s <- readIORef (wSent w); b <- readIORef (epBought ep)
        check c label (n == s && nb == length b)
  sentBought "exchange: the retry happens once, not in a loop" 401 Nothing [] 2 2
  sentBought "exchange: a status outside exchange.statuses is not an expiry" 403 Nothing [] 1 1
  statuses <- ja [VNum 403]
  sentBought "exchange: exchange.statuses is configurable" 403 (Just 200) [("statuses", statuses)] 2 2

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    err <- runWith (endpointClient ep w) =<< refreshOpts base [] [("request", Str "rt"), ("response", Str "at")]
    b <- readIORef (epBought ep); n <- readIORef (wSent w)
    check c ("exchange: the request and response field names are configurable (got " ++ show (b, err) ++ ")")
      ((case b of [(_, _, body)] -> hasText body "\"rt\":\"r1\""; _ -> False) && 0 == n
        && maybe False (`hasText` "returned no 'at' field") err)

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    empty <- memoryOf [] "vault"
    x <- xActive []
    err <- runWith (endpointClient ep w) =<< optsWith [("base", Str base)]
      =<< secretsOpts [empty] [("name", Str "refresh_token"), ("exchange", x)]
    n <- readIORef (wSent w); b <- readIORef (epBought ep)
    check c "exchange: no refresh token anywhere is an error, not an unauthenticated call"
      (0 == n && null b && maybe False (`hasText` "secrets: no refresh token") err)

  do
    resetEndpoint ep
    w <- mkWire 401 (Just 200)
    held <- cred (Str "held-access") VNoval
    _ <- runWith (endpointClient ep w) =<< refreshOpts base held []
    auths <- readIORef (wAuth w); b <- readIORef (epBought ep)
    check c "exchange: an explicit credential is spent before anything is bought, then falls through on expiry"
      (2 == length auths && credentialIs cf (head auths) "held-access" && credentialIs cf (auths !! 1) "AT1" && 1 == length b)

  do
    resetEndpoint ep
    writeIORef (epStatus ep) 500
    w2 <- mkWire 401 Nothing
    err <- runWith (endpointClient ep w2) =<< refreshOpts base [] []
    n2 <- readIORef (wSent w2)
    check c "exchange: a failing token endpoint at first resolve refuses, never sends"
      (0 == n2 && maybe False (`hasText` "secrets: token exchange failed: 500") err)
    writeIORef (epStatus ep) 200
    w3 <- mkWire 401 Nothing
    _ <- runWith (endpointClient ep w3) =<< refreshOpts base [] []
    n3 <- readIORef (wSent w3)
    check c "exchange: control - a working endpoint retries once" (2 == n3)
    before <- length <$> readIORef (epBought ep)
    writeIORef (epStatus ep) 500
    w4 <- mkWire 401 Nothing
    err4 <- runWith (endpointClient ep w4) =<< refreshOpts base [("refresh", Str "r-held")] []
    n4 <- readIORef (wSent w4); after <- length <$> readIORef (epBought ep)
    check c "exchange: a failing token endpoint surfaces the refusal, not a spin"
      (0 == n4 && isJust err4 && before + 1 == after)

  do
    resetEndpoint ep
    w <- mkWire 401 Nothing
    authoff <- authOff
    _ <- runWith (endpointClient ep w) =<< refreshOpts base [("auth", authoff)] []
    n <- readIORef (wSent w); a <- lastAuth w
    check c "exchange: auth switched off suppresses the credential, refusal or not - and never retries" (1 == n && isNothing a)

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    chain <- memoryOf [("REFRESH_TOKEN", Str "r1")] "vault"
    xoff <- jo [("active", VBool False)]
    plain <- cred (Str "PLAINKEY01") VNoval
    _ <- runWith (endpointClient ep w) =<< optsWith (("base", Str base) : plain)
      =<< secretsOpts [chain] [("name", Str "refresh_token"), ("exchange", xoff)]
    b <- readIORef (epBought ep); a <- lastAuth w
    check c "exchange: exchange off leaves the feature exactly as it was" (null b && credentialIs cf a "PLAINKEY01")

  do
    resetEndpoint ep
    seed <- emptyMap
    cl <- C.testSdk seed =<< pin =<< refreshOpts base [] []
    err <- attempt cl ent
    b <- readIORef (epBought ep); p <- purchases cl
    check c ("exchange: test mode buys nothing and needs no token endpoint (" ++ show err ++ ")")
      (isNothing err && null b && 1 == p)
  where
    runWith mk x = mk x >>= \cl -> attempt cl ent

exchangeTransportCases :: Counters -> String -> IO ()
exchangeTransportCases c ent = do
  cf <- credForm
  ep <- mkEndpoint
  let base = "http://api.test"

  do
    w <- mkWire 200 Nothing
    cl <- endpointClient ep w =<< refreshOpts base [] []
    err <- attempt cl ent
    fds <- readIORef (epFetchdefs ep)
    ok <- case fds of
      [f] -> do
        r <- getStrD f "redirect" ""; t <- getp f "timeout"; h <- getp f "headers"; ct <- getStrD h "content-type" ""
        pure ("manual" == r && (case t of VNum 30 -> True; _ -> False) && "application/json" == ct)
      _ -> pure False
    check c "exchange: the purchase goes through the base transport, bounded at 30 seconds, following no redirect"
      (isNothing err && ok)

  do
    err <- getonly (do cl <- keyedSdk =<< refreshOpts base [] []; attempt cl ent)
    check c ("exchange: a GET-only run refuses the purchase with the guard's own error (" ++ show err ++ ")")
      (maybe False (`hasText` "[GET-ONLY GUARD] blocked POST /auth/token") err)

  let redirected st loc opt = do
        resetEndpoint ep
        writeIORef (epRedirect ep) (Just (st, loc))
        w <- mkWire 200 Nothing
        cl <- endpointClient ep w =<< refreshOpts base [] [("redirect", Str "same-origin") | opt]
        err <- attempt cl ent
        asked <- boughtUrls ep
        a <- lastAuth w
        pure (err, asked, a)
      failed (err, asked, _) st n = n == length asked && maybe False (`hasText` ("token exchange failed: " ++ show st)) err
      away = "http://elsewhere.test/auth/token"

  outs <- forM [(307, away), (308, away), (302, away), (307, "/auth/token2")] $ \(st, loc) -> do
    r@(_, asked, _) <- redirected st loc False
    let ok = failed r st 1
    unless ok (check c ("exchange: a " ++ show st ++ " to " ++ loc ++ " is a failed purchase by default (" ++ show r ++ ")") False)
    pure (ok, length asked - 1)
  let refused = length (filter fst outs)
      followed = sum (map snd outs)
  check c "exchange: a redirect answering the exchange is a failed purchase, and nothing follows it" (4 == refused && 0 == followed)
  putStrLn ("secrets: exchange refused " ++ show refused ++ " redirect(s), " ++ show followed ++ " followed")

  let cases =
        [ (307, "/auth/token2", Just (base ++ "/auth/token2"))
        , (308, "token2", Just (base ++ "/auth/token2"))
        , (307, "?step=2", Just (base ++ "/auth/token?step=2"))
        , (307, "http://elsewhere.test/auth/token", Nothing)
        , (302, "/auth/token2", Nothing)
        , (307, "/auth/token", Nothing) ]
  results <- forM cases $ \(st, loc, next) -> do
    r@(err, asked, a) <- redirected st loc True
    let elsewhere = length (filter (not . (base `isPrefixOf`)) asked)
        seen = show st ++ " to " ++ loc ++ ": " ++ show (err, asked)
    pure $ case next of
      Just at2 | isNothing err && asked == [base ++ "/auth/token", at2] && credentialIs cf a "AT1" -> (1, 0, elsewhere, [])
      Nothing | failed r st (if "/auth/token" == loc then 6 else 1) -> (0, 1, elsewhere, [])
      _ -> (0 :: Int, 0 :: Int, elsewhere, [seen])
  let optFollowed = sum [f | (f, _, _, _) <- results]
      optRefused = sum [r | (_, r, _, _) <- results]
      elsewhere = sum [e | (_, _, e, _) <- results]
      wrong = concat [s | (_, _, _, s) <- results]
  check c ("exchange: same-origin follows a 307 or 308 on the exchange's own origin, five hops at most, and no other " ++ show wrong)
    (null wrong && 3 == optFollowed && 3 == optRefused && 0 == elsewhere)
  putStrLn ("secrets: exchange opt-in followed " ++ show optFollowed ++ " redirect(s) on its own origin, refused "
    ++ show optRefused ++ ", " ++ show elsewhere ++ " elsewhere")

  let idp = "http://idp.test/auth/token"
      idpOpts = refreshOpts base [] [("url", Str idp), ("redirect", Str "same-origin")]
  resetEndpoint ep
  writeIORef (epRedirect ep) (Just (307, "/auth/token2"))
  err <- flip attempt ent =<< clientOf ep 200 idpOpts
  asked <- boughtUrls ep
  resetEndpoint ep
  writeIORef (epRedirect ep) (Just (307, base ++ "/auth/token2"))
  err2 <- flip attempt ent =<< clientOf ep 200 idpOpts
  asked2 <- boughtUrls ep
  check c ("exchange: with exchange.url, the own origin is that url's, not the base's " ++ show (asked, asked2, err2))
    (isNothing err && asked == [idp, "http://idp.test/auth/token2"] && asked2 == [idp]
      && maybe False (`hasText` ("token exchange failed: 307 from " ++ idp)) err2)

expiryCases :: Counters -> String -> IO ()
expiryCases c ent = do
  cf <- credForm
  ep <- mkEndpoint
  let base = "http://api.test"
  writeIORef (epExpires ep) (Just 3600)
  lasting <- clientOf ep 200 (refreshOpts base [] [])
  _ <- attempt lasting ent
  _ <- attempt lasting ent
  b1 <- readIORef (epBought ep)
  check c "expiry: a token still in its life is not bought again" (1 == length b1)

  resetEndpoint ep
  writeIORef (epExpires ep) (Just 1)
  w <- mkWire 200 Nothing
  cl <- endpointClient ep w =<< refreshOpts base [] []
  _ <- attempt cl ent
  before <- length <$> readIORef (epBought ep)
  threadDelay 1100000
  _ <- attempt cl ent
  b <- readIORef (epBought ep)
  auths <- readIORef (wAuth w)
  let renewed = length b - before
  seen <- onwire w
  check c ("expiry: a token past its expires_in is renewed before it is sent (" ++ show renewed ++ ", " ++ seen ++ ")")
    (1 == renewed && 2 == length auths && credentialIs cf (auths !! 1) "AT2"
      && all (\(_, _, body) -> hasText body "\"refresh_token\":\"r1\"") b)
  putStrLn ("secrets: refresh grant renewed " ++ show renewed ++ " token(s) on expiry")

urlCases :: Counters -> String -> IO ()
urlCases c ent = do
  cf <- credForm
  ep <- mkEndpoint
  let url = "https://auth.example.com/auth/token"
      opts u extra = refreshOpts "http://api.test" [] (("url", Str u) : extra)
  w <- mkWire 200 Nothing
  err <- flip attempt ent =<< endpointClient ep w =<< opts url [("path", Str "not/here")]
  asked <- boughtUrls ep
  n <- readIORef (wSent w); a <- lastAuth w
  check c ("exchange: exchange.url is the token endpoint, and path is not read " ++ show (asked, err))
    (isNothing err && [url] == asked && 1 == n && credentialIs cf a "AT1")
  outs <- forM ["auth/token", "/auth/token", "ftp://auth.example.com/token", "https://", "auth.example.com/token", "http://?x"] $ \bad -> do
    r <- try (do w' <- mkWire 200 Nothing; _ <- endpointClient ep w' =<< opts bad []; pure ())
    msg <- case r of
      Left (SdkException e) -> errMsg e
      Right () -> pure ""
    let ok = hasText msg "feature.secrets" && hasText msg ("url:" ++ bad)
    unless ok (check c ("exchange: construction refuses exchange.url " ++ bad ++ " (" ++ msg ++ ")") False)
    pure ok
  let refused = length (filter id outs)
  check c "exchange: construction refuses a url that is not absolute http(s)" (6 == refused)
  putStrLn ("secrets: exchange.url bought " ++ show (length asked) ++ " token(s) at its endpoint, and construction refused "
    ++ show refused ++ " url(s)")

placementCases :: Counters -> String -> IO ()
placementCases c ent = do
  cf <- credForm
  ep <- mkEndpoint
  let base = "http://api.test"
  w <- mkWire 401 (Just 200)
  second <- cred VNoval (Str "PASS01")
  _ <- flip attempt ent =<< endpointClient ep w =<< refreshOpts base second []
  auths <- readIORef (wAuth w)
  check c ("exchange: a token bought on a refusal is placed as prepareAuth places it, the secret kept " ++ show auths)
    (2 == length auths && credentialWith cf (head auths) "AT1" "PASS01" && credentialWith cf (auths !! 1) "AT2" "PASS01")

  -- Whichever scheme the client chose, the re-placed token is what
  -- prepareAuth places with it as the credential.
  schemes <- configSchemes
  let whereOf s = do v <- getpathS s "auth.in"; pure (case v of Str a | not (null a) -> a; _ -> "header")
  primary <- case schemes of (s : _) -> whereOf s; [] -> pure "header"
  others <- filterM (\s -> do
      name <- vstring <$> getp s "name"
      kind <- vstring <$> getp s "kind"
      at <- whereOf s
      own <- vstring <$> getp (sValue scheme) "name"
      pure (not (null name) && name /= own && kind `elem` placingKinds && at == primary)) schemes
  let choices = Nothing : map Just others
  replaced <- forM choices $ \choice -> do
    let chosen = fromMaybe (sValue scheme) choice
    auth <- case choice of
      Just s -> do n <- getp s "name"; jo [("scheme", n)]
      Nothing -> emptyMap
    keys <- credentialPairs (Just chosen) VNoval (Str "PASS01")
    resetEndpoint ep
    rw <- mkWire 401 (Just 200)
    _ <- flip attempt ent =<< endpointClient ep rw =<< refreshOpts base (keys ++ [("auth", auth)]) []
    sent <- readIORef (wAuth rw)
    access <- credentialPairs (Just chosen) (Str "AT2") (Str "PASS01")
    auth' <- clone auth
    testopts <- emptyMap
    probe <- C.testSdk testopts =<< pin =<< jo (keys ++ [("auth", auth')] ++ access)
    fd <- F.prepare probe =<< jo [("path", Str "/")]
    url <- getStrD fd "url" ""
    want <- placedIn url =<< getp fd "headers"
    let got = if 1 < length sent then sent !! 1 else Nothing
    shown <- jsonifyCompact auth
    check c ("exchange: auth " ++ shown ++ ": the re-placed token is prepareAuth's (" ++ show (got, want) ++ ")")
      (isJust want && want == got)
    pure ()
  putStrLn ("secrets: re-placed " ++ show (length replaced) ++ " bought token(s) in the " ++ sIn scheme
    ++ " as prepareAuth places one")

  resetEndpoint ep
  writeIORef (epPrefix ep) "ACCESS0"
  dropSecret "REFRESH_TOKEN"
  writeSecret "REFRESH_TOKEN" "REFRESH01"
  fs <- fileSpec
  x <- xActive []
  w2 <- mkWire 401 (Just 200)
  c2 <- endpointClient ep w2 =<< optsWith [("base", Str "http://api.test")]
    =<< secretsOpts [fs] [("name", Str "refresh_token"), ("exchange", x)]
  _ <- attempt c2 ent
  dropSecret "REFRESH_TOKEN"
  held <- optionsText c2
  said <- cleaned c2 "bought ACCESS01, then ACCESS02, with REFRESH01"
  a <- lastAuth w2
  check c ("exchange: a bought token is held by the feature and registered, never written into the options (" ++ said ++ ")")
    (credentialIs cf a "ACCESS02" && all (\v -> not (hasText held v) && not (hasText said v)) ["REFRESH01", "ACCESS01", "ACCESS02"])

grantCases :: Counters -> String -> IO ()
grantCases c ent = do
  cf <- credForm
  ep <- mkEndpoint
  let base = "http://grant.test/api"
      clientid = "CLIENT01"
      clientsecret = "S3CR:ET/01 x"
      pair = base64Encode "CLIENT01:S3CR%3AET%2F01+x"
      grantBody = "grant_type=client_credentials"
      clients = memoryOf [("CLIENT_ID", Str clientid), ("CLIENT_SECRET", Str clientsecret)] "vault"
      grantOpts providers top = do
        x <- jo [("active", VBool True), ("grant", Str "client_credentials")]
        optsWith (("base", Str base) : top) =<< secretsOpts providers [("exchange", x)]
      client pairs = (\v -> [("client", v)]) <$> jo pairs
  boughtR <- newIORef (0 :: Int)
  onRefusal <- newIORef (0 :: Int)
  onExpiry <- newIORef (0 :: Int)
  getonlyR <- newIORef (0 :: Int)
  leaks <- newIORef (0 :: Int)
  let granted body basic = do
        fds <- readIORef (epFetchdefs ep)
        goods <- forM fds $ \f -> do
          h <- getp f "headers"
          m <- getStrD f "method" ""; ct <- getStrD h "content-type" ""; au <- getStrD h "authorization" ""
          bd <- getStrD f "body" ""; rd <- getStrD f "redirect" ""
          pure ("POST" == m && "application/x-www-form-urlencoded" == ct && ("Basic " ++ basic) == au
            && body == bd && "manual" == rd)
        modifyIORef' boughtR (+ length fds)
        pure (and goods)

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    cs <- clients
    scope <- client [("scope", Str "payments:read accounts")]
    err <- flip attempt ent =<< endpointClient ep w =<< grantOpts [cs] scope
    form <- granted (grantBody ++ "&scope=payments%3Aread+accounts") pair
    n <- length <$> readIORef (epFetchdefs ep); s <- readIORef (wSent w); a <- lastAuth w
    check c ("grant: the purchase posts a form body with Basic client authentication, and the request carries the token (" ++ show err ++ ")")
      (isNothing err && 1 == n && form && 1 == s && credentialIs cf a "AT1")

  do
    resetEndpoint ep
    writeIORef (epExpires ep) (Just 3600)
    w <- mkWire 200 Nothing
    cs <- clients
    cl <- endpointClient ep w =<< grantOpts [cs] []
    _ <- attempt cl ent
    _ <- attempt cl ent
    form <- granted grantBody pair
    n <- length <$> readIORef (epFetchdefs ep); s <- readIORef (wSent w); a <- lastAuth w
    check c "grant: without a scope the body is the grant alone, and a token with a life serves the next request"
      (1 == n && form && 2 == s && credentialIs cf a "AT1")

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    cs <- clients
    given <- client [("id", Str "EXPLICITID01"), ("secret", Str "EXPLICITSECRET01")]
    _ <- flip attempt ent =<< endpointClient ep w =<< grantOpts [cs] given
    form <- granted grantBody (base64Encode "EXPLICITID01:EXPLICITSECRET01")
    n <- length <$> readIORef (epFetchdefs ep)
    check c "grant: an explicit client id and secret win over the chain" (1 == n && form)

  do
    resetEndpoint ep
    w <- mkWire 401 (Just 200)
    cs <- clients
    err <- flip attempt ent =<< endpointClient ep w =<< grantOpts [cs] []
    form <- granted grantBody pair
    n <- length <$> readIORef (epFetchdefs ep); auths <- readIORef (wAuth w)
    let renewed = isNothing err && 2 == n && form && 2 == length auths && credentialIs cf (auths !! 1) "AT2"
    when renewed (modifyIORef' onRefusal (+ 1))
    check c ("grant: a 401 buys another token with the grant and retries the request (" ++ show err ++ ")") renewed

  do
    resetEndpoint ep
    writeIORef (epExpires ep) (Just 1)
    w <- mkWire 200 Nothing
    cs <- clients
    cl <- endpointClient ep w =<< grantOpts [cs] []
    _ <- attempt cl ent
    threadDelay 1100000
    _ <- attempt cl ent
    form <- granted grantBody pair
    n <- length <$> readIORef (epFetchdefs ep); auths <- readIORef (wAuth w)
    let renewed = 2 == n && form && 2 == length auths && credentialIs cf (auths !! 1) "AT2"
    when renewed (modifyIORef' onExpiry (+ 1))
    seen <- onwire w
    check c ("grant: a token past its expires_in is renewed before it is sent (" ++ seen ++ ")") renewed

  do
    resetEndpoint ep
    w <- mkWire 200 Nothing
    only <- memoryOf [("CLIENT_ID", Str clientid)] "vault"
    err <- flip attempt ent =<< endpointClient ep w =<< grantOpts [only] []
    s <- readIORef (wSent w); n <- length <$> readIORef (epFetchdefs ep)
    check c ("grant: no client credentials anywhere is an error, not an unauthenticated call (" ++ show err ++ ")")
      (0 == s && 0 == n && maybe False (`hasText` "no client credentials: the provider chain has no 'client.secret'") err)

  do
    cs <- clients
    err <- getonly (do cl <- keyedSdk =<< grantOpts [cs] []; attempt cl ent)
    let refused = maybe False (`hasText` "[GET-ONLY GUARD] blocked POST /api/auth/token") err
    when refused (modifyIORef' getonlyR (+ 1))
    check c ("grant: a GET-only run refuses the purchase before anything is sent (" ++ show err ++ ")") refused

  do
    writeSecret "CLIENT_ID" clientid
    writeSecret "CLIENT_SECRET" clientsecret
    fs <- fileSpec
    resetEndpoint ep
    writeIORef (epOkFor ep) (Just 1)
    cl <- clientOf ep 401 (grantOpts [fs] [])
    failed <- attempt cl ent
    twice <- (2 ==) . length <$> readIORef (epFetchdefs ep)
    resetEndpoint ep
    writeIORef (epOkFor ep) (Just 0)
    broken <- flip attempt ent =<< clientOf ep 200 (grantOpts [fs] [])
    dropSecret "CLIENT_ID"
    dropSecret "CLIENT_SECRET"
    held <- optionsText cl
    said <- cleaned cl ("id " ++ clientid ++ ", secret " ++ clientsecret ++ ", basic " ++ pair)
    let surfaces = [held, maybe "" id failed, maybe "" id broken, said]
        leaked = filter (\t -> any (hasText t) [clientid, clientsecret, pair]) surfaces
    modifyIORef' leaks (+ length leaked)
    check c ("grant: the client credentials stay in the feature: the options and an error hold none of them " ++ show leaked)
      (twice && isJust failed && maybe False (`hasText` "token exchange failed: 500") broken && null leaked)

  b <- readIORef boughtR; r <- readIORef onRefusal; e <- readIORef onExpiry; g <- readIORef getonlyR; l <- readIORef leaks
  putStrLn ("secrets: client credentials grant bought " ++ show b ++ " token(s), renewed " ++ show r ++ " on a refusal and "
    ++ show e ++ " on expiry, refused " ++ show g ++ " under GET-only, " ++ show l ++ " leak(s)")
  check c "grant: every part of the grant ran" (0 < b && 0 < r && 0 < e && 0 < g && 0 == l)

-- With the feature active the auth step leaves no mark, since the credential
-- is placed later, at the transport: a refusal reads as the server sent it.
bareCases :: Counters -> String -> IO ()
bareCases c ent = do
  cf <- credForm
  let marker = "request: 401: "
      bare err = case err of
        Just t -> case [drop (i + length marker) t | i <- reverse [0 .. length t - length marker]
                                                   , marker `isPrefixOf` drop i t] of
          (rest : _) -> ':' `notElem` rest
          [] -> False
        Nothing -> False

  resolved <- do
    w <- mkWire 401 Nothing
    m <- memoryOf [(credKey, Str "BAREKEY01")] "vault"
    err <- flip attempt ent =<< liveClient w =<< optsWith [] =<< secretsOpts [m] []
    a <- lastAuth w
    let ok = bare err && credentialIs cf a "BAREKEY01"
    check c ("bare: a 401 with a credential the chain resolved reads as sent (" ++ show err ++ ")") ok
    pure ok

  purchased <- do
    ep <- mkEndpoint
    w <- mkWire 401 Nothing
    err <- flip attempt ent =<< endpointClient ep w =<< refreshOpts "http://api.test" [] []
    b <- readIORef (epBought ep); n <- readIORef (wSent w); a <- lastAuth w
    let ok = bare err && 2 == length b && 2 == n && credentialIs cf a "AT2"
    check c ("bare: a 401 after a purchase reads as sent (" ++ show err ++ ")") ok
    pure ok

  none <- do
    w <- mkWire 401 Nothing
    m <- memoryOf [] "empty"
    err <- flip attempt ent =<< liveClient w =<< optsWith [] =<< secretsOpts [m] []
    a <- lastAuth w
    let ok = bare err && isNothing a
    check c ("bare: a 401 with nothing resolved reads as sent (" ++ show err ++ ")") ok
    pure ok

  let count ok = if ok then 1 else 0 :: Int
  putStrLn ("secrets: 401 bare with a resolved credential: " ++ show (count resolved)
    ++ ", after a purchase: " ++ show (count purchased) ++ ", with none: " ++ show (count none))

-- Off by the config where it declares no auth, else by the auth.active
-- option: either way the feature places no credential, buys no token and
-- retries nothing.
authOffCases :: Counters -> String -> Bool -> IO ()
authOffCases c ent byConfig = do
  ep <- mkEndpoint
  let secrets = ["OFFKEY01", "OFFKEY02", "OFFREFRESH01"]
  sentR <- newIORef (0 :: Int)
  carried <- newIORef (0 :: Int)
  authoff <- authOff
  let tally w = do
        hs <- readIORef (wHeaders w)
        urls <- readIORef (wUrls w)
        forM_ (zip urls hs) $ \(u, h) -> do
          modifyIORef' sentR (+ 1)
          ks <- keysof h
          vals <- mapM (\k -> vstring <$> getp h k) ks
          au <- placedIn u h
          let has = isJust au || any (\v -> any (hasText v) secrets) (u : vals)
          when has (modifyIORef' carried (+ 1))
      off top s = optsWith ([("base", Str "http://api.test")] ++
        [("auth", authoff) | not byConfig] ++ top) s

  do
    w <- mkWire 200 Nothing
    m <- memoryOf [(credKey, Str "OFFKEY01")] "vault"
    _ <- flip attempt ent =<< endpointClient ep w =<< off [] =<< secretsOpts [m] []
    tally w
    n <- readIORef (wSent w)
    check c "auth off: a key the chain resolves is not placed" (1 == n)

  -- Off by the config, no client of this SDK asks the chain, so no control
  -- can show the store fails when asked.
  unless byConfig $ do
    broken <- jo [("kind", Str "dotenv"), ("name", Str "broken"), ("file", Str ".")]
    cw <- mkWire 200 Nothing
    control <- flip attempt ent =<< endpointClient ep cw =<< optsWith [("base", Str "http://api.test")] =<< secretsOpts [broken] []
    w <- mkWire 200 Nothing
    err <- flip attempt ent =<< endpointClient ep w =<< off [] =<< secretsOpts [broken] []
    tally w
    cn <- readIORef (wSent cw); n <- readIORef (wSent w)
    check c ("auth off: the chain is not asked for a credential nothing will place (" ++ show err ++ ")")
      (isJust control && 0 == cn && isNothing err && 1 == n)

  do
    w <- mkWire 200 Nothing
    given <- credentialPairs Nothing (Str "OFFKEY02") VNoval
    _ <- flip attempt ent =<< endpointClient ep w =<< off given =<< secretsOpts [] []
    tally w
    n <- readIORef (wSent w)
    check c "auth off: an explicit credential is not placed" (1 == n)

  do
    resetEndpoint ep
    w <- mkWire 401 Nothing
    m <- memoryOf [("REFRESH_TOKEN", Str "OFFREFRESH01")] "vault"
    x <- xActive []
    _ <- flip attempt ent =<< endpointClient ep w =<< off [] =<< secretsOpts [m] [("name", Str "refresh_token"), ("exchange", x)]
    tally w
    b <- readIORef (epBought ep); n <- readIORef (wSent w)
    check c "auth off: a refusal buys no token and is not retried" (null b && 1 == n)

  -- The secret is named as with auth on, by the scheme's credential option, or
  -- not at all where the API declares no scheme: either way the client is built.
  unnamedR <- newIORef (0 :: Int)
  do
    pair <- jo [("id", Str "OFFKEY01"), ("secret", Str "OFFKEY02")]
    plain <- xActive []
    grant <- xActive [("grant", Str "client_credentials")]
    forM_ [([("refresh", Str "OFFREFRESH01")], plain), ([("client", pair)], grant)] $ \(given, x) -> do
      resetEndpoint ep
      w <- mkWire 401 Nothing
      before <- readIORef carried
      built <- try (endpointClient ep w =<< off given =<< secretsOpts [] [("exchange", x)])
      case built of
        Left (e :: SomeException) -> check c ("auth off: an unnamed exchange builds a client (" ++ show e ++ ")") False
        Right cl -> do
          err <- attempt cl ent
          tally w
          modifyIORef' unnamedR (+ 1)
          b <- readIORef (epBought ep); n <- readIORef (wSent w); after <- readIORef carried
          check c ("auth off: an unnamed exchange builds a client that sends no credential (" ++ show err ++ ")")
            (null b && 1 == n && before == after)

  s <- readIORef sentR; cr <- readIORef carried; t <- length <$> readIORef (epBought ep)
  putStrLn ("secrets: auth off by " ++ (if byConfig then "config" else "option") ++ ": " ++ show s ++ " request(s), " ++ show cr ++ " credential(s), " ++ show t ++ " token(s)")
  unnamed <- readIORef unnamedR
  putStrLn ("secrets: auth off with an unnamed exchange: " ++ show unnamed ++ " client(s) built")
  check c "auth off: no request carried a credential, and no token was bought" (0 < s && 0 == cr && 0 == t)
