-- Direct unit tests for the operation-pipeline utilities (mirrors the dynamic
-- donors' test_pipeline). Drives the error/edge branches a happy-path op never
-- reaches. API-agnostic: everything is reached through the client utility.

{-# LANGUAGE PatternSynonyms #-}
module TPipeline (tests) where

import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (filterM, forM, forM_, replicateM, unless, when)
import Data.IORef
import qualified Data.Text as T
import System.Environment (setEnv, unsetEnv)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe)

import VoxgigStruct (Value (..), pattern Str, InjArg (INone), clone, emptyMap, emptyList, mkList, size, ismap, isNoval, vint, listItems, transform, jsonEncode, keysof)
import SdkTypes
import SdkHelpers
import SdkRuntime
import qualified SdkFeatures as F
import qualified SdkClient as C
import SdkConfig (makeConfig, makeFeature)
import SdkJson (jsonRead)
import SdkOption (derivedFeatureorder, featureOption, featurePath, option, optionEntries, optionEntry, optionPath, placeAt, splitPath, walkKeys)
import SdkSchema (optSpec)
import Testutil

client :: IO Client
client = C.testSdk0

mkCtx :: Client -> String -> IO Context
mkCtx cl opname = do
  root <- readIORef (clRootctx cl)
  makeContextImpl (defaultCtxSpec { csOpname = Just opname, csClient = Just cl, csUtility = Just (clUtility cl) }) root

mkCtxCtrl :: Client -> String -> Value -> IO Context
mkCtxCtrl cl opname ctrl = do
  root <- readIORef (clRootctx cl)
  makeContextImpl (defaultCtxSpec { csOpname = Just opname, csClient = Just cl, csUtility = Just (clUtility cl), csCtrl = Just ctrl }) root

fullSpec :: IO Value
fullSpec = do
  pm <- emptyMap; qm <- emptyMap; hm <- emptyMap
  newSpec =<< jo [("base", Str "http://h"), ("prefix", Str ""), ("suffix", Str ""), ("path", Str "a"), ("method", Str "GET"), ("params", pm), ("query", qm), ("headers", hm), ("step", Str "s")]

respMap :: Int -> Value -> [(String, Value)] -> IO Value
respMap status dat headers = do
  hm <- emptyMap
  mapM_ (\(k, v) -> setp hm (lower k) v) headers
  newResponse =<< jo [("status", vint status), ("statusText", Str (if status < 400 then "OK" else "ERR")), ("headers", hm), ("json", jsonThunk dat), ("body", Str "body")]

namedFeature :: String -> Value -> IO Feature
namedFeature nm opts = do
  active <- newIORef True; fopts <- newIORef opts
  pure Feature { fName = nm, fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = \_ _ -> pure (), fHook = \_ _ -> pure () }

-- A value as JSON; nothing where there is none.
shown :: Value -> IO String
shown v = case v of VNoval -> pure ""; _ -> jsonifyCompact v

-- A live client over a transport of the test's own, given the URL and the fetch
-- definition, with the features a project may start for every client off.
answering :: [(String, Value)] -> (String -> Value -> IO Value) -> IO Client
answering = answeringWith []

-- The same, with these of them on.
answeringWith :: [String] -> [(String, Value)] -> (String -> Value -> IO Value) -> IO Client
answeringWith started more answer = do
  names <- filterM generates ["retry", "cache", "timeout"]
  quiet <- forM names $ \name -> (,) name <$> jo [("active", VBool (name `elem` started))]
  feature <- jo quiet
  off <- authOff
  sys <- jo . (: []) . (,) "fetch" $ VFunc (\_ args _ _ -> do
    given <- listItems args
    case given of [url, fetchdef] -> answer (vstring url) fetchdef; _ -> pure VNoval)
  newSdkAt =<< jo ([("base", Str "http://h"), ("auth", off), ("system", sys), ("feature", feature)] ++ more)

-- The result of an operation's request over the client's own transport, its
-- answer read, where the model gives JSON.
answerOf :: Client -> IO Value
answerOf cl = do
  ctx <- mkCtx cl "load"
  json <- jo [("kind", Str "json")]
  writeIORef (cPoint ctx) =<< jo [("response", json)]
  writeIORef (cSpec ctx) =<< fullSpec
  _ <- makeRequestUtil ctx
  _ <- makeResponseUtil ctx
  readIORef (cResult ctx)

errCodeIs :: Value -> String -> IO Bool
errCodeIs e code = do c <- errCode e; pure (c == code)

prepareAs :: Client -> String -> IO (Either SdkException Value)
prepareAs cl m = do
  fa <- jo [("path", Str "/a"), ("method", Str m)]
  try (F.prepare cl fa)

-- Whether the client prepares a POST and refuses a HEAD with spec_method_allow.
postSentHeadRefused :: Client -> IO Bool
postSentHeadRefused cl = do
  sent <- prepareAs cl "post" >>= either (const (pure False))
    (\fd -> (== "POST") . vstring <$> getp fd "method")
  refused <- prepareAs cl "HEAD" >>= either
    (\(SdkException e) -> errCodeIs e "spec_method_allow") (const (pure False))
  pure (sent && refused)

-- The names a list holds; Nothing where it is not a list.
namesOf :: Value -> IO (Maybe [String])
namesOf v = case v of
  VList _ -> Just . map vstring <$> listItems v
  _ -> pure Nothing

strList :: [String] -> IO Value
strList = ja . map Str

-- The allow.method and allow.op lists the client resolved.
allowLists :: Client -> IO (Maybe [String], Maybe [String])
allowLists cl = do
  opts <- atHome =<< options cl
  am <- namesOf =<< getpathS opts "allow.method"
  ao <- namesOf =<< getpathS opts "allow.op"
  pure (am, ao)

-- The lists an allow option defaults to.
defaultAllowLists :: (Maybe [String], Maybe [String])
defaultAllowLists = (dflt "allow.method", dflt "allow.op")
  where dflt oid = case oeDefault (optionEntry oid) of
          Just (CVList xs) -> Just [x | CVStr x <- xs]
          _ -> Nothing

-- A cookie credential as prepareAuth writes the key `K`: `<name>=K`.
cookieKeyed :: String -> Bool
cookieKeyed v = case break (== '=') v of
  (name, "=K") -> not (null name) && ';' `notElem` name
  _ -> False

-- The map that holds allow.method and allow.op, where the model puts it.
allowParent :: [String]
allowParent = init (splitPath (optionPath "allow.method"))

-- Options holding `v` where the allow map goes: a map, or what stands in its place.
allowAs :: Value -> IO Value
allowAs v = do o <- emptyMap; placeAt o allowParent v; pure o

-- The key of an allow option inside that map.
allowKey :: String -> String
allowKey oid = last (splitPath (optionPath oid))

takesDefaultAllow :: Value -> IO Bool
takesDefaultAllow sdkopts = do
  cl <- C.testSdk VNoval sdkopts
  lists <- allowLists cl
  ok <- postSentHeadRefused cl
  pure (lists == defaultAllowLists && ok)

prepareAuthTests :: Counters -> IO ()
prepareAuthTests c = do
  -- The first scheme decides what goes out: a key or a token as it is, HTTP
  -- Basic the user and password joined and base64-encoded (RFC 7617).
  first <- firstScheme
  firstKind <- if isNoval first then pure "" else vstring <$> getp first "kind"
  firstIds <- slotIds first
  let basic = "basic" == firstKind
      sentAs key pass = if basic then base64Encode (key ++ ":" ++ pass) else key
      withAuth auth cred = do a <- jo auth; pure (cred ++ [("auth", a)])
      bearer = withAuth [("prefix", Str "Bearer")]
      credOf key = credentialPairs Nothing (Str key) VNoval
      credOf2 key pass = credentialPairs Nothing (Str key) (Str pass)
      bags = do hm <- emptyMap; qm <- emptyMap; pure [("headers", hm), ("query", qm)]
      -- prepareAuth over a context of these options, at the generator's
      -- paths, and this config, the client's own where Nothing.
      authed opts mcfg spec = do
        cl <- client; ctx <- mkCtx cl "load"
        forM_ mcfg (writeIORef (cConfig ctx))
        ownOptions ctx =<< jo opts
        writeIORef (cSpec ctx) =<< newSpec =<< jo spec
        _ <- prepareAuthUtil ctx
        pure ctx
      bagOf ctx place = do sp <- readIORef (cSpec ctx); getp sp place
      -- Where prepareAuth writes a credential: the bag, its name, the value
      -- and a cookie credential's `<scheme>=` lead-in; Nothing where this SDK
      -- places none, a public API.
      probe opts = do
        ctx <- authed opts Nothing =<< bags
        found <- forM ["headers", "query"] $ \place -> do
          bag <- bagOf ctx place
          ks <- if ismap bag then keysof bag else pure []
          case ks of
            (name : _) -> do
              v <- vstring <$> getp bag name
              let pair = if "cookie" == name && "headers" == place && cookieKeyed v then init v else ""
              pure (Just (place, name, v, pair))
            [] -> pure Nothing
        pure (listToMaybe (catMaybes found))
  cred <- probe =<< bearer =<< credOf "K"
  -- Every credential this SDK could place: each slot its scheme binds set,
  -- so something lands unless the API is public.
  anyCred <- probe =<< bearer =<< credOf2 "K" "S"
  let -- What prepareAuth leaves where the probe found the credential, over a
      -- spec seeded there.
      placed seed opts = do
        spec <- bags
        forM_ [(w, n, p, v) | Just (w, n, _, p) <- [cred], Just v <- [seed]] $ \(w, n, p, v) ->
          forM_ (lookup w spec) $ \bag -> setp bag n (Str (p ++ v))
        ctx <- authed opts Nothing spec
        case cred of
          Nothing -> pure Nothing
          Just (w, n, _, _) -> do
            v <- flip getp n =<< bagOf ctx w
            pure (case v of Str got -> Just got; _ -> Nothing)
      -- A config whose primary scheme is this SDK's, placed as given;
      -- Nothing where this SDK's primary places no credential.
      placedAs auth = if isNoval first || "hmac" == firstKind || null firstIds then pure Nothing else do
        scheme <- clone first
        setp scheme "auth" =<< jo auth
        schemes <- ja [scheme]
        o <- emptyMap
        name <- getp first "name"
        ids <- ja (map Str firstIds)
        none <- emptyList
        set <- jo [("name", name), ("scheme", schemes), ("option", ids), ("credential", none)]
        sets <- ja [set]
        Just <$> jo [("options", o), ("schemes", schemes), ("sets", sets)]
      -- Where no credential is placed, what holds the scheme's name is the
      -- caller's and goes out.
      left = (\(_, _, _, pair) -> pair ++ "stale") <$> cred
      unplaced = "this SDK declares no scheme that places a credential"
      withPlaced name auth body = do
        cfg <- placedAs auth
        maybe (skipTest c name unplaced) (runTest c name . body) cfg

  runTest c "prepare_auth.guards_a_missing_spec" $ do
    cl <- client; ctx <- mkCtx cl "load"
    ownOptions ctx =<< jo =<< withAuth [("prefix", Str "")] =<< credOf "K"
    writeIORef (cSpec ctx) VNoval
    (_, merr) <- prepareAuthUtil ctx
    maybe (pure False) (`errCodeIs` "auth_no_spec") merr

  -- Without this the cases below cannot fail for an SDK whose credential
  -- the probe misses: every one of them takes the public-API path instead.
  runTest c "prepare_auth.the_probe_finds_the_credential" $ do
    needs <- if isNoval first then pure VNoval else getp first "needs"
    needed <- case needs of VList _ -> not . null <$> listItems needs; _ -> pure False
    pure (isJust cred == isJust anyCred && (isJust cred || "hmac" == firstKind || not needed))

  runTest c "prepare_auth.credential_placed_where_this_api_puts_it" $ case cred of
    -- A public API places nothing, and that is the whole assertion.
    Nothing -> isNothing <$> (placed Nothing =<< bearer =<< credOf "K")
    -- A cookie credential is a `<scheme>=<key>` pair, and the scheme name
    -- leaves no room for the option's prefix.
    Just (_, _, v, pair) | not (null pair) -> pure (cookieKeyed v)
    -- A header credential is prefix-joined; a query credential is the raw
    -- key, because a query parameter has nowhere to put a scheme name.
    Just (w, _, v, _) -> pure (v == (if "headers" == w then "Bearer " ++ sentAs "K" "" else "K"))

  runTest c "prepare_auth.raw_credential_goes_in_as_is" $ do
    got <- placed Nothing =<< withAuth [("prefix", Str "")] =<< credOf "K"
    pure (got == fmap (\(_, _, _, pair) -> pair ++ sentAs "K" "") cred)

  runTest c "prepare_auth.empty_credential_places_none" $
    (left ==) <$> (placed (Just "stale") =<< bearer =<< credOf "")

  runTest c "prepare_auth.auth_off_places_no_credential" $
    (left ==) <$> (placed (Just "stale") =<< withAuth [("active", VBool False)] =<< credOf "K")

  runTest c "prepare_auth.missing_credential_option_places_no_credential" $
    (left ==) <$> (placed (Just "stale") =<< bearer [])

  -- A header's name has no case, the header that holds the cookies included; a
  -- cookie's and a query parameter's name has one. A query argument gives way.
  let replaces = "prepare_auth.credential_replaces_the_callers_and_what_a_call_passes_stays"
  case cred of
    Nothing -> skipTest c replaces unplaced
    Just (bag, found, _, pair) -> runTest c replaces $ do
      let name = if null pair then found else init pair
          other = if upper name == name then lower name else upper name
          kind | not (null pair) = "cookie"
               | "query" == bag = "query"
               | otherwise = "header"
          cookies = "other=1; " ++ other ++ "=2; " ++ name
          (seeded, wanted) = case kind of
            "cookie" -> ([("Cookie", cookies ++ "=stale")], [("cookie", cookies ++ "=K")])
            "query" -> ( [("other", "1"), (other, "2"), (name, "stale")]
                       , [("other", "1"), (other, "2"), (name, "K")] )
            _ -> ([("x-other", "1"), (other, "stale")], [("x-other", "1"), (name, sentAs "K" "")])
          cases = [([], wanted), ([("own", "stale")], if "query" == kind then wanted else seeded)]
      results <- forM cases $ \(given, want) -> do
        cl <- client; ctx <- mkCtx cl "load"
        ownOptions ctx =<< jo =<< withAuth [("prefix", Str "")] =<< credOf "K"
        arg <- jo [("name", Str "own"), ("orig", Str name), ("kind", Str kind)]
        declared <- ja [arg]
        args <- jo [(kind, declared)]
        writeIORef (cPoint ctx) =<< jo [("args", args)]
        writeIORef (cReqmatch ctx) =<< jo [(k, Str v) | (k, v) <- given]
        spec <- bags
        forM_ (lookup bag spec) $ \held -> forM_ seeded $ \(k, v) -> setp held k (Str v)
        writeIORef (cSpec ctx) =<< newSpec =<< jo spec
        _ <- prepareAuthUtil ctx
        got <- bagOf ctx bag
        ks <- keysof got
        kept <- mapM (\k -> (,) k . vstring <$> getp got k) ks
        pure (sort kept == sort want)
      pure (and results)

  -- HTTP Basic joins the user with a password, which may be empty (RFC
  -- 7617): Lob documents its key as the user with a blank password.
  let blankName = "prepare_auth.basic_sends_the_user_with_a_blank_password"
  case cred of
    _ | not basic -> skipTest c blankName "this SDK's primary scheme is not HTTP Basic"
    Just (w, _, _, pair) | "headers" /= w || not (null pair) ->
      skipTest c blankName "this SDK's HTTP Basic credential travels outside a header of its own"
    _ -> runTest c blankName $ do
      let auth = withAuth [("prefix", Str "Basic")]
          encoded = Just . ("Basic " ++) . base64Encode
      full <- placed Nothing =<< auth =<< credOf2 "K" "S"
      lone <- placed Nothing =<< auth =<< credOf "K"
      blank <- placed Nothing =<< auth =<< credOf2 "K" ""
      nouser <- placed (Just "stale") =<< auth =<< credOf2 "" "S"
      pure (isJust cred && full == encoded "K:S" && lone == encoded "K:" && blank == encoded "K:"
            && nouser == Just "stale")

  runTest c "prepare_auth.undeclared_auth_places_no_credential" $ do
    eo <- emptyMap; cfg <- jo [("options", eo)]
    opts <- bearer =<< credOf "K"
    hm <- emptyMap
    ctx <- authed opts (Just cfg) [("headers", hm)]
    av <- flip getp "authorization" =<< bagOf ctx "headers"
    pure (isNoval av)

  runTest c "prepare_auth.undeclared_auth_leaves_the_requests_own_header" $ do
    eo <- emptyMap; cfg <- jo [("options", eo)]
    opts <- bearer =<< credOf "K"
    own <- jo [("authorization", Str "mine")]
    ctx <- authed opts (Just cfg) [("headers", own)]
    av <- flip getp "authorization" =<< bagOf ctx "headers"
    pure (vstring av == "mine")

  -- A query parameter has no room for a prefix, and HTTP Basic is a header
  -- form: the credential goes in as given.
  withPlaced "prepare_auth.query_placement_named_key_no_header"
    [("prefix", Str ""), ("in", Str "query"), ("name", Str "api_key")] $ \cfg -> do
      opts <- credOf2 "K" "S"
      ctx <- authed opts (Just cfg) =<< bags
      av <- flip getp "authorization" =<< bagOf ctx "headers"
      kv <- flip getp "api_key" =<< bagOf ctx "query"
      pure (isNoval av && vstring kv == "K")

  withPlaced "prepare_auth.cookie_placement_keeps_other_cookies"
    [("prefix", Str ""), ("in", Str "cookie"), ("name", Str "session")] $ \cfg -> do
      opts <- credOf "K"
      hm <- jo [("cookie", Str "a=1; session=old")]
      ctx <- authed opts (Just cfg) [("headers", hm)]
      h <- bagOf ctx "headers"; cv <- getp h "cookie"; av <- getp h "authorization"
      pure (isNoval av && vstring cv == "a=1; session=K")

  withPlaced "prepare_auth.named_header_lower_cased"
    [("prefix", Str ""), ("name", Str "X-Api-Key")] $ \cfg -> do
      opts <- credOf "K"
      hm <- emptyMap
      ctx <- authed opts (Just cfg) [("headers", hm)]
      h <- bagOf ctx "headers"; kv <- getp h "x-api-key"; av <- getp h "authorization"
      pure (isNoval av && vstring kv == sentAs "K" "")

  -- A context steered by these options and this config, over a call that
  -- sets these headers of its own.
  let ownCall cfg opts own = do
        cl <- client
        hs <- jo own
        ctx <- mkCtxCtrl cl "load" =<< jo [("headers", hs)]
        writeIORef (cConfig ctx) cfg
        ownOptions ctx =<< jo opts
        sp <- newSpec =<< jo [("headers", hs)]; writeIORef (cSpec ctx) sp
        pure ctx

  withPlaced "prepare_auth.call_header_goes_in_place_of_the_client_credential"
    [("prefix", Str "Bearer")] $ \cfg -> do
      opts <- bearer =<< credOf "K"
      ctx <- ownCall cfg opts [("Authorization", Str "Basic mine")]
      _ <- prepareAuthUtil ctx
      h <- bagOf ctx "headers"
      mine <- getp h "Authorization"; placedV <- getp h "authorization"
      out <- readIORef (cOut ctx); sent <- getp out "credential" >>= \m -> getp m "sent"
      pure (vstring mine == "Basic mine" && isNoval placedV && isTrueV sent)

  withPlaced "prepare_auth.call_header_kept_without_a_credential"
    [("prefix", Str "Bearer")] $ \cfg -> do
      opts <- bearer =<< credOf ""
      ctx <- ownCall cfg opts [("authorization", Str "mine")]
      _ <- prepareAuthUtil ctx
      av <- flip getp "authorization" =<< bagOf ctx "headers"
      pure (vstring av == "mine")

  withPlaced "prepare_auth.header_argument_goes_in_place_of_the_client_credential"
    [("prefix", Str "Bearer")] $ \cfg -> do
      let argCtx val = do
            cl <- client; ctx <- mkCtx cl "load"
            writeIORef (cConfig ctx) cfg
            ownOptions ctx =<< jo =<< bearer =<< credOf "K"
            ad <- jo [("name", Str "authorization"), ("orig", Str "Authorization")]
            hl <- mkList [ad]; args <- jo [("header", hl)]
            writeIORef (cPoint ctx) =<< jo [("args", args)]
            writeIORef (cReqmatch ctx) =<< jo [("authorization", v) | Just v <- [val]]
            own <- jo [("authorization", v) | Just v <- [val]]
            sp <- newSpec =<< jo [("headers", own)]; writeIORef (cSpec ctx) sp
            _ <- prepareAuthUtil ctx
            flip getp "authorization" =<< bagOf ctx "headers"
      given <- argCtx (Just (Str "Basic arg"))
      absent <- argCtx Nothing
      pure (vstring given == "Basic arg" && vstring absent == "Bearer " ++ sentAs "K" "")

  withPlaced "prepare_auth.no_mark_where_a_feature_supplies_the_credential"
    [("prefix", Str "Bearer")] $ \cfg -> do
      let marked names = do
            entries <- forM names $ \name -> (,) name <$> jo [("active", VBool True)]
            feature <- jo entries
            opts <- bearer =<< credOf ""
            ctx <- authed (("feature", feature) : opts) (Just cfg) =<< bags
            out <- readIORef (cOut ctx)
            not . isNoval <$> getp out "credential"
      found <- mapM marked [[], ["secrets"], ["station"]]
      pure (found == [True, False, False])

  -- A set whose two keys share one name, sent as a query parameter and as a
  -- header: a call's own header of that name is kept, and the parameter is the
  -- caller's until this step places its key there, step after step on one
  -- request.
  withPlaced "prepare_auth.call_header_leaves_a_parameter_of_its_name" [] $ \_ -> do
    let oid = head firstIds
        keyed (name, at) = do
          slot <- jo [("key", Str oid)]
          auth <- jo [("in", Str at), ("name", Str "key"), ("prefix", Str "")]
          jo [("name", Str name), ("kind", Str "apikey"), ("slot", slot), ("auth", auth)]
    schemes <- ja =<< mapM keyed [("qkey", "query"), ("hkey", "header")]
    ids <- ja [Str oid]
    none <- emptyList
    set <- jo [("name", Str "qkey+hkey"), ("scheme", schemes), ("option", ids), ("credential", none)]
    o <- emptyMap
    sets <- ja [set]
    cfg <- jo [("options", o), ("schemes", schemes), ("sets", sets)]
    hs <- jo [("accept", Str "application/json"), ("key", Str "OWN")]
    qs <- jo [("key", Str "OLD"), ("page", Str "2")]
    sp <- newSpec =<< jo [("headers", hs), ("query", qs)]
    let steps = [ (Nothing, True, "OWN", "OLD"), (Just "Q", True, "OWN", "Q")
                , (Just "Q", False, "Q", "Q") ]
    results <- forM steps $ \(value, own, header, param) -> do
      cl <- client; ctx <- mkCtx cl "load"
      writeIORef (cConfig ctx) cfg
      ownOptions ctx =<< jo =<< maybe (pure []) (\v -> credentialPairs (Just first) (Str v) VNoval) value
      ad <- jo [("name", Str "key"), ("orig", Str "key")]
      hl <- mkList [ad]; args <- jo [("header", hl)]
      writeIORef (cPoint ctx) =<< jo [("args", args)]
      writeIORef (cReqmatch ctx) =<< jo [("key", Str "OWN") | own]
      writeIORef (cSpec ctx) sp
      _ <- prepareAuthUtil ctx
      h <- bagOf ctx "headers"; q <- bagOf ctx "query"
      hks <- keysof h; qks <- keysof q
      hv <- mapM (\k -> (,) k . vstring <$> getp h k) hks
      qv <- mapM (\k -> (,) k . vstring <$> getp q k) qks
      pure (sort hv == sort [("accept", "application/json"), ("key", header)]
        && sort qv == sort [("page", "2"), ("key", param)])
    pure (and results)

tests :: Counters -> IO ()
tests c = do
  -- feature order (PR review #2): makeOptions resolves the feature add-order
  -- into the derived featureorder. A map defaults test-first (so the test mock
  -- is the base transport), an explicit array preserves the developer order,
  -- and a map without test is deterministic (names sorted).
  -- The order is of the active ones, as the constructor reads it: an option
  -- filled in names its feature too.
  let orderNames ctx = do
        fo <- option ctx derivedFeatureorder
        names <- case fo of
          VList ref -> do { xs <- readIORef ref; pure [s | Str s <- xs] }
          _ -> pure []
        filterM (\name -> isTrueV <$> featureOption ctx name "active") names
      resolveOrder feature = do
        cl <- client
        ctx <- mkCtx cl "load"
        o <- withRequired =<< atPath =<< jo [("feature", feature)]; writeIORef (cOptions ctx) o
        -- The config declares each feature named here, and the server the
        -- options name: makeOptions refuses any other.
        declared <- mapM (\name -> (,) name <$> emptyMap) ["cache", "metrics", "retry", "test"]
        cfgo <- emptyMap; cff <- jo declared
        named <- walkKeys o (splitPath (pathOf "server.name"))
        server <- jo [("name", named), ("url", Str "https://order.example.test")]
        servers <- ja [server]
        cf <- jo [("options", cfgo), ("servers", servers), ("feature", cff)]; writeIORef (cConfig ctx) cf
        _ <- makeOptionsUtil ctx
        pure ctx

  runTest c "feature_order.map_test_first" $ do
    m <- jo [("active", VBool True)]; t <- jo [("active", VBool True)]
    feat <- jo [("metrics", m), ("test", t)]
    order <- orderNames =<< resolveOrder feat
    pure (order == ["test", "metrics"])

  runTest c "feature_order.array_preserves_order" $ do
    e1 <- jo [("name", Str "metrics"), ("active", VBool True)]
    e2 <- jo [("name", Str "test"), ("active", VBool True)]
    feat <- ja [e1, e2]
    ctx <- resolveOrder feat
    order <- orderNames ctx
    ma <- featureOption ctx "metrics" "active"
    ta <- featureOption ctx "test" "active"
    pure (order == ["metrics", "test"] && isTrueV ma && isTrueV ta)

  runTest c "feature_order.map_no_test_deterministic" $ do
    r <- jo [("active", VBool True)]; ca <- jo [("active", VBool True)]
    feat <- jo [("retry", r), ("cache", ca)]
    order <- orderNames =<< resolveOrder feat
    pure (order == ["cache", "retry"])

  runTest c "make_point.rejects_disallowed_op" $ do
    cl <- client; ctx <- mkCtx cl "nope"
    ao <- jo . (: []) . (,) "op" =<< strList ["load"]; ownOptions ctx =<< jo [("allow", ao)]
    (_, merr) <- makePointUtil ctx
    case merr of Just e -> errCodeIs e "point_op_allow"; Nothing -> pure False

  runTest c "make_point.allow_names_whole_ops" $ do
    let attempt allowop = do
          cl <- client; ctx <- mkCtx cl "load"
          parts <- ja [Str "a"]
          point <- jo [("method", Str "GET"), ("parts", parts)]
          pts <- ja [point]
          op <- newOperation =<< jo [("name", Str "load"), ("points", pts)]
          writeIORef (cOp ctx) op
          ao <- jo . (: []) . (,) "op" =<< strList allowop; ownOptions ctx =<< jo [("allow", ao)]
          snd <$> makePointUtil ctx
    refused <- attempt ["reload", "unload"]
    named <- attempt ["list", " LOAD"]
    isRefused <- case refused of Just e -> errCodeIs e "point_op_allow"; Nothing -> pure False
    pure (isRefused && isNothing named)

  let pointCode declared called = do
        cl <- client; ctx <- mkCtx cl "load"
        let selectOf a = maybe (jo []) (\v -> jo [("$action", Str v)]) a
        pts <- mapM (\a -> do
                       parts <- ja [Str "items", Str "all"]
                       sel <- selectOf a
                       jo [("method", Str "DELETE"), ("parts", parts), ("select", sel)]) declared
        ptsv <- ja pts
        op <- newOperation =<< jo [("name", Str "load"), ("points", ptsv)]
        writeIORef (cOp ctx) op
        writeIORef (cReqmatch ctx) =<< selectOf called
        (_, merr) <- makePointUtil ctx
        maybe (pure "ok") errCode merr

  runTest c "make_point.lone_action_needs_its_action" $ do
    codes <- mapM (uncurry pointCode)
      [([Just "purge"], Nothing), ([Just "purge"], Just "purge"), ([Just "purge"], Just "other")]
    pure (codes == ["point_action_required", "ok", "point_action_invalid"])

  runTest c "make_point.lone_plain_refuses_an_action" $ do
    codes <- mapM (uncurry pointCode) [([Nothing], Just "nope"), ([Nothing], Nothing)]
    pure (codes == ["point_action_invalid", "ok"])

  runTest c "make_point.all_actions_need_one" $ do
    codes <- mapM (uncurry pointCode)
      [([Just "purge", Just "archive"], Nothing), ([Just "purge", Just "archive"], Just "archive")]
    pure (codes == ["point_action_required", "ok"])

  -- The label of the point makePoint picks among `points` for the op, after
  -- `fill` sets the call's argument and the entity's state.
  -- A param written "name=orig" carries the API's name for it.
  let mkPtAs label parts params exist alias action = do
        partsV <- ja (map Str parts)
        pds <- mapM (\n -> case break (== '=') n of
                       (nm, '=' : orig) -> jo [("name", Str nm), ("orig", Str orig)]
                       _ -> jo [("name", Str n)]) params
        args <- ja pds >>= \pdsV -> jo [("params", pdsV)]
        ex <- ja (map Str exist)
        sel <- jo (("exist", ex) : [("$action", Str a) | Just a <- [action]])
        al <- jo [(k, Str v) | (k, v) <- alias]
        jo [("method", Str "GET"), ("orig", Str label), ("parts", partsV),
            ("args", args), ("select", sel), ("alias", al)]
      mkPt label parts params exist alias = mkPtAs label parts params exist alias Nothing
      runPoint opname points fill = do
        cl <- client; ctx <- mkCtx cl opname
        ptsv <- ja points
        let input = if opname == "create" then "data" else "match"
        op <- newOperation =<< jo [("name", Str opname), ("input", Str input), ("points", ptsv)]
        writeIORef (cOp ctx) op
        mapM_ (\r -> writeIORef r =<< emptyMap) [cMatch ctx, cReqmatch ctx, cData ctx, cReqdata ctx]
        fill ctx
        makePointUtil ctx
      pickPoint opname points fill = do
        (out, merr) <- runPoint opname points fill
        case merr of
          Just e -> errCode e
          Nothing -> getStrD out "orig" ""
      -- The code and message of the error makePoint answers.
      pointErr points fill = do
        (_, merr) <- runPoint "load" points fill
        case merr of
          Just e -> do code <- errCode e; msg <- getStrD e "message" ""; pure (code, msg)
          Nothing -> pure ("ok", "")
      put ref kvs ctx = writeIORef (ref ctx) =<< jo kvs
      withParams kvs ctx = do
        options <- atHome =<< readIORef (cOptions ctx)
        setp options "params" =<< jo kvs
        ownOptions ctx options

  -- A path parameter satisfies a point wherever param finds its value.
  runTest c "make_point.create_reaches_the_route_its_match_fills" $ do
    let points = sequence [mkPt "byid" ["pet", "{id}"] ["id"] ["id"] [], mkPt "plain" ["pet"] [] [] []]
    r1 <- points >>= \ps -> pickPoint "create" ps (put cMatch [("id", vint 101)])
    r2 <- points >>= \ps -> pickPoint "create" ps (put cReqmatch [("id", vint 101)])
    r3 <- points >>= \ps -> pickPoint "create" ps (put cReqdata [("id", vint 101)])
    r4 <- points >>= \ps -> pickPoint "create" ps (\_ -> pure ())
    pure ([r1, r2, r3, r4] == ["byid", "byid", "byid", "plain"])

  runTest c "make_point.create_reaches_the_route_a_default_fills" $ do
    let points = sequence [mkPt "byid" ["pet", "{id}"] ["id=petId"] ["id"] [], mkPt "plain" ["pet"] [] [] []]
    r1 <- points >>= \ps -> pickPoint "create" ps (withParams [("id", vint 101)])
    r2 <- points >>= \ps -> pickPoint "create" ps (withParams [("petId", vint 101)])
    r3 <- points >>= \ps -> pickPoint "create" ps (withParams [("other", vint 1)])
    pure ([r1, r2, r3] == ["byid", "byid", "plain"])

  -- A route whose placeholder the call cannot fill went out with a literal
  -- `{id}` in it.
  let byid = mkPt "byid" ["public", "database", "{database_id}", "permission", "{id}"] []
        ["api_key", "database_id", "id"] []
      permanent = mkPt "permanent" ["public", "database", "{database_id}", "permission", "permanent", "{msisdn}"] []
        ["api_key", "database_id", "msisdn"] []

  runTest c "make_point.fallback_takes_a_route_the_call_fills" $ do
    r1 <- sequence [byid, permanent] >>= \ps -> pickPoint "load" ps
            (put cReqmatch [("database_id", vint 1), ("msisdn", Str "m")])
    r2 <- sequence [byid, permanent] >>= \ps -> pickPoint "load" ps
            (put cReqmatch [("database_id", vint 1), ("id", Str "i")])
    pure ([r1, r2] == ["permanent", "byid"])

  runTest c "make_point.unfillable_call_names_what_is_missing" $ do
    r <- sequence [byid, permanent] >>= \ps -> pointErr ps (put cReqmatch [("database_id", vint 1)])
    pure (r == ("point_no_match",
      "Operation \"load\" has no endpoint whose path parameters are all given (missing: id)."))

  -- The action names a declared endpoint, so the refusal is the field it
  -- lacks; point_action_invalid is for an action no endpoint declares.
  runTest c "make_point.unbuildable_action_names_what_is_missing" $ do
    let plain = mkPt "plain" ["planet", "{id}"] [] ["not_a_real_key"] []
        action = mkPtAs "action" ["planet", "{id}", "terraform"] [] ["not_a_real_key"] [] (Just "terraform")
        short = mkPtAs "short" ["terraform"] [] ["not_a_real_key"] [] (Just "terraform")
        nested = mkPt "nested" ["systems", "{system_id}", "planets", "{id}"] [] ["not_a_real_key"] []
        call = put cReqmatch [("id", Str "x"), ("$action", Str "terraform")]
    r1 <- sequence [plain, action] >>= \ps -> pointErr ps call
    r2 <- sequence [nested, short] >>= \ps -> pointErr ps call
    let want = ("point_no_match", "Operation \"load\" action \"terraform\" has no endpoint whose required fields are all given (missing: not_a_real_key).")
    pure (r1 == want && r2 == want)

  -- Only a path parameter widens: a record's other fields never steer a list.
  runTest c "make_point.non_param_key_read_as_before" $ do
    let points = sequence [mkPt "byq" ["planet", "search"] [] ["q"] [], mkPt "plain" ["planet"] [] [] []]
    r1 <- points >>= \ps -> pickPoint "load" ps (put cData [("q", Str "held")])
    r2 <- points >>= \ps -> pickPoint "load" ps (put cReqmatch [("q", Str "asked")])
    pure ([r1, r2] == ["plain", "byq"])

  -- A header every call sends must not shadow the route the call names.
  runTest c "make_point.closest_named_route_wins" $ do
    let points = sequence
          [ mkPt "users" ["v2", "users"] [] ["lw_client"] []
          , mkPt "seat" ["v2", "seats", "{seat_id}", "users"] ["seat_id"] ["seat_id"] []
          , mkPt "group" ["v2", "user_groups", "{user_group_id}", "users"] ["user_group_id"] ["user_group_id"] [] ]
    r1 <- points >>= \ps -> pickPoint "load" ps
            (put cReqmatch [("seat_id", Str "p1"), ("lw_client", Str "h1"), ("page", Str "v1")])
    r2 <- points >>= \ps -> pickPoint "load" ps
            (put cReqmatch [("user_group_id", Str "g1"), ("lw_client", Str "h1")])
    r3 <- points >>= \ps -> pickPoint "load" ps (put cReqmatch [("lw_client", Str "h1")])
    pure ([r1, r2, r3] == ["seat", "group", "users"])

  runTest c "make_point.alias_named_param_counts" $ do
    ps <- sequence [mkPt "plain" ["planet"] [] [] [], mkPt "own" ["planet", "{id}"] ["id"] ["id"] [("id", "planet_id")]]
    r <- pickPoint "load" ps (put cReqmatch [("planet_id", Str "p1")])
    pure (r == "own")

  runTest c "make_point.first_of_equals_wins" $ do
    let one = mkPt "one" ["a", "{id}"] ["id"] ["id"] []
        two = mkPt "two" ["b", "{id}"] ["id"] ["id"] []
    r1 <- sequence [one, two] >>= \ps -> pickPoint "load" ps (put cReqmatch [("id", Str "x")])
    r2 <- sequence [two, one] >>= \ps -> pickPoint "load" ps (put cReqmatch [("id", Str "x")])
    pure ([r1, r2] == ["one", "two"])

  runTest c "make_point.steps_aside_for_one_that_asks_for_more" $ do
    let own = do
          pt <- mkPt "own" ["payments", "{id}"] ["id"] ["id"] []
          sel <- getp pt "select"
          setp sel "unless" =<< ja =<< mapM strList [["kind", "page"], ["type"]]
          pure pt
        typed = mkPt "typed" ["reconcile"] [] ["id", "type"] []
        paged = mkPt "paged" ["pages"] [] ["id", "kind", "page"] []
        called kvs = put cReqmatch (("id", Str "p") : kvs)
        kind = ("kind", Str "k")
        invoice = ("type", Str "invoice")
    picks <- forM [[own, typed, paged], [paged, typed, own]] $ \points ->
      forM [ called [], called [invoice], called [kind], called [kind, ("page", vint 2)]
           , \ctx -> do called [] ctx; put cMatch [("id", Str "p"), invoice] ctx ] $ \fill ->
        sequence points >>= \ps -> pickPoint "remove" ps fill
    pure (all (== ["own", "typed", "own", "paged", "own"]) picks)

  -- What the entity holds satisfies a point but does not draw the call to it.
  runTest c "make_point.entity_state_does_not_outrank_the_call" $ do
    let points = sequence [mkPt "all" ["planet"] [] ["x"] [], mkPt "byid" ["system", "{id}", "planet"] ["id"] ["id", "x"] []]
    r1 <- points >>= \ps -> pickPoint "load" ps
            (\ctx -> do put cReqmatch [("x", vint 1)] ctx; put cMatch [("id", Str "s1")] ctx)
    r2 <- points >>= \ps -> pickPoint "load" ps (put cReqmatch [("x", vint 1), ("id", Str "s3")])
    r3 <- points >>= \ps -> pickPoint "load" ps
            (\ctx -> do put cReqmatch [("x", vint 1)] ctx; withParams [("id", Str "s2")] ctx)
    pure ([r1, r2, r3] == ["all", "byid", "all"])

  -- An allow.op entry may name an action. The keys are tried most specific
  -- first: <entity>.<op>:<action>, <entity>.<op>, <op>, *.
  let allowAt allowop call = do
        cl <- client; ctx <- mkCtx cl "load"
        plain <- mkPt "plain" ["episode", "{id}"] ["id"] ["id"] []
        audio <- mkPtAs "audio" ["episode", "{id}", "audio"] ["id"] ["id"] [] (Just "audio")
        ptsv <- ja [plain, audio]
        op <- newOperation =<< jo [ ("name", Str "load"), ("entity", Str "episode")
                                  , ("input", Str "match"), ("points", ptsv) ]
        writeIORef (cOp ctx) op
        writeIORef (cMatch ctx) =<< emptyMap
        writeIORef (cReqmatch ctx) =<< jo call
        ao <- jo . (: []) . (,) "op" =<< strList [allowop]; ownOptions ctx =<< jo [("allow", ao)]
        (out, merr) <- makePointUtil ctx
        case merr of
          Just e -> do code <- errCode e; msg <- getStrD e "message" ""; pure (code, msg)
          Nothing -> do orig <- getStrD out "orig" ""; pure (orig, "")
      audioCall = [("$action", Str "audio"), ("id", Str "e1")]
      plainCall = [("id", Str "e1")]

  runTest c "make_point.allow_names_an_action" $ do
    r <- mapM (fmap fst . uncurry allowAt)
      [ ("episode.load:audio", audioCall), ("episode.load:audio", plainCall)
      , ("episode.load:video", audioCall), ("episode.load", audioCall), ("planet.load", audioCall)
      , ("load", plainCall), ("list", plainCall), ("*", audioCall), ("episode.*", plainCall) ]
    pure (r == [ "audio", "point_op_allow", "point_op_allow", "audio", "point_op_allow"
               , "plain", "point_op_allow", "audio", "point_op_allow" ])

  runTest c "make_point.allow_refusal_names_the_action" $ do
    r <- allowAt "episode.load:video" audioCall
    pure (r == ("point_op_allow",
      "Operation \"load:audio\" not allowed by SDK option " ++ optionPath "allow.op"
        ++ " value: \"episode.load:video\""))

  -- The client's params option gives a query parameter the call does not,
  -- under the model's name for it or the API's; the call's own value wins.
  runTest c "prepare_query.params_option_fills_a_query_parameter" $ do
    let sent call defaults = do
          cl <- client; ctx <- mkCtx cl "list"
          q <- jo [("name", Str "size"), ("orig", Str "pageSize")]
          qs <- ja [q]; args <- jo [("query", qs)]
          writeIORef (cPoint ctx) =<< jo [("args", args)]
          writeIORef (cReqmatch ctx) =<< jo call
          writeIORef (cReqdata ctx) =<< emptyMap
          withParams defaults ctx
          out <- prepareQueryUtil ctx
          v <- getp out "pageSize"
          pure (if isNoval v then Nothing else Just (vstring v))
    r1 <- sent [] [("size", Str "10")]
    r2 <- sent [] [("pageSize", Str "20")]
    r3 <- sent [("size", Str "5")] [("size", Str "10")]
    r4 <- sent [] [("other", Str "30")]
    pure ([r1, r2, r3, r4] == [Just "10", Just "20", Just "5", Nothing])

  -- A list, load or remove routed to a method with a body sends the match
  -- fields its point declares as that body, and keeps them out of the query.
  let routedTo pointKV match = do
        cl <- client; ctx <- mkCtx cl "list"
        writeIORef (cPoint ctx) =<< jo pointKV
        writeIORef (cReqmatch ctx) =<< jo match
        writeIORef (cReqdata ctx) =<< emptyMap
        q <- prepareQueryUtil ctx; qk <- keysof q
        b <- prepareBodyUtil ctx
        bk <- case b of VMap _ -> Just <$> keysof b; _ -> pure Nothing
        pure (qk, bk)
      strs = ja . map Str
      named n extra = jo (("name", Str n) : extra)

  runTest c "prepare_body.match_field_goes_in_the_body_not_the_query" $ do
    fs <- strs ["title"]
    r <- routedTo [("fields", fs)] [("title", Str "t"), ("size", Str "10")]
    pure (r == (["size"], Just ["title"]))

  runTest c "prepare_body.field_a_query_parameter_names_stays_in_the_query" $ do
    fs <- strs ["size"]
    q <- named "size" []; qs <- ja [q]; args <- jo [("query", qs)]
    r <- routedTo [("fields", fs), ("args", args)] [("size", Str "10")]
    pure (r == (["size"], Just []))

  runTest c "prepare_body.path_parameter_is_not_in_the_body" $ do
    fs <- strs ["id", "title"]
    p <- named "id" []; ps <- ja [p]; args <- jo [("params", ps)]
    r <- routedTo [("fields", fs), ("args", args)] [("id", Str "p1"), ("title", Str "t")]
    pure (r == ([], Just ["title"]))

  runTest c "prepare_body.header_argument_is_in_the_body_only_as_a_field" $ do
    fs <- strs ["h1", "h2"]
    h1 <- named "h1" []; h2 <- named "h2" [("field", VBool True)]
    hs <- ja [h1, h2]; args <- jo [("header", hs)]
    r <- routedTo [("fields", fs), ("args", args)] [("h1", Str "a"), ("h2", Str "b")]
    pure (r == ([], Just ["h2"]))

  runTest c "prepare_body.action_is_never_in_the_body" $ do
    fs <- strs ["$action", "title"]
    r <- routedTo [("fields", fs)] [("$action", Str "x"), ("title", Str "t")]
    pure (r == ([], Just ["title"]))

  runTest c "prepare_body.null_field_is_left_out" $ do
    fs <- strs ["title", "note"]
    r <- routedTo [("fields", fs)] [("title", Str "t"), ("note", VNull)]
    pure (r == ([], Just ["title"]))

  runTest c "prepare_body.no_fields_sends_no_body_and_keeps_the_query" $ do
    r <- routedTo [] [("title", Str "t")]
    pure (r == (["title"], Nothing))

  -- The fetch definition's headers for a request that carries the call's own,
  -- or else the client's.
  let fetchedHeaders ctx method body call = do
        ctrl <- readIORef (cCtrl ctx)
        forM_ call $ \own -> setp ctrl "headers" =<< jo own
        sp <- fullSpec
        setp sp "method" (Str method)
        setp sp "body" body
        setp sp "headers" =<< jo (maybe [("content-type", Str "application/json")] id call)
        writeIORef (cSpec ctx) sp
        (fd, merr) <- makeFetchDefUtil ctx
        headers <- getp fd "headers"
        ks <- keysof headers
        held <- mapM (\k -> (,) k . vstring <$> getp headers k) ks
        pure (if isNothing merr then held else [("refused", "")])
      ownType = [("Content-Type", Str "text/plain")]
      clientType = [("content-type", "application/json")]

      -- What the generated config holds for an update whose definition declares
      -- no body.
      undeclared given call = do
        cl <- client; ctx <- mkCtx cl "update"
        let args kind entries = (,) kind <$> (ja =<< mapM (\(n, o) -> jo [("name", Str n), ("orig", Str o), ("kind", Str kind)]) entries)
        declared <- sequence [args "params" [("id", "id")], args "header" [("trace", "X-Trace")], args "query" [("full", "full")]]
        path <- ja . pure =<< jo [("name", Str "id")]
        argsV <- jo (declared ++ [("path", path)])
        parts <- strs ["thing", "{id}", "seen"]; params <- strs ["id"]
        tf <- jo [("req", Str "`reqdata`"), ("res", Str "`body`")]
        none <- jo [("kind", Str "none")]
        writeIORef (cPoint ctx) =<< jo
          [("method", Str "PUT"), ("parts", parts), ("params", params), ("args", argsV), ("transform", tf), ("body", none)]
        writeIORef (cReqdata ctx) =<< jo given
        filled <- flip getp "id" =<< prepareParamsUtil ctx
        body <- prepareBodyUtil ctx
        text <- case body of VMap _ -> Just <$> jsonEncode True Nothing body; _ -> pure Nothing
        headers <- fetchedHeaders ctx "PUT" body call
        pure (vstring filled, text, headers)

  runTest c "prepare_body.undeclared_sends_the_arguments_without_one" $ do
    r <- undeclared [("id", Str "t1"), ("trace", Str "a1"), ("full", VBool True)] Nothing
    pure (r == ("t1", Nothing, []))

  runTest c "prepare_body.undeclared_keeps_the_content_type_the_call_passes" $ do
    r <- undeclared [("id", Str "t1")] (Just ownType)
    pure (r == ("t1", Nothing, [("Content-Type", "text/plain")]))

  runTest c "prepare_body.undeclared_sends_a_name_beyond_the_arguments" $ do
    r <- undeclared [("id", Str "t1"), ("trace", Str "a1"), ("note", Str "n")] Nothing
    pure (r == ("t1", Just "{\"note\":\"n\"}", clientType))

  let typeSent method body call = do cl <- client; ctx <- mkCtx cl "load"; fetchedHeaders ctx method body call

      writes = ["POST", "PUT", "PATCH", "DELETE"]

  runTest c "make_fetch_def.a_write_or_a_delete_without_a_body_states_no_content_type" $
    all null <$> mapM (\method -> typeSent method VNoval Nothing) writes

  runTest c "make_fetch_def.a_write_or_a_delete_without_a_body_keeps_the_content_type_its_call_passes" $
    all ([("Content-Type", "text/plain")] ==) <$> mapM (\method -> typeSent method VNoval (Just ownType)) writes

  runTest c "make_fetch_def.a_body_keeps_that_of_the_client_as_a_get_or_a_head_does_without_one" $ do
    body <- jo [("x", VNum 1)]
    given <- mapM (\method -> typeSent method body Nothing) writes
    bare <- mapM (\method -> typeSent method VNoval Nothing) ["GET", "HEAD"]
    pure (all (clientType ==) (given ++ bare))

  -- A direct call's path has no point to name its parameters: a placeholder
  -- takes the params option under the API's name or a model name for it.
  runTest c "prepare.params_option_fills_a_direct_path" $ do
    cfg <- clone =<< makeConfig
    pid <- jo [("name", Str "id"), ("orig", Str "petId"), ("reqd", VBool True)]
    pdefs <- ja [pid]; args <- jo [("params", pdefs)]
    parts <- ja [Str "pet", Str "{id}"]
    pt <- jo [("parts", parts), ("args", args)]
    pts <- ja [pt]; load <- jo [("points", pts)]; opm <- jo [("load", load)]
    zz <- jo [("op", opm)]
    ents <- getp cfg "entity"
    case ents of
      VMap _ -> setp ents "zzpet" zz
      _ -> setp cfg "entity" =<< jo [("zzpet", zz)]
    let url defaults path given = do
          dv <- jo defaults
          sdkopts <- atPath =<< jo [("base", Str "http://api.test"), ("params", dv)]
          cl <- F.sdkTest cfg makeFeature VNoval sdkopts
          gv <- jo given
          fa <- jo [("path", Str path), ("method", Str "GET"), ("params", gv)]
          r <- try (F.prepare cl fa) :: IO (Either SdkException Value)
          case r of
            Right fd -> getStrD fd "url" ""
            Left (SdkException e) -> errCode e
    r1 <- url [("id", Str "p1")] "/pet/{petId}" []
    r2 <- url [("petId", Str "p2")] "/pet/{petId}" []
    r3 <- url [("thing_ref", Str "t1")] "/thing/{thing_ref}" []
    r4 <- url [("petId", Str "p2")] "/pet/{petId}" [("petId", Str "own")]
    r5 <- url [("other", Str "o1")] "/pet/{petId}" []
    pure ("/pet/p1" `isSuffixOf` r1 && "/pet/p2" `isSuffixOf` r2 && "/thing/t1" `isSuffixOf` r3
          && "/pet/own" `isSuffixOf` r4 && r5 == "url_param_missing")

  runTest c "make_context.patch_takes_data" $ do
    cl <- client
    ins <- mapM (\name -> do ctx <- mkCtx cl name; opInput <$> readIORef (cOp ctx)) ["patch", "update", "load"]
    pure (ins == ["data", "data", "match"])

  runTest c "make_spec.allow_names_whole_methods" $ do
    cl <- client; ctx <- mkCtx cl "update"
    parts <- ja [Str "a"]
    point <- jo [("method", Str "pu"), ("parts", parts)]
    writeIORef (cPoint ctx) point
    am <- jo . (: []) . (,) "method" =<< strList ["GET", "PUT"]
    ownOptions ctx =<< jo [("allow", am), ("base", Str "http://x")]
    (_, merr) <- makeSpecUtil ctx
    case merr of Just e -> errCodeIs e "spec_method_allow"; Nothing -> pure False

  runTest c "prepare.allow_names_whole_methods" $ do
    am <- jo . (: []) . (,) "method" =<< strList ["PUT", " get"]; sdkopts <- jo [("allow", am)]
    cl <- testSdkAt VNoval sdkopts
    let prep m = do
          fa <- jo [("path", Str "/a"), ("method", Str m)]
          try (F.prepare cl fa) :: IO (Either SdkException Value)
        refused r = case r of
          Left (SdkException e) -> errCodeIs e "spec_method_allow"
          Right _ -> pure False
    got <- prep "get"
    sent <- case got of
      Right fd -> do m <- getp fd "method"; pure (vstring m == "GET")
      Left _ -> pure False
    post <- refused =<< prep "POST"
    pu <- refused =<< prep "PU"
    pure (sent && post && pu)

  runTest c "prepare.empty_allow_method_refuses" $ do
    am <- jo . (: []) . (,) "method" =<< strList []; sdkopts <- jo [("allow", am)]
    cl <- testSdkAt VNoval sdkopts
    fa <- jo [("path", Str "/a"), ("method", Str "get")]
    r <- try (F.prepare cl fa) :: IO (Either SdkException Value)
    case r of
      Left (SdkException e) -> errCodeIs e "spec_method_allow"
      Right _ -> pure False

  -- A null allow takes the defaults. A null list is read as the spec reads
  -- it, an empty list, and permits nothing.
  runTest c "prepare.null_allow_takes_default" $ do
    whole <- takesDefaultAllow =<< allowAs VNull
    nomethod <- C.testSdk VNoval =<< allowAs =<< jo [(allowKey "allow.method", VNull)]
    (nm, no) <- allowLists nomethod
    getRefused <- prepareAs nomethod "get" >>= either
      (\(SdkException e) -> errCodeIs e "spec_method_allow") (const (pure False))
    noop <- C.testSdk VNoval =<< allowAs =<< jo [(allowKey "allow.op", VNull)]
    (_, oo) <- allowLists noop
    res <- F.direct noop =<< jo [("path", Str "/a")]
    okv <- getp res "ok"; errv <- getp res "err"
    errText <- case errv of VMap _ -> vstring <$> getp errv "message"; _ -> pure (vstring errv)
    pure (whole && nm == Just [] && no == snd defaultAllowLists && getRefused && oo == Just []
          && not (isTrueV okv)
          && ("direct: operation not allowed by SDK option " ++ optionPath "allow.op" ++ " value: \"\"") `isSuffixOf` errText)

  runTest c "prepare.undefined_allow_takes_default" $ do
    nm <- jo [(allowKey "allow.method", VNoval)]; no <- jo [(allowKey "allow.op", VNoval)]
    shapes <- mapM allowAs [nm, no, VNoval]
    and <$> mapM takesDefaultAllow shapes

  -- The caller's allow map replaces a config allow that is null or not a map.
  runTest c "prepare.omitted_allow_key_takes_default" $ do
    let over cfgallow allow = do
          cfg <- clone =<< makeConfig
          cfgopts <- getp cfg "options"
          placeAt cfgopts allowParent cfgallow
          sdkopts <- atPath =<< jo [("allow", allow)]
          F.sdkTest cfg makeFeature VNoval sdkopts
        opOnly cfgallow = do
          cl <- over cfgallow =<< jo . (: []) . (,) "op" =<< strList ["load"]
          lists <- allowLists cl
          ok <- postSentHeadRefused cl
          pure (lists == (fst defaultAllowLists, Just ["load"]) && ok)
    viaStr <- opOnly (Str "x")
    viaNull <- opOnly VNull
    methodOnly <- allowLists =<< over (Str "x") =<< jo . (: []) . (,) "method" =<< strList ["GET"]
    pure (viaStr && viaNull && methodOnly == (Just ["GET"], snd defaultAllowLists))

  -- One options map builds two clients, the second over the model with its
  -- allow.method narrowed to GET. The first leaves the map as it was, down to
  -- its params block, so the second resolves what a fresh map gives it and
  -- refuses a POST, and building the second leaves its model as it was.
  runTest c "options.reused_map_builds_independent_clients" $ do
    let literal = do
          ao <- jo . (: []) . (,) "op" =<< strList ["create", "load", "list"]
          hs <- jo [("x-caller", Str "c1")]
          off <- jo [("active", VBool False)]
          ps <- jo [("widget_id", Str "c1")]
          withRequired =<< atPath =<< jo
            [ ("base", Str "http://api.test"), ("auth", off), ("allow", ao), ("headers", hs)
            , ("params", ps) ]
        getOnly = do
          cfg <- clone =<< makeConfig
          cfgopts <- getp cfg "options"
          placeAt cfgopts (splitPath (optionPath "allow.method")) =<< strList ["GET"]
          pure cfg
        snapshot = jsonEncode True Nothing
        resolved cl = snapshot =<< options cl
    shared <- literal
    before <- snapshot shared
    _ <- C.newSdk shared
    after <- snapshot shared
    model <- getOnly
    modelBefore <- snapshot model
    second <- F.makeClientBase model makeFeature shared
    modelAfter <- snapshot model
    freshModel <- getOnly
    fresh <- F.makeClientBase freshModel makeFeature =<< literal
    same <- (==) <$> resolved second <*> resolved fresh
    refused <- prepareAs second "post" >>= either
      (\(SdkException e) -> errCodeIs e "spec_method_allow") (const (pure False))
    pure (after == before && modelAfter == modelBefore && same && refused)

  runTest c "direct.allow_names_whole_ops" $ do
    ao <- jo . (: []) . (,) "op" =<< strList ["indirect", "reload"]; sdkopts <- jo [("allow", ao)]
    cl <- testSdkAt VNoval sdkopts
    fa <- jo [("path", Str "/a")]
    res <- F.direct cl fa
    okv <- getp res "ok"
    errv <- getp res "err"
    errText <- case errv of VMap _ -> vstring <$> getp errv "message"; _ -> pure (vstring errv)
    pure (not (isTrueV okv)
          && ("not allowed by SDK option " ++ optionPath "allow.op" ++ " value: \"indirect,reload\"") `isSuffixOf` errText)

  runTest c "direct.reports_unreadable_body" $ do
    let page = "<html>key NONJSON-SECRET-7f2c " ++ replicate 300 'x' ++ "</html>"
        fetchFn = VFunc (\_ _ _ _ -> do
          hm <- jo [("content-type", Str "text/html")]
          jo [ ("status", VNum 200), ("statusText", Str "OK"), ("headers", hm)
             , ("body", Str page), ("json", jsonThunk VNoval), ("unreadable", VBool True) ])
    sys <- jo [("fetch", fetchFn)]
    hs <- jo [("user-agent", Str "Probe/1.0")]
    -- The value is a credential where the SDK takes one, else a value to clean.
    keys <- credentialPairs Nothing (Str "NONJSON-SECRET-7f2c") VNoval
    given <- if null keys
      then do vals <- strList ["NONJSON-SECRET-7f2c"]; cl <- jo [("values", vals)]; pure [("clean", cl)]
      else pure keys
    opts <- jo =<< withCredential "NONJSON-SECRET-7f2c"
      ([ ("base", Str "http://nonjson.test"), ("headers", hs), ("system", sys) ] ++ given)
    cl <- C.newSdk =<< withRequired =<< unsignedAt =<< atPath opts
    fa <- jo [("path", Str "/a")]
    res <- F.direct cl fa
    okv <- getp res "ok"
    errv <- getp res "err"
    code <- getp errv "code"; msg <- getp errv "message"; status <- errStatus errv
    let m = vstring msg
    pure (not (isTrueV okv) && vstring code == "response_content_type" && 200 == status
          && "expected JSON, got text/html (HTTP 200, content-type text/html, user-agent Probe/1.0, body: <html>key " `isInfixOf` m
          && not ("NONJSON-SECRET-7f2c" `isInfixOf` m) && "...)" `isSuffixOf` m)

  runTest c "make_point.rejects_no_endpoints" $ do
    cl <- client; ctx <- mkCtx cl "load"
    (_, merr) <- makePointUtil ctx
    case merr of Just e -> errCodeIs e "point_no_points"; Nothing -> pure False

  runTest c "make_point.single_point" $ do
    cl <- client; ctx <- mkCtx cl "load"
    parts <- ja [Str "a"]
    point <- jo [("method", Str "GET"), ("parts", parts)]
    pts <- ja [point]
    op <- newOperation =<< jo [("name", Str "load"), ("points", pts)]
    writeIORef (cOp ctx) op
    (out, merr) <- makePointUtil ctx
    m <- getp out "method"
    pt <- readIORef (cPoint ctx)
    pure (isNothing merr && vstring m == "GET" && ismap pt)

  runTest c "make_point.short_circuits_preset" $ do
    cl <- client; ctx <- mkCtx cl "load"
    preset <- jo [("method", Str "GET")]
    out <- readIORef (cOut ctx); setp out "point" preset
    (o, merr) <- makePointUtil ctx
    m <- getp o "method"
    pure (isNothing merr && vstring m == "GET")

  runTest c "make_point.surfaces_feature_error" $ do
    cl <- client; ctx <- mkCtx cl "load"
    denied <- mkErr "rbac_denied" "no permission"
    out <- readIORef (cOut ctx); setp out "point" denied
    (_, merr) <- makePointUtil ctx
    case merr of Just e -> errCodeIs e "rbac_denied"; Nothing -> pure False

  runTest c "make_spec.short_circuits_preset" $ do
    cl <- client; ctx <- mkCtx cl "load"
    preset <- newSpec =<< jo [("method", Str "GET")]
    out <- readIORef (cOut ctx); setp out "spec" preset
    (o, merr) <- makeSpecUtil ctx
    m <- getp o "method"
    pure (isNothing merr && vstring m == "GET")

  runTest c "make_spec.surfaces_feature_error" $ do
    cl <- client; ctx <- mkCtx cl "load"
    boom <- mkErr "boom" "boom"
    out <- readIORef (cOut ctx); setp out "spec" boom
    (_, merr) <- makeSpecUtil ctx
    case merr of Just e -> errCodeIs e "boom"; Nothing -> pure False

  runTest c "test_mock.item_envelope" $ do
    cl <- client; ctx <- mkCtx cl "list"
    mergeSpec <- jo [("`$MERGE`", Str "`.badge`")]
    restf <- ja [Str "`$EACH`", Str "body", mergeSpec]
    tm <- jo [("res", restf)]; point <- jo [("transform", tm)]
    writeIORef (cPoint ctx) point
    r1 <- jo [("id", Str "b1")]; r2 <- jo [("id", Str "b2")]
    out <- F.mockEnvelope ctx =<< ja [r1, r2]
    wrapped <- mapM (\i -> getp i "badge" >>= \r -> getp r "id") =<< listItems out
    back <- (\b -> transform INone b restf) =<< jo [("body", out)]
    ids <- mapM (\r -> getp r "id") =<< listItems back
    pure ([s | Str s <- wrapped] == ["b1", "b2"] && [s | Str s <- ids] == ["b1", "b2"])

  runTest c "test_mock.body_envelope" $ do
    cl <- client; ctx <- mkCtx cl "load"
    tm <- jo [("res", Str "`body.item`")]; point <- jo [("transform", tm)]
    writeIORef (cPoint ctx) point
    out <- F.mockEnvelope ctx =<< jo [("id", Str "i1")]
    i <- getp out "item" >>= \r -> getp r "id"
    pure (case i of Str "i1" -> True; _ -> False)

  runTest c "test_mock.deep_body_envelope" $ do
    cl <- client
    let answer op res dat = do
          ctx <- mkCtx cl op
          tm <- jo [("res", Str res)]; point <- jo [("transform", tm)]
          writeIORef (cPoint ctx) point
          out <- F.mockEnvelope ctx dat
          (\b -> transform INone b (Str res)) =<< jo [("body", out)]
    g1 <- jo [("id", Str "g1")]; g2 <- jo [("id", Str "g2")]
    one <- answer "load" "`body.data.thing`" g1
    many <- answer "list" "`body.data.things`" =<< ja [g1, g2]
    oid <- getp one "id"
    ids <- mapM (\r -> getp r "id") =<< listItems many
    pure (vstring oid == "g1" && [s | Str s <- ids] == ["g1", "g2"])

  runTest c "make_response.guard_no_spec" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (cSpec ctx) VNoval
    r <- respMap 200 VNoval []; writeIORef (cResponse ctx) r
    res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
    (_, merr) <- makeResponseUtil ctx
    case merr of Just e -> errCodeIs e "response_no_spec"; Nothing -> pure False

  runTest c "make_response.4xx_sets_err_and_headers" $ do
    cl <- client; ctx <- mkCtx cl "load"
    sp <- fullSpec; writeIORef (cSpec ctx) sp
    r <- respMap 404 VNoval [("x-a", Str "1")]; writeIORef (cResponse ctx) r
    res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
    _ <- makeResponseUtil ctx
    rv <- readIORef (cResult ctx)
    errv <- getp rv "err"; isE <- isErr errv
    st <- getp rv "status"; ha <- getp rv "headers" >>= \h -> getp h "x-a"
    ok <- getp rv "ok"
    pure (isE && toInt st == 404 && vstring ha == "1" && not (isTrueV ok))

  runTest c "make_response.2xx_parses_body" $ do
    cl <- client; ctx <- mkCtx cl "load"
    sp <- fullSpec; writeIORef (cSpec ctx) sp
    d <- jo [("v", VNum 1)]
    r <- respMap 200 d []; writeIORef (cResponse ctx) r
    res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
    _ <- makeResponseUtil ctx
    rv <- readIORef (cResult ctx)
    ok <- getp rv "ok"; bv <- getp rv "body" >>= \b -> getp b "v"
    pure (isTrueV ok && (case bv of VNum n -> n == 1; _ -> False))

  runTest c "make_response.records_explain" $ do
    cl <- client; ex <- emptyMap; ctrl <- jo [("explain", ex)]
    ctx <- mkCtxCtrl cl "load" ctrl
    sp <- fullSpec; writeIORef (cSpec ctx) sp
    d <- jo [("v", VNum 2)]; r <- respMap 200 d []; writeIORef (cResponse ctx) r
    res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
    _ <- makeResponseUtil ctx
    ctrlV <- readIORef (cCtrl ctx); exv <- getp ctrlV "explain"; resv <- getp exv "result"
    pure (ismap resv)

  -- A body the transport marks as not JSON is named by its label.
  let unreadableErr status ctype body = do
        cl <- client; ctx <- mkCtx cl "load"
        sp <- fullSpec
        sh <- getp sp "headers"; setp sh "user-agent" (Str "Probe/1.0")
        writeIORef (cSpec ctx) sp
        hm <- emptyMap
        mapM_ (\t -> setp hm "content-type" (Str t)) ctype
        r <- newResponse =<< jo [ ("status", vint status), ("statusText", Str (if status < 400 then "OK" else "ERR"))
                                 , ("headers", hm), ("json", jsonThunk VNoval), ("body", Str body)
                                 , ("unreadable", VBool True) ]
        writeIORef (cResponse ctx) r
        res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
        _ <- makeResponseUtil ctx
        rv <- readIORef (cResult ctx)
        e <- getp rv "err"
        code <- errCode e; msg <- errMsg e
        pure (code, msg)

  runTest c "make_response.unreadable_json_label" $ do
    (code, msg) <- unreadableErr 200 (Just "application/json") "{\"a\": "
    pure (code == "response_json_invalid"
          && "body is not valid JSON (HTTP 200, content-type application/json, user-agent Probe/1.0, body: {\"a\":)" `isInfixOf` msg)

  runTest c "make_response.unreadable_no_label" $ do
    (code, msg) <- unreadableErr 200 Nothing "not json"
    pure (code == "response_json_invalid" && "content-type none" `isInfixOf` msg)

  runTest c "make_response.unreadable_other_label" $ do
    (code, msg) <- unreadableErr 200 (Just "text/html") "<p>\n  challenge </p>"
    pure (code == "response_content_type" && "expected JSON, got text/html" `isInfixOf` msg
          && "body: <p> challenge </p>)" `isInfixOf` msg)

  runTest c "make_response.unreadable_http_failure" $ do
    (code, msg) <- unreadableErr 503 (Just "text/html") "<p>down</p>"
    pure (code == "request_status"
          && "request: 503: ERR (HTTP 503, content-type text/html, user-agent Probe/1.0, body: <p>down</p>)" `isInfixOf` msg)

  runTest c "make_result.guard_no_result" $ do
    cl <- client; ctx <- mkCtx cl "load"
    sp <- fullSpec; writeIORef (cSpec ctx) sp
    writeIORef (cResult ctx) VNoval
    (_, merr) <- makeResultUtil ctx
    case merr of Just e -> errCodeIs e "result_no_result"; Nothing -> pure False

  runTest c "make_result.list_wraps_resdata" $ do
    cl <- client; ctx <- mkCtx cl "list"
    ent <- F.makeEntity cl "planet" VNoval; writeIORef (cEntity ctx) (Just ent)
    sp <- fullSpec; writeIORef (cSpec ctx) sp
    a1 <- jo [("a", VNum 1)]; a2 <- jo [("a", VNum 2)]; rd <- ja [a1, a2]
    res <- newResult =<< jo [("resdata", rd)]; writeIORef (cResult ctx) res
    (ro, merr) <- makeResultUtil ctx
    n <- getp ro "resdata" >>= size
    pure (isNothing merr && n == 2)

  -- What makeUrl answers for a path beside these parameters: the URL or the
  -- refusal's code, unless what the entity matched holds the credential.
  let asked base prefix path query = do
        cl <- client; ctx <- mkCtx cl "load"
        params <- jo [("id", Str "u1"), ("author_id", Str "a1")]
        qs <- jo [(k, Str v) | (k, v) <- query]
        sp <- newSpec =<< jo [("base", Str base), ("prefix", Str prefix), ("path", Str path), ("params", params), ("query", qs)]
        setp sp "authquery" =<< strList ["api_key"]
        writeIORef (cSpec ctx) sp
        writeIORef (cResult ctx) =<< newResult =<< emptyMap
        (url, merr) <- makeUrlUtil ctx
        matched <- flip getp "resmatch" =<< readIORef (cResult ctx)
        kept <- getp matched "api_key"
        maybe (pure (if isNoval kept then vstring url else "matched the credential")) errCode merr

  runTest c "make_url.parameters_follow_the_query_a_path_holds_and_its_fragment_ends_the_url" $ do
    let size = [("size", "5")]
        cases =
          [ ("/x?page=2", [], "/x?page=2"), ("/x?page=2", size, "/x?page=2&size=5")
          , ("/x?page=2&", size, "/x?page=2&size=5")
          , ("/x?page=2", [("api_key", "KEY01")], "/x?page=2&api_key=KEY01")
          , ("/x?page=2#top", size, "/x?page=2&size=5#top"), ("/x#top", size, "/x?size=5#top")
          , ("/x?", size, "/x?size=5"), ("/x/?next=https://a/b", [], "/x/?next=https://a/b")
          , ("/x/{id}?user={id}", [], "/x/u1?user=u1"), ("?page=2", [], "/?page=2"), ("", size, "/?size=5") ]
    held <- mapM (\(path, query, _) -> asked "http://h" "" path query) cases
    prefixed <- asked "http://h" "/v1/" "/x/?page=2" []
    based <- asked "https://api.test/v1" "" "?page=2" []
    pure (held == ["http://h" ++ url | (_, _, url) <- cases] && prefixed == "http://h/v1/x/?page=2"
          && based == "https://api.test/v1?page=2")

  runTest c "make_url.a_parameter_is_filled_at_every_place_the_route_names_it" $ do
    url <- asked "http://h" "" "/authors/{author_id}/books/{author_id}" []
    pure (url == "http://h/authors/a1/books/a1")

  runTest c "make_url.a_query_or_a_fragment_with_no_value_for_its_parameter_is_refused" $ do
    codes <- mapM (\path -> asked "http://h" "" path []) ["/x?user={name}", "/x#{name}"]
    pure (codes == ["url_param_missing", "url_param_missing"])

  -- The URL of a path whose parameter holds this value, or the refusal's code.
  let filled path at = do
        cl <- client; ctx <- mkCtx cl "load"
        params <- jo [("id", at)]
        writeIORef (cSpec ctx) =<< newSpec =<< jo [("base", Str "http://h"), ("path", Str path), ("params", params)]
        writeIORef (cResult ctx) =<< newResult =<< emptyMap
        (url, merr) <- makeUrlUtil ctx
        maybe (pure (vstring url)) errCode merr

  runAction c "make_url.a_whole_dot_or_two_are_refused_only_where_the_route_holds_the_parameter" $
    forM_ [".", ".."] $ \ident ->
      forM_ [("/graphql", "http://h/graphql"), ("/x?q={id}", "http://h/x?q=" ++ ident), ("/x/{id}", "url_param_invalid")] $
        \(path, want) -> do
          got <- filled path (Str ident)
          ensure (got == want) ("expected " ++ want ++ ", got " ++ got)

  runAction c "make_url.a_list_or_a_map_in_a_path_goes_out_in_the_simple_style_and_an_empty_one_fills_nothing" $ do
    words' <- ja [Str "a", Str "b c"]; mixed <- ja [VNum 1, VNull, VBool True]
    named <- jo [("r", VNum 1), ("g", VBool True), ("n", VNull)]
    none <- emptyList; bare <- emptyMap; nulls <- ja [VNull]; up <- ja [Str ".."]
    forM_ [ (words', "http://h/x/a,b%20c"), (mixed, "http://h/x/1,true"), (named, "http://h/x/g,true,r,1")
          , (Str "a,b", "http://h/x/a%2Cb"), (none, "url_param_missing"), (bare, "url_param_missing")
          , (nulls, "url_param_missing"), (up, "url_param_invalid") ] $ \(at, want) -> do
      got <- filled "/x/{id}" at
      ensure (got == want) ("expected " ++ want ++ ", got " ++ got)

  let json = jsonRead . T.pack
      -- The one argument a point declares, named q.
      onePoint kind more = do
        own <- jo ([("name", Str "q"), ("orig", Str "q")] ++ more)
        declared <- ja [own]; args <- jo [(kind, declared)]
        jo [("args", args)]
      -- The path and the query of a request that sends a value in both.
      askedWith val point = do
        cl <- client; ctx <- mkCtx cl "load"
        params <- jo [("id", val)]; query <- jo [("q", val)]
        writeIORef (cPoint ctx) point
        writeIORef (cSpec ctx) =<< newSpec =<< jo [("base", Str "http://h"), ("path", Str "/x/{id}"), ("params", params), ("query", query)]
        writeIORef (cResult ctx) =<< newResult =<< emptyMap
        (url, merr) <- makeUrlUtil ctx
        maybe (pure (vstring url)) errCode merr
      askedQuery val style explode = do
        point <- onePoint "query" [("style", Str style), ("explode", explode)]
        drop 1 . dropWhile (/= '?') <$> askedWith val point
      same want got = ensure (got == want) ("expected " ++ want ++ ", got " ++ got)

  runAction c "make_url.a_list_or_a_map_inside_another_goes_out_as_its_json_text" $ do
    let one = "{\"t\":\"a\\\"b, c\",\"n\":null,\"d\":[1,2.5]}"
    forM_ [ ("{\"a\":{\"b\":1}}", ["a", "{\"b\":1}"], ["a"]), ("[{\"a\":1},2]", ["{\"a\":1}", "2"], ["q", "q"])
          , ("[[1,2],[3]]", ["[1,2]", "[3]"], ["q", "q"]), ("{\"a\":[1,2]}", ["a", "[1,2]"], ["a"])
          , ("[[],{}]", ["[]", "{}"], ["q", "q"]), ("[" ++ one ++ "]", [one], ["q"]) ] $ \(text, items, names) -> do
      val <- json text
      path <- mapM escurlS items
      -- The names of a map stand beside its values.
      let pairs = zipWith (\name part -> name ++ "=" ++ part) names (drop (length items - length names) path)
      same ("http://h/x/" ++ intercalate "," path ++ "?" ++ intercalate "&" pairs) =<< askedWith val VNoval

      cl <- client; ctx <- mkCtx cl "load"
      writeIORef (cPoint ctx) =<< onePoint "cookie" []
      writeIORef (cReqmatch ctx) =<< jo [("q", val)]
      own <- jo [("x-a", val)]
      writeIORef (cCtrl ctx) =<< jo [("headers", own)]
      headers <- prepareHeadersUtil ctx
      same (intercalate "," items) . vstring =<< getp headers "x-a"
      same (intercalate "; " pairs) . vstring =<< getp headers "cookie"

  runAction c "make_url.a_list_or_a_map_inside_another_goes_out_so_under_each_style_of_a_query" $ do
    names <- json "{\"a\":{\"b\":1},\"c\":[1,2]}"
    items <- json "[{\"b\":1},[1,2],3]"
    let (one, two) = ("%7B%22b%22%3A1%7D", "%5B1%2C2%5D")
    forM_ [ (names, "form", VNull, "a=" ++ one ++ "&c=" ++ two)
          , (names, "form", VBool False, "q=a," ++ one ++ ",c," ++ two)
          , (items, "form", VBool False, "q=" ++ one ++ "," ++ two ++ ",3")
          , (items, "spaceDelimited", VBool False, "q=" ++ one ++ "%20" ++ two ++ "%203")
          , (items, "pipeDelimited", VBool False, "q=" ++ one ++ "%7C" ++ two ++ "%7C3")
          , (items, "tabDelimited", VBool False, "q=" ++ one ++ "%09" ++ two ++ "%093") ] $ \(val, style, explode, want) ->
      same want =<< askedQuery val style explode

  runAction c "make_url.under_deep_object_a_list_of_plain_values_in_a_map_is_its_items" $ do
    let sent text = do
          val <- json ("{\"a\":" ++ text ++ ",\"z\":1}")
          askedQuery val "deepObject" VNoval
    forM_ [ ("[500,1000]", "500,1000"), ("[\"Brand\",\"a, b\"]", "Brand,a, b"), ("[1,null,true]", "1,true")
          , ("null", "") ] $ \(text, want) -> do
      held <- escurlS want
      same ("q%5Ba%5D=" ++ held ++ "&q%5Bz%5D=1") =<< sent text
    forM_ ["[]", "[null]"] $ \text -> same "q%5Bz%5D=1" =<< sent text

  runAction c "make_url.under_deep_object_a_list_or_a_map_goes_out_in_brackets" $ do
    let quoted = map (\ch -> if ch == '\'' then '"' else ch)
        escaped pair = let (name, held) = break (== '=') pair in
          (\key text -> key ++ "=" ++ text) <$> escurlS name <*> escurlS (drop 1 held)
    -- A value, and the pairs that a query sends for it.
    forM_ [ ("'x y'", ["q=x y"]), ("{'b':1,'c d':'x y'}", ["q[b]=1", "q[c d]=x y"])
          , ("{'b':{'d':{'e':true},'c':2}}", ["q[b][d][e]=true", "q[b][c]=2"])
          , ("['x y',2,false]", ["q[]=x y", "q[]=2", "q[]=false"])
          , ("[{'b':'p','c':2},{'b':'r'}]", ["q[0][b]=p", "q[0][c]=2", "q[1][b]=r"])
          , ("[1,{'b':2},'c']", ["q[0]=1", "q[1][b]=2", "q[2]=c"])
          , ("[[1,2],[3]]", ["q[0][]=1", "q[0][]=2", "q[1][]=3"])
          , ("{'b':[1,'x y']}", ["q[b]=1,x y"]), ("{'b':{'c':[1,2]}}", ["q[b][c][]=1", "q[b][c][]=2"])
          , ("{'b':[{'c':1,'d':[2,3]},4]}", ["q[b][0][c]=1", "q[b][0][d][]=2", "q[b][0][d][]=3", "q[b][1]=4"])
          , ("{'b':[[1],2]}", ["q[b][0][]=1", "q[b][1]=2"])
          , ("[null,1]", ["q[]=1"]), ("[null,{'b':1,'c':null}]", ["q[1][b]=1"])
          , ("{'b':null,'c':{'d':null},'e':[null]}", ["q[b]="])
          , ("{}", []), ("[]", []), ("{'b':{},'c':[],'d':[{}]}", [])
          , ("{'b':'','c':['']}", ["q[b]=", "q[c]="])
          , ("{'b':2.50,'c':[{'d':9007199254740993}]}", ["q[b]=2.5", "q[c][0][d]=9007199254740992"])
          ] $ \(text, pairs) -> do
      val <- json (quoted text)
      want <- intercalate "&" <$> mapM escaped pairs
      forM_ [VNoval, VBool False] $ \explode -> same want =<< askedQuery val "deepObject" explode

  -- It would never end in the JSON writer.
  runAction c "make_url.a_list_that_holds_itself_still_goes_out" $ do
    held <- newIORef [VNum 1]
    let ring = VList held
    modifyIORef held (++ [ring])
    got <- askedWith ring VNoval
    ensure ("http://h/x/1," `isPrefixOf` got) got
    deep <- jo [("a", ring)] >>= \val -> askedQuery val "deepObject" VNoval
    ensure ("q%5Ba%5D=" `isPrefixOf` deep) deep

  runTest c "make_request.guard_no_spec" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (cSpec ctx) VNoval
    (_, merr) <- makeRequestUtil ctx
    case merr of Just e -> errCodeIs e "request_no_spec"; Nothing -> pure False

  runTest c "make_request.transport_error_on_response" $ do
    cl <- client; ctx <- mkCtx cl "load"
    u <- copyUtility (clUtility cl)
    boom <- mkErr "boom" "boom"
    writeIORef (uFetcher u) (\_ _ _ -> pure (VNoval, Just boom))
    writeIORef (cUtility ctx) (Just u)
    sp <- fullSpec; writeIORef (cSpec ctx) sp
    (ro, _) <- makeRequestUtil ctx
    errv <- getp ro "err"; errCodeIs errv "boom"

  runTest c "make_request.null_transport" $ do
    cl <- client; ctx <- mkCtx cl "load"
    u <- copyUtility (clUtility cl)
    writeIORef (uFetcher u) (\_ _ _ -> pure (VNoval, Nothing))
    writeIORef (cUtility ctx) (Just u)
    sp <- fullSpec; writeIORef (cSpec ctx) sp
    (ro, _) <- makeRequestUtil ctx
    errv <- getp ro "err"; errCodeIs errv "request_no_response"

  runTest c "make_fetch_def.guard_no_spec" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (cSpec ctx) VNoval
    (_, merr) <- makeFetchDefUtil ctx
    case merr of Just e -> errCodeIs e "fetchdef_no_spec"; Nothing -> pure False

  runTest c "make_fetch_def.serialises_body" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (cResult ctx) VNoval
    sp <- fullSpec; setp sp "method" (Str "POST"); b <- jo [("x", VNum 1)]; setp sp "body" b
    writeIORef (cSpec ctx) sp
    (fd, merr) <- makeFetchDefUtil ctx
    bs <- getp fd "body"
    rv <- readIORef (cResult ctx)
    pure (isNothing merr && (case bs of Str s -> not (null s); _ -> False) && ismap rv)

  runAction c "make_url.a_null_in_a_list_or_a_map_of_the_query_goes_out_empty_and_a_null_alone_is_not_sent" $ do
    cl <- client; ctx <- mkCtx cl "load"
    named <- jo [("a", VNum 1), ("b", VNull)]
    listed <- ja [Str "a", VNull, Str "b"]
    query <- jo [("m", named), ("q", listed), ("z", VNull)]
    writeIORef (cSpec ctx) =<< newSpec =<< jo [("base", Str "http://h"), ("path", Str "/x"), ("query", query)]
    writeIORef (cResult ctx) =<< newResult =<< emptyMap
    (url, merr) <- makeUrlUtil ctx
    ensure (isNothing merr && vstring url == "http://h/x?a=1&b=&q=a&q=&q=b") (vstring url)

  runAction c "make_fetch_def.a_text_goes_as_given_and_any_other_value_as_json" $ do
    cl <- client
    listed <- ja [VNum 1, Str "a"]
    let sent kind body = do
          ctx <- mkCtx cl "load"
          declared <- jo [("kind", Str kind)]
          writeIORef (cPoint ctx) =<< jo [("body", declared)]
          sp <- fullSpec
          setp sp "method" (Str "POST")
          setp sp "body" body
          writeIORef (cSpec ctx) sp
          (fd, merr) <- makeFetchDefUtil ctx
          ensure (isNothing merr) kind
          getp fd "body"
    forM_ [ ("json", listed, "[1,\"a\"]"), ("raw", listed, "[1,\"a\"]"), ("json", Str "a b", "\"a b\"")
          , ("json", VNum 2.5, "2.5"), ("json", VBool True, "true"), ("raw", Str "a b", "a b")
          , ("raw", VNum 42, "42"), ("raw", VNum 2.5, "2.5"), ("raw", VBool False, "false") ] $
      \(kind, body, text) -> sameAs (kind ++ " " ++ text) (Str text) =<< sent kind body

  runTest c "done.returns_resdata_on_success" $ do
    cl <- client; ctx <- mkCtx cl "load"
    res <- newResult =<< jo [("ok", VBool True), ("resdata", VNum 42)]; writeIORef (cResult ctx) res
    r <- doneUtil ctx
    pure (case r of VNum n -> n == 42; _ -> False)

  runTest c "make_error.returns_resdata_when_throw_disabled" $ do
    cl <- client; ctrl <- jo [("throw_err", VBool False)]
    ctx <- mkCtxCtrl cl "load" ctrl
    res <- newResult =<< jo [("ok", VBool False), ("resdata", Str "fallback")]; writeIORef (cResult ctx) res
    r <- makeErrorUtil ctx Nothing
    pure (vstring r == "fallback")

  runTest c "make_error.records_explain" $ do
    cl <- client; ex <- emptyMap; ctrl <- jo [("throw_err", VBool False), ("explain", ex)]
    ctx <- mkCtxCtrl cl "load" ctrl
    res <- newResult =<< jo [("ok", VBool False)]; writeIORef (cResult ctx) res
    _ <- makeErrorUtil ctx Nothing
    ctrlV <- readIORef (cCtrl ctx); exv <- getp ctrlV "explain"; errv <- getp exv "err"
    pure (ismap errv)

  runTest c "feature_add.appends_in_order" $ do
    cl <- client; ctx <- mkCtx cl "load"
    start <- readIORef (clFeatures cl) >>= \fs -> pure (map fName fs)
    a <- namedFeature "aaa" VNoval; z <- namedFeature "zzz" VNoval
    featureAddUtil ctx a; featureAddUtil ctx z
    names <- readIORef (clFeatures cl) >>= \fs -> pure (map fName fs)
    pure (names == start ++ ["aaa", "zzz"])

  runTest c "feature_add.ordering" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (clFeatures cl) []
    let names = readIORef (clFeatures cl) >>= \fs -> pure (map fName fs)
    fa <- namedFeature "a" VNoval; fb <- namedFeature "b" VNoval
    featureAddUtil ctx fa; featureAddUtil ctx fb
    n1 <- names
    ob <- jo [("__before__", Str "b")]; z1 <- namedFeature "z1" ob; featureAddUtil ctx z1
    n2 <- names
    oa <- jo [("__after__", Str "a")]; z2 <- namedFeature "z2" oa; featureAddUtil ctx z2
    n3 <- names
    orp <- jo [("__replace__", Str "z1")]; z3 <- namedFeature "z3" orp; featureAddUtil ctx z3
    n4 <- names
    om <- jo [("__before__", Str "missing")]; z4 <- namedFeature "z4" om; featureAddUtil ctx z4
    n5 <- names
    pure (n1 == ["a", "b"] && n2 == ["a", "z1", "b"] && n3 == ["a", "z2", "z1", "b"] && n4 == ["a", "z2", "z3", "b"] && n5 == ["a", "z2", "z3", "b", "z4"])

  runTest c "feature.transport_wrapping_order" $ do
    cl <- client; ctx <- readIORef (clRootctx cl) >>= \(Just r) -> pure r
    let u = clUtility cl
    order <- newIORef []
    writeIORef (uFetcher u) (\_ _ _ -> do modifyIORef order (++ ["server"]); r <- jo [("status", VNum 200), ("statusText", Str "OK")]; pure (r, Nothing))
    let wrap tag = do inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\cc url fd -> do modifyIORef order (++ [tag]); inner cc url fd)
    wrap "first"; wrap "second"
    fetcher <- readIORef (uFetcher u)
    hm <- emptyMap; fd <- jo [("method", Str "GET"), ("headers", hm)]
    _ <- fetcher ctx "http://h/a" fd
    o <- readIORef order
    pure (o == ["second", "first", "server"])

  -- A first set of several schemes places each where the API declares it,
  -- and takes no auth.prefix.
  firstSchemes <- setSchemesOf . head . (++ [VNoval]) =<< configSets
  if 1 < length firstSchemes
    then skipTest c "prepare_auth.every_case"
      "the first set of this SDK sends several schemes, each placed where the API declares it"
    else prepareAuthTests c

  runTest c "result_headers.no_headers_empty_map" $ do
    cl <- client; ctx <- mkCtx cl "load"
    r <- newResponse =<< jo [("status", VNum 200)]; writeIORef (cResponse ctx) r
    res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
    resultHeadersUtil ctx
    rv <- readIORef (cResult ctx); h <- getp rv "headers"; n <- size h
    pure (n == 0)

  runTest c "result_body.reads_an_answer_that_names_no_body_and_skips_a_null_one" $ do
    cl <- client; ctx <- mkCtx cl "load"
    bodies <- forM [[], [("body", VNull)]] $ \named -> do
      d <- jo [("a", VNum 1)]
      r <- newResponse =<< jo (("status", VNum 200) : ("json", jsonThunk d) : named); writeIORef (cResponse ctx) r
      res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
      resultBodyUtil ctx
      shown =<< flip getp "body" =<< readIORef (cResult ctx)
    pure (bodies == ["{\"a\":1}", ""])

  answers c >> eventStreams c >> directMethods c

  ---------------------------------------------------------------- the December round
  runTest c "make_options.model_defaults_and_strict_keys" $ do
    cl <- client; ctx <- mkCtx cl "load"
    zon <- do o <- jo [("active", VBool True), ("x", VNum 1)]; sp <- emptyMap; jo [("options", o), ("optspec", sp), ("strict", VBool True)]
    zoff <- do o <- jo [("active", VBool False), ("y", VNum 1)]; jo [("options", o), ("strict", VBool True)]
    zopen <- do o <- jo [("active", VBool False)]; jo [("options", o), ("strict", VBool False)]
    cfgfeat <- jo [("zzon", zon), ("zzoff", zoff), ("zzopen", zopen)]
    eo <- emptyMap
    writeIORef (cConfig ctx) =<< jo [("options", eo), ("feature", cfgfeat)]
    let opts fm = do raw <- mocked =<< jo [("feature", fm)]; writeIORef (cOptions ctx) raw; try (makeOptionsUtil ctx) :: IO (Either SomeException Value)
    given <- jo [("x", VNum 2)]
    r1 <- opts =<< jo [("zzon", given)]
    ok1 <- case r1 of
      Right o -> do
        x <- getpathS o (featurePath "zzon" "x"); a <- getpathS o (featurePath "zzon" "active")
        off <- getpathS o (optionPath "feature" ++ ".zzoff")
        pure (vstring x == "2" && isTrueV a && isNoval off)
      Left _ -> pure False
    r3 <- opts =<< (jo . (: []) . (,) "zzopen" =<< jo [("anything", VNum 1)])
    r4 <- opts =<< (jo . (: []) . (,) "zzunknown" =<< jo [("own", VNum 1)])
    pure (ok1 && either (const False) (const True) r3 && either (const False) (const True) r4)

  -- The option spec names each key a generated feature takes: another under
  -- a closed feature refuses construction, naming it.
  spec <- optSpec
  closed <- filterM (\f -> do v <- getpathS spec ("feature." ++ f); pure (case v of VList _ -> True; _ -> False))
    (nub [f | e <- optionEntries, oeActive e, Just f <- [oeFeature e]])
  case closed of
    [] -> skipTest c "make_options.closed_feature_refuses_an_undeclared_key"
      "this SDK generates no feature with options of its own"
    (strict : _) -> runTest c "make_options.closed_feature_refuses_an_undeclared_key" $ do
      fm <- jo . (: []) . (,) strict =<< jo [("zzretires", VNum 5)]
      r <- try (C.newSdk =<< mocked =<< jo [("feature", fm)]) :: IO (Either SomeException Client)
      case r of
        Left e -> do t <- failureText e; pure ("options_invalid: " `isPrefixOf` t && "zzretires" `isInfixOf` t)
        Right _ -> pure False

  asked <- sdkCalls
  case asked of
    [] -> skipTest c "pipeline.predone_once_on_every_exit" uncalledReason
    (call : _) -> runTest c "pipeline.predone_once_on_every_exit" $
      fmap and $ forM [True, False] $ \refuse -> do
        counts <- newIORef ([] :: [String])
        active <- newIORef True; fopts <- newIORef VNoval
        let probe = Feature { fName = "hookprobe", fVersion = "0.0.1", fActive = active, fOptions = fopts
                            , fInit = \_ _ -> pure ()
                            , fHook = \stage ctx -> do
                                modifyIORef counts (stage :)
                                when (refuse && stage == "PrePoint") $ do
                                  e <- mkErr "probe_refused" "refused by the probe"
                                  out <- readIORef (cOut ctx); setp out "point" e }
        topts <- jo [("active", VBool True)]
        fm <- jo [("test", topts)]
        -- The probe is a feature of the test's own, which no option names.
        sdk <- flip extendedClient [probe] =<< jo [("feature", fm)]
        r <- try (runCall sdk call =<< emptyMap) :: IO (Either SomeException Value)
        cs <- readIORef counts
        let n s = length (filter (== s) cs)
        pure (n "PreDone" == 1 && n "PreUnexpected" == either (const 1) (const 0) r)

  runTest c "fetcher.getonly_guard_refuses_before_no_transport" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (clMode cl) "live"
    ownOptions ctx =<< emptyMap
    fd <- jo [("method", Str "POST")]
    setEnv "VOXGIG_GETONLY_GUARD" "TRUE"
    (_, refused) <- fetcherUtil ctx "http://127.0.0.1:9/planet/p1?apikey=GUARDKEY01" fd
    getfd <- jo [("method", Str "GET")]
    (_, passed) <- fetcherUtil ctx "http://127.0.0.1:9/planet/p1" getfd
    unsetEnv "VOXGIG_GETONLY_GUARD"
    rc <- maybe (pure "") errCode refused; rm <- maybe (pure "") errMsg refused
    pc <- maybe (pure "") errCode passed
    pure (rc == "fetch_getonly_block" && rm == "[GET-ONLY GUARD] blocked POST /planet/p1"
          && not ("GUARDKEY01" `isInfixOf` rm) && pc == "fetch_no_transport")

  runAction c "transform_response.one_path_reads_the_answers_own_value_and_a_map_is_shaped" $ do
    cl <- client
    body <- jsonRead (T.pack "{\"items\":{\"id\":\"item0\",\"b\":[1,{\"x\":null}]}}")
    record <- getp body "items"
    shape <- jo [("name", Str "`body.items.id`")]
    shaped <- jo [("name", Str "item0")]
    let made form = do
          ctx <- mkCtx cl "load"
          tr <- jo [("res", form)]
          writeIORef (cPoint ctx) =<< jo [("transform", tr)]
          writeIORef (cResult ctx) =<< newResult =<< jo [("ok", VBool True), ("body", body)]
          transformResponseUtil ctx
    forM_ [ (Str "`body.items`", record), (Str "`body.items.b.0`", VNum 1), (Str "`body.items.b.1.x`", VNoval)
          , (Str "`body.nope`", VNoval), (shape, shaped) ] $ \(form, want) -> do
      name <- jsonEncode True Nothing form
      sameAs name want =<< made form
    got <- made (Str "`body.items`")
    ensure (case (got, record) of (VMap x, VMap y) -> x == y; _ -> False) "the record is a copy"

  runTest c "test_feature.update_finds_its_record_as_load_does" $ do
    cfg0 <- clone =<< makeConfig
    let point = do
          pid <- jo [("name", Str "planet_id"), ("reqd", VBool True)]
          iid <- jo [("name", Str "id"), ("reqd", VBool True)]
          params <- ja [pid, iid]; args <- jo [("params", params)]
          parts <- ja [Str "planet", Str "{planet_id}", Str "moon", Str "{id}"]
          tm <- jo [("req", Str "`reqdata`"), ("res", Str "`body`")]
          jo [("parts", parts), ("args", args), ("transform", tm)]
    opm <- emptyMap
    forM_ ["load", "update", "patch"] $ \op -> do pt <- point; pts <- ja [pt]; o <- jo [("points", pts)]; setp opm op o
    from <- jo [("planet_id", Str "planet.id")]
    idm <- jo [("field", Str "id"), ("from", from)]
    zz <- jo [("op", opm), ("id", idm)]
    entm <- jo [("zzmoon", zz)]
    setp cfg0 "entity" entm
    let seed = do
          m1 <- jo [("planet_id", Str "p1"), ("title", Str "a")]
          m2 <- jo [("planet_id", Str "p2"), ("title", Str "b")]
          m3 <- do pl <- jo [("id", Str "p3")]; jo [("planet", pl), ("title", Str "c")]
          m4 <- jo [("planet_id", Str "p2"), ("title", Str "d")]
          recs <- jo [("m1", m1), ("m2", m2), ("m3", m3), ("m4", m4)]
          jo [("zzmoon", recs)]
        run op reqdata held = do
          s <- seed
          topts <- jo [("entity", s)]
          sdk <- F.sdkTest cfg0 makeFeature topts VNoval
          ent <- F.makeEntity sdk "zzmoon" VNoval
          case held of { Just h -> do { m <- jo [("id", Str h)]; writeIORef (eMatch ent) m }; Nothing -> pure () }
          rd <- jo reqdata; ctrl <- emptyMap
          r <- try ((if op == "update" then eUpdate else ePatch) ent rd ctrl) :: IO (Either SomeException Entity)
          case r of
            Left _ -> pure Nothing
            Right e -> Just <$> eDataGet e
    wrong <- run "update" [("id", Str "m1"), ("planet_id", Str "p2"), ("title", Str "x")] Nothing
    right <- run "update" [("id", Str "m1"), ("planet_id", Str "p1"), ("title", Str "x")] Nothing
    heldR <- run "patch" [("planet_id", Str "p2"), ("title", Str "y")] (Just "m4")
    nested <- run "update" [("id", Str "m3"), ("planet_id", Str "p3"), ("title", Str "z")] Nothing
    let idOf mv = case mv of Just d -> getStrD d "id" ""; Nothing -> pure ""
    rid <- idOf right; hid <- idOf heldR; nid <- idOf nested
    pure (isNothing wrong && rid == "m1" && hid == "m4" && nid == "m3")

-- What a JSON library of a program's own may raise.
data NoJSON = NoJSON deriving Show

instance Exception NoJSON

-- A transport may answer with its `json` alone, and its `json` may fail.
answers :: Counters -> IO ()
answers c = do
  short <- jo [("Content-Length", VNum 0)]
  let item = jo [("id", Str "mock01")]
      cut = ioError (userError "terminated")
      bad = jsonRead (T.pack "no json")
      record = (True, "{\"id\":\"mock01\"}", "")
      none = (True, "", "")
      failed code = (False, "", code)
      down = ("status", VNum 500)
      told part v = (,,) <$> (isTrueV <$> getp v "ok") <*> (shown =<< getp v part) <*> (errCode =<< getp v "err")

      -- What two operations and two raw requests make of an answer, and how
      -- often its json was called.
      made started more json = do
        calls <- newIORef (0 :: Int)
        cl <- answeringWith started [] $ \_ _ -> do
          headers <- emptyMap
          let plain = [("status", VNum 200), ("statusText", Str "OK"), ("headers", headers)]
          jo ([(k, v) | (k, v) <- plain, k `notElem` map fst more]
            ++ ("json", vfunc0 (modifyIORef' calls (+ 1) >> json)) : more)
        ops <- replicateM 2 (told "body" =<< answerOf cl)
        raw <- replicateM 2 (told "data" =<< F.direct cl =<< jo [("path", Str "b")])
        (,) (ops ++ raw) <$> readIORef calls

      -- Each answer, its json, what a request makes of it, and the calls of its
      -- json without the cache and with it.
      cases =
        [ ("one_that_names_no_body_is_read_by_its_json", [], item, record, 4, 2)
        , ("its_own_text_is_read_past_a_byte_order_mark", [("body", Str "\xFEFF{\"id\":\"mock01\"}")]
          , jsonRead (T.pack "\xFEFF{\"id\":\"mock01\"}"), record, 4, 2)
        , ("a_null_body_is_no_content", [("body", VNull)], item, none, 0, 0)
        , ("a_204_that_names_no_body_has_no_content", [("status", VNum 204)], item, none, 0, 0)
        , ("nor_has_an_answer_of_no_length", [("headers", short)], item, none, 0, 0)
        , ("a_json_that_finds_no_json_is_an_error", [], bad, failed "response_json_invalid", 4, 4)
        , ("so_is_one_of_another_library", [], throwIO NoJSON, failed "response_json_invalid", 4, 4)
        , ("a_json_that_fails_to_read_its_body", [], cut, failed "response_body_read", 4, 4)
        , ("an_http_failure_stays_the_error", [down], bad, failed "request_status", 4, 4)
        , ("an_http_failure_whose_body_is_cut_off", [down], cut, failed "request_status", 4, 4)
        , ("an_http_failure_that_names_a_body", [down, ("body", Str "x")], bad, failed "request_status", 4, 4) ]

  forM_ cases $ \(name, more, json, want, calls, stored) -> do
    let sees started count = do
          seen <- made started more json
          ensure ((replicate 4 want, count) == seen) (show seen)
    runAction c ("answer." ++ name) (sees [] calls)
    runWith c ["cache"] ("answer." ++ name ++ "_through_the_cache") (True <$ sees ["cache"] stored)

  -- The error an operation and a raw request give where a json raises this.
  let errsOf raising = do
        cl <- answering [] $ \_ _ -> do
          headers <- jo [("content-type", Str "application/json")]
          jo [("status", VNum 200), ("headers", headers), ("json", vfunc0 raising)]
        op <- flip getp "err" =<< answerOf cl
        raw <- flip getp "err" =<< F.direct cl =<< jo [("path", Str "b")]
        pure [op, raw]

  runAction c "answer.a_body_that_could_not_be_read_names_the_kind_of_failure_alone" $ do
    msgs <- mapM errMsg =<< errsOf cut
    let want = "response: body could not be read (IOException) (HTTP 200, content-type application/json)"
    ensure (msgs == [want, want]) (show msgs)

  runAction c "answer.an_error_the_sdk_coded_itself_stands" $ do
    codes <- mapM errCode =<< errsOf (throwIO . SdkException =<< mkErr "own" "its own")
    ensure (codes == ["own", "own"]) (show codes)

-- A server that answers with an event stream where the model gives JSON.
eventStreams :: Counters -> IO ()
eventStreams c = do
  let streamed = "text/event-stream"
      text = "event: ping\ndata: {\"id\": \"e1\"}\n\ndata: [DONE]\n\n"
      held body = jo [("$body", Str body)]

      -- As a transport that reads JSON itself marks the text, or as one raises
      -- on it.
      reply marks kind status body = do
        headers <- jo [("content-type", Str kind)]
        let parse = jsonRead (T.pack (concat body))
        parsed <- try parse :: IO (Either SomeException Value)
        let unread = either (const True) (const False) parsed && not (null (concat body))
        jo [ ("status", vint status), ("statusText", Str (if status < 400 then "OK" else "ERR"))
           , ("headers", headers), ("body", maybe VNoval Str (listToMaybe body))
           , ("json", if marks then jsonThunk (either (const VNoval) id parsed) else vfunc0 parse)
           , ("unreadable", VBool (marks && unread)) ]

      ranWith options opname res = do
        cl <- client
        ctx <- mkCtx cl opname
        unless (null options) (ownOptions ctx =<< jo options)
        u <- copyUtility (clUtility cl)
        writeIORef (uFetcher u) (\_ _ _ -> pure (res, Nothing))
        writeIORef (cUtility ctx) (Just u)
        json <- jo [("kind", Str "json"), ("media", Str "application/json")]
        unwrap <- jo [("res", Str "`body.item`")]
        writeIORef (cPoint ctx) =<< jo [("response", json), ("transform", unwrap)]
        sp <- fullSpec
        setp sp "method" (Str "POST")
        writeIORef (cSpec ctx) sp
        _ <- makeRequestUtil ctx
        _ <- makeResponseUtil ctx
        _ <- makeResultUtil ctx
        pure ctx
      ran opname res = readIORef . cResult =<< ranWith [] opname res
      gives what want result = do
        code <- errCode =<< getp result "err"
        ok <- getp result "ok"
        ensure (code == "" && isTrueV ok) (what ++ ": " ++ code)
        sameAs what want =<< getp result "resdata"
      both = [False, True]

  runAction c "event_stream.its_text_is_the_record_which_no_response_transform_reads" $
    forM_ [(op, marks) | op <- ["load", "create", "update", "patch", "remove"], marks <- both] $ \(op, marks) -> do
      want <- held text
      gives (op ++ " " ++ show marks) want =<< ran op =<< reply marks streamed 200 [text]

  runAction c "event_stream.only_a_failure_at_its_json_leaves_the_text" $ do
    let raising what = do
          headers <- jo [("content-type", Str streamed)]
          jo [("status", VNum 200), ("statusText", Str "OK"), ("headers", headers), ("body", Str text), ("json", vfunc0 what)]
        own = throwIO . SdkException =<< mkErr "own" "its own"
    forM_ [ (jsonRead (T.pack "no json"), ""), (ioError (userError "reset"), "response_body_read"), (own, "own") ] $
      \(what, want) -> do
        result <- ran "load" =<< raising what
        cl <- answering [] (\_ _ -> raising what)
        res <- F.direct cl =<< jo [("path", Str "b")]
        codes <- mapM (\v -> errCode =<< getp v "err") [result, res]
        ensure (codes == [want, want]) (want ++ ": " ++ show codes)

  runAction c "event_stream.its_type_counts_in_any_case_and_with_parameters" $
    forM_ ["text/event-stream; charset=utf-8", "TEXT/Event-Stream", "text/event-stream;x=y"] $ \kind -> do
      want <- held text
      gives kind want =<< ran "create" =<< reply False kind 200 [text]

  runAction c "event_stream.an_empty_one_is_an_empty_text_and_a_204_has_none" $ do
    forM_ both $ \marks -> do
      want <- held ""
      gives (show marks) want =<< ran "load" =<< reply marks streamed 200 [""]
    gives "204" VNoval =<< ran "load" =<< reply False streamed 204 []

  runAction c "event_stream.a_body_that_is_one_json_value_is_its_record_not_a_text" $
    forM_ both $ \marks -> do
      want <- jo [("id", Str "e1")]
      gives (show marks) want =<< ran "load" =<< reply marks streamed 200 ["{\"item\": {\"id\": \"e1\"}}"]

  runAction c "event_stream.a_list_another_type_and_a_failed_status_keep_their_errors" $
    forM_ both $ \marks -> do
      forM_ [("list", streamed), ("load", "text/html"), ("load", "text/plain")] $ \(op, kind) -> do
        code <- errCode =<< flip getp "err" =<< ran op =<< reply marks kind 200 [text]
        ensure (code == "response_content_type") (unwords [op, kind, show marks, code])
      refused <- flip getp "err" =<< ran "load" =<< reply marks streamed 401 [text]
      code <- errCode refused
      msg <- errMsg refused
      ensure (code == "request_status" && "body: event: ping" `isInfixOf` msg) (code ++ " " ++ msg)

  runAction c "event_stream.it_is_held_to_limit_buffer" $ do
    limit <- jo [("buffer", VNum 64)]
    let bounded body stated = do
          res <- reply False streamed 200 [body]
          headers <- getp res "headers"
          forM_ (stated :: Maybe Double) (setp headers "content-length" . VNum)
          readIORef . cResult =<< ranWith [("limit", limit)] "load" res
    want <- held (replicate 64 'x')
    gives "64 bytes" want =<< bounded (replicate 64 'x') Nothing
    -- The second is three bytes each as UTF-8.
    forM_ [ (replicate 65 'x', Nothing, "is longer than"), (replicate 22 '\x20AC', Nothing, "is longer than")
          , ("data: one\n\n", Just 1000, "of 1000 bytes exceeds") ] $ \(body, stated, how) -> do
      err <- flip getp "err" =<< bounded body stated
      code <- errCode err
      msg <- errMsg err
      ensure (code == "response_too_large"
        && ("response: body " ++ how ++ " " ++ optionPath "limit.buffer" ++ " (64 bytes)") == msg) (code ++ " " ++ msg)

  runAction c "event_stream.a_cleaned_copy_masks_a_secret_in_it" $ do
    let secret = "PIPELINE-STREAM-a1b2c3d4e5f6"
    ctx <- ranWith [] "load" =<< reply False streamed 200 ["data: " ++ secret ++ "\n\n"]
    cleanAddUtil ctx (Str secret)
    raw <- readIORef (cResult ctx)
    let textOf v = vstring <$> (flip getp "$body" =<< getp v "body")
    before <- textOf raw
    after <- textOf =<< cleanUtil ctx raw
    ensure (secret `isInfixOf` before && not (secret `isInfixOf` after) && "data: " `isPrefixOf` after) after

  runAction c "event_stream.direct_answers_its_text_as_the_data" $
    forM_ both $ \marks -> do
      let direct kind status body = do
            res <- reply marks kind status [body]
            cl <- answering [] (\_ _ -> pure res)
            sent <- jo [("stream", VBool True)]
            F.direct cl =<< jo [("method", Str "POST"), ("path", Str "thing"), ("body", sent)]
          code res = errCode =<< getp res "err"
      forM_ [text, ""] $ \whole -> do
        res <- direct (streamed ++ "; charset=utf-8") 200 whole
        got <- (,,) <$> (isTrueV <$> getp res "ok") <*> getp res "data" <*> getp res "text"
        failed <- code res
        ensure (case got of (True, Str d, Str t) -> d == whole && t == whole && null failed; _ -> False)
          (show marks ++ " " ++ failed)
      record <- jo [("id", Str "e1")]
      sameAs (show marks) record =<< flip getp "data" =<< direct streamed 200 "{\"id\": \"e1\"}"
      codes <- mapM (\(kind, status) -> code =<< direct kind status text) [("text/html", 200), (streamed, 401)]
      ensure (codes == ["response_content_type", "request_status"]) (show codes)

-- A transport hears the method a call asks for, and says itself that a HEAD's
-- answer has no body.
directMethods :: Counters -> IO ()
directMethods c = runAction c "direct.a_request_goes_out_under_the_method_it_names" $ do
  let methods = ["HEAD", "OPTIONS", "PURGE"]
  heard <- newIORef []
  allowed <- jo . (: []) . (,) "method" =<< strList methods
  cl <- answering [("allow", allowed)] $ \_ fetchdef -> do
    method <- getp fetchdef "method"
    modifyIORef' heard (++ [vstring method])
    headers <- jo [("content-length", VNum 11)]
    item <- jo [("id", Str "e1")]
    jo ([("status", VNum 200), ("statusText", Str "OK"), ("headers", headers), ("json", jsonThunk item)]
      ++ [("body", VNull) | "HEAD" == vstring method])
  got <- forM [f method | method <- methods, f <- [id, lower]] $ \given -> do
    res <- F.direct cl =<< jo [("path", Str "a"), ("method", Str given)]
    ok <- getp res "ok"
    (,) (isTrueV ok) <$> (shown =<< getp res "data")
  sent <- readIORef heard
  let answered method = (True, if "HEAD" == method then "" else "{\"id\":\"e1\"}")
      twice = concatMap (replicate 2)
  ensure (sent == twice methods && got == map answered (twice methods)) (show (sent, got))
  refused <- flip getp "err" =<< F.direct cl =<< jo [("path", Str "a"), ("method", Str "TRACE")]
  code <- errCode refused
  msg <- errMsg refused
  ensure (code == "spec_method_allow" && "\"HEAD,OPTIONS,PURGE\"" `isInfixOf` msg) (code ++ " " ++ msg)
  putStrLn ("methods: " ++ intercalate ", " (nub sent) ++ " went out as given, and TRACE was refused")
