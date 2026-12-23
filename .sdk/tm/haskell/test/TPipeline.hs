-- Direct unit tests for the operation-pipeline utilities (mirrors the dynamic
-- donors' test_pipeline). Drives the error/edge branches a happy-path op never
-- reaches. API-agnostic: everything is reached through the client utility.

{-# LANGUAGE PatternSynonyms #-}
module TPipeline (tests) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, when)
import Data.IORef
import System.Environment (setEnv, unsetEnv)
import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (isNothing)

import VoxgigStruct (Value (..), pattern Str, InjArg (INone), clone, emptyMap, emptyList, mkList, size, ismap, isNoval, vint, listItems, transform, jsonEncode, keysof)
import SdkTypes
import SdkHelpers
import SdkRuntime
import qualified SdkFeatures as F
import qualified SdkClient as C
import SdkConfig (makeConfig, makeFeature)
import SdkOption (derivedFeatureorder, featureOption, featurePath, option, optionPath, placeAt, splitPath)
import Testutil

client :: IO Client
client = C.testSdk0

mkCtx :: Client -> String -> IO Context
mkCtx cl opname = do
  root <- readIORef (clRootctx cl)
  makeContextImpl (defaultCtxSpec { csOpname = Just opname, csClient = Just cl, csUtility = Just (clUtility cl) }) root

-- A config that declares auth, as one generated for an API with a scheme
-- does: prepareAuth places a credential only under one.
declareAuth :: Context -> IO ()
declareAuth ctx = do
  a <- jo [("prefix", Str "Bearer")]
  o <- atPath =<< jo [("auth", a)]
  writeIORef (cConfig ctx) =<< jo [("options", o)]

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

-- The allow.method and allow.op lists the client resolved.
allowLists :: Client -> IO (String, String)
allowLists cl = do
  opts <- atHome =<< clientOptionsMap cl
  am <- getpathS opts "allow.method"
  ao <- getpathS opts "allow.op"
  pure (vstring am, vstring ao)

defaultAllowLists :: (String, String)
defaultAllowLists =
  ("GET,PUT,POST,PATCH,DELETE,OPTIONS", "create,update,patch,load,list,remove,command,direct,graphql")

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

tests :: Counters -> IO ()
tests c = do
  -- feature order (PR review #2): makeOptions resolves the feature add-order
  -- into the derived featureorder. A map defaults test-first (so the test mock
  -- is the base transport), an explicit array preserves the developer order,
  -- and a map without test is deterministic (names sorted).
  let orderNames ctx = do
        fo <- option ctx derivedFeatureorder
        case fo of
          VList ref -> do { xs <- readIORef ref; pure [s | Str s <- xs] }
          _ -> pure []
      resolveOrder feature = do
        cl <- client
        ctx <- mkCtx cl "load"
        o <- withRequired =<< atPath =<< jo [("feature", feature)]; writeIORef (cOptions ctx) o
        cfgo <- emptyMap; cf <- jo [("options", cfgo)]; writeIORef (cConfig ctx) cf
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
    ao <- jo [("op", Str "load")]; ownOptions ctx =<< jo [("allow", ao)]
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
          ao <- jo [("op", Str allowop)]; ownOptions ctx =<< jo [("allow", ao)]
          snd <$> makePointUtil ctx
    refused <- attempt "reload,unload"
    named <- attempt "list,\n LOAD"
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
        ao <- jo [("op", Str allowop)]; ownOptions ctx =<< jo [("allow", ao)]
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
    am <- jo [("method", Str "GET,PUT")]
    ownOptions ctx =<< jo [("allow", am), ("base", Str "http://x")]
    (_, merr) <- makeSpecUtil ctx
    case merr of Just e -> errCodeIs e "spec_method_allow"; Nothing -> pure False

  runTest c "prepare.allow_names_whole_methods" $ do
    am <- jo [("method", Str "PUT,\n get")]; sdkopts <- jo [("allow", am)]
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
    am <- jo [("method", Str "")]; sdkopts <- jo [("allow", am)]
    cl <- testSdkAt VNoval sdkopts
    fa <- jo [("path", Str "/a"), ("method", Str "get")]
    r <- try (F.prepare cl fa) :: IO (Either SdkException Value)
    case r of
      Left (SdkException e) -> errCodeIs e "spec_method_allow"
      Right _ -> pure False

  runTest c "prepare.null_allow_takes_default" $ do
    nm <- jo [(allowKey "allow.method", VNull)]; no <- jo [(allowKey "allow.op", VNull)]
    shapes <- mapM allowAs [nm, no, VNull]
    and <$> mapM takesDefaultAllow shapes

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
          cl <- over cfgallow =<< jo [("op", Str "load")]
          lists <- allowLists cl
          ok <- postSentHeadRefused cl
          pure (lists == (fst defaultAllowLists, "load") && ok)
    viaStr <- opOnly (Str "x")
    viaNull <- opOnly VNull
    methodOnly <- allowLists =<< over (Str "x") =<< jo [("method", Str "GET")]
    pure (viaStr && viaNull && methodOnly == ("GET", snd defaultAllowLists))

  -- One options map builds two clients, the second over the model with its
  -- allow.method narrowed to GET. The first leaves the map as it was, down to
  -- its entity block, so the second resolves what a fresh map gives it and
  -- refuses a POST, and building the second leaves its model as it was.
  runTest c "options.reused_map_builds_independent_clients" $ do
    let literal = do
          ao <- jo [("op", Str "create,load,list")]; hs <- jo [("x-caller", Str "c1")]
          w <- jo [("note", Str "c1")]; ent <- jo [("widget", w)]
          withRequired =<< atPath =<< jo
            [ ("base", Str "http://api.test"), ("auth", VNull), ("allow", ao), ("headers", hs)
            , ("entity", ent) ]
        getOnly = do
          cfg <- clone =<< makeConfig
          cfgopts <- getp cfg "options"
          placeAt cfgopts (splitPath (optionPath "allow.method")) (Str "GET")
          pure cfg
        snapshot = jsonEncode True Nothing
        resolved cl = snapshot =<< clientOptionsMap cl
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
    ao <- jo [("op", Str "indirect,reload")]; sdkopts <- jo [("allow", ao)]
    cl <- testSdkAt VNoval sdkopts
    fa <- jo [("path", Str "/a")]
    res <- F.direct cl fa
    okv <- getp res "ok"
    errv <- getp res "err"
    pure (not (isTrueV okv) && ("not allowed by SDK option " ++ optionPath "allow.op") `isInfixOf` vstring errv)

  runTest c "direct.reports_unreadable_body" $ do
    let page = "<html>key NONJSON-SECRET-7f2c " ++ replicate 300 'x' ++ "</html>"
        fetchFn = VFunc (\_ _ _ _ -> do
          hm <- jo [("content-type", Str "text/html")]
          jo [ ("status", VNum 200), ("statusText", Str "OK"), ("headers", hm)
             , ("body", Str page), ("json", jsonThunk VNoval), ("unreadable", VBool True) ])
    sys <- jo [("fetch", fetchFn)]
    hs <- jo [("user-agent", Str "Probe/1.0")]
    opts <- jo =<< withCredential "NONJSON-SECRET-7f2c"
      [ ("base", Str "http://nonjson.test"), ("apikey", Str "NONJSON-SECRET-7f2c")
      , ("headers", hs), ("system", sys) ]
    cl <- newSdkAt opts
    fa <- jo [("path", Str "/a")]
    res <- F.direct cl fa
    okv <- getp res "ok"
    errv <- getp res "err"
    code <- getp errv "code"; msg <- getp errv "message"
    let m = vstring msg
    pure (not (isTrueV okv) && vstring code == "response_content_type"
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

  runTest c "prepare_auth.apikey_prefix_space_joined" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str "Bearer")]; ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    hm <- emptyMap; sp <- newSpec =<< jo [("headers", hm)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; av <- getp h "authorization"
    pure (vstring av == "Bearer K")

  runTest c "prepare_auth.undeclared_auth_places_no_credential" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (cConfig ctx) =<< jo [("options", VNoval)]
    ap <- jo [("prefix", Str "Bearer")]; ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    hm <- emptyMap; sp <- newSpec =<< jo [("headers", hm)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; av <- getp h "authorization"
    pure (isNoval av)

  runTest c "prepare_auth.undeclared_auth_leaves_the_requests_own_header" $ do
    cl <- client; ctx <- mkCtx cl "load"
    writeIORef (cConfig ctx) =<< jo [("options", VNoval)]
    ap <- jo [("prefix", Str "Bearer")]; ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    own <- jo [("authorization", Str "mine")]; sp <- newSpec =<< jo [("headers", own)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; av <- getp h "authorization"
    pure (vstring av == "mine")

  runTest c "prepare_auth.empty_apikey_drops_header" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str "Bearer")]; ownOptions ctx =<< jo [("apikey", Str ""), ("auth", ap)]
    stale <- jo [("authorization", Str "stale")]; sp <- newSpec =<< jo [("headers", stale)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; av <- getp h "authorization"
    pure (isNoval av)

  runTest c "prepare_auth.query_placement_named_key_no_header" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str ""), ("in", Str "query"), ("name", Str "api_key")]
    ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    hm <- emptyMap; qm <- emptyMap; sp <- newSpec =<< jo [("headers", hm), ("query", qm)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; q <- getp spv "query"
    av <- getp h "authorization"; kv <- getp q "api_key"
    pure (isNoval av && vstring kv == "K")

  runTest c "prepare_auth.basic_header_joins_key_and_secret" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str "Basic"), ("basic", VBool True)]
    ownOptions ctx =<< jo [("apikey", Str "user"), ("secret", Str "pass"), ("auth", ap)]
    hm <- emptyMap; sp <- newSpec =<< jo [("headers", hm)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; av <- getp h "authorization"
    pure (vstring av == "Basic dXNlcjpwYXNz")

  runTest c "prepare_auth.basic_in_query_sets_no_authorization_header" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str "Basic"), ("basic", VBool True), ("in", Str "query"), ("name", Str "api_key")]
    ownOptions ctx =<< jo [("apikey", Str "user"), ("secret", Str "pass"), ("auth", ap)]
    hm <- emptyMap; qm <- emptyMap; sp <- newSpec =<< jo [("headers", hm), ("query", qm)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; q <- getp spv "query"
    av <- getp h "authorization"; kv <- getp q "api_key"
    pure (isNoval av && vstring kv == "user")

  runTest c "prepare_auth.cookie_placement_keeps_other_cookies" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str ""), ("in", Str "cookie"), ("name", Str "session")]
    ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    hm <- jo [("cookie", Str "a=1; session=old")]; sp <- newSpec =<< jo [("headers", hm)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; cv <- getp h "cookie"; av <- getp h "authorization"
    pure (isNoval av && vstring cv == "a=1; session=K")

  runTest c "prepare_auth.named_header_lower_cased" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str ""), ("name", Str "X-Api-Key")]
    ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    hm <- emptyMap; sp <- newSpec =<< jo [("headers", hm)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; kv <- getp h "x-api-key"; av <- getp h "authorization"
    pure (isNoval av && vstring kv == "K")

  runTest c "prepare_auth.call_header_goes_in_place_of_the_client_credential" $ do
    cl <- client
    hs <- jo [("Authorization", Str "Basic mine")]
    ctx <- mkCtxCtrl cl "load" =<< jo [("headers", hs)]; declareAuth ctx
    ap <- jo [("prefix", Str "Bearer")]; ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    own <- jo [("Authorization", Str "Basic mine")]; sp <- newSpec =<< jo [("headers", own)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"
    mine <- getp h "Authorization"; placed <- getp h "authorization"
    out <- readIORef (cOut ctx); sent <- getp out "credential" >>= \m -> getp m "sent"
    pure (vstring mine == "Basic mine" && isNoval placed && isTrueV sent)

  runTest c "prepare_auth.call_header_kept_without_an_apikey" $ do
    cl <- client
    hs <- jo [("authorization", Str "mine")]
    ctx <- mkCtxCtrl cl "load" =<< jo [("headers", hs)]; declareAuth ctx
    ap <- jo [("prefix", Str "Bearer")]; ownOptions ctx =<< jo [("apikey", Str ""), ("auth", ap)]
    own <- jo [("authorization", Str "mine")]; sp <- newSpec =<< jo [("headers", own)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; av <- getp h "authorization"
    pure (vstring av == "mine")

  runTest c "prepare_auth.header_argument_goes_in_place_of_the_client_credential" $ do
    cl <- client; ctx <- mkCtx cl "load"; declareAuth ctx
    ap <- jo [("prefix", Str "Bearer")]; ownOptions ctx =<< jo [("apikey", Str "K"), ("auth", ap)]
    ad <- jo [("name", Str "authorization"), ("orig", Str "Authorization")]
    hl <- mkList [ad]; args <- jo [("header", hl)]
    writeIORef (cPoint ctx) =<< jo [("args", args)]
    writeIORef (cReqmatch ctx) =<< jo [("authorization", Str "Basic arg")]
    own <- jo [("authorization", Str "Basic arg")]; sp <- newSpec =<< jo [("headers", own)]; writeIORef (cSpec ctx) sp
    _ <- prepareAuthUtil ctx
    spv <- readIORef (cSpec ctx); h <- getp spv "headers"; av <- getp h "authorization"
    pure (vstring av == "Basic arg")

  runTest c "result_headers.no_headers_empty_map" $ do
    cl <- client; ctx <- mkCtx cl "load"
    r <- newResponse =<< jo [("status", VNum 200)]; writeIORef (cResponse ctx) r
    res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
    resultHeadersUtil ctx
    rv <- readIORef (cResult ctx); h <- getp rv "headers"; n <- size h
    pure (n == 0)

  runTest c "result_body.skips_absent_body" $ do
    cl <- client; ctx <- mkCtx cl "load"
    d <- jo [("a", VNum 1)]
    r <- newResponse =<< jo [("status", VNum 200), ("json", jsonThunk d)]; writeIORef (cResponse ctx) r
    res <- newResult =<< emptyMap; writeIORef (cResult ctx) res
    resultBodyUtil ctx
    rv <- readIORef (cResult ctx); b <- getp rv "body"
    pure (isNoval b)

  ---------------------------------------------------------------- the December round
  runTest c "make_options.model_defaults_and_strict_keys" $ do
    cl <- client; ctx <- mkCtx cl "load"
    zon <- do o <- jo [("active", VBool True), ("x", VNum 1)]; sp <- emptyMap; jo [("options", o), ("optspec", sp), ("strict", VBool True)]
    zoff <- do o <- jo [("active", VBool False), ("y", VNum 1)]; jo [("options", o), ("strict", VBool True)]
    zopen <- do o <- jo [("active", VBool False)]; jo [("options", o), ("strict", VBool False)]
    cfgfeat <- jo [("zzon", zon), ("zzoff", zoff), ("zzopen", zopen)]
    eo <- emptyMap
    writeIORef (cConfig ctx) =<< jo [("options", eo), ("feature", cfgfeat)]
    let opts fm = do raw <- withRequired =<< atPath =<< jo [("feature", fm)]; writeIORef (cOptions ctx) raw; try (makeOptionsUtil ctx) :: IO (Either SomeException Value)
    given <- jo [("x", VNum 2)]
    r1 <- opts =<< jo [("zzon", given)]
    ok1 <- case r1 of
      Right o -> do
        x <- getpathS o (featurePath "zzon" "x"); a <- getpathS o (featurePath "zzon" "active")
        off <- getpathS o (optionPath "feature" ++ ".zzoff")
        pure (vstring x == "2" && isTrueV a && isNoval off)
      Left _ -> pure False
    r2 <- opts =<< (jo . (: []) . (,) "zzon" =<< jo [("retires", VNum 5)])
    ok2 <- case r2 of Left e -> pure ((optionPath "feature" ++ ".zzon") `isInfixOf` show e && "retires" `isInfixOf` show e); Right _ -> pure False
    r3 <- opts =<< (jo . (: []) . (,) "zzopen" =<< jo [("anything", VNum 1)])
    r4 <- opts =<< (jo . (: []) . (,) "zzunknown" =<< jo [("own", VNum 1)])
    pure (ok1 && ok2 && either (const False) (const True) r3 && either (const False) (const True) r4)

  runTest c "pipeline.predone_once_on_every_exit" $ do
    cfg <- makeConfig
    ents <- getp cfg "entity"
    names <- case ents of VMap _ -> keysof ents; _ -> pure []
    case names of
      [] -> pure True
      (name : _) -> fmap and $ forM [True, False] $ \refuse -> do
        counts <- newIORef ([] :: [String])
        active <- newIORef True; fopts <- newIORef VNoval
        let probe = Feature { fName = "hookprobe", fVersion = "0.0.1", fActive = active, fOptions = fopts
                            , fInit = \_ _ -> pure ()
                            , fHook = \stage ctx -> do
                                modifyIORef counts (stage :)
                                when (refuse && stage == "PrePoint") $ do
                                  e <- mkErr "probe_refused" "refused by the probe"
                                  out <- readIORef (cOut ctx); setp out "point" e }
            mk n = if n == "hookprobe" then pure probe else makeFeature n
        popts <- jo [("active", VBool True)]; topts <- jo [("active", VBool True)]
        fm <- jo [("hookprobe", popts), ("test", topts)]
        sdk <- F.makeClientBase cfg mk =<< atPath =<< jo [("feature", fm)]
        ent <- F.makeEntity sdk name VNoval
        args <- emptyMap; ctrl <- emptyMap
        r <- try (eLoad ent args ctrl) :: IO (Either SomeException Entity)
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
