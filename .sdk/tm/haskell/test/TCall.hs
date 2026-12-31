-- Whole calls, on a config and over a transport of this suite's own, so every
-- SDK runs every case.

{-# LANGUAGE PatternSynonyms #-}

module TCall (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM, forM_, when)
import Data.IORef
import Data.List (isInfixOf, isSuffixOf, nub, sort, stripPrefix)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import Foreign.C (CInt (..), CString, withCString)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO
import System.Timeout (timeout)

import VoxgigStruct (Value (..), pattern Str, select, clone, emptyMap, isNullish, jsonify, keysof, listItems, mapEntries)
import SdkTypes
import SdkHelpers
import SdkConfig (makeConfig, makeFeature)
import SdkJson (jsonRead)
import SdkRuntime (valueList)
import qualified SdkFeatures as F
import Testutil

-- The one entity of a client's config, with one operation, once `setup` has
-- given the client its transport.
entityOf :: String -> [(String, Value)] -> [(String, Value)] -> (Client -> IO ()) -> IO Entity
entityOf action point options setup = do
  cfg <- clone =<< makeConfig
  args <- emptyMap
  tr <- jo [("req", Str "`reqdata`"), ("res", Str "`body`")]
  pt <- jo [("method", Str "GET"), ("args", args), ("transform", tr)]
  mapM_ (uncurry (setp pt)) point
  setp cfg "entity" =<< nest ["zzmoon", "op", action, "points"] =<< ja [pt]
  off <- authOff
  opts <- jo [("base", Str "http://api.test"), ("auth", off)]
  mapM_ (uncurry (setp opts)) options
  sdk <- F.makeClientBase cfg makeFeature =<< withRequired =<< atPath opts
  setup sdk
  F.makeEntity sdk "zzmoon" VNoval
  where nest keys inner = foldr (\k made -> jo . (: []) . (,) k =<< made) (pure inner) keys

-- That entity, and each request its transport was handed, as its method and URL
-- and its body. Every one is answered with an empty list.
calls :: String -> [(String, Value)] -> [(String, Value)] -> IO (Entity, IORef [(String, String)])
calls action point options = do
  sent <- newIORef []
  ent <- entityOf action point options $ \sdk ->
    writeIORef (uFetcher (clUtility sdk)) $ \_ url fetchdef -> do
      method <- getStrD fetchdef "method" ""
      body <- getStrD fetchdef "body" ""
      modifyIORef' sent (++ [(method ++ " " ++ url, body)])
      answer 200
  pure (ent, sent)

-- An empty list, under a status.
answer :: Double -> IO (Value, Maybe Value)
answer status = do
  headers <- emptyMap
  items <- ja []
  res <- jo [ ("status", VNum status), ("statusText", Str "OK"), ("body", Str "[]")
            , ("headers", headers), ("json", jsonThunk items) ]
  pure (res, Nothing)

moonPoint :: IO [(String, Value)]
moonPoint = do
  parts <- ja [Str "moon"]
  pure [("orig", Str "/moon"), ("parts", parts)]

-- An entity over a transport that answers `status`, whose client has a feature
-- that runs `hook`.
hooked :: String -> [(String, Value)] -> Double -> (String -> Context -> IO ()) -> IO Entity
hooked action options status hook = do
  point <- moonPoint
  entityOf action point options $ \sdk -> do
    writeIORef (uFetcher (clUtility sdk)) $ \_ _ _ -> answer status
    active <- newIORef True
    opts <- newIORef VNoval
    let probe = Feature { fName = "probe", fVersion = "0.0.1", fActive = active, fOptions = opts
                        , fInit = \_ _ -> pure (), fHook = hook }
    modifyIORef' (clFeatures sdk) (++ [probe])

-- A point whose route has these parts. It requires the parameters they name and
-- these of its query.
pointAt :: [String] -> [String] -> Maybe String -> IO Value
pointAt parts query action = do
  let names = [init (drop 1 part) | part@('{' : _) <- parts]
      required = mapM (\n -> jo [("name", Str n), ("orig", Str n), ("reqd", VBool True)])
  path <- ja (map Str parts)
  params <- ja =<< required names
  queries <- ja =<< required query
  args <- jo [("params", params), ("query", queries)]
  exist <- ja (map Str names)
  taken <- jo (("exist", exist) : [("$action", Str name) | Just name <- [action]])
  tr <- jo [("req", Str "`reqdata`"), ("res", Str "`body`")]
  jo [("parts", path), ("args", args), ("select", taken), ("transform", tr)]

-- A client in test mode, seeded with these records of one entity, whose
-- operations have these points.
mockOf :: [(String, [Value])] -> [(String, [(String, Value)])] -> IO Client
mockOf actions records = do
  seeds <- jo =<< mapM (\(key, fields) -> (,) key <$> jo fields) records
  entity <- jo [("zzmoon", seeds)]
  mockOver actions =<< jo [("entity", entity)]

-- The same, over these test options.
mockOver :: [(String, [Value])] -> Value -> IO Client
mockOver actions topts = do
  cfg <- clone =<< makeConfig
  ops <- forM actions $ \(action, points) -> do
    listed <- ja points
    (,) action <$> jo [("points", listed)]
  moon <- jo . (: []) . (,) "op" =<< jo ops
  setp cfg "entity" =<< jo [("zzmoon", moon)]
  F.sdkTest cfg makeFeature topts VNoval

-- The same, whose one route takes these parameters and whose list takes a size.
seeded :: [String] -> [(String, [(String, Value)])] -> IO Client
seeded names records = do
  own <- forM ["load", "create", "update", "remove"] $ \action ->
    (,) action . (: []) <$> pointAt ("moon" : ["{" ++ n ++ "}" | n <- names]) [] Nothing
  list <- pointAt ["moon"] ["size"] Nothing
  mockOf (("list", [list]) : own) records

-- The same, with a route for each operation that takes no planet and one that
-- takes it from the call or the entity. The last moon names none.
orbiting :: IO Client
orbiting = do
  let around = pointAt ["planet", "{planet_id}", "moon"] [] Nothing
  lists <- sequence
    [pointAt ["moon"] [] Nothing, around, pointAt ["planet", "{planet_id}", "recent"] [] (Just "recent")]
  own <- forM ["load", "update", "remove"] $ \action ->
    (,) action <$> sequence [pointAt ["moon", "{id}"] [] Nothing, around]
  mockOf (("list", lists) : own)
    [("m1", [("planet_id", Str "a")]), ("m2", [("planet_id", Str "b")]), ("m3", [])]

-- An operation's error, as its code and message.
failure :: IO a -> IO (Maybe (String, String))
failure act = do
  r <- try act
  case r of
    Left (SdkException e) -> Just <$> ((,) <$> errCode e <*> errMsg e)
    Right _ -> pure Nothing

-- The point of an update whose route names the planet and the moon, with the
-- names its config keeps out of the body.
updatePoint :: Maybe [String] -> Value -> IO [(String, Value)]
updatePoint named req = do
  parts <- ja [Str "planet", Str "{planet_id}", Str "moon", Str "{id}"]
  params <- ja [Str "planet_id", Str "id"]
  planet <- jo [("name", Str "planet_id"), ("orig", Str "planetId")]
  moon <- jo [("name", Str "id"), ("orig", Str "moonId")]
  defs <- ja [planet, moon]
  path <- mapM (\n -> jo [("name", Str n)]) (maybe [] id named) >>= ja
  args <- jo (("params", defs) : [("path", path) | named /= Nothing])
  tr <- jo [("req", req), ("res", Str "`body`")]
  pure [ ("method", Str "PUT"), ("orig", Str "/planet/{planetId}/moon/{moonId}"), ("parts", parts)
       , ("params", params), ("args", args), ("transform", tr) ]

-- An operation whose transforms are one plain path each: the entity, each body
-- it sent, how often its answer was read, and the context of its last call.
-- `write` is run on the body of a request that is about to go out.
moonOf :: String -> [(String, Value)] -> (Value -> IO ()) -> IO (Entity, IORef [String], IORef Int, IORef (Maybe Context))
moonOf action options write = do
  sent <- newIORef []
  asked <- newIORef 0
  seen <- newIORef Nothing
  active <- newIORef True
  opts <- newIORef VNoval
  parts <- ja [Str "moon"]
  tr <- jo [("req", Str "`reqdata`"), ("res", Str "`body.items`")]
  let probe = Feature { fName = "probe", fVersion = "0.0.1", fActive = active, fOptions = opts
                      , fInit = \_ _ -> pure ()
                      , fHook = \stage ctx -> do
                          writeIORef seen (Just ctx)
                          when (stage == "PreRequest") $ write =<< flip getp "body" =<< readIORef (cSpec ctx) }
      method = if action `elem` ["load", "remove"] then "GET" else "POST"
  ent <- entityOf action
    [("method", Str method), ("orig", Str "/moon"), ("parts", parts), ("transform", tr)] options $ \sdk -> do
      writeIORef (uFetcher (clUtility sdk)) $ \_ _ fetchdef -> do
        body <- getStrD fetchdef "body" ""
        modifyIORef' sent (++ [body])
        headers <- emptyMap
        res <- jo [ ("status", VNum 200), ("statusText", Str "OK"), ("headers", headers), ("body", Str moonText)
                  , ("json", vfunc0 (modifyIORef' asked (+ 1) >> fromText moonText)) ]
        pure (res, Nothing)
      modifyIORef' (clFeatures sdk) (++ [probe])
  pure (ent, sent, asked, seen)

moonText :: String
moonText = "{\"items\":{\"id\":\"item0\",\"list\":[{\"n\":1.5}],\"none\":null}}"

fromText :: String -> IO Value
fromText = jsonRead . T.pack

-- A record as the answer holds it, and a change to one at both its levels.
moonRecord :: IO Value
moonRecord = flip getp "items" =<< fromText moonText

spoil :: Value -> IO ()
spoil v = do
  setp v "id" (Str "changed")
  mapM_ (\item -> setp item "n" (Str "changed")) =<< listItems =<< getp v "list"

foreign import ccall unsafe "remove" removeFile :: CString -> IO CInt

-- What an action writes to stderr, a line each.
stderrLines :: IO a -> IO [String]
stderrLines act = do
  (path, h) <- openTempFile "." "stderr.txt"
  _ <- withCString path removeFile
  saved <- hDuplicate stderr
  hDuplicateTo h stderr
  _ <- act `finally` (hDuplicateTo saved stderr >> hClose saved)
  hSeek h AbsoluteSeek 0
  text <- hGetContents h
  length text `seq` pure (lines text)

tests :: Counters -> IO ()
tests c = do
  pathArguments c >> outdone c >> dotSegments c >> contentTypes c >> trailingSlash c >> followedLinks c
  logLevels c >> thrownErrors c >> quietErrors c
  failedStream c >> proxies c >> seededRecords c >> onePath c >> largeNumbers c >> numberTexts c

-- An endpoint of this SDK's own config names in `select.unless` what a call
-- gives for another one.
outdone :: Counters -> IO ()
outdone c = do
  let name = "call.goes_to_the_endpoint_that_asks_for_more_of_what_it_gives"
      exists point = map vstring <$> (valueList =<< flip getp "exist" =<< getp point "select")
  asked <- endpoints ["list", "load", "create", "update", "patch", "remove"]
  pairs <- fmap concat $ forM asked $ \(call, point) -> do
    unless' <- valueList =<< flip getp "unless" =<< getp point "select"
    forM unless' $ \names -> (,,) call point . map vstring <$> valueList names
  if null pairs then skipTest c name "no endpoint of this SDK gives way to another" else
    runTest c name $ do
      sent <- newIORef ""
      cfg <- clone =<< makeConfig
      off <- authOff
      opts <- jo [("base", Str "http://api.test"), ("auth", off)]
      sdk <- F.makeClientBase cfg makeFeature =<< withRequired =<< atPath opts
      writeIORef (uFetcher (clUtility sdk)) $ \ctx url fetchdef -> do
        method <- getStrD fetchdef "method" ""
        writeIORef sent (method ++ " " ++ url)
        op <- opName <$> readIORef (cOp ctx)
        headers <- emptyMap
        item <- if op == "list" then ja [] else emptyMap
        res <- jo [ ("status", VNum 200), ("statusText", Str "OK"), ("headers", headers)
                  , ("body", Str (if op == "list" then "[]" else "{}")), ("json", jsonThunk item) ]
        pure (res, Nothing)
      let request call more = do
            _ <- runCall sdk call { callGiven = callGiven call ++ [(n, Str "x01") | n <- more] } =<< emptyMap
            splitOnChar '/' . takeWhile (/= '?') <$> readIORef sent
          reached route point = do
            method <- getStrD point "method" ""
            orig <- getStrD point "orig" ""
            let want = splitOnChar '/' (method ++ " http://api.test" ++ orig)
            pure (length want == length route && and (zipWith (\w got -> '{' `elem` w || w == got) want route))
      went <- forM pairs $ \(call, point, names) -> do
        own <- request call [] >>= flip reached point
        route <- request call names
        still <- reached route point
        others <- forM [p | (other, p) <- asked, callEntity other == callEntity call, callOp other == callOp call] $ \p -> do
          held <- exists p
          if all (`elem` held) names then reached route p else pure False
        pure (own && not still && or others)
      let told = show (length pairs)
      when (and went) $ putStrLn ("call: " ++ told ++ " call(s) went to the endpoint that asks for more, and "
        ++ told ++ " to their own without it")
      pure (and went)

pathArguments :: Counters -> IO ()
pathArguments c = do
  let record = jo [("planet_id", Str "p1"), ("id", Str "m1"), ("moon_id", Str "m1"), ("title", Str "T")]
      whole = "{\"planet_id\":\"p1\",\"id\":\"m1\",\"moon_id\":\"m1\",\"title\":\"T\"}"
      routed = Just ["planet_id", "id", "moon_id"]
      update named req = do
        (ent, sent) <- (\p -> calls "update" p []) =<< updatePoint named req
        given <- record
        ctrl <- emptyMap
        _ <- eUpdate ent given ctrl
        left <- jsonifyCompact given
        reqs <- readIORef sent
        pure (reqs, left)
      line = "PUT http://api.test/planet/p1/moon/m1"

  runTest c "call.path_arguments_go_in_the_url_alone" $ do
    (reqs, left) <- update routed (Str "`reqdata`")
    pure (reqs == [(line, "{\"title\":\"T\"}")] && left == whole)

  runTest c "call.a_transform_wraps_the_record_without_path_arguments" $ do
    wrapped <- jo [("moon", Str "`reqdata`")]
    (reqs, _) <- update routed wrapped
    pure (reqs == [(line, "{\"moon\":{\"title\":\"T\"}}")])

  runTest c "call.a_config_naming_no_path_arguments_leaves_the_record_whole" $ do
    (reqs, _) <- update Nothing (Str "`reqdata`")
    pure (reqs == [(line, whole)])

  forM_ ["m1", "."] $ \ident -> runTest c ("call.a_graphql_input_object_leaves_out_what_another_variable_takes: " ++ ident) $ do
    vars <- ja =<< mapM (\(name, from) -> jo [("name", Str name), ("from", Str from)]) [("id", "id"), ("input", "")]
    gql <- jo [("doc", Str "q"), ("vars", vars)]
    parts <- ja []
    (ent, sent) <- calls "update" [ ("kind", Str "graphql"), ("method", Str "POST"), ("orig", Str "moonUpdate")
                                  , ("parts", parts), ("graphql", gql) ] []
    given <- jo [("id", Str ident), ("title", Str "T")]
    ctrl <- emptyMap
    _ <- eUpdate ent given ctrl
    bodies <- map snd <$> readIORef sent
    pure (bodies == ["{\"query\":\"q\",\"variables\":{\"id\":\"" ++ ident ++ "\",\"input\":{\"title\":\"T\"}}}"])

  runTest c "call.a_failed_raw_graphql_request_gives_its_kind_and_status" $ do
    point <- moonPoint
    let asked (named, status) = do
          ent <- entityOf "load" point [] $ \sdk ->
            writeIORef (uFetcher (clUtility sdk)) $ \_ _ _ -> do
              first <- jo . (++ [("message", Str "Refused")]) =<< named
              errors <- ja [first]
              body <- jo [("errors", errors)]
              headers <- jo [("content-type", Str "application/json")]
              res <- jo [ ("status", VNum status), ("statusText", Str "OK"), ("headers", headers)
                        , ("body", Str "{}"), ("json", jsonThunk body) ]
              pure (res, Nothing)
          err <- flip getp "err" =<< F.graphql (eClient ent) "query { a }" VNoval VNoval
          (,,,) <$> errCode err <*> errStatus err <*> errNotFound err <*> errMsg err
        extensions kinds = (: []) . (,) "extensions" <$> jo [(name, Str kind) | (name, kind) <- kinds]
        failure code status missing = (code, status, missing, "ProjectNameSDK: graphql: Refused")
    got <- mapM asked
      [ (pure [("type", Str "NOT_FOUND")], 200)
      , (pure [("type", Str "INSUFFICIENT_SCOPES")], 200)
      , (extensions [("code", "THROTTLED")], 200)
      , (extensions [("type", "invalid input"), ("code", "INPUT_ERROR")], 400)
      , (pure [], 200) ]
    pure (got == [ failure "request_notfound" 200 True, failure "request_auth" 200 False
                 , failure "request_ratelimit" 200 False, failure "request_invalid" 400 False
                 , failure "request_graphql" 200 False ])

numberTexts :: Counters -> IO ()
numberTexts c = runAction c "call.a_number_has_the_text_that_JavaScript_gives_it" $
  forM_ rows $ \(n, text) -> ensure (numToStr n == text) (text ++ ": " ++ numToStr n)
  where
    rows :: [(Double, String)]
    rows =
      [ (2, "2"), (-0.0, "0"), (12345678.9, "12345678.9"), (0.1 + 0.2, "0.30000000000000004")
      , (0.00005, "0.00005"), (-0.0005, "-0.0005"), (0.000001, "0.000001")
      , (0.0000005, "5e-7"), (1.5e-7, "1.5e-7"), (5e-324, "5e-324")
      , (100000000000000000000, "100000000000000000000"), (1e21, "1e+21"), (1e23, "1e+23")
      , (-1.5e300, "-1.5e+300"), (9007199254740993, "9007199254740992")
      , (1234567890123456789, "1234567890123456800"), (123456789012.5, "123456789012.5") ]

-- A number is a double, which tells whole ones apart up to 2^53.
largeNumbers :: Counters -> IO ()
largeNumbers c = runAction c "call.a_large_whole_number_goes_out_as_the_double_that_holds_it" $ do
  parts <- ja [Str "moon", Str "{id}"]
  params <- ja [Str "id"]
  let named (kind, name, orig) = do
        def <- jo [("name", Str name), ("orig", Str orig)]
        (,) kind <$> ja [def]
  args <- jo =<< mapM named
    [ ("params", "id", "id"), ("path", "id", "id"), ("query", "after", "after")
    , ("header", "since", "X-Since"), ("cookie", "mark", "mark") ]
  sent <- newIORef []
  made <- entityOf "update"
    [ ("method", Str "PUT"), ("orig", Str "/moon/{id}"), ("parts", parts), ("params", params), ("args", args) ] [] $ \sdk ->
    writeIORef (uFetcher (clUtility sdk)) $ \_ url fetchdef -> do
      headers <- getp fetchdef "headers"
      own <- mapM (fmap vstring . getp headers) ["x-since", "cookie"]
      body <- getStrD fetchdef "body" ""
      writeIORef sent (url : own ++ [body])
      answer 200
  let rows :: [(String, Double, String, String)]
      rows =
        [ ("1234567890123456", 1234567890123456, "1234567890123456", "1234567890123456")
        , ("-9007199254740992", -9007199254740992, "-9007199254740992", "-9007199254740992")
        , ("9007199254740993", 9007199254740993, "9007199254740992", "9007199254740992")
        , ("9223372036854775807", 9223372036854775807, "9223372036854776000", "9.223372036854776e18") ]
  places <- forM rows $ \(text, given, digits, inBody) -> do
    held <- flip getp "id" =<< fromText ("{\"id\":" ++ text ++ "}")
    forM [("read", held), ("given", VNum given)] $ \(how, n) -> do
      ent <- F.makeEntity (eClient made) "zzmoon" VNoval
      after <- ja [n, VNum 1]
      record <- jo [("id", n), ("after", after), ("since", n), ("mark", n), ("at", n)]
      _ <- eUpdate ent record =<< emptyMap
      got <- readIORef sent
      ensure (got == [ "http://api.test/moon/" ++ digits ++ "?after=" ++ digits ++ "&after=1", digits
                     , "mark=" ++ digits, "{\"at\":" ++ inBody ++ "}" ]) (text ++ ", " ++ how ++ ": " ++ show got)
      pure (length got)
  putStrLn ("numbers: " ++ show (length rows) ++ " sent back in " ++ show (sum (concat places)) ++ " place(s)")

dotSegments :: Counters -> IO ()
dotSegments c = do
  let moon = do
        parts <- ja [Str "moon", Str "{id}"]
        params <- ja [Str "id"]
        def <- jo [("name", Str "id"), ("orig", Str "id")]
        defs <- ja [def]
        args <- jo [("params", defs)]
        pure [("orig", Str "/moon/{id}"), ("parts", parts), ("params", params), ("args", args)]
      load ent ident = do
        match <- jo [("id", Str ident)]
        eLoad ent match =<< emptyMap
      refusal ident (code, msg) = code == "url_param_invalid"
        && ("URL path parameter id cannot be \"" ++ ident ++ "\".") `isSuffixOf` msg

  runTest c "call.a_path_parameter_that_is_a_dot_segment_is_refused_before_the_transport" $ do
    (ent, sent) <- (\p -> calls "load" p []) =<< moon
    refused <- forM [".", ".."] $ \ident -> do
      raised <- failure (load ent ident)
      params <- jo [("id", Str ident)]
      res <- F.direct (eClient ent) =<< jo [("path", Str "/moon/{id}"), ("params", params)]
      ok <- getp res "ok"
      err <- getp res "err"
      said <- (,) <$> errCode err <*> errMsg err
      pure (maybe False (refusal ident) raised && refusal ident said && not (isTrueV ok))
    reqs <- readIORef sent
    pure (and refused && null reqs)

  runTest c "call.a_value_with_more_in_it_than_a_dot_segment_goes_out_as_it_is" $ do
    (ent, sent) <- (\p -> calls "load" p []) =<< moon
    let idents = ["...", "..a", "a.b"]
    mapM_ (load ent) idents
    reqs <- readIORef sent
    pure (map fst reqs == map ("GET http://api.test/moon/" ++) idents)

  runTest c "call.a_boolean_goes_out_as_true_or_false_and_a_fraction_in_digits" $ do
    (ent, sent) <- (\p -> calls "load" p []) =<< moon
    forM_ [True, False] $ \on -> do
      flags <- ja [VBool True, VBool False]
      match <- jo [("id", VBool on), ("archived", VBool on), ("flags", flags), ("ratio", VNum 0.05)]
      eLoad ent match =<< emptyMap
    reqs <- readIORef sent
    pure (map fst reqs ==
      [ "GET http://api.test/moon/" ++ on ++ "?archived=" ++ on ++ "&flags=true&flags=false&ratio=0.05"
      | on <- ["true", "false"] ])

  runTest c "call.a_text_outside_ascii_goes_out_by_the_bytes_of_its_utf_8" $ do
    (ent, sent) <- (\p -> calls "load" p []) =<< moon
    match <- jo [("id", Str "\233\8364\128512"), ("near", Str "\26085\26412")]
    _ <- eLoad ent match =<< emptyMap
    reqs <- readIORef sent
    pure (map fst reqs == ["GET http://api.test/moon/%C3%A9%E2%82%AC%F0%9F%98%80?near=%E6%97%A5%E6%9C%AC"])

contentTypes :: Counters -> IO ()
contentTypes c = runTest c "call.a_delete_without_a_body_states_no_content_type_but_the_one_its_call_passes" $ do
  sent <- newIORef []
  parts <- ja [Str "moon", Str "{id}"]
  params <- ja [Str "id"]
  defs <- ja . pure =<< jo [("name", Str "id"), ("orig", Str "id")]
  args <- jo [("params", defs)]
  json <- jo [("content-type", Str "application/json")]
  let point = [ ("method", Str "DELETE"), ("orig", Str "/moon/{id}"), ("parts", parts)
              , ("params", params), ("args", args) ]
  ent <- entityOf "remove" point [("headers", json)] $ \sdk ->
    writeIORef (uFetcher (clUtility sdk)) $ \_ url fetchdef -> do
      method <- getStrD fetchdef "method" ""
      body <- getp fetchdef "body"
      headers <- getp fetchdef "headers"
      names <- filter (("content-type" ==) . lower) <$> keysof headers
      types <- mapM (fmap vstring . getp headers) names
      modifyIORef' sent (++ [(method ++ " " ++ url, isNullish body, types)])
      answer 200
  moon <- jo [("id", Str "m1")]
  _ <- eRemove ent moon =<< emptyMap
  own <- jo [("Content-Type", Str "text/plain")]
  forM_ [[], [("headers", own)]] $ \given ->
    F.direct (eClient ent) =<< jo
      ([("method", Str "DELETE"), ("path", Str "/moon/{id}"), ("params", moon)] ++ given)
  reqs <- readIORef sent
  pure (reqs == [("DELETE http://api.test/moon/m1", True, types) | types <- [[], [], ["text/plain"]]])

trailingSlash :: Counters -> IO ()
trailingSlash c = do
  let host = "GET http://api.test"
      point orig = do
        parts <- ja [Str "planet", Str "{planet_id}", Str "moon"]
        params <- ja [Str "planet_id"]
        planet <- jo [("name", Str "planet_id"), ("orig", Str "planetId")]
        defs <- ja [planet]
        args <- jo [("params", defs)]
        pure [("orig", Str orig), ("parts", parts), ("params", params), ("args", args)]
      slashed = "/planet/{planetId}/moon/"
      list orig options paging = do
        pt <- point orig
        (ent, sent) <- calls "list" pt options
        match <- jo [("planet_id", Str "p1"), ("q", Str "x y")]
        ctrl <- jo [("paging", paging)]
        _ <- eList ent match ctrl
        map fst <$> readIORef sent

  runTest c "call.a_route_that_ends_in_a_slash_keeps_it_and_no_other_gets_one" $ do
    with <- list slashed [] VNoval
    without <- list "/planet/{planetId}/moon" [] VNoval
    pure (with == [host ++ "/planet/p1/moon/?q=x%20y"] && without == [host ++ "/planet/p1/moon?q=x%20y"])

  runTest c "call.a_suffix_ends_the_path_in_place_of_the_slash" $ do
    path <- jo [("suffix", Str "v1")]
    lines' <- list slashed [("path", path)] VNoval
    pure (lines' == [host ++ "/planet/p1/moon/v1?q=x%20y"])

  runTest c "call.a_path_given_to_direct_keeps_its_own_ending" $ do
    (ent, sent) <- (\p -> calls "list" p []) =<< point slashed
    let paths = ["/a/b/", "/a/b"]
    forM_ paths $ \path -> F.direct (eClient ent) =<< jo [("path", Str path)]
    reqs <- readIORef sent
    pure (map fst reqs == map (host ++) paths)

  runTest c "call.a_query_given_to_direct_as_text_follows_the_one_in_its_path" $ do
    (ent, sent) <- (\p -> calls "list" p []) =<< point slashed
    forM_ ["q=1", "?q=1", ""] $ \text ->
      F.direct (eClient ent) =<< jo [("path", Str "/a?z=0"), ("query", Str text)]
    reqs <- readIORef sent
    pure (map fst reqs == map (host ++) ["/a?z=0&q=1", "/a?z=0&q=1", "/a?z=0"])

  runTest c "call.direct_refuses_an_argument_that_holds_no_names" $ do
    (ent, sent) <- (\p -> calls "list" p []) =<< point slashed
    listed <- ja [Str "a"]
    named <- mapM (\(name, v) -> jo [("path", Str "/a"), (name, v)])
      [(name, v) | name <- ["headers", "query", "params"], v <- [listed, VNum 5]]
    codes <- forM (Str "/a" : named) $ \args -> do
      res <- F.direct (eClient ent) args
      errCode =<< getp res "err"
    reqs <- readIORef sent
    pure (all (== "request_args_invalid") codes && null reqs)

  runWith c ["paging"] "call.a_followed_link_keeps_the_ending_the_server_gave_it" $ do
    let links = ["/c1/page?cursor=n2", "/c2/page/?cursor=n3"]
    lines' <- forM links $ \link -> do
      on <- jo [("active", VBool True)]
      feature <- jo [("paging", on)]
      list slashed [("feature", feature)] =<< jo [("next", Str link)]
    pure (concat lines' == map (host ++) links)

followedLinks :: Counters -> IO ()
followedLinks c = do
  -- The requests of a walk after its first, where the server answers with
  -- these links in turn. The list declares `range` in brackets.
  let walk base links = do
        sent <- newIORef []
        range <- jo [("name", Str "range"), ("orig", Str "range"), ("style", Str "deepObject")]
        args <- ja [range] >>= \declared -> jo [("query", declared)]
        point <- (++ [("args", args)]) <$> moonPoint
        on <- jo [("active", VBool True)]
        feature <- jo [("paging", on)]
        ent <- entityOf "list" point [("base", Str base), ("feature", feature)] $ \sdk ->
          writeIORef (uFetcher (clUtility sdk)) $ \_ url _ -> do
            n <- length <$> readIORef sent
            modifyIORef' sent (++ [url])
            (res, err) <- answer 200
            headers <- jo [("link", Str ("<" ++ link ++ ">; rel=\"next\"")) | link <- take 1 (drop n links)]
            (res, err) <$ setp res "headers" headers
        match <- emptyMap
        paging <- emptyMap
        ctrl <- jo [("paging", paging)]
        forM_ ("" : links) $ \_ -> eList ent match ctrl
        drop 1 <$> readIORef sent

  runWith c ["paging"] "call.a_followed_link_is_sent_as_the_server_wrote_it" $ do
    urls <- walk "http://api.test" ["/v1//items?page=2", "more/?page=3"]
    pure (urls == ["http://api.test/v1//items?page=2", "http://api.test/v1//more/?page=3"])

  runWith c ["paging"] "call.a_followed_link_that_starts_with_two_slashes_stays_on_the_host" $ do
    urls <- walk "http://api.test" ["/.//other.test/items?page=2"]
    pure (urls == ["http://api.test//other.test/items?page=2"])

  runWith c ["paging"] "call.a_followed_link_names_no_host_where_the_base_has_none" $ do
    urls <- walk "/api" ["/.//other.test/items?page=2"]
    pure (urls == ["/other.test/items?page=2"])

  runWith c ["paging"] "call.a_followed_link_keeps_each_value_of_a_name_it_repeats" $ do
    let links = ["/page?cursor=n5&tag=a&tag=b%20c&tag=d"]
    urls <- walk "http://api.test" links
    pure (urls == map ("http://api.test" ++) links)

  runWith c ["paging"] "call.a_followed_link_repeats_an_argument_as_it_stands_there" $ do
    let links = ["/page?cursor=n6&range=a&range=b"]
    urls <- walk "http://api.test" links
    pure (urls == map ("http://api.test" ++) links)

logLevels :: Counters -> IO ()
logLevels c = do
  let stages = ["PrePoint", "PreSpec", "PreRequest", "PreResponse", "PreResult"]
      staged = filter (`elem` stages)
      logging opts = do
        logOpts <- jo (("active", VBool True) : opts)
        feature <- jo [("log", logOpts)]
        point <- moonPoint
        fst <$> calls "list" point [("feature", feature)]
      list ent = do
        match <- emptyMap
        ctrl <- emptyMap
        eList ent match ctrl
      level name = [("level", Str name)]
      -- The hooks the built-in logger writes a line for while an action runs.
      written act = map hookOf <$> stderrLines act
      hookOf line = maybe line (takeWhile (/= ' ')) (stripPrefix "name=log hook=" line)

  runWith c ["log"] "call.log_writes_a_line_per_hook_up_to_info_and_for_an_unknown_level" $ do
    hooks <- forM ([] : map level ["trace", "debug", "info", "verbose"]) $ \opts ->
      written (logging opts >>= list)
    pure (all ((== stages) . staged) hooks)

  runWith c ["log"] "call.log_writes_nothing_above_info" $ do
    hooks <- forM ["warn", "error", "fatal", "silent"] $ \name ->
      written (logging (level name) >>= list)
    pure (all null hooks)

  runWith c ["log"] "call.a_client_keeps_its_log_level_when_another_is_made" $ do
    hooks <- written $ do
      first <- logging (level "info")
      _ <- logging (level "silent")
      list first
    pure (staged hooks == stages)

  runWith c ["log"] "call.a_supplied_logger_takes_every_record" $ do
    taken <- newIORef []
    let logger = vfunc1 $ \record -> do
          hook <- getStrD record "hook" ""
          VNoval <$ modifyIORef' taken (++ [hook])
    hooks <- written (logging (("logger", logger) : level "silent") >>= list)
    records <- readIORef taken
    pure (staged records == stages && null hooks)

  runWith c ["log"] "call.log_writes_a_line_for_setting_and_reading_the_match" $ do
    hooks <- written $ do
      ent <- logging []
      F.entityMatch ent . Just =<< jo [("id", Str "m1")]
    pure (hooks == ["PostConstruct", "PostConstructEntity", "SetMatch", "GetMatch"])

  runWith c ["log"] "call.a_list_makes_the_entity_of_each_record_once" $ do
    on <- jo [("active", VBool True)]
    feature <- jo [("log", on)]
    point <- moonPoint
    items <- ja =<< mapM (\key -> jo [("id", Str key)]) ["m1", "m2"]
    made <- newIORef (0 :: Int)
    hooks <- written $ do
      ent <- entityOf "list" point [("feature", feature)] $ \sdk ->
        writeIORef (uFetcher (clUtility sdk)) $ \_ _ _ -> do
          headers <- emptyMap
          res <- jo [ ("status", VNum 200), ("statusText", Str "OK"), ("body", Str "[]")
                    , ("headers", headers), ("json", jsonThunk items) ]
          pure (res, Nothing)
      writeIORef made . length =<< list ent
    count <- readIORef made
    -- One is the entity that the call is made on.
    pure (count == 2 && length (filter (== "PostConstructEntity") hooks) == 3)

  runWith c ["log", "paging"] "call.log_masks_a_credential_in_its_line" $ do
    let key = "k0123456789abcdef"
    point <- moonPoint
    on <- jo [("active", VBool True)]
    feature <- jo [("log", on), ("paging", on)]
    match <- emptyMap
    ctrl <- (\next -> jo [("paging", next)]) =<< jo [("next", Str ("/" ++ key ++ "/page"))]
    secret <- secretPairs key
    lines' <- stderrLines $ do
      (ent, _) <- calls "list" point (("feature", feature) : secret)
      eList ent match ctrl
    pure (any ("/page" `isInfixOf`) lines' && not (any (key `isInfixOf`) lines'))

thrownErrors :: Counters -> IO ()
thrownErrors c = do
  -- A list over a transport that throws on the first `n` requests it is
  -- handed, under a retry feature of two retries, and how many it was handed.
  let throwing n = do
        handed <- newIORef (0 :: Int)
        point <- moonPoint
        ent <- entityOf "list" point [] $ \sdk -> do
          writeIORef (uFetcher (clUtility sdk)) $ \_ _ _ -> do
            modifyIORef' handed (+ 1)
            k <- readIORef handed
            if k <= n then ioError (userError "no route to host") else answer 200
          retry sdk
        pure (ent, handed)
      retry sdk = do
        feature <- makeFeature "retry"
        opts <- jo [("active", VBool True), ("retries", VNum 2), ("minDelay", VNum 1)]
        root <- readIORef (clRootctx sdk)
        forM_ root $ \ctx -> fInit feature ctx opts
      list ent = do { match <- emptyMap; ctrl <- emptyMap; eList ent match ctrl }

  runTest c "call.a_transport_that_throws_fails_the_operation_by_name" $ do
    (ent, handed) <- throwing 3
    failed <- failure (list ent)
    n <- readIORef handed
    pure (n == 3 && failed == Just ("request_fetch", "ProjectNameSDK: list: user error (no route to host)"))

  runTest c "call.retry_tries_again_what_a_transport_throws" $ do
    (ent, handed) <- throwing 2
    failed <- failure (list ent)
    n <- readIORef handed
    pure (n == 3 && isNothing failed)

  runTest c "call.a_timeout_around_an_operation_ends_it" $ do
    handed <- newIORef (0 :: Int)
    point <- moonPoint
    ent <- entityOf "list" point [] $ \sdk -> do
      writeIORef (uFetcher (clUtility sdk)) $ \_ _ _ -> do
        modifyIORef' handed (+ 1)
        threadDelay 5000000
        answer 200
      retry sdk
    ended <- timeout 50000 (list ent)
    n <- readIORef handed
    pure (n == 1 && isNothing ended)

quietErrors :: Counters -> IO ()
quietErrors c = do
  let boomAt stages name _ = when (name `elem` stages) (ioError (userError ("boom at " ++ name)))
      -- What a call returns, as a count of items, with its control map.
      quiet call ent = do
        match <- emptyMap
        ctrl <- jo [("throw", VBool False)]
        n <- call ent match ctrl
        err <- getp ctrl "err"
        found <- isErr err
        left <- if found then Just <$> ((,) <$> errCode err <*> errMsg err) else pure Nothing
        gone <- readIORef (eDeleted ent)
        pure (n, left, gone)
      list ent match ctrl = length <$> eList ent match ctrl
      load ent match ctrl = 0 <$ eLoad ent match ctrl
      remove ent match ctrl = 0 <$ eRemove ent match ctrl
      stream ent match ctrl = do { opts <- jo [("ctrl", ctrl)]; length <$> eStream ent "list" match opts }
      ops = [("list", list), ("load", load), ("remove", remove), ("list", stream)]

  forM_ ["PreSpec", "PreDone"] $ \stage ->
    runTest c ("call.no_throw_returns_past_a_throw_at_" ++ stage) $
      fmap and $ forM ops $ \(action, call) -> do
        got <- quiet call =<< hooked action [] 200 (boomAt [stage])
        pure (got == (0, Just ("unexpected", "user error (boom at " ++ stage ++ ")"), False))

  runTest c "call.no_throw_leaves_the_last_error_a_hook_threw" $ do
    let refuse name ctx = when (name == "PrePoint") $ do
          e <- mkErr "probe_refused" "refused by the probe"
          out <- readIORef (cOut ctx)
          setp out "point" e
    unexpected <- quiet list =<< hooked "list" [] 200 (boomAt ["PreSpec", "PreUnexpected"])
    late <- quiet list =<< hooked "list" [] 200 (\name ctx -> refuse name ctx >> boomAt ["PreDone"] name ctx)
    pure ( unexpected == (0, Just ("unexpected", "user error (boom at PreUnexpected)"), False)
        && late == (0, Just ("unexpected", "user error (boom at PreDone)"), False) )

  runTest c "call.a_hook_s_throw_is_raised_unless_switched_off" $ do
    ent <- hooked "list" [] 200 (boomAt ["PreSpec"])
    match <- emptyMap
    ctrl <- emptyMap
    failed <- failure (eList ent match ctrl)
    pure (failed == Just ("unexpected", "user error (boom at PreSpec)"))

  runTest c "call.no_throw_marks_an_entity_removed_only_when_it_was" $ do
    failed <- quiet remove =<< hooked "remove" [] 500 (boomAt [])
    removed <- quiet remove =<< hooked "remove" [] 200 (boomAt [])
    pure ( failed == (0, Just ("request_status", "ProjectNameSDK: remove: request: 500: OK"), False)
        && removed == (0, Nothing, True) )

  runTest c "call.no_throw_lets_a_timeout_end_the_call" $ do
    ent <- hooked "list" [] 200 (\name _ -> when (name == "PreSpec") (threadDelay 5000000))
    isNothing <$> timeout 50000 (quiet list ent)

failedStream :: Counters -> IO ()
failedStream c = do
  let key = "k0123456789abcdef"
      -- What a stream of a failed result yields, and its explain record.
      stream give = do
        secret <- secretPairs key
        ent <- hooked "list" secret 500 $ \name ctx -> when (name == "PreResult") $ do
          result <- readIORef (cResult ctx)
          when give (setp result "stream" . vfunc0 $ ja [Str "a", Str "b"])
        explain <- emptyMap
        ctrl <- jo [("explain", explain)]
        opts <- jo [("ctrl", ctrl)]
        match <- jo [("q", Str key)]
        got <- try (eStream ent "list" match opts)
        record <- jsonify explain VNoval
        pure (either (\(SdkException _) -> Nothing) (Just . map vstring) got, record)

  runTest c "call.a_failed_result_that_a_feature_streams_is_read" $ do
    (items, record) <- stream True
    pure (items == Just ["a", "b"] && "fetchdef" `isInfixOf` record && not (key `isInfixOf` record))

  runTest c "call.a_failed_result_with_no_stream_raises_its_error" $ do
    (items, record) <- stream False
    pure (isNothing items && not (key `isInfixOf` record))

proxies :: Counters -> IO ()
proxies c = do
  let names = ["HTTPS_PROXY", "https_proxy", "HTTP_PROXY", "http_proxy", "NO_PROXY", "no_proxy"]
      put (name, value) = maybe (unsetEnv name) (setEnv name) value
      -- The proxy a request to api.test is marked with, under an environment
      -- and the options `url`, `bypass` and `env`.
      marked env url hosts fromEnv = do
        seen <- newIORef []
        bypass <- ja (map Str hosts)
        proxy <- jo [ ("active", VBool True), ("url", Str url), ("bypass", bypass)
                    , ("env", VBool fromEnv) ]
        feature <- jo [("proxy", proxy)]
        system <- jo [("fetch", VFunc (\_ args _ _ -> do
          sent <- listItems args
          given <- mapM (`getStr` "proxy") (drop 1 (take 2 sent))
          modifyIORef' seen (++ given)
          fst <$> answer 200))]
        point <- moonPoint
        before <- forM names $ \name -> (,) name <$> lookupEnv name
        flip finally (mapM_ put before) $ do
          forM_ names $ \name -> put (name, lookup name env)
          ent <- entityOf "list" point [("feature", feature), ("system", system)] (const (pure ()))
          match <- emptyMap
          ctrl <- emptyMap
          _ <- eList ent match ctrl
          readIORef seen
      routed = [("HTTP_PROXY", "http://env.test:1"), ("no_proxy", "other.test, pi.test")]
      direct hosts = [("http_proxy", "http://env.test:1"), ("NO_PROXY", hosts)]

  runWith c ["proxy"] "call.proxy_from_env_reads_the_proxy_and_the_hosts_that_bypass_it" $ do
    sent <- marked routed "" [] True
    named <- forM ["other.test, api.test", ".test", "*"] $ \hosts -> marked (direct hosts) "" [] True
    pure (sent == [Just "http://env.test:1"] && all (== [Nothing]) named)

  runWith c ["proxy"] "call.proxy_from_env_leaves_an_option_that_is_set" $ do
    url <- marked routed "http://mine.test:2" [] True
    listed <- marked (direct "api.test") "" ["other.test"] True
    pure (url == [Just "http://mine.test:2"] && listed == [Just "http://env.test:1"])

  runWith c ["proxy"] "call.proxy_without_a_url_marks_no_request" $ do
    sent <- marked routed "" [] False
    pure (sent == [Nothing])

seededRecords :: Counters -> IO ()
seededRecords c = do
  let call sdk op args = do
        ent <- F.makeEntity sdk "zzmoon" VNoval
        given <- jo args
        ctrl <- emptyMap
        op ent given ctrl
      -- The title of the record a load finds, if it finds one.
      title sdk args = do
        r <- try (call sdk eLoad args) :: IO (Either SomeException Entity)
        either (const (pure "missed")) (\ent -> eDataGet ent >>= \d -> getStrD d "title" "") r
      ident ent = eDataGet ent >>= \d -> getStrD d "id" ""

  runTest c "call.test_mode_finds_a_record_by_a_number" $ do
    sdk <- seeded ["id"] [("7", [("title", Str "seven")]), ("8", [("title", Str "eight")])]
    found <- mapM (\v -> title sdk [("id", v)]) [VNum 8, Str "8", VNum 9]
    _ <- call sdk eUpdate [("id", VNum 7), ("title", Str "sept")]
    updated <- title sdk [("id", VNum 7)]
    made <- call sdk eCreate [("id", VNum 5), ("title", Str "five")] >>= eDataGet >>= flip getp "id"
    created <- mapM (\v -> title sdk [("id", v)]) [VNum 5, Str "5"]
    removed <- forM [(VNum 7, Str "7"), (Str "5", VNum 5)] $ \(given, asked) -> do
      _ <- call sdk eRemove [("id", given)]
      title sdk [("id", asked)]
    pure (found == ["eight", "eight", "missed"] && updated == "sept"
      && (case made of VNum 5 -> True; _ -> False)
      && created == ["five", "five"] && removed == ["missed", "missed"])

  -- Half of the threads write every field of a record alike, the others load it.
  runAction c "call.test_mode_loads_no_half_of_an_update_made_at_once" $ do
    let alike n = [("f" ++ show i, Str (show (n :: Int))) | i <- [1 .. 200 :: Int]]
    sdk <- seeded ["id"] [("m1", alike 0)]
    halves <- newIORef (0 :: Int)
    together 8 $ \t -> forM_ [1 .. 20] $ \n ->
      if even t then () <$ call sdk eUpdate (("id", Str "m1") : alike n)
      else do
        record <- eDataGet =<< call sdk eLoad [("id", Str "m1")]
        written <- mapM (getStr record . fst) (alike 0)
        when (length (nub written) /= 1) (atomicModifyIORef' halves (\k -> (k + 1, ())))
    n <- readIORef halves
    ensure (0 == n) (show n ++ " of 80 loads found half of an update")

  runTest c "call.test_mode_finds_a_record_by_a_large_number" $ do
    sdk <- seeded ["id"] [("30000000000000000", [("title", Str "text")])]
    _ <- call sdk eCreate [("id", VNum 1e16), ("title", Str "number")]
    found <- mapM (\v -> title sdk [("id", v)]) [VNum 1e16, VNum 3e16, VNum 2e16]
    pure (found == ["number", "text", "missed"])

  runTest c "call.test_mode_matches_a_number_and_its_text" $ do
    sdk <- seeded ["id"] [("a", [("size", VNum 2)]), ("b", [("size", Str "2")]), ("c", [("size", VNum 3)])]
    found <- forM [VNum 2, Str "2", VNum 4] $ \size -> mapM ident =<< call sdk eList [("size", size)]
    pure (found == [["a", "b"], ["a", "b"], []])

  runTest c "call.test_mode_clears_a_field_that_an_update_gives_as_null" $ do
    sdk <- seeded ["id"] [("m1", [("title", Str "one")])]
    changed <- call sdk eUpdate [("id", Str "m1"), ("title", VNull)]
    loaded <- call sdk eLoad [("id", Str "m1")]
    titles <- forM [changed, loaded] $ \ent -> lookup "title" <$> (mapEntries =<< eDataGet ent)
    pure (all (\held -> case held of Just VNull -> True; _ -> False) titles)

  runAction c "call.test_mode_replaces_a_list_that_a_call_gives_and_merges_a_map_by_name" $ do
    own <- pointAt ["moon", "{id}"] [] Nothing
    lend <- pointAt ["moon", "{id}", "lend"] [] (Just "lend")
    let json = jsonRead . T.pack
    forM_ [(eUpdate, []), (eCreate, [("$action", Str "lend")])] $ \(op, action) -> do
      held <- json "{\"codes\":[\"p\"],\"deep\":{\"kept\":true,\"rows\":[[1,2],{\"a\":1,\"b\":2}]},\"name\":\"n\"}"
      old <- json "[\"x\",\"y\",\"z\"]"
      sdk <- mockOf [("load", [own]), ("update", [own]), ("create", [own, lend])]
        [("m1", [("tags", old), ("box", held)])]
      tags <- json "[\"u\"]"
      box <- json "{\"codes\":[],\"deep\":{\"rows\":[[3],{\"a\":4}]}}"
      written <- call sdk op ([("id", Str "m1"), ("tags", tags), ("box", box)] ++ action)
      setp tags "0" (Str "late")
      loaded <- call sdk eLoad [("id", Str "m1")]
      forM_ [written, loaded] $ \ent -> do
        record <- eDataGet ent
        got <- forM ["tags", "box"] $ \name -> getp record name >>= jsonifyCompact
        ensure (got == [ "[\"u\"]"
                       , "{\"codes\":[],\"deep\":{\"kept\":true,\"rows\":[[3],{\"a\":4}]},\"name\":\"n\"}" ])
          (show got)

  runTest c "call.test_mode_keeps_no_raw_body_in_a_record" $ do
    sdk <- seeded ["id"] [("m1", [("title", Str "one")])]
    written <- forM [(eCreate, "m2"), (eUpdate, "m1")] $ \(op, moon) -> do
      record <- eDataGet =<< call sdk op
        [("id", Str moon), ("title", Str "two"), ("$body", Str "a text")]
      sort <$> keysof record
    pure (written == replicate 2 ["id", "title"])

  runTest c "call.probe" $ do
    a <- jo [("id", Str "a"), ("part", VNoval)]
    held <- jo [("a", a)]
    alt <- jo [("id", Str "a")]
    ors <- ja [alt]
    o <- jo [("`$OR`", ors)]
    ands <- ja [o]
    q <- jo [("`$AND`", ands)]
    nested <- select held q >>= listItems
    plain <- jo [("id", Str "a")] >>= select held >>= listItems
    putStrLn ("probe: haskell select of a record with a name given no value: " ++ show (length nested)
      ++ " under $AND and $OR, " ++ show (length plain) ++ " by the id alone")
    putStrLn . ("probe: haskell JSON " ++) =<< jsonifyCompact =<< jo [("note", VNoval), ("title", Str "x")]
    pure True

  runTest c "call.test_mode_finds_a_record_that_was_given_a_name_without_a_value" $ do
    sdk <- seeded ["id"] [("m1", [("title", Str "one")])]
    made <- ident =<< call sdk eCreate [("title", Str "new"), ("note", VNoval)]
    _ <- call sdk eUpdate [("id", Str "m1"), ("title", VNoval), ("note", Str "kept")]
    found <- forM [made, "m1"] $ \moon -> title sdk [("id", Str moon)]
    pure (found == ["new", "one"])

  runTest c "call.test_mode_finds_a_record_created_for_an_entity_nothing_seeded" $ do
    own <- forM ["load", "remove"] $ \action -> (,) action . (: []) <$> pointAt ["moon", "{id}"] [] Nothing
    all' <- forM ["create", "list"] $ \action -> (,) action . (: []) <$> pointAt ["moon"] [] Nothing
    none <- emptyMap
    planets <- jo . (: []) . (,) "p1" =<< emptyMap
    seeds <- sequence [emptyMap, jo [("entity", none)], jo . (: []) . (,) "entity" =<< jo [("zzplanet", planets)]]
    found <- forM seeds $ \seed -> do
      sdk <- mockOver (own ++ all') seed
      moon <- ident =<< call sdk eCreate [("title", Str "new")]
      loaded <- title sdk [("id", Str moon)]
      listed <- mapM ident =<< call sdk eList []
      _ <- call sdk eRemove [("id", Str moon)]
      left <- call sdk eList []
      pure (loaded == "new" && listed == [moon] && null left)
    pure (and found)

  runTest c "call.test_mode_acts_by_an_action_on_the_record_its_id_names" $ do
    own <- forM ["load", "list", "create", "update", "remove"] $ \action ->
      (,) action <$> sequence
        [pointAt ["moon", "{id}", "lend"] ["reader"] (Just "lend"), pointAt ["moon", "{id}"] [] Nothing]
    sdk <- mockOf own [("m1", [("title", Str "one")]), ("m2", [])]
    let lent more = [("id", Str "m1"), ("reader", Str "ann"), ("$action", Str "lend")] ++ more
        names ent = eDataGet ent >>= fmap sort . keysof
    loaded <- title sdk (lent [])
    listed <- mapM ident =<< call sdk eList (lent [])
    updated <- names =<< call sdk eUpdate (lent [])
    made <- names =<< call sdk eCreate (lent [("page", VNum 7)])
    _ <- call sdk eRemove (lent [])
    left <- title sdk [("id", Str "m1")]
    pure (loaded == "one" && listed == ["m1"] && updated == ["id", "reader", "title"]
      && made == ["id", "page", "reader", "title"] && left == "one")

  runTest c "call.test_mode_keeps_what_a_seed_says_of_its_route" $ do
    sdk <- seeded ["moon_id"]
      [ ("m1", [("title", Str "one")]), ("m2", [("moon_id", Str "own"), ("title", Str "two")]) ]
    found <- forM ["m1", "own", "m2"] $ \moon -> title sdk [("moon_id", Str moon)]
    pure (found == ["one", "two", "missed"])

  runTest c "call.test_mode_keeps_what_a_seed_says_beside_the_id" $ do
    sdk <- seeded ["planet_id", "id", "filename"]
      [ ("m1", [("planet_id", Str "p1"), ("filename", Str "one.txt"), ("title", Str "one")])
      , ("m2", [("planet_id", Str "p2"), ("title", Str "two")]) ]
    found <- forM [("m1", "p1", "one.txt"), ("m1", "p1", "m1"), ("m2", "p2", "m2")] $
      \(moon, planet, filename) ->
        title sdk [("id", Str moon), ("planet_id", Str planet), ("filename", Str filename)]
    pure (found == ["one", "missed", "two"])

  runTest c "call.test_mode_compares_a_call_with_the_route_it_takes" $ do
    sdk <- orbiting
    listed <- mapM ident =<< call sdk eList [("planet_id", Str "b")]
    loaded <- ident =<< call sdk eLoad [("planet_id", Str "c")]
    updated <- ident =<< call sdk eUpdate [("planet_id", Str "b"), ("title", Str "new")]
    _ <- call sdk eRemove [("planet_id", Str "b")]
    left <- mapM ident =<< call sdk eList []
    pure (listed == ["m2", "m3"] && [loaded, updated] == ["m3", "m2"] && left == ["m1", "m3"])

  runTest c "call.test_mode_counts_a_parameter_the_entity_holds_as_given" $ do
    sdk <- orbiting
    ent <- F.makeEntity sdk "zzmoon" VNoval
    writeIORef (eMatch ent) =<< jo [("planet_id", Str "b")]
    match <- emptyMap
    loaded <- ident =<< eLoad ent match =<< emptyMap
    pure (loaded == "m2")

  runTest c "call.test_mode_rules_no_record_out_for_the_route_of_an_action" $ do
    sdk <- orbiting
    listed <- mapM ident =<< call sdk eList [("$action", Str "recent"), ("planet_id", Str "b")]
    pure (listed == ["m1", "m2", "m3"])

onePath :: Counters -> IO ()
onePath c = do
  let ops = [("load", eLoad), ("create", eCreate), ("update", eUpdate), ("patch", ePatch), ("remove", eRemove)]
      nothing = const (pure ())
      sameNode a b = case (a, b) of (VMap x, VMap y) -> x == y; _ -> False

  forM_ ops $ \(action, run) ->
    runAction c ("call.one_path_a_" ++ action ++ "_reads_its_answer_once_and_holds_the_record_itself") $ do
      (ent, _, asked, seen) <- moonOf action [] nothing
      given <- moonRecord
      _ <- run ent given =<< emptyMap
      count <- readIORef asked
      ensure (count == 1) ("the answer was read " ++ show count ++ " times")
      result <- maybe (pure VNoval) (readIORef . cResult) =<< readIORef seen
      told <- flip getp "items" =<< getp result "body"
      held <- readIORef (eData ent)
      ensure (sameNode told held) "the entity holds a copy"

  forM_ [op | op@(action, _) <- ops, action `notElem` ["load", "remove"]] $ \(action, run) ->
    runAction c ("call.one_path_a_" ++ action ++ "_sends_a_body_of_its_own") $ do
      (ent, sent, _, _) <- moonOf action [] spoil
      given <- moonRecord
      _ <- run ent given =<< emptyMap
      bodies <- mapM fromText =<< readIORef sent
      want <- moonRecord
      sameAs "the data of the caller" want given
      spoil want
      ensure (length bodies == 1) (show (length bodies) ++ " requests")
      mapM_ (sameAs "the body" want) bodies

  runAction c "call.one_path_an_entity_gives_and_takes_copies_of_its_data" $ do
    (ent, _, _, _) <- moonOf "load" [] nothing
    given <- moonRecord
    want <- moonRecord
    eDataSet ent given
    spoil given
    sameAs "the data, once what it was given is changed" want =<< eDataGet ent
    spoil =<< eDataGet ent
    sameAs "the data, once what it gave is changed" want =<< eDataGet ent

  forM_ [True, False] $ \on ->
    runAction c ("call.one_path_the_explain_record_holds_data_of_its_own_with_clean_" ++ (if on then "on" else "off")) $ do
      clean <- jo [("active", VBool on)]
      (ent, _, _, _) <- moonOf "load" [("clean", clean)] nothing
      match <- emptyMap
      explain <- emptyMap
      _ <- eLoad ent match =<< jo [("explain", explain)]
      result <- getp explain "result"
      want <- moonRecord
      forM_ [flip getp "items" =<< getp result "body", getp result "resdata"] $ \part -> do
        shown <- part
        sameAs "the explain record" want shown
        spoil shown
      sameAs "the data of the entity" want =<< eDataGet ent
