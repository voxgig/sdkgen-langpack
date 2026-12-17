-- How construction treats a client's credential, as this SDK's config
-- describes it: a client built outside test mode with none of it, or only
-- part of it where the project requires it, is refused; otherwise it is
-- created, and its one request carries what it was given. Then the options
-- the model moved, retired or requires, and what a write into the options a
-- caller can reach does to a request: nothing.

{-# LANGUAGE PatternSynonyms #-}
module TConstruction (tests) where

import Control.Exception (throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Char (toLower, toUpper)
import Data.IORef
import Data.List (intercalate, isInfixOf, isPrefixOf)

import VoxgigStruct (Value (..), pattern Str, emptyList, emptyMap, isNoval, keysof, listItems, vint)
import SdkTypes
import SdkHelpers
import SdkRuntime (clientOptionsMap, makeContextImpl, makeRequestUtil, makeResponseUtil, makeSpecUtil)
import SdkOption (optionEntries, optionEntry, optionPath, placeAt, splitPath, walkKeys)
import qualified SdkClient as C
import qualified SdkFeatures as F
import SdkConfig (makeConfig)
import Testutil

-- A base of its own, so no server variable is needed.
keylessBase :: String
keylessBase = "https://keyless.example.test"

type Sent = IORef [(String, [(String, String)])]

names :: Value -> IO [String]
names v = do xs <- listItems v; pure [s | Str s <- xs]

valueOf :: String -> String
valueOf name = if optionPath "password" == name then "s1" else "k1"

ensure :: Bool -> String -> IO ()
ensure ok msg = unless ok (ioError (userError msg))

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

optionsWith :: Sent -> [(String, Value)] -> IO Value
optionsWith sent extra = do
  let fetch = VFunc (\_ args _ _ -> do
        req <- transported args
        modifyIORef sent (++ [req])
        answer 200 "OK")
  sys <- jo [("fetch", fetch)]
  withRequired =<< atPath =<< jo ([("base", Str keylessBase), ("system", sys)] ++ extra)

-- The refusal's code and message, or Nothing where the client was created.
refusal :: Value -> IO (Maybe (String, String))
refusal opts = do
  r <- try (C.newSdk opts) :: IO (Either SdkException Client)
  case r of
    Right _ -> pure Nothing
    Left (SdkException e) -> do
      code <- errCode e
      msg <- errMsg e
      pure (Just (code, msg))

oneRequest :: Sent -> Value -> IO (String, [(String, String)])
oneRequest sent opts = do
  cl <- C.newSdk opts
  fa <- jo [("path", Str "/keyless"), ("method", Str "GET")]
  res <- F.direct cl fa
  okv <- getp res "ok"
  errv <- getp res "err"
  emsg <- case errv of VMap _ -> errMsg errv; _ -> pure (vstring errv)
  ensure (isTrueV okv) ("the request failed: " ++ emsg)
  reqs <- readIORef sent
  ensure (1 == length reqs) ("requests: " ++ show (length reqs))
  pure (head reqs)

-- Where the scheme puts the credential, and under which name.
placement :: Value -> IO (String, String)
placement cfg = do
  inV <- configAt cfg "auth.in"
  nameV <- configAt cfg "auth.name"
  pure ( case inV of Str s | not (null s) -> map toLower s; _ -> "header"
       , case nameV of Str s -> s; _ -> "" )

-- An option's default in the config, at the path the model gives it.
configAt :: Value -> String -> IO Value
configAt cfg oid = do
  opts <- getp cfg "options"
  walkKeys opts (splitPath (optionPath oid))

queryParam :: String -> String -> Maybe String
queryParam name url = case break (== '?') url of
  (_, '?' : q) -> lookup name
    [(k, drop 1 v) | p <- words (map (\ch -> if '&' == ch then ' ' else ch) q), let (k, v) = break (== '=') p]
  _ -> Nothing

carriesNone :: Value -> (String, [(String, String)]) -> IO ()
carriesNone cfg (url, hs) = do
  (place, given) <- placement cfg
  let seen = show (url, hs)
      scheme v = takeWhile (/= ' ') (map toLower v)
  forM_ (["authorization", "cookie"] ++ [map toLower given | "header" == place, not (null given)])
    (\h -> ensure (Nothing == lookup h hs) (h ++ " was sent: " ++ seen))
  ensure (not (any (\(_, v) -> scheme v `elem` ["basic", "bearer"]) hs))
    ("a credential header was sent: " ++ seen)
  when ("query" == place && not (null given)) $
    ensure (Nothing == queryParam given url) ("the credential parameter was sent: " ++ seen)

carried :: Value -> (String, [(String, String)]) -> IO String
carried cfg (url, hs) = do
  (place, given) <- placement cfg
  pure $ if "query" == place
    then maybe "" (\v -> given ++ "=" ++ v ++ " in the query") (queryParam given url)
    else
      let name = if "cookie" == place then "cookie"
                 else if null given then "authorization" else map toLower given
      in maybe "" (\v -> name ++ ": " ++ v) (lookup name hs)

tests :: Counters -> IO ()
tests c = do
  cfg <- makeConfig
  credential <- names =<< getp cfg "credential"
  keyed <- or <$> forM ["apikey", "password"] (\n -> do
    v <- configAt cfg n
    pure (case v of Str s -> not (null s); _ -> False))
  needs <- names =<< getp cfg "needs"
  authV <- configAt cfg "auth"
  if keyed
    then putStrLn "keyless: skipped, this SDK's config sets a credential"
    else do
      runAction c "construction.keyless" (keyless cfg credential)
      runAction c "construction.auth_null" (authNull cfg)
      if 1 < length credential
        then runAction c "construction.partly_set" (partlySet credential)
        else putStrLn "keyless: partly set skipped, the config names fewer than two options"
      case authV of
        VMap _ -> runAction c "construction.keyed" (keyedClient cfg credential)
        _ -> putStrLn "keyed: skipped, this SDK's config declares no auth"
      runAction c "construction.keyless_401" (keyless401 cfg credential needs)
  runAction c "construction.option_refusals" optionRefusals
  runAction c "construction.option_writes" optionWrites

-- `auth: null` as a caller passes it, at the path the model gives auth.
authOff :: String
authOff = case splitPath (optionPath "auth") of
  (key : rest) -> "(" ++ show key ++ ", " ++ foldr (\k inner -> "{" ++ show k ++ ": " ++ inner ++ "}") "VNull" rest ++ ")"
  [] -> "VNull"

keyless :: Value -> [String] -> IO ()
keyless cfg credential = do
  sent <- newIORef []
  opts <- optionsWith sent []
  if not (null credential)
    then do
      r <- refusal opts
      case r of
        Nothing -> ioError (userError "a client with no credential was created")
        Just (code, msg) -> do
          ensure ("auth_required" == code) (code ++ ": " ++ msg)
          forM_ credential (\n -> ensure (n `isInfixOf` msg) (n ++ ": " ++ msg))
          ensure (authOff `isInfixOf` msg) msg
      count <- length <$> readIORef sent
      ensure (0 == count) "a request was sent"
      putStrLn ("keyless: refused without " ++ intercalate ", " credential)
    else do
      carriesNone cfg =<< oneRequest sent opts
      putStrLn "keyless: sent 1 request, no credential"

authNull :: Value -> IO ()
authNull cfg = do
  sent <- newIORef []
  opts <- optionsWith sent [("auth", VNull)]
  carriesNone cfg =<< oneRequest sent opts
  putStrLn "keyless: with auth null, sent 1 request, no credential"

partlySet :: [String] -> IO ()
partlySet credential = forM_ credential $ \missing -> do
  sent <- newIORef []
  let given = filter (/= missing) credential
  opts <- optionsWith sent [(homeOf n, Str (valueOf n)) | n <- given]
  r <- refusal opts
  case r of
    Nothing -> ioError (userError ("a client without " ++ missing ++ " was created"))
    Just (code, msg) -> do
      ensure ("auth_required" == code) (code ++ ": " ++ msg)
      ensure (("set the " ++ missing ++ " option,") `isInfixOf` msg) msg
  count <- length <$> readIORef sent
  ensure (0 == count) "a request was sent"
  putStrLn ("keyless: refused without " ++ missing ++ ", given " ++ intercalate ", " given)

keyedClient :: Value -> [String] -> IO ()
keyedClient cfg credential = do
  sent <- newIORef []
  let set = if null credential then [optionPath "apikey"] else credential
  opts <- optionsWith sent [(homeOf n, Str (valueOf n)) | n <- set]
  req <- oneRequest sent opts
  what <- carried cfg req
  ensure (not (null what)) ("no credential was sent: " ++ show req)
  putStrLn ("keyed: " ++ intercalate ", " set ++ " set, sent 1 request with " ++ what)

-- The keyless client's request answered 401, through the steps an operation
-- takes from its point to its response: the error names the options the
-- scheme takes that the client has not set, and only those. With auth
-- switched off it says that, and with a credential it reads as it always has.
keyless401 :: Value -> [String] -> [String] -> IO ()
keyless401 cfg credential needs = do
  lastSent <- newIORef ([] :: [(String, String)])
  let respond extra = do
        let fetch = VFunc (\_ args _ _ -> do
              (_, hs) <- transported args
              writeIORef lastSent hs
              answer 401 "Unauthorized")
        sys <- jo [("fetch", fetch)]
        cl <- newSdkAt =<< jo ([("base", Str keylessBase), ("system", sys)] ++ extra)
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

  when (null credential) $ do
    got <- respond []
    expect got (if null needs then bare else bare ++ unset needs)
    putStrLn ("keyless: 401 names " ++ (if null needs then "no option" else intercalate " and " needs))
    when (1 < length needs) $ do
      let set = drop 1 needs
      partly <- respond [(homeOf n, Str "k1") | n <- set]
      expect partly (bare ++ unset (take 1 needs))
      putStrLn ("keyless: 401 with " ++ intercalate " and " set ++ " set names " ++ head needs)
  unless (null needs) $ do
    got <- respond [("auth", VNull)]
    expect got (bare ++ ": auth is switched off for this client")
    putStrLn "keyless: 401 with auth off says so"
  keyedGot <- respond [(homeOf n, Str "k1") | n <- if null needs then [optionPath "apikey"] else needs]
  expect keyedGot bare
  putStrLn ("keyless: 401 with a credential reads " ++ keyedGot)

  -- The caller's own header under the scheme's name, its first letter upper
  -- case: where it went out, the refusal names no option.
  when (null credential) $ do
    (place, name) <- placement cfg
    let lower = map toLower (if null name then (if null needs then "" else "authorization") else name)
    if "header" /= place || null lower
      then putStrLn "keyless: 401 with the caller's own header: none, the scheme places no header"
      else do
        let own = toUpper (head lower) : tail lower
        outcomes <- forM [[], [("auth", VNull)]] $ \off -> do
          hm <- jo [(own, Str "OWN01")]
          said <- respond (("headers", hm) : off)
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

-- Each option the model moved, retired or requires: set where it was, set at
-- all, or left unset, construction is refused, naming where it is set now.
optionRefusals :: IO ()
optionRefusals = do
  let off = atPath =<< jo [("auth", VNull)]
      refusalOf given = do
        r <- try (C.newSdk given) :: IO (Either SdkException Client)
        case r of
          Right _ -> pure Nothing
          Left (SdkException e) -> do code <- errCode e; msg <- errMsg e; pure (Just (code, msg))
      refused given code wording = do
        r <- refusalOf given
        case r of
          Nothing -> ioError (userError ("options: no " ++ code ++ " error"))
          Just (got, msg) -> do
            ensure (code == got) ("options: the refusal " ++ got ++ ": " ++ msg)
            forM_ wording (\w -> ensure (w `isInfixOf` msg) ("options: the refusal names " ++ w ++ ": " ++ msg))
      earlier = [(at, oePath e) | e <- optionEntries, at <- oeWas e]
  movedN <- fmap sum $ forM optionEntries $ \e -> do
    forM_ (oeWas e) $ \was -> do
      given <- off
      placeAt given (splitPath was) (Str "x")
      r <- refusalOf given
      case r of
        Nothing -> ioError (userError ("options: the " ++ was ++ " option was taken where it was"))
        Just (code, msg) -> do
          ensure ("option_moved" == code) ("options: " ++ was ++ ": " ++ code ++ ": " ++ msg)
          -- A path beneath another moved option is refused at the outer one.
          case [at | (at, now) <- earlier, ("the " ++ at ++ " option has moved: set " ++ now ++ " instead") `isInfixOf` msg] of
            (at : _) -> ensure (was == at || (at ++ ".") `isPrefixOf` was) ("options: " ++ was ++ ": " ++ msg)
            [] -> ioError (userError ("options: " ++ was ++ ": " ++ msg))
    pure (length (oeWas e))
  retiredN <- fmap sum $ forM optionEntries $ \e -> case oeRetired e of
    Just reason -> do
      given <- off
      placeAt given (oeKeys e) (Str "x")
      refused given "option_retired"
        ["the " ++ oePath e ++ " option is retired" ++ (if null reason then "" else ": " ++ reason)]
      pure (1 :: Int)
    Nothing -> pure 0
  let required = [e | e <- optionEntries, oeRequired e]
  case required of
    (first : _) -> do
      refused' <- off
      refused refused' "option_required" ["the " ++ oePath first ++ " option is required"]
      _ <- C.testSdk VNoval =<< off
      pure ()
    [] -> pure ()
  putStrLn ("options: refused " ++ show movedN ++ " moved, " ++ show retiredN ++ " retired, "
    ++ show (length required) ++ " required")

-- What a caller can write into: the client's options and its root context's,
-- at any depth, or a new map in their place. None of it reaches a request or
-- clientOptionsMap.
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
  forM_ holders $ \(holder, holding) -> forM_ writes $ \(write, at) -> do
    let label = "options: " ++ holder ++ ", " ++ write
    kept <- jo [("x-kept", Str "kept")]
    sys <- jo [("fetch", fetch)]
    cl <- newSdkAt =<< jo [("auth", VNull), ("base", Str before), ("headers", kept), ("system", sys)]
    ref <- holding cl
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
    ensure (Nothing == lookup "x-written" headers) (label ++ ": a header written in was sent")
    read' <- atHome =<< clientOptionsMap cl
    base <- getp read' "base"
    ensure (before == text base) (label ++ ": clientOptionsMap reads the base " ++ text base)
    hs <- getp read' "headers"
    written <- case hs of VMap _ -> getp hs "x-written"; _ -> pure VNoval
    ensure (isNoval written) (label ++ ": clientOptionsMap reads a header written in")
  putStrLn "options: 3 writes into the client's options and 3 into the root context's, no request changed"
