-- How construction treats a client's credential, as this SDK's config
-- describes it: a client built outside test mode with none of it, or only
-- part of it where the project requires it, is refused; otherwise it is
-- created, and its one request carries what it was given.

module TConstruction (tests) where

import Control.Exception (try)
import Control.Monad (forM, forM_, unless, when)
import Data.Char (toLower)
import Data.IORef
import Data.List (intercalate, isInfixOf)

import VoxgigStruct (Value (..), emptyMap, keysof, listItems, vint)
import SdkTypes
import SdkHelpers
import qualified SdkClient as C
import qualified SdkFeatures as F
import SdkConfig (makeConfig)
import Testutil

-- A base of its own, so no server variable is needed.
keylessBase :: String
keylessBase = "https://keyless.example.test"

type Sent = IORef [(String, [(String, String)])]

names :: Value -> IO [String]
names v = do xs <- listItems v; pure [s | VStr s <- xs]

valueOf :: String -> String
valueOf name = if "secret" == name then "s1" else "k1"

ensure :: Bool -> String -> IO ()
ensure ok msg = unless ok (ioError (userError msg))

answer :: Int -> String -> IO Value
answer status text = do
  hm <- jo [("content-type", VStr "application/json")]
  jo [ ("status", vint status), ("statusText", VStr text), ("headers", hm)
     , ("body", VStr "{}"), ("json", VFunc (\_ _ _ _ -> emptyMap)) ]

optionsWith :: Sent -> [(String, Value)] -> IO Value
optionsWith sent extra = do
  let fetch = VFunc (\_ args _ _ -> do
        xs <- listItems args
        let (url, fd) = case xs of (VStr u : d : _) -> (u, d); _ -> ("", VNoval)
        hv <- case fd of VMap _ -> getp fd "headers"; _ -> pure VNoval
        hs <- case hv of
          VMap _ -> do
            ks <- keysof hv
            concat <$> forM ks (\k -> do
              v <- getp hv k
              pure (case v of VStr s -> [(map toLower k, s)]; _ -> []))
          _ -> pure []
        modifyIORef sent (++ [(url, hs)])
        answer 200 "OK")
  sys <- jo [("fetch", fetch)]
  jo ([("base", VStr keylessBase), ("system", sys)] ++ extra)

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
  fa <- jo [("path", VStr "/keyless"), ("method", VStr "GET")]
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
  inV <- getpathS cfg "options.auth.in"
  nameV <- getpathS cfg "options.auth.name"
  pure ( case inV of VStr s | not (null s) -> map toLower s; _ -> "header"
       , case nameV of VStr s -> s; _ -> "" )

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
  keyed <- or <$> forM ["apikey", "secret"] (\n -> do
    v <- getpathS cfg ("options." ++ n)
    pure (case v of VStr s -> not (null s); _ -> False))
  authV <- getpathS cfg "options.auth"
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
          ensure ("(\"auth\", VNull)" `isInfixOf` msg) msg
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
  opts <- optionsWith sent [(n, VStr (valueOf n)) | n <- given]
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
  let set = if null credential then ["apikey"] else credential
  opts <- optionsWith sent [(n, VStr (valueOf n)) | n <- set]
  req <- oneRequest sent opts
  what <- carried cfg req
  ensure (not (null what)) ("no credential was sent: " ++ show req)
  putStrLn ("keyed: " ++ intercalate ", " set ++ " set, sent 1 request with " ++ what)
