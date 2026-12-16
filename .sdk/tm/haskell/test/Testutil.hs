-- Minimal SDK test harness: a shared Counters record accumulates pass/fail;
-- `runTest` executes an IO Bool assertion (exceptions count as failures);
-- `check` records a pure boolean. A final `summary` prints counts and exits
-- non-zero on any failure.

{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE PatternSynonyms #-}

module Testutil where

import Control.Exception (SomeException, evaluate, fromException, try)
import Data.IORef
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents, hSetEncoding, utf8, withFile)

import VoxgigStruct (Value (..), pattern Str, clone, emptyMap, keysof, listItems)
import SdkHelpers (errCode, errMsg, getp, getpathS)
import SdkJson (jsonRead)
import SdkTypes (SdkException (..))
import SdkConfig (sharedConfig)

-- The options given, plus each option the config's credential list names
-- that they leave out, set to `value`.
withCredential :: String -> [(String, Value)] -> IO [(String, Value)]
withCredential value opts = do
  credV <- getp sharedConfig "credential"
  names <- case credV of VList _ -> listItems credV; _ -> pure []
  pure (opts ++ [(n, Str value) | Str n <- names, n `notElem` map fst opts])

data Counters = Counters
  { npass    :: IORef Int
  , nfail    :: IORef Int
  , failures :: IORef [String]
  }

-- A file's text decoded as UTF-8: readFile decodes with the locale's
-- encoding, which cannot read the generated docs under a C or POSIX locale.
readUtf8 :: FilePath -> IO String
readUtf8 path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8
  s <- hGetContents h
  _ <- evaluate (length s)
  pure s

-- An entity's test data, ../.sdk/test/entity/<name>/<Name>TestData.json, where
-- <name> is the snake_case of the CamelCase <Name>.
loadFixture :: String -> IO Value
loadFixture entName = do
  raw <- readUtf8 ("../.sdk/test/entity/" ++ camelToSnake entName ++ "/" ++ entName ++ "TestData.json")
  jsonRead raw
  where
    toLowerCh ch = if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch
    camelToSnake [] = []
    camelToSnake (c0 : rest) = toLowerCh c0 : go rest
    go [] = []
    go (c : cs)
      | c >= 'A' && c <= 'Z' = '_' : toLowerCh c : go cs
      | otherwise = c : go cs

-- A copy of the first new record a fixture holds for an entity
-- (fixture.new.<entity>.<ref0>), or an empty map.
newRefData :: Value -> String -> IO Value
newRefData fixture entName = do
  newEnts <- getpathS fixture ("new." ++ entName)
  refs <- keysof newEnts
  case refs of
    [] -> emptyMap
    (r0 : _) -> do d <- getp newEnts r0; clone d

newCounters :: IO Counters
newCounters = Counters <$> newIORef 0 <*> newIORef 0 <*> newIORef []

recordPass :: Counters -> IO ()
recordPass c = modifyIORef' (npass c) (+ 1)

recordFail :: Counters -> String -> IO ()
recordFail c msg = do modifyIORef' (nfail c) (+ 1); modifyIORef' (failures c) (++ ["FAIL " ++ msg])

-- Record a pure boolean assertion.
check :: Counters -> String -> Bool -> IO ()
check c name ok = if ok then recordPass c else recordFail c name

-- The first line of what an exception says. An SdkException's Show cannot read
-- the error it carries, so its code and message stand in.
failureText :: SomeException -> IO String
failureText e = firstLine <$> case fromException e of
  Just (SdkException v) -> do code <- errCode v; msg <- errMsg v; pure (code ++ ": " ++ msg)
  Nothing -> pure (show e)
  where firstLine s = case lines s of (l : _) -> l; [] -> s

-- Run an IO Bool assertion; an exception (or False) is a failure.
runTest :: Counters -> String -> IO Bool -> IO ()
runTest c name act = do
  r <- try act :: IO (Either SomeException Bool)
  case r of
    Right True -> recordPass c
    Right False -> recordFail c (name ++ " (assertion false)")
    Left e -> do t <- failureText e; recordFail c (name ++ " (exception: " ++ t ++ ")")

-- A text that ends inside a string, or inside an escape, is not a document.
-- The reader refuses it and does not return what it had read.
jsonTests :: Counters -> IO ()
jsonTests c =
  runTest c "json.cut_inside_string" $ do
    cut <- mapM (\t -> try (jsonRead t) :: IO (Either SomeException Value))
      ["{\"a\":\"bc", "\"bc\\", "[\"b\\u00"]
    whole <- jsonRead "{\"a\":\"b\\\"c\"}" >>= \v -> getp v "a"
    pure (all (either (const True) (const False)) cut
      && (case whole of Str s -> s == "b\"c"; _ -> False))

-- Run an IO action that raises on failure (used for imperative-style checks).
runAction :: Counters -> String -> IO () -> IO ()
runAction c name act = do
  r <- try act :: IO (Either SomeException ())
  case r of
    Right () -> recordPass c
    Left e -> do t <- failureText e; recordFail c (name ++ " (exception: " ++ t ++ ")")

summary :: Counters -> IO ()
summary c = do
  fs <- readIORef (failures c)
  mapM_ putStrLn fs
  p <- readIORef (npass c)
  f <- readIORef (nfail c)
  putStrLn ("\nSDK PASS " ++ show p ++ "  FAIL " ++ show f)
  if f > 0 then exitFailure else pure ()
