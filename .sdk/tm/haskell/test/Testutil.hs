-- Minimal SDK test harness: a shared Counters record accumulates pass/fail;
-- `runTest` executes an IO Bool assertion (exceptions count as failures);
-- `check` records a pure boolean. A final `summary` prints counts and exits
-- non-zero on any failure.

{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE PatternSynonyms #-}

module Testutil where

import Control.Exception (SomeException, evaluate, fromException, try)
import Control.Monad (forM_, when)
import Data.IORef
import Data.List (isPrefixOf, maximumBy, sortBy)
import Data.Maybe (catMaybes, isJust)
import Data.Ord (Down (..), comparing)
import System.Exit (exitFailure)
import qualified Data.Text.IO as TIO
import System.IO (IOMode (ReadMode), hGetContents, hSetEncoding, utf8, withFile)

import VoxgigStruct (Value (..), pattern Str, clone, delprop, emptyMap, getpropRaw, keysof, listItems, mkList)
import SdkHelpers (OptionEntry (..), errCode, errMsg, getp, getpathS, jo, setp)
import SdkTypes (Client (..), Context (..), Feature (..), SdkException (..))
import SdkConfig (makeConfig)
import SdkJson (jsonRead)
import SdkOption (optionEntries, optionEntry, placeAt, splitPath, walkKeys)
import SdkRuntime (featureAddUtil)
import SdkSchema (optSpec)
import qualified SdkClient as C

-- The options given, plus each option the config's credential list names
-- that they leave out, set to `value`; where the generator sets them.
withCredential :: String -> [(String, Value)] -> IO [(String, Value)]
withCredential value opts = do
  credV <- flip getp "credential" =<< makeConfig
  names <- case credV of VList _ -> listItems credV; _ -> pure []
  pure (opts ++ [(at, Str value) | Str n <- names, let at = homeOf n, at `notElem` map fst opts])

-- ---- options where this SDK's model sets them ----

-- Each option the model sets elsewhere than the generator: from where to
-- where, or back; deepest first.
moves :: Bool -> [(String, String)]
moves toPath = sortBy (comparing (Down . length . splitPath . fst))
  [ if toPath then (home, oePath e) else (oePath e, home) | e <- optionEntries, Just home <- [oeHome e] ]

renamed :: String -> [(String, String)] -> String
renamed path ms = case [m | m@(from, _) <- ms, path == from || (from ++ ".") `isPrefixOf` path] of
  [] -> path
  found -> let (from, to) = maximumBy (comparing (length . fst)) (reverse found)
           in to ++ drop (length from) path

-- Where this SDK's model sets what the generator sets at a path, and back.
pathOf, homeOf :: String -> String
pathOf path = renamed path (moves True)
homeOf path = renamed path (moves False)

-- The value at a path, removed with every map that held only it; null is a value.
takeAt :: Value -> [String] -> IO (Maybe Value)
takeAt node@(VMap _) [key] = do
  v <- getpropRaw node key
  case v of
    VNoval -> pure Nothing
    _ -> do _ <- delprop node (Str key); pure (Just v)
takeAt node@(VMap _) (key : rest) = do
  next <- getpropRaw node key
  case next of
    VMap _ -> do
      found <- takeAt next rest
      emptied <- null <$> keysof next
      when (emptied && isJust found) (() <$ delprop node (Str key))
      pure found
    _ -> pure Nothing
takeAt _ _ = pure Nothing

-- Sets a value at a path; a map merges into a map already there, which wins.
putAt :: Value -> [String] -> Value -> IO ()
putAt node@(VMap _) [key] v = do
  here <- getpropRaw node key
  merged <- case (here, v) of
    (VMap _, VMap _) -> do
      m <- emptyMap
      forM_ [v, here] (\src -> keysof src >>= mapM_ (\k -> getpropRaw src k >>= setp m k))
      pure m
    _ -> pure v
  setp node key merged
putAt node@(VMap _) (key : rest) v = do
  cur <- getpropRaw node key
  next <- case cur of
    VMap _ -> pure cur
    _ -> do m <- emptyMap; setp node key m; pure m
  putAt next rest v
putAt _ _ _ = pure ()

-- Deepest first, each value leaves the maps it emptied and merges into a map
-- already at its new path. A feature list is moved as the map it names.
moved :: Value -> [(String, String)] -> IO Value
moved opts@(VMap _) ms@(_ : _) = do
  out <- clone opts
  listed <- getpropRaw out "feature"
  items <- case listed of VList _ -> Just <$> listItems listed; _ -> pure Nothing
  let nameOf item = case item of
        VMap _ -> do n <- getpropRaw item "name"; pure (case n of Str s -> Just s; _ -> Nothing)
        _ -> pure Nothing
  forM_ items $ \list -> do
    fmap' <- emptyMap
    forM_ list $ \item -> nameOf item >>= mapM_ (\name -> do
      rest <- clone item
      _ <- delprop rest (Str "name")
      setp fmap' name rest)
    setp out "feature" fmap'
  forM_ ms $ \(from, to) -> takeAt out (splitPath from) >>= mapM_ (putAt out (splitPath to))
  forM_ items $ \list -> do
    fm <- getpropRaw out "feature"
    fmap' <- case fm of VMap _ -> pure fm; _ -> emptyMap
    let held name = do
          item <- jo [("name", Str name)]
          given <- getpropRaw fmap' name
          case given of
            VMap _ -> keysof given >>= mapM_ (\k -> getpropRaw given k >>= setp item k)
            _ -> pure ()
          pure item
    names <- catMaybes <$> mapM nameOf list
    kept <- mapM (\item -> nameOf item >>= maybe (pure item) held) list
    others <- filter (`notElem` names) <$> keysof fmap'
    rest <- mapM held others
    setp out "feature" =<< mkList (kept ++ rest)
  pure out
moved opts _ = pure opts

-- Options a test writes where the generator sets them, at this SDK's model paths.
atPath :: Value -> IO Value
atPath opts = moved opts (moves True)

-- Options this SDK hands back, where the generator sets them.
atHome :: Value -> IO Value
atHome opts = moved opts (moves False)

-- Each option the model requires, where these options leave it unset, set to
-- a value its spec takes: the suite's live clients are not what the refusal
-- is about, and the construction test pins it. Where the options switch off
-- the map that holds it, as `auth: null` does, nothing can set it, and the
-- client is put in test mode instead, which no requirement binds.
withRequired :: Value -> IO Value
withRequired opts = do
  out <- case opts of VMap _ -> clone opts; _ -> emptyMap
  spec <- optSpec
  forM_ [e | e <- optionEntries, oeRequired e] $ \e -> do
    v <- walkKeys out (oeKeys e)
    let unset = case v of VNoval -> True; VNull -> True; Str "" -> True; _ -> False
        keys = oeKeys e
    held <- mapM (\n -> walkKeys out (take n keys)) [1 .. length keys - 1]
    let switchedOff = not (null [() | VNull <- held])
    when unset $ if switchedOff
      then placeAt out (oeKeys (optionEntry "test.active")) (VBool True)
      else do
        typed <- walkKeys spec keys
        placeAt out keys (case typed of
          VNum _ -> VNum 1
          VBool _ -> VBool True
          Str t | "`$NUMBER`" == t || "`$INTEGER`" == t -> VNum 1
                | "`$BOOLEAN`" == t -> VBool True
          _ -> Str "required")
  pure out

-- A live client of options a test writes where the generator sets them.
newSdkAt :: Value -> IO Client
newSdkAt opts = C.newSdk =<< withRequired =<< atPath opts

-- A test client of options a test writes where the generator sets them.
testSdkAt :: Value -> Value -> IO Client
testSdkAt testopts sdkopts = C.testSdk testopts =<< atPath sdkopts

-- A client with features of a test's own. This SDK has no option that
-- carries one, so each active one joins after construction, at the end of
-- its features, as the constructor adds those its options switch on.
extendedClient :: Value -> [Feature] -> IO Client
extendedClient opts extra = do
  sdk <- newSdkAt opts
  root <- readIORef (clRootctx sdk)
  forM_ extra $ \f -> do
    on <- readIORef (fActive f)
    when on (mapM_ (`featureAddUtil` f) root)
  pure sdk

-- A context steered by options of a test's own: they replace its options and
-- its table, so each option it reads comes from them, at this SDK's paths.
ownOptions :: Context -> Value -> IO ()
ownOptions ctx given = do
  placed <- atPath given
  writeIORef (cOptions ctx) placed
  writeIORef (cOptable ctx) Nothing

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

-- A JSON file read as UTF-8 text.
readJson :: FilePath -> IO Value
readJson path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8
  TIO.hGetContents h >>= jsonRead

-- Load an entity fixture (../.sdk/test/entity/<name>/<Name>TestData.json).
loadFixture :: String -> IO Value
loadFixture entName = do
  -- The fixture DIRECTORY is the snake_case entity name (create_result), so a
  -- plain lowercase of the CamelCase entName (createresult) misses the
  -- underscores for multi-word entities. Convert CamelCase -> snake_case.
  let lname = camelToSnake entName
  readJson ("../.sdk/test/entity/" ++ lname ++ "/" ++ entName ++ "TestData.json")
  where
    toLowerCh ch = if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch
    camelToSnake [] = []
    camelToSnake (c0 : rest) = toLowerCh c0 : go rest
    go [] = []
    go (c : cs)
      | c >= 'A' && c <= 'Z' = '_' : toLowerCh c : go cs
      | otherwise = c : go cs

-- The first new-ref data map for an entity (fixture.new.<entity>.<ref0>).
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
