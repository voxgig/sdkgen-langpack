-- Minimal SDK test harness: a shared Counters record accumulates pass/fail;
-- `runTest` executes an IO Bool assertion (exceptions count as failures);
-- `check` records a pure boolean. A final `summary` prints counts and exits
-- non-zero on any failure.

{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE PatternSynonyms #-}

module Testutil where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (SomeException, evaluate, fromException, throwIO, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.Char (isAlphaNum, isSpace, isUpper, toLower, toUpper)
import Data.IORef
import Data.List (dropWhileEnd, elemIndex, isInfixOf, isPrefixOf, maximumBy, nub, sortBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Ord (Down (..), comparing)
import System.Exit (exitFailure)
import qualified Data.Text.IO as TIO
import System.IO (IOMode (ReadMode), hGetContents, hSetEncoding, utf8, withFile)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import VoxgigStruct (Value (..), pattern Str, clone, deepEqual, delprop, emptyMap, getpropRaw, isNoval, isNullish, keysof, listItems, mkList, stringify, vint)
import SdkHelpers (CV (..), OptionEarlier (..), OptionEntry (..), buildCV, errCode, errMsg, getp, getpathS, isTrueV, jo, setp, splitOnChar, vstring)
import SdkTypes (Client (..), Context (..), CtxSpec (..), Entity (..), Feature (..), SdkException (..), defaultCtxSpec)
import SdkConfig (makeConfig)
import SdkFeatures (makeEntity, seedKey)
import SdkJson (jsonRead)
import SdkOption (featurePath, kindOf, optionEntries, optionEntry, placeAt, splitPath, walkKeys)
import SdkRuntime
  ( cleanUtil, featureAddUtil, makeContextImpl, makeRequestUtil, makeResponseUtil, makeSpecUtil, options
  , percentDecode, valueList )
import SdkSchema (optSpec)
import qualified SdkClient as C

-- The options given, plus each option the config's credential list names
-- that they leave out, set to `value`; where the generator sets them.
withCredential :: String -> [(String, Value)] -> IO [(String, Value)]
withCredential value opts = do
  credV <- flip getp "credential" =<< makeConfig
  names <- case credV of VList _ -> listItems credV; _ -> pure []
  filledAt value [n | Str n <- names] opts

-- The options given, with `value` at each of these paths they leave unset,
-- each nested where the generator sets it.
filledAt :: String -> [String] -> [(String, Value)] -> IO [(String, Value)]
filledAt value paths opts = do
  m <- jo opts
  forM_ (map (splitPath . homeOf) paths) $ \keys -> do
    held <- walkKeys m keys
    when (case held of VNoval -> True; VNull -> True; _ -> False) $ placeAt m keys (Str value)
  ks <- keysof m
  mapM (\k -> (,) k <$> getp m k) ks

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

-- ---- the schemes of this SDK, and the options each binds ----

-- The slots a scheme binds, a key or user before a secret.
slotOrder :: [String]
slotOrder = ["key", "token", "user", "id", "pass", "secret"]

-- A scheme's options by slot, the credential's slot first.
slotIds :: Value -> IO [String]
slotIds scheme = do
  slot <- case scheme of VMap _ -> getp scheme "slot"; _ -> pure VNoval
  case slot of
    VMap _ -> do
      ks <- keysof slot
      vals <- mapM (getp slot) (sortOn (\k -> fromMaybe (length slotOrder) (elemIndex k slotOrder)) ks)
      pure [oid | Str oid <- vals]
    _ -> pure []

configSchemes :: IO [Value]
configSchemes = do
  schemes <- flip getp "schemes" =<< makeConfig
  case schemes of VList _ -> listItems schemes; _ -> pure []

-- The sets of schemes a client chooses between, in declared order.
configSets :: IO [Value]
configSets = do
  sets <- flip getp "sets" =<< makeConfig
  case sets of VList _ -> listItems sets; _ -> pure []

setSchemesOf :: Value -> IO [Value]
setSchemesOf set = case set of
  VMap _ -> do
    schemes <- getp set "scheme"
    case schemes of VList _ -> listItems schemes; _ -> pure []
  _ -> pure []

-- A set's options, scheme by scheme; of a scheme that refreshes its token,
-- the token.
setIds :: Value -> IO [String]
setIds set = do
  schemes <- setSchemesOf set
  foldM (\acc scheme -> do
      kind <- vstring <$> getp scheme "kind"
      each <- if kind `elem` ["client", "refresh"]
        then (\v -> [oid | Str oid <- [v]]) <$> getpathS scheme "slot.token"
        else slotIds scheme
      pure (acc ++ filter (`notElem` acc) each)) [] schemes

-- The first scheme of this SDK, which places every credential.
firstScheme :: IO Value
firstScheme = do
  schemes <- configSchemes
  pure (case schemes of (first : _) -> first; [] -> VNoval)

-- The options the first set binds, read once.
{-# NOINLINE boundIds #-}
boundIds :: [String]
boundIds = unsafePerformIO $ do
  sets <- configSets
  case sets of
    (first : _) -> setIds first
    [] -> slotIds =<< firstScheme

-- The options giving a scheme (the first by default) `value` and `second` by
-- slot, where the generator sets them.
credentialOf :: Maybe Value -> Value -> Value -> IO Value
credentialOf mscheme value second = do
  ids <- maybe (pure boundIds) slotIds mscheme
  out <- emptyMap
  forM_ (zip [0 :: Int ..] ids) $ \(i, oid) -> do
    let v = case i of 0 -> value; 1 -> second; _ -> VNoval
    unless (isNoval v) (placeAt out (splitPath (settingPath oid)) v)
  pure out

-- Where a test sets an option: where the generator sets it, else its path.
settingPath :: String -> String
settingPath oid = let e = optionEntry oid in fromMaybe (oePath e) (oeHome e)

-- The same as pairs, to sit beside a test's own.
credentialPairs :: Maybe Value -> Value -> Value -> IO [(String, Value)]
credentialPairs mscheme value second = do
  m <- credentialOf mscheme value second
  ks <- keysof m
  mapM (\k -> (,) k <$> getp m k) ks

-- The auth option of a client that sends no credential.
authOff :: IO Value
authOff = jo [("active", VBool False)]

-- Options making `value` a secret: the credential where this SDK takes one,
-- else a value to clean.
secretPairs :: String -> IO [(String, Value)]
secretPairs value = do
  keys <- credentialPairs Nothing (Str value) VNoval
  if not (null keys) then pure keys else do
    values <- mkList [Str value]
    clean <- jo [("values", values)]
    pure [("clean", clean)]

-- The set a client of these options, at this SDK's paths, uses. A set is
-- chosen by the values its schemes' slots hold too. Options no client takes
-- use no set; building the client says why.
setOf :: Value -> IO Value
setOf opts = do
  sets <- configSets
  slots <- fmap concat $ forM sets $ \set -> do
    schemes <- setSchemesOf set
    fmap concat $ forM schemes $ \scheme -> do
      slot <- getp scheme "slot"
      case slot of
        VMap _ -> do ks <- keysof slot; vs <- mapM (getp slot) ks; pure [oid | Str oid <- vs]
        _ -> pure []
  scope <- emptyMap
  forM_ (nub (["auth.active", "auth.scheme", "server.name", "base"] ++ slots)) $ \oid -> do
    let keys = splitPath (pathOf oid)
    v <- walkKeys opts keys
    unless (isNoval v) (placeAt scope keys v)
  held <- try (options =<< C.testSdk VNoval scope) :: IO (Either SomeException Value)
  name <- either (const (pure VNoval)) (`walkKeys` splitPath (pathOf "auth.scheme")) held
  found <- filterM' (\s -> do n <- getp s "name"; pure (isStr name && vstring n == vstring name)) sets
  pure (case found of (s : _) -> s; [] -> VNoval)
  where isStr v = case v of Str _ -> True; _ -> False

-- The scheme of a set of one a client of these options uses; none where the
-- set sends several.
schemeOf :: Value -> IO Value
schemeOf opts = do
  schemes <- setSchemesOf =<< setOf opts
  case schemes of
    [lone] -> do
      name <- getp lone "name"
      declared <- configSchemes
      found <- filterM' (\s -> do n <- getp s "name"; pure (vstring n == vstring name)) declared
      pure (case found of (s : _) -> s; [] -> VNoval)
    _ -> pure VNoval

-- Whether a client of these options would sign.
signs :: Value -> IO Bool
signs opts = do
  schemes <- setSchemesOf =<< setOf opts
  or <$> mapM (\s -> (\k -> "hmac" == vstring k) <$> getp s "kind") schemes

filterM' :: (a -> IO Bool) -> [a] -> IO [a]
filterM' p = foldM (\acc x -> do yes <- p x; pure (if yes then acc ++ [x] else acc)) []

-- The kinds of scheme that place a credential, and those that send it as given.
placingKinds, rawKinds :: [String]
placingKinds = ["apikey", "bearer", "basic"]
rawKinds = ["apikey", "bearer"]

-- A test of where the credential goes needs a scheme of one of `kinds`, sent
-- alone: options (at this SDK's paths) whose client would use another set, or
-- that give the credential at another such scheme's options, are pinned to
-- the first such scheme placing it where the primary does, each credential
-- at the option of its slot; Nothing where none.
keyed :: Value -> [String] -> IO (Maybe Value)
keyed opts kinds = do
  set <- setOf opts
  if isNoval set then Just <$> clone opts else do
    chosen <- schemeOf opts
    chosenKind <- if isNoval chosen then pure "" else vstring <$> getp chosen "kind"
    let held ids = or <$> mapM (\oid -> not . isNoval <$> walkKeys opts (oeKeys (optionEntry oid))) ids
    own <- if isNoval chosen then setIds set else slotIds chosen
    ownHeld <- held own
    sets <- configSets
    every <- concat <$> mapM setSchemesOf sets
    given <- if ownHeld then pure [] else filterM' (\s -> do
        k <- vstring <$> getp s "kind"
        h <- held =<< slotIds s
        pure (k `elem` kinds && h)) every
    if not (isNoval chosen) && chosenKind `elem` kinds && null given then Just <$> clone opts else do
      schemes <- configSchemes
      alone <- fmap concat $ forM sets $ \st -> do
        held' <- setSchemesOf st
        case held' of [one] -> (\n -> [vstring n]) <$> getp one "name"; _ -> pure []
      let whereOf s = do v <- getpathS s "auth.in"; pure (case v of Str w -> w; _ -> "header")
      primary <- maybe (pure "header") whereOf (case schemes of (s : _) -> Just s; [] -> Nothing)
      candidates <- filterM' (\s -> do
          k <- vstring <$> getp s "kind"
          n <- vstring <$> getp s "name"
          w <- whereOf s
          pure (n `elem` alone && k `elem` kinds && w == primary)) schemes
      case candidates of
        [] -> pure Nothing
        (scheme : _) -> do
          out <- clone opts
          from <- case given of (g : _) -> slotIds g; [] -> pure own
          to <- slotIds scheme
          values <- mapM (\oid -> takeAt out (oeKeys (optionEntry oid))) from
          sname <- getp scheme "name"
          placeAt out (splitPath (pathOf "auth.scheme")) sname
          forM_ (zip values to) $ \(mv, oid) -> forM_ mv (placeAt out (oeKeys (optionEntry oid)))
          pure (Just out)

-- Options (at this SDK's paths) whose client the project refuses for want of
-- the hmac feature, which this SDK lacks, pinned to a set placing a
-- credential; Nothing where none.
unsigned :: Value -> IO (Maybe Value)
unsigned opts = do
  refused <- refusedUnsigned opts
  if refused then keyed opts placingKinds else Just <$> clone opts

-- The same options pinned as `unsigned` pins them, else as they are.
unsignedAt :: Value -> IO Value
unsignedAt opts = fromMaybe opts <$> unsigned opts

refusedUnsigned :: Value -> IO Bool
refusedUnsigned opts = do
  set <- setOf opts
  credV <- if isNoval set then pure VNoval else getp set "credential"
  credential <- case credV of VList _ -> listItems credV; _ -> pure []
  signing <- signs opts
  hmac <- generates "hmac"
  pure (signing && not (null credential) && not hmac)

-- Why a test of where the credential goes skips: no scheme places one alone where
-- the client signs or sends several, or each encodes the key a raw case sends as given.
unkeyedReason, unrawReason :: String
unkeyedReason = "a client of these options signs or sends several credentials, and this SDK declares no scheme placing one alone where its primary does"
unrawReason = "this SDK declares no scheme sending a key as given where its primary places one"

-- Each option by its id, and each active one by each path it was set at. A
-- former path several options list names the one the first scheme binds,
-- else the first.
byName :: Map.Map String String
byName = foldl claim (Map.fromList [(oeId e, oeId e) | e <- optionEntries]) ordered
  where
    claims e = if oeId e `elem` boundIds then 0 else 1 :: Int
    ordered = sortBy (comparing (\e -> (claims e, oeSlot e))) optionEntries
    claim m e = foldl (\acc was -> if held acc was then acc else Map.insert was (oeId e) acc) m
      (if oeActive e then oeWas e else [])
    held acc was = maybe False (oeActive . optionEntry) (Map.lookup was acc)

-- Where this SDK sets an option a test names by its id or by a path it was
-- set at, and back. A name no option has, beneath one that has, follows it.
pathOf, homeOf :: String -> String
pathOf name = case [n | n <- Map.keys byName, name == n || (n ++ ".") `isPrefixOf` name] of
  [] -> renamed name (moves True)
  heads -> let top = maximumBy (comparing length) heads
           in oePath (optionEntry (byName Map.! top)) ++ drop (length top) name
homeOf path = renamed path (moves False)

-- The earlier names a message can quote: camel-cased or dotted, never a word.
quotedNames :: [String]
quotedNames = sortOn (Down . length)
  [n | (n, oid) <- Map.toList byName, n /= oid, any (\ch -> isUpper ch || '.' == ch) n]

-- A feature's option by the key its source reads, where no id or former path
-- names it.
byKey :: Map.Map String String
byKey = Map.fromList
  [ (k, oeId e) | e <- optionEntries, oeActive e, Just f <- [oeFeature e], Just key <- [oeKey e]
  , let k = "feature." ++ f ++ "." ++ key, Map.notMember k byName ]

-- A corpus value in a former form, given to `into` in today's; True where it
-- was one. A map holding keys no option has replaced a scalar: a number sets
-- each leaf; a string sets a list of its comma-separated parts, or a number;
-- null switches it off.
formerOption :: String -> Value -> (String -> Value -> IO ()) -> IO Bool
formerOption name value into = do
  let kind = kindOf value
      known key = any (\n -> n == name ++ "." ++ key || (name ++ "." ++ key ++ ".") `isPrefixOf` n) (Map.keys byName)
  current <- case value of
    VMap _ -> all known <$> keysof value
    _ -> pure False
  let at = [name, pathOf name]
      found = [(e, ea) | e <- optionEntries, Just ea <- [oeEarlier e], eaAt ea `elem` at, kind == eaFrom ea]
  case (current, found) of
    (False, (e, ea) : _) -> do
      if "option_moved" == eaCode ea then into (oeId e) value
      else if "null" == kind then into (name ++ ".active") (VBool False)
      else if oeId e /= name then
        forM_ [o | o <- optionEntries, oeActive o, (name ++ ".") `isPrefixOf` oeId o] $ \o -> into (oeId o) value
      else case oeDefault e of
        Just (CVList _) -> into (oeId e) =<< mkList [Str part | part <- commaParts (vstring value)]
        _ -> into (oeId e) (VNum (fromMaybe (0 / 0) (readMaybe (vstring value))))
      pure True
    _ -> pure False
  where
    commaParts text = filter (not . null) (map trim (splitOn ',' text))
    trim = dropWhileEnd isSpace . dropWhile isSpace
    splitOn sep text = case break (== sep) text of
      (part, []) -> [part]
      (part, _ : rest) -> part : splitOn sep rest

-- Sets a value at a dotted path; a map merges over a map already there,
-- unless `replace`.
place :: Value -> String -> Value -> Bool -> IO ()
place node path value replace = do
  let keys = splitPath path
  parent <- foldM (\at key -> do
      cur <- getpropRaw at key
      case cur of
        VMap _ -> pure cur
        _ -> do m <- emptyMap; setp at key m; pure m) node (init keys)
  here <- getpropRaw parent (last keys)
  merged <- case (here, value) of
    (VMap _, VMap _) | not replace -> do
      m <- emptyMap
      forM_ [here, value] (\src -> keysof src >>= mapM_ (\k -> getpropRaw src k >>= setp m k))
      pure m
    _ -> pure value
  setp parent (last keys) merged

-- The values a request carries under a header name, however it is spelled.
valuesOf :: Value -> String -> IO [String]
valuesOf headers name = case headers of
  VMap _ -> do
    ks <- filter ((map toLower name ==) . map toLower) <$> keysof headers
    vals <- mapM (getpropRaw headers) ks
    pure [vstring v | v <- vals, not (isNullish v)]
  _ -> pure []

-- A header name in lower case, and with its first letter upper case.
spellings :: String -> [String]
spellings name = case map toLower name of
  [] -> []
  low@(first : rest) -> [low, toUpper first : rest]

-- ---- what this SDK can be asked ----

-- An operation of an entity, and what one of its endpoints needs to be given.
data Call = Call { callEntity :: String, callOp :: String, callGiven :: [(String, Value)] }

-- Why a test that calls an operation skips.
uncalledReason :: String
uncalledReason = "this SDK declares no operation to call"

-- What a call has to give an endpoint: each argument it requires, by its
-- type, any other name that chooses the endpoint but one the client sends,
-- and its action.
neededArgs :: Value -> IO [(String, Value)]
neededArgs point = do
  args <- getp point "args"
  select <- getp point "select"
  params <- valueList =<< getp args "params"
  routed <- concat <$> mapM (\kind -> valueList =<< getp args kind) ["query", "header", "cookie"]
  sent <- mapM (`getp` "name") routed
  chosen <- valueList =<< getp select "exist"
  asked <- filterM' (fmap isTrueV . (`getp` "reqd")) (params ++ routed)
  typed <- forM asked $ \arg -> (,) <$> (vstring <$> getp arg "name") <*> (sample . vstring <$> getp arg "type")
  action <- getp select "$action"
  pure ([(n, Str "x01") | Str n <- chosen, n `notElem` ([s | Str s <- sent] ++ map fst typed)]
        ++ typed ++ [("$action", action) | Str _ <- [action]])
  where
    sample kind = case filter isUpper kind of
      "INTEGER" -> VNum 1
      "NUMBER" -> VNum 1
      "BOOLEAN" -> VBool True
      _ -> Str "x01"

-- Every endpoint of these operations, each with the call that reaches it.
endpoints :: [String] -> IO [(Call, Value)]
endpoints ops = do
  ents <- (`getp` "entity") =<< makeConfig
  names <- case ents of VMap _ -> keysof ents; _ -> pure []
  fmap concat $ forM [(name, op) | name <- names, op <- ops] $ \(name, op) -> do
    declared <- flip getp op =<< flip getp "op" =<< getp ents name
    points <- valueList =<< getp declared "points"
    forM points $ \point -> (\args -> (Call name op args, point)) <$> neededArgs point

-- What this SDK can be asked: its lists and loads, or its writes where it
-- declares neither.
sdkCalls :: IO [Call]
sdkCalls = do
  asked <- endpoints ["list", "load"]
  map fst <$> if null asked then endpoints ["remove", "update", "patch", "create"] else pure asked

-- Makes a call on a new entity of this client: the record it answers, or how
-- many a list does.
runCall :: Client -> Call -> Value -> IO Value
runCall cl call ctrl = do
  ent <- makeEntity cl (callEntity call) VNoval
  args <- jo (callGiven call)
  case callOp call of
    "list" -> vint . length <$> eList ent args ctrl
    "load" -> eDataGet =<< eLoad ent args ctrl
    "create" -> eDataGet =<< eCreate ent args ctrl
    "update" -> eDataGet =<< eUpdate ent args ctrl
    "patch" -> eDataGet =<< ePatch ent args ctrl
    _ -> eDataGet =<< eRemove ent args ctrl

-- Streams a call on a new entity of this client.
streamCall :: Client -> Call -> Value -> IO [Value]
streamCall cl call callopts = do
  ent <- makeEntity cl (callEntity call) VNoval
  args <- jo (callGiven call)
  eStream ent (callOp call) args callopts

-- Test options holding one record of what a call gives, which answers it.
seedFor :: Call -> IO Value
seedFor call = do
  record <- jo [(k, v) | (k, v) <- callGiven call, k /= "$action"]
  records <- jo [(maybe "x01" vstring (lookup "id" (callGiven call)), record)]
  entities <- jo [(callEntity call, records)]
  jo [("entity", entities)]

-- ---- where a credential travels ----

-- Where a placement puts the credential, and the name it gives it there.
whereOf, givenOf :: Value -> IO String
whereOf auth = case auth of
  VMap _ -> do
    v <- getp auth "in"
    pure (case v of Str s | not (null s) -> map toLower s; _ -> "header")
  _ -> pure "header"
givenOf auth = case auth of
  VMap _ -> do v <- getp auth "name"; pure (case v of Str s -> s; _ -> "")
  _ -> pure ""

-- A place and a name in it; the config omits the name where it is the default.
type At = (String, String)

atOf :: Value -> IO At
atOf scheme = authAt =<< getp scheme "auth"

authAt :: Value -> IO At
authAt auth = do
  at <- whereOf auth
  name <- givenOf auth
  pure (at, if null name then "Authorization" else name)

-- The options that set a value under a name for every call: a header or a
-- cookie, in each spelling of the header, or a parameter's default.
ways :: At -> String -> IO [(String, Value)]
ways (at, name) value = case at of
  "query" -> (\given -> [("params", given)]) <$> jo [(name, Str value)]
  "cookie" -> headed "cookie" ("theme=dark; " ++ name ++ "=" ++ value)
  _ -> headed name value
  where headed header text = forM (spellings header) $ \own -> (,) "headers" <$> jo [(own, Str text)]

-- What one request, a URL and its headers, carries under a name, where it is
-- placed.
carriesAt :: (String, Value) -> At -> IO [String]
carriesAt (url, headers) (at, name)
  | "header" == at = valuesOf headers name
  | otherwise = do
      cookies <- valuesOf headers "cookie"
      let query = takeWhile (/= '#') (drop 1 (dropWhile (/= '?') url))
          pairs = if "cookie" == at then concatMap (splitOnChar ';') cookies else splitOnChar '&' query
          plain text = fromMaybe text (percentDecode text)
      pure [ plain (drop 1 val) | pair <- pairs, let (key, val) = break (== '=') (dropWhile (== ' ') pair)
           , name == plain key ]

-- Whether a value that went out as a credential is one the cleaned copies mask.
registered :: Client -> String -> IO Bool
registered cl value = do
  root <- readIORef (clRootctx cl) >>= maybe (ioError (userError "a client has no root context")) pure
  cleaned <- vstring <$> cleanUtil root (Str ("sent " ++ value))
  pure (not (value `isInfixOf` cleaned))

-- An operation that declares a name as an argument, which its match gives or
-- not, as far as its response.
operate :: Client -> Maybe At -> [(String, Value)] -> IO Context
operate cl named match = do
  root <- readIORef (clRootctx cl)
  ctx <- makeContextImpl (defaultCtxSpec { csOpname = Just "list", csClient = Just cl
                                         , csUtility = Just (clUtility cl) }) root
  params <- mkList []
  declared <- forM (maybeToList named) $ \(at, name) -> do
    arg <- jo [("name", Str name), ("orig", Str name), ("kind", Str at)]
    (,) at <$> mkList [arg]
  args <- jo (("params", params) : declared)
  plist <- mkList []
  alias <- emptyMap
  transform <- emptyMap
  parts <- mkList []
  writeIORef (cPoint ctx) =<< jo [ ("parts", parts), ("args", args), ("params", plist)
                                 , ("alias", alias), ("transform", transform) ]
  writeIORef (cReqmatch ctx) =<< jo match
  forM_ [makeSpecUtil, makeRequestUtil, makeResponseUtil] $ \step -> do
    (_, merr) <- step ctx
    forM_ merr (throwIO . SdkException)
  pure ctx

-- The active feature that resolves the credential, in these options.
resolver :: Value -> IO (Maybe String)
resolver opts = listToMaybe <$> filterM'
  (\name -> isTrueV <$> walkKeys opts (splitPath (featurePath name "active"))) ["secrets", "station"]

-- The options a corpus case writes, where this SDK sets them: by id or former
-- path, in today's form, less any it does not take, a retired one among them.
-- A feature's options in the list form of `feature` stay in its entry.
translated :: Value -> IO Value
translated opts = do
  out <- emptyMap
  let visit node prefix into = do
        ks <- keysof node
        forM_ ks $ \key -> do
          let name = if null prefix then key else prefix ++ "." ++ key
          value <- getpropRaw node key
          was <- formerOption name value into
          unless was $ do
            filled <- case value of VMap _ -> not . null <$> keysof value; _ -> pure False
            if filled && any ((name ++ ".") `isPrefixOf`) (Map.keys byName)
              then visit value name into
              else when (maybe True (oeActive . optionEntry) (Map.lookup name byName)) (into name value)
      at name = pathOf (Map.findWithDefault name name byKey)
  feature <- case opts of VMap _ -> getpropRaw opts "feature"; _ -> pure VNoval
  let listed = case feature of VList _ -> True; _ -> False
  given <- emptyMap
  case opts of
    VMap _ -> keysof opts >>= mapM_ (\k -> unless (listed && "feature" == k) (getpropRaw opts k >>= setp given k))
    _ -> pure ()
  visit given "" (\name value -> place out (at name) value False)
  when listed $ do
    let block = pathOf "feature" ++ "."
    items <- listItems feature
    entries <- forM items $ \item -> do
      n <- case item of VMap _ -> getpropRaw item "name"; _ -> pure VNoval
      case n of
        Str fname -> do
          entry <- jo [("name", Str fname)]
          rest <- emptyMap
          keysof item >>= mapM_ (\k -> unless ("name" == k) (getpropRaw item k >>= setp rest k))
          let own = block ++ fname ++ "."
          visit rest ("feature." ++ fname) $ \key value -> do
            let path = at key
            if own `isPrefixOf` path
              then place entry (drop (length own) path) value False
              else place out path value False
          pure entry
        _ -> pure item
    lst <- mkList entries
    place out (pathOf "feature") lst True
  pure out

-- A message naming an option by a former name, renamed as this SDK sets it.
renamedText :: String -> String
renamedText text = foldl rename text quotedNames
  where
    rename s name = swap name (oePath (optionEntry (byName Map.! name))) Nothing s
    word ch = isAlphaNum ch || '_' == ch || '$' == ch
    swap from to prev s = case s of
      [] -> []
      (ch : rest)
        | from `isPrefixOf` s && maybe True (\p -> not (word p || '.' == p)) prev
            && maybe True (not . word) (listToMaybe (drop (length from) s))
          -> to ++ swap from to (Just (last from)) (drop (length from) s)
        | otherwise -> ch : swap from to (Just ch) rest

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

-- A copy of options, changed while a feature list is the map it names.
changed :: Value -> (Value -> IO ()) -> IO Value
changed opts change = do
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
  change out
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

-- Deepest first, each value leaves the maps it emptied and merges into a map
-- already at its new path.
moved :: Value -> [(String, String)] -> IO Value
moved opts@(VMap _) ms@(_ : _) = changed opts $ \out ->
  forM_ ms $ \(from, to) -> takeAt out (splitPath from) >>= mapM_ (putAt out (splitPath to))
moved opts _ = pure opts

-- Options a test writes where the generator sets them, at this SDK's model
-- paths, with nothing added.
atPath :: Value -> IO Value
atPath opts = moved opts (moves True)

-- Options this SDK hands back, where the generator sets them.
atHome :: Value -> IO Value
atHome opts = moved opts (moves False)

-- The options the model requires.
asked :: [OptionEntry]
asked = filter oeRequired optionEntries

-- What a test client of this SDK holds, which shows each feature the model
-- turns on, read once.
{-# NOINLINE modelOptions #-}
modelOptions :: Value
modelOptions = unsafePerformIO (options =<< C.testSdk0)

-- Whether options at their paths, or the model, turn a feature on.
turnedOn :: Value -> String -> IO Bool
turnedOn opts name = do
  let keys = splitPath (featurePath name "active")
  own <- walkKeys opts keys
  isTrueV <$> if isNullish own then walkKeys modelOptions keys else pure own

-- Whether a value put at these keys would replace none.
vacant :: Value -> [String] -> IO Bool
vacant node@(VMap _) (key : rest) = do
  held <- getpropRaw node key
  case held of
    VNoval -> pure True
    _ -> if null rest then pure False else vacant held rest
vacant _ _ = pure False

-- A plain value of the type the option spec gives an option, where it has one.
-- A type that may be left out stands third in a list.
typedOf :: OptionEntry -> IO Value
typedOf e = do
  spec <- optSpec
  type' <- foldM inside spec (oeKeys e)
  case type' of
    VNum _ -> pure (VNum 1)
    VBool _ -> pure (VBool False)
    VMap _ -> emptyMap
    VList _ -> mkList []
    Str t
      | t `elem` ["`$NUMBER`", "`$INTEGER`"] -> pure (VNum 1)
      | "`$BOOLEAN`" == t -> pure (VBool False)
      | "`$MAP`" == t -> emptyMap
      | "`$LIST`" == t -> mkList []
      | "`$STRING`" == t || not ("`$" `isPrefixOf` t) -> pure (Str "required")
    _ -> pure VNoval
  where
    inside node key = do
      slot <- getpropRaw node key
      parts <- case slot of VList _ -> listItems slot; _ -> pure []
      pure (case parts of (Str "`$NOF`" : _ : inner : _) -> inner; _ -> slot)

-- The value a test gives a required option: the table's example, else one of
-- its type.
sampleOf :: OptionEntry -> IO Value
sampleOf e = maybe (typedOf e) buildCV (oeExample e)

-- Gives each option the model requires that a live client lacks its value,
-- where it has one, but for the paths in `left`: a feature's only where these
-- options, or the model, turn the feature on, and for the scheme the set their
-- own credential chooses.
fill :: [String] -> Value -> IO ()
fill left out = do
  exempt <- or <$> mapM (\oid -> isTrueV <$> walkKeys out (oeKeys (optionEntry oid)))
    ["test.active", "feature.test.active"]
  unless exempt $ forM_ [e | e <- asked, oePath e `notElem` left] $ \e -> do
    open <- vacant out (oeKeys e)
    wanted <- if open then maybe (pure True) (turnedOn out) (oeFeature e) else pure False
    when wanted $ do
      set <- if "auth.scheme" == oeId e then setOf out else pure VNoval
      name <- case set of VMap _ -> getp set "name"; _ -> pure VNoval
      value <- case name of Str n | not (null n) -> pure name; _ -> sampleOf e
      unless (isNoval value) (placeAt out (oeKeys e) value)

-- Options at their paths, so filled.
filled :: [String] -> Value -> IO Value
filled left opts
  | null asked = pure opts
  | otherwise = do
      given <- case opts of VMap _ -> pure opts; _ -> emptyMap
      changed given (fill left)

-- The same for a live client, with each variable that the address of this
-- SDK's own server leaves open. One still unset, since the options switch off
-- the map that holds it as `auth: null` does, puts the client in test mode,
-- which no requirement binds.
withRequired :: Value -> IO Value
withRequired opts = do
  given <- case opts of VMap _ -> pure opts; _ -> emptyMap
  held <- flip getp "options" =<< makeConfig
  let blank v = case v of VNoval -> True; VNull -> True; Str "" -> True; _ -> False
      slot = oeKeys (optionEntry "server.variable")
  variables <- walkKeys held slot
  names <- case variables of VMap _ -> keysof variables; _ -> pure []
  changed given $ \out -> do
    fill [] out
    forM_ names $ \name -> do
      vals <- mapM (`walkKeys` (slot ++ [name])) [out, held]
      when (all blank vals) (placeAt out (slot ++ [name]) (Str "v1"))
    unset <- filterM' (\e -> do
        vals <- mapM (`walkKeys` oeKeys e) [out, held]
        on <- maybe (pure True) (turnedOn out) (oeFeature e)
        pure (on && all blank vals)) asked
    unless (null unset) (placeAt out (oeKeys (optionEntry "test.active")) (VBool True))

-- Options a test writes where the generator sets them, for a client in test
-- mode, which asks for none: for a config of the test's own, which has no
-- server a name filled in would be of.
mocked :: Value -> IO Value
mocked opts = do
  placed <- atPath =<< case opts of VMap _ -> pure opts; _ -> emptyMap
  changed placed $ \out -> placeAt out (oeKeys (optionEntry "test.active")) (VBool True)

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

-- A seeded record as test mode holds it: its key also stands under each name
-- the entity's own route gives it.
seededRecord :: Client -> String -> Value -> String -> IO Value
seededRecord sdk entName entmap key = do
  record <- clone =<< getp entmap key
  record <$ seedKey (clConfig sdk) entName (Str key) record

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

-- A test this SDK cannot run, named with the reason; it counts as neither.
skipTest :: Counters -> String -> String -> IO ()
skipTest _ name reason = putStrLn ("skip: " ++ name ++ " (" ++ reason ++ ")")

-- Whether this SDK was generated with the named feature: its config's
-- `feature` map holds it. The constructor refuses an active feature that map
-- does not hold, though every feature is compiled in.
generates :: String -> IO Bool
generates name = do
  fm <- flip getp "feature" =<< makeConfig
  v <- case fm of VMap _ -> getp fm name; _ -> pure VNoval
  pure (case v of VMap _ -> True; _ -> False)

-- A test whose client the constructor builds with the named features on: it
-- runs where this SDK was generated with each of them, and skips otherwise.
runWith :: Counters -> [String] -> String -> IO Bool -> IO ()
runWith c names name act = do
  missing <- filterM' (fmap not . generates) names
  case missing of
    (n : _) -> skipTest c name ("this SDK was generated without the " ++ n ++ " feature")
    [] -> runTest c name act

-- Run an IO action that raises on failure (used for imperative-style checks).
runAction :: Counters -> String -> IO () -> IO ()
runAction c name act = do
  r <- try act :: IO (Either SomeException ())
  case r of
    Right () -> recordPass c
    Left e -> do t <- failureText e; recordFail c (name ++ " (exception: " ++ t ++ ")")

ensure :: Bool -> String -> IO ()
ensure ok msg = unless ok (ioError (userError msg))

-- An action on each of `n` threads, all begun at once. The first failure is
-- the caller's, once every thread has ended.
together :: Int -> (Int -> IO ()) -> IO ()
together n act = do
  start <- newEmptyMVar
  ends <- forM [1 .. n] $ \t -> do
    end <- newEmptyMVar
    end <$ forkIO (do () <- readMVar start; r <- try (act t); putMVar end (r :: Either SomeException ()))
  putMVar start ()
  mapM takeMVar ends >>= mapM_ (either throwIO pure)

-- Fails with both values where they are not equal as JSON.
sameAs :: String -> Value -> Value -> IO ()
sameAs what want got = do
  same <- deepEqual want got
  wanted <- stringify want
  held <- stringify got
  ensure same (what ++ ": expected " ++ wanted ++ ", got " ++ held)

summary :: Counters -> IO ()
summary c = do
  fs <- readIORef (failures c)
  mapM_ putStrLn fs
  p <- readIORef (npass c)
  f <- readIORef (nfail c)
  putStrLn ("\nSDK PASS " ++ show p ++ "  FAIL " ++ show f)
  if f > 0 then exitFailure else pure ()
