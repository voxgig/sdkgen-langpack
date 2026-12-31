-- ProjectName SDK value helpers — thin wrappers over the vendored voxgig
-- struct `Value` type used throughout the pipeline, plus the pipeline-object
-- constructors (spec/response/result/operation/control are struct maps).

{-# LANGUAGE PatternSynonyms #-}
module SdkHelpers where

import Control.Exception (evaluate)
import Data.Char (toLower, toUpper)
import Data.IORef
import Data.List (isPrefixOf)
import qualified Data.Text as T
import Numeric (showEFloat)

import VoxgigStruct
  ( Value (..), pattern Str, InjArg (..), condenseGuard, dummyInj, emptyList, emptyMap, mkList, mkMap, opPut
  , getprop, getpropAlt, getpropRaw, setprop, delprop, getpath, getelem, keysof, listItems, mapEntries
  , clone, isnode, ismap, islist, isfunc, iskey, isNoval, isNullish, vint
  , vIsTrue, vStrEq, jsonEncode )

import SdkTypes

-- ----- map / list construction & access -----

jo :: [(String, Value)] -> IO Value
jo = mkMap

ja :: [Value] -> IO Value
ja = mkList

getp :: Value -> String -> IO Value
getp v k = getprop v (Str k)

-- One update of the map: what another thread writes to it meanwhile stays.
setp :: Value -> String -> Value -> IO ()
setp v k nv = case v of
  VMap r | iskey (Str k) -> do condenseGuard v; atomicModifyIORef' r (\held -> (opPut (T.pack k) nv held, ()))
  _ -> () <$ setprop v (Str k) nv

delp :: Value -> String -> IO ()
delp v k = () <$ delprop v (Str k)

getpathS :: Value -> String -> IO Value
getpathS store p = getpath INone store (Str p)

toMap :: Value -> Value
toMap v = case v of VMap _ -> v; _ -> VNoval

toInt :: Value -> Int
toInt v = case v of VNum n -> truncate n; _ -> -1

getStr :: Value -> String -> IO (Maybe String)
getStr m k = (\v -> case v of Str s -> Just s; _ -> Nothing) <$> getp m k

getStrD :: Value -> String -> String -> IO String
getStrD m k d = maybe d id <$> getStr m k

getBool :: Value -> String -> IO (Maybe Bool)
getBool m k = (\v -> case v of VBool b -> Just b; _ -> Nothing) <$> getp m k

getNum :: Value -> String -> IO (Maybe Double)
getNum m k = (\v -> case v of VNum n -> Just n; _ -> Nothing) <$> getp m k

isTrueV :: Value -> Bool
isTrueV = vIsTrue

vlistItems :: Value -> IO [Value]
vlistItems = listItems

-- ----- string form of a value (JS String(v)) -----

vstring :: Value -> String
vstring v = case v of
  Str s -> s
  VNoval -> ""
  VNull -> ""
  VBool b -> if b then "true" else "false"
  VNum n -> numToStr n
  _ -> ""

-- JavaScript's text of a number: an exponent only below 0.000001 and from 1e21
-- on.
numToStr :: Double -> String
numToStr n
  | isNaN n = "NaN"
  | isInfinite n = if n < 0 then "-Infinity" else "Infinity"
  | abs n < 2 ^ (53 :: Int) && fromIntegral whole == n = show whole
  | n < 0 = '-' : numToStr (negate n)
  | point <= -6 || 21 < point = split 1 ++ (if point < 0 then "e" else "e+") ++ show (point - 1)
  | point <= 0 = "0." ++ replicate (negate point) '0' ++ digits
  | otherwise = split point
  where
    whole = truncate n :: Integer
    (digits, point) = shortest n
    split at = case drop at digits of
      "" -> digits ++ replicate (at - length digits) '0'
      rest -> take at digits ++ "." ++ rest

-- The fewest digits that read back as a positive number, and where its decimal
-- point stands among them. `show` can give more: 9.999999999999999e22 for 1e23.
shortest :: Double -> (String, Int)
shortest n = go 0
  where
    go places
      | places < 16 && read text /= n = go (places + 1)
      | otherwise = (reverse (dropWhile (== '0') (reverse mantissa)), read (drop 1 power) + 1)
      where
        text = showEFloat (Just places) n ""
        (before, power) = break (== 'e') text
        mantissa = filter (/= '.') before

lower :: String -> String
lower = map toLower

upper :: String -> String
upper = map toUpper

-- ----- callables (struct Func) -----

callVfn :: Value -> Value -> IO Value
callVfn fn arg = case fn of VFunc f -> f dummyInj arg "" VNoval; _ -> pure VNoval

-- Evaluated, so a parse that fails when its value is looked at fails here.
callJson :: Value -> IO Value
callJson j = evaluate =<< callVfn j VNoval

jsonThunk :: Value -> Value
jsonThunk d = VFunc (\_ _ _ _ -> pure d)

vfunc0 :: IO Value -> Value
vfunc0 f = VFunc (\_ _ _ _ -> f)

vfunc1 :: (Value -> IO Value) -> Value
vfunc1 f = VFunc (\_ v _ _ -> f v)

isCallable :: Value -> Bool
isCallable = isfunc

-- ----- errors (Value maps tagged __sdkerr__) -----

mkErr :: String -> String -> IO Value
mkErr code msg = jo
  [ ("__sdkerr__", VBool True)
  , ("code", Str code)
  , ("message", Str msg)
  , ("status", vint (-1))
  , ("result", VNoval)
  , ("spec", VNoval) ]

ctxMakeError :: Context -> String -> String -> IO Value
ctxMakeError _ = mkErr

isErr :: Value -> IO Bool
isErr v = case v of
  VMap _ -> (\t -> case t of VBool True -> True; _ -> False) <$> getp v "__sdkerr__"
  _ -> pure False

errMsg :: Value -> IO String
errMsg e = getStrD e "message" ""

errCode :: Value -> IO String
errCode e = getStrD e "code" ""

-- The HTTP status of the answer that an error reports, or -1 without one.
errStatus :: Value -> IO Int
errStatus e = toInt <$> getp e "status"

-- A GraphQL server says so in its errors, under any status.
errNotFound :: Value -> IO Bool
errNotFound e = do
  code <- errCode e
  status <- errStatus e
  pure (404 == status || "request_notfound" == code)

errToValue :: Value -> IO Value
errToValue e = do
  c <- errCode e; m <- errMsg e; status <- errStatus e
  jo [("code", Str c), ("message", Str m), ("status", vint status)]

-- ----- ctx utility / client unwrap -----

cu :: Context -> IO Utility
cu ctx = do
  m <- readIORef (cUtility ctx)
  case m of Just u -> pure u; Nothing -> error "context utility not set"

cc :: Context -> IO Client
cc ctx = do
  m <- readIORef (cClient ctx)
  case m of Just c -> pure c; Nothing -> error "context client not set"

-- ----- per-op feature scratch (cScratch map) -----

scratchGet :: Context -> String -> IO Value
scratchGet ctx k = do s <- readIORef (cScratch ctx); getp s k

scratchSet :: Context -> String -> Value -> IO ()
scratchSet ctx k v = do s <- readIORef (cScratch ctx); setp s k v

scratchDel :: Context -> String -> IO ()
scratchDel ctx k = do s <- readIORef (cScratch ctx); delp s k

-- ----- client feature-tracking sink (client._retry / _cache / ...) -----

trackGet :: Client -> String -> IO Value
trackGet cl name = do t <- readIORef (clTrack cl); getp t name

trackSet :: Client -> String -> Value -> IO ()
trackSet cl name v = do t <- readIORef (clTrack cl); setp t name v

trackBucket :: Client -> String -> IO Value -> IO Value
trackBucket cl name mk = do t <- readIORef (clTrack cl); bucketAt t name mk

-- The bucket under a map's key, made where there is none. Threads that make it
-- at once all get the one that was set first.
bucketAt :: Value -> String -> IO Value -> IO Value
bucketAt m k mk = do
  b <- getp m k
  case (b, m) of
    (VMap _, _) -> pure b
    (_, VMap r) -> do
      nb <- mk
      atomicModifyIORef' r $ \held -> case lookup (T.pack k) held of
        Just first@(VMap _) -> (held, first)
        _ -> (opPut (T.pack k) nb held, nb)
    _ -> mk

bumpNum :: Value -> String -> Double -> IO ()
bumpNum m k by = changeNum m k (+ by)

changeNum :: Value -> String -> (Double -> Double) -> IO ()
changeNum m k f = case m of
  VMap r -> () <$ atomicModifyIORef' r (\held ->
    let n = VNum (f (case lookup (T.pack k) held of Just (VNum c) -> c; _ -> 0))
    in (opPut (T.pack k) n held, n))
  _ -> pure ()

-- ----- header lookup (case-insensitive) over a struct map -----

headerCI :: Value -> String -> IO Value
headerCI headers name = do
  ks <- keysof headers
  let ln = lower name
      go [] = pure VNoval
      go (k : rest) = if lower k == ln then getp headers k else go rest
  go ks

-- A 204, a 304 and a stated length of 0 have no body.
noBody :: Int -> Value -> IO Bool
noBody status headers = do
  stated <- headerCI headers "content-length"
  pure (status `elem` [204, 304] || "0" == vstring stated)

-- Whether an answer has a body to read. A null one is no content; one left out
-- is read by the answer's json, unless its status or its length says none.
hasBody :: Value -> IO Bool
hasBody res = do
  body <- getpropRaw res "body"
  case body of
    VNull -> pure False
    VNoval -> do
      status <- toInt <$> getp res "status"
      not <$> (noBody status =<< getp res "headers")
    _ -> pure True

-- ----- JSON compact encode (for request bodies) -----

-- A name without a value is left out, as it has no form in JSON. A list keeps
-- the place of such an item as a null.
jsonifyCompact :: Value -> IO String
jsonifyCompact v = present v >>= jsonEncode False Nothing
  where
    present val = case val of
      VMap _ -> do
        held <- mapEntries val
        jo =<< sequence [(,) name <$> present item | (name, item) <- held, not (isNoval item)]
      VList _ -> listItems val >>= mapM present >>= ja
      _ -> pure val

-- ----- pipeline-object constructors (Value maps) -----

newControl :: IO Value
newControl = jo
  [ ("throw", VNoval), ("err", VNoval), ("explain", VNoval)
  , ("actor", VNoval), ("paging", VNoval) ]

newOperation :: Value -> IO Operation
newOperation m = do
  ent <- gstr "entity"; nm <- gstr "name"; inp <- gstr "input"
  ptsV <- getp m "points"
  pts <- case ptsV of VList _ -> filterMaps ptsV; _ -> emptyList
  aliasV <- getp m "alias"
  let alias = case aliasV of VMap _ -> aliasV; _ -> VNoval
  pure (Operation ent nm inp pts alias)
  where
    gstr k = do
      v <- getp m k
      pure (case v of Str s | s /= "" -> s; _ -> "_")
    filterMaps l = do its <- listItems l; mkList [x | x <- its, ismap x]

newSpec :: Value -> IO Value
newSpec m = do
  parts <- gv "parts" emptyList
  headers <- gv "headers" emptyMap
  alias <- gv "alias" emptyMap
  params <- gv "params" emptyMap
  query <- gv "query" emptyMap
  base <- gs "base"; prefix <- gs "prefix"; suffix <- gs "suffix"; step <- gs "step"
  method <- gsD "method" "GET"; path <- gs "path"; url <- gs "url"
  body <- getp m "body"
  jo [ ("parts", parts), ("headers", headers), ("alias", alias)
     , ("base", Str base), ("prefix", Str prefix), ("suffix", Str suffix)
     , ("params", params), ("query", query), ("step", Str step)
     , ("method", Str method), ("body", body), ("url", Str url), ("path", Str path) ]
  where
    gs k = do v <- getp m k; pure (case v of Str s -> s; _ -> "")
    gsD k d = do v <- getp m k; pure (case v of Str s -> s; _ -> d)
    gv k dfl = do v <- getp m k; case v of VNoval -> dfl; _ -> pure v

newResponse :: Value -> IO Value
newResponse m = do
  sv <- getp m "status"
  let status = case sv of VNum n -> truncate n :: Int; _ -> -1
  st <- getStrD m "statusText" ""
  headers <- getp m "headers"
  jv <- getp m "json"
  let jsn = case jv of VFunc _ -> jv; _ -> VNoval
  -- As given: a null body says something else than a missing one.
  body <- getpropRaw m "body"
  -- Set by a transport that could not read a non-blank body as JSON.
  unr <- getp m "unreadable"
  let unreadable = case unr of VBool True -> True; _ -> False
  jo [ ("status", vint status), ("statusText", Str st), ("headers", headers)
     , ("json", jsn), ("body", body), ("err", VNoval), ("unreadable", VBool unreadable) ]

newResult :: Value -> IO Value
newResult m = do
  okv <- getp m "ok"
  let ok = case okv of VBool True -> True; _ -> False
  sv <- getp m "status"
  let status = case sv of VNum n -> truncate n :: Int; _ -> -1
  st <- getStrD m "statusText" ""
  hv <- getp m "headers"
  headers <- case hv of VMap _ -> pure hv; _ -> emptyMap
  body <- getp m "body"
  resdata <- getp m "resdata"
  rmv <- getp m "resmatch"
  let resmatch = case rmv of VMap _ -> rmv; _ -> VNoval
  jo [ ("ok", VBool ok), ("status", vint status), ("statusText", Str st)
     , ("headers", headers), ("body", body), ("err", VNoval)
     , ("resdata", resdata), ("resmatch", resmatch), ("paging", VNoval)
     , ("streaming", VBool False), ("stream", VNoval) ]

-- Match-map snapshots for explain records / attached error payloads.
specToValue :: Value -> IO Value
specToValue = clone

resultToValue :: Value -> IO Value
resultToValue rt = do
  out <- emptyMap
  ok <- getp rt "ok"; setp out "ok" ok
  status <- getp rt "status"; setp out "status" status
  st <- getp rt "statusText"; setp out "statusText" st
  hdr <- getp rt "headers"; setp out "headers" hdr
  body <- getp rt "body"
  case body of VNoval -> pure (); _ -> setp out "body" body
  err <- getp rt "err"
  isE <- isErr err
  if isE then do em <- getp err "message"; emap <- jo [("message", em)]; setp out "err" emap else pure ()
  resdata <- getp rt "resdata"
  case resdata of VNoval -> pure (); _ -> setp out "resdata" resdata
  resmatch <- getp rt "resmatch"
  case resmatch of VNoval -> pure (); _ -> setp out "resmatch" resmatch
  paging <- getp rt "paging"
  case paging of VNoval -> pure (); _ -> setp out "paging" paging
  pure out

-- Operation resolution key
opCacheKey :: String -> String -> String
opCacheKey ent op = ent ++ ":" ++ op

-- Small local string helpers
substrContains :: String -> String -> Bool
substrContains hay needle
  | null needle = True
  | otherwise = go hay
  where
    go [] = False
    go s@(_ : rest) = needle `isPrefixOf` s || go rest

strReplaceAll :: String -> String -> String -> String
strReplaceAll s find repl
  | null find = s
  | otherwise = go s
  where
    fl = length find
    go [] = []
    go xs@(c : cs)
      | take fl xs == find = repl ++ go (drop fl xs)
      | otherwise = c : go cs

splitOnChar :: Char -> String -> [String]
splitOnChar c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOnChar c rest

strip :: String -> String
strip = f . f where f = reverse . dropWhile (== ' ')

-- ----- config literal builder (used by the generated SdkConfig) -----

-- | A pure config literal the generator emits; `buildCV` realises it as a
-- struct 'Value' (the config is JSON-shaped API model data).
data CV
  = CVNull
  | CVStr String
  | CVNum Double
  | CVBool Bool
  | CVList [CV]
  | CVMap [(String, CV)]

buildCV :: CV -> IO Value
buildCV CVNull = pure VNull
buildCV (CVStr s) = pure (Str s)
buildCV (CVNum n) = pure (VNum n)
buildCV (CVBool b) = pure (VBool b)
buildCV (CVList xs) = mapM buildCV xs >>= mkList
buildCV (CVMap kvs) = mapM (\(k, v) -> (,) k <$> buildCV v) kvs >>= mkMap

-- | A client option's row in the generated table: the path a caller sets it
-- at, the earlier paths a caller is refused at, its flags, and what a test
-- gives it where the model requires it. A feature's option names the feature
-- and the key its source reads.
data OptionEntry = OptionEntry
  { oeId       :: String
  , oeSlot     :: Int
  , oePath     :: String
  , oeKeys     :: [String]
  , oeHome     :: Maybe String
  , oeWas      :: [String]
  , oeActive   :: Bool
  , oeRequired :: Bool
  , oeSecret   :: Bool
  , oeRetired  :: Maybe String
  , oeEarlier  :: Maybe OptionEarlier
  , oeUnused   :: Maybe String
  , oeDefault  :: Maybe CV
  , oeExample  :: Maybe CV
  , oeFeature  :: Maybe String
  , oeKey      :: Maybe String
  }

-- A form the option had: a value of kind `eaFrom` at `eaAt` is refused with `eaCode`.
data OptionEarlier = OptionEarlier
  { eaAt   :: String
  , eaFrom :: String
  , eaCode :: String
  , eaText :: String
  }

blankOption :: OptionEntry
blankOption = OptionEntry
  { oeId = "", oeSlot = -1, oePath = "", oeKeys = [], oeHome = Nothing, oeWas = []
  , oeActive = False, oeRequired = False, oeSecret = False, oeRetired = Nothing
  , oeEarlier = Nothing, oeUnused = Nothing, oeDefault = Nothing, oeExample = Nothing
  , oeFeature = Nothing, oeKey = Nothing }
