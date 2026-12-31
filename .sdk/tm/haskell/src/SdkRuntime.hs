-- ProjectName SDK runtime: the operation pipeline.
--
-- The context builder, all the `*Util` pipeline utilities (the dynamic donors'
-- utility/ layer), the utility bundle constructor, make_options and the
-- innermost transport (fetcher). Utilities are top-level IO functions that call
-- each other directly; the two members that vary per client — the transport
-- (`uFetcher`, wrapped by features) and `uParam` — are IORef cells so features
-- and tests can rebind them. Everything runs in IO because struct nodes are
-- IORef-backed and reference-stable.

{-# LANGUAGE PatternSynonyms #-}
module SdkRuntime where

import Control.Exception
  ( IOException, SomeAsyncException (..), SomeException (..), displayException, fromException
  , throwIO, try )
import Control.Monad (filterM, foldM, forM, forM_, replicateM, unless, when, (<=<))
import Data.Bits ((.&.), (.|.), shiftL, shiftR, xor)
import Data.Char (chr, isAlphaNum, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, isSpace, digitToInt, ord, toLower, toUpper)
import Data.IORef
import Data.List (dropWhileEnd, elemIndex, intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Ord (Down (..), comparing)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Typeable (tyConModule, tyConName, typeOf, typeRepTyCon)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (lookupEnv)
import System.IO (BufferMode (NoBuffering), IOMode (ReadMode), hGetChar, hSetBuffering, withBinaryFile)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import VoxgigStruct
  ( Value (..), pattern Str, InjArg (..), StructError (..), emptyList, emptyMap, mkList, mkMap, readMap
  , getprop, getpropRaw, setprop, delprop, getpath, getelem, keysof, listItems
  , mapEntries, items, clone, merge, validate, transform, select, size, isempty
  , isnode, ismap, islist, isfunc, isNoval, isNullish, vint
  , escurl, escre, stringify, walk, join, jsonEncode, hasCycle )
import SdkTypes
import SdkHelpers
import SdkSchema (optSpec)
import SdkOption hiding (secretsActive)
import qualified SdkOption

-- ------------------------------------------------------------------
-- random values
-- ------------------------------------------------------------------

-- The system's random source: a seed of the SDK's own would start every
-- program with the same values.
randomBytes :: Int -> IO [Int]
randomBytes = randomBytesFrom "/dev/urandom"

-- A system without the device, such as Windows, draws from its clocks and a
-- count.
randomBytesFrom :: FilePath -> Int -> IO [Int]
randomBytesFrom device n = do
  got <- try (withBinaryFile device ReadMode (\h -> do
    hSetBuffering h NoBuffering
    replicateM n (fromEnum <$> hGetChar h)))
  case got of
    Right bytes -> pure bytes
    Left e -> const (clockBytes n) (e :: IOException)

{-# NOINLINE clockDraws #-}
clockDraws :: IORef Word64
clockDraws = unsafePerformIO (newIORef 0)

clockBytes :: Int -> IO [Int]
clockBytes n = do
  count <- atomicModifyIORef' clockDraws (\c -> (c + 1, c + 1))
  wall <- getPOSIXTime
  tick <- getMonotonicTimeNSec
  let seed = splitmix (splitmix (splitmix (round (wall * 1000000000)) + tick) + count)
      at i = splitmix (seed + fromIntegral i * 0x9e3779b97f4a7c15)
  pure [fromIntegral (at i .&. 0xff) | i <- [1 .. n]]

splitmix :: Word64 -> Word64
splitmix z = c `xor` (c `shiftR` 31)
  where
    a = z `xor` (z `shiftR` 30)
    b = a * 0xbf58476d1ce4e5b9
    c = (b `xor` (b `shiftR` 27)) * 0x94d049bb133111eb

-- Lowercase hex digits, never all zeros.
randomHex :: Int -> IO String
randomHex digits = do
  bytes <- randomBytes digits
  let hex = map (\b -> "0123456789abcdef" !! (b `mod` 16)) bytes
  if all (== '0') hex then randomHex digits else pure hex

randInt :: Int -> IO Int
randInt n
  | n <= 0 = pure 0
  | otherwise = (`mod` n) . foldl (\v b -> v * 256 + b) 0 <$> randomBytes 6

nextCtxId :: IO String
nextCtxId = do n <- randInt 90000000; pure ("C" ++ show (10000000 + n))

-- By the bytes of the text's UTF-8: the library writes a character's code point.
escurlS :: String -> IO String
escurlS s = do r <- escurl (Str (map toEnum (utf8Bytes s))); pure (case r of Str x -> x; _ -> s)

escreS :: String -> IO String
escreS s = do r <- escre (Str s); pure (case r of Str x -> x; _ -> s)

valEqScalar :: Value -> Value -> Bool
valEqScalar a b = case (a, b) of
  (VNoval, VNoval) -> True
  (VNull, VNull) -> True
  (VNoval, VNull) -> True
  (VNull, VNoval) -> True
  (Str x, Str y) -> x == y
  (VNum x, VNum y) -> x == y
  (VBool x, VBool y) -> x == y
  _ -> False

-- ------------------------------------------------------------------
-- context builder
-- ------------------------------------------------------------------

-- A copy of the map the client reads: a write into it changes no request.
options :: Client -> IO Value
options cl = do
  o <- readIORef (clHeld cl)
  c <- clone o
  case c of VMap _ -> pure c; _ -> emptyMap

resolveOp :: Context -> String -> IO Operation
resolveOp ctx opname = do
  ment <- readIORef (cEntity ctx)
  let entname = maybe "_" eName ment
      cacheKey = opCacheKey entname opname
  m <- readIORef (cOpmap ctx)
  case Map.lookup cacheKey m of
    Just op -> pure op
    Nothing ->
      if opname == ""
        then newOperation =<< emptyMap
        else do
          cfg <- readIORef (cConfig ctx)
          opcfg <- getpathS cfg ("entity." ++ entname ++ ".op." ++ opname)
          let inpt = if opname `elem` ["update", "create", "patch"] then "data" else "match"
          pts <- case opcfg of
            VMap _ -> do p <- getp opcfg "points"; case p of VList _ -> pure p; _ -> emptyList
            _ -> emptyList
          opm <- jo [("entity", Str entname), ("name", Str opname), ("input", Str inpt), ("points", pts)]
          op <- newOperation opm
          modifyIORef' (cOpmap ctx) (Map.insert cacheKey op)
          pure op

makeContextImpl :: CtxSpec -> Maybe Context -> IO Context
makeContextImpl cs basectx = do
  cid <- nextCtxId

  client <- case csClient cs of
    Just c -> pure (Just c)
    Nothing -> maybe (pure Nothing) (readIORef . cClient) basectx

  utility <- case csUtility cs of
    Just u -> pure (Just u)
    Nothing -> maybe (pure Nothing) (readIORef . cUtility) basectx

  ctrl <- case csCtrl cs of
    Just cr@(VMap _) -> do
      c <- newControl
      thr <- getp cr "throw_err"
      case thr of
        VBool b -> setp c "throw" (VBool b)
        _ -> do t2 <- getp cr "throw"; case t2 of VBool b -> setp c "throw" (VBool b); _ -> pure ()
      ex <- getp cr "explain"; case ex of VMap _ -> setp c "explain" ex; _ -> pure ()
      ac <- getp cr "actor"; case ac of VNoval -> pure (); _ -> setp c "actor" ac
      pg <- getp cr "paging"; case pg of VMap _ -> setp c "paging" pg; _ -> pure ()
      hd <- getp cr "headers"; case hd of VMap _ -> setp c "headers" hd; _ -> pure ()
      pure c
    _ -> maybe newControl (readIORef . cCtrl) basectx

  meta <- case csMeta cs of
    Just m@(VMap _) -> pure m
    _ -> case basectx of
      Just b -> do mv <- readIORef (cMeta b); case mv of VMap _ -> pure mv; _ -> emptyMap
      Nothing -> emptyMap

  config <- inheritMap (csConfig cs) (cConfig <$> basectx) VNoval
  entopts <- inheritMap (csEntopts cs) (cEntopts <$> basectx) VNoval
  options <- inheritMap (csOptions cs) (cOptions <$> basectx) VNoval

  entity <- case csEntity cs of
    Just e -> pure (Just e)
    Nothing -> maybe (pure Nothing) (readIORef . cEntity) basectx

  shared <- case csShared cs of
    Just m@(VMap _) -> pure m
    _ -> maybe (pure VNoval) (readIORef . cShared) basectx

  opmapRef <- case csOpmap cs of
    Just r -> pure r
    Nothing -> case basectx of Just b -> pure (cOpmap b); Nothing -> newIORef Map.empty

  dat <- mapOf (csData cs)
  reqdata <- mapOf (csReqdata cs)
  mtch <- mapOf (csMatch cs)
  reqmatch <- mapOf (csReqmatch cs)

  point <- case csPoint cs of
    Just m@(VMap _) -> pure m
    _ -> maybe (pure VNoval) (readIORef . cPoint) basectx

  spec <- inheritObj (csSpec cs) (cSpec <$> basectx)
  result <- inheritObj (csResult cs) (cResult <$> basectx)
  response <- inheritObj (csResponse cs) (cResponse <$> basectx)

  op0 <- newOperation =<< emptyMap
  scratch <- emptyMap
  out <- emptyMap
  cleancfg <- maybe (pure VNoval) (readIORef . cCleancfg) basectx
  optable <- maybe (pure Nothing) (readIORef . cOptable) basectx

  cOutR <- newIORef out
  cCtrlR <- newIORef ctrl
  cMetaR <- newIORef meta
  cClientR <- newIORef client
  cUtilR <- newIORef utility
  cOpR <- newIORef op0
  cPointR <- newIORef point
  cConfigR <- newIORef config
  cEntoptsR <- newIORef entopts
  cOptionsR <- newIORef options
  cResponseR <- newIORef response
  cResultR <- newIORef result
  cSpecR <- newIORef spec
  cDataR <- newIORef dat
  cReqdataR <- newIORef reqdata
  cMatchR <- newIORef mtch
  cReqmatchR <- newIORef reqmatch
  cEntityR <- newIORef entity
  cSharedR <- newIORef shared
  cScratchR <- newIORef scratch
  cCleancfgR <- newIORef cleancfg
  cOptableR <- newIORef optable

  let ctx = Context
        { cId = cid, cOut = cOutR, cCtrl = cCtrlR, cMeta = cMetaR
        , cClient = cClientR, cUtility = cUtilR, cOp = cOpR, cPoint = cPointR
        , cConfig = cConfigR, cEntopts = cEntoptsR, cOptions = cOptionsR
        , cOpmap = opmapRef, cResponse = cResponseR, cResult = cResultR
        , cSpec = cSpecR, cData = cDataR, cReqdata = cReqdataR, cMatch = cMatchR
        , cReqmatch = cReqmatchR, cEntity = cEntityR, cShared = cSharedR
        , cScratch = cScratchR, cCleancfg = cCleancfgR, cOptable = cOptableR }

  let opname = maybe "" id (csOpname cs)
  op <- resolveOp ctx opname
  writeIORef cOpR op
  pure ctx
  where
    inheritMap mcs mbfield dflt = case mcs of
      Just m@(VMap _) -> pure m
      _ -> case mbfield of Just r -> readIORef r; Nothing -> pure dflt
    inheritObj mcs mbfield = case mcs of
      Just v -> pure v
      _ -> case mbfield of Just r -> readIORef r; Nothing -> pure VNoval
    mapOf mv = case mv of
      Just d -> case toMap d of VMap _ -> pure d; _ -> emptyMap
      Nothing -> emptyMap

-- ------------------------------------------------------------------
-- utilities
-- ------------------------------------------------------------------

-- ----- clean: what leaves the pipeline is masked -----
--
-- Everything that leaves the pipeline passes through cleanUtil; inside it
-- data stays raw, so a hook can still read the header it must add to. See
-- the generator's docs/explanation/secret-redaction.md.

cleanMaxDepth :: Int
cleanMaxDepth = 32

cleanCircular :: String
cleanCircular = "[circular]"

-- The clean settings, by the key after `clean.` in each option's id.
cleanSettings :: [String]
cleanSettings = ["active", "keys", "values", "mask", "hint", "min"]

-- Each clean setting's default: the table's where the spec holds a type, else the spec's.
cleanDefaults :: IO Value
cleanDefaults = do
  spec <- optSpec
  vals <- forM cleanSettings $ \key -> do
    let e = optionEntry ("clean." ++ key)
    v <- maybe (clone =<< walkKeys spec (oeKeys e)) buildCV (oeDefault e)
    pure (key, v)
  mkMap vals

normkey :: String -> String
normkey = filter (\c -> c /= '-' && c /= '_') . lower

-- The names a list of keys gives, each as a key is compared.
cleanKeys :: Value -> IO [String]
cleanKeys v = filter (/= "") . map normkey <$> cleanValues v

cleanValues :: Value -> IO [String]
cleanValues v = case v of
  VList _ -> do its <- listItems v; pure [s | Str s <- its]
  _ -> pure []

countOpt :: Value -> Int -> Int
countOpt v dflt = case v of
  VNum n | n >= 0 && n == fromIntegral (truncate n :: Integer) -> clampCount n
  _ -> dflt

-- floor of a Double beyond the Int range is undefined, so a count caps.
clampCount :: Double -> Int
clampCount n = if n >= fromIntegral (maxBound :: Int) then maxBound else floor n

-- The derived clean block is a map, so features can register into its
-- `values` list after makeOptions; `keys` holds the normalised names.
makeCleanConfig :: Value -> IO Value
makeCleanConfig cleanopts = do
  opts <- case cleanopts of VMap _ -> pure cleanopts; _ -> emptyMap
  activeV <- getp opts "active"
  keysV <- getp opts "keys"
  maskV <- getp opts "mask"
  hintV <- getp opts "hint"
  minV <- getp opts "min"
  keys <- ja . map Str =<< cleanKeys keysV
  values <- emptyList
  jo [ ("active", VBool (case activeV of VBool False -> False; _ -> True))
     , ("keys", keys), ("values", values)
     , ("mask", Str (case maskV of Str m -> m; _ -> "[redacted]"))
     , ("hint", vint (countOpt hintV 0))
     , ("min", vint (max 1 (countOpt minV 4))) ]

-- A context without a registry (makeError accepts a bare one) still masks by
-- the defaults.
cleanConfigOf :: Context -> IO Value
cleanConfigOf ctx = do
  held <- readIORef (cCleancfg ctx)
  case held of
    VMap _ -> pure held
    _ -> makeCleanConfig =<< cleanDefaults

data CleanRule = CleanRule
  { crActive :: Bool
  , crMask   :: String
  , crHint   :: Int
  , crKeys   :: [String]
  , crValues :: [String]
  }

cfgStrings :: Value -> String -> IO [String]
cfgStrings cfg k = do
  v <- getp cfg k
  case v of { VList _ -> do { its <- listItems v; pure [s | Str s <- its] }; _ -> pure [] }

cfgInt :: Value -> String -> Int -> IO Int
cfgInt cfg k d = do v <- getp cfg k; pure (case v of VNum n -> clampCount n; _ -> d)

cleanRule :: Value -> IO CleanRule
cleanRule cfg = do
  activeV <- getp cfg "active"
  mask <- getStrD cfg "mask" "[redacted]"
  hint <- cfgInt cfg "hint" 0
  keys <- cfgStrings cfg "keys"
  values <- cfgStrings cfg "values"
  pure CleanRule { crActive = case activeV of VBool False -> False; _ -> True
                 , crMask = mask, crHint = hint, crKeys = keys, crValues = values }

utf8Bytes :: String -> [Int]
utf8Bytes = concatMap enc
  where
    enc c
      | n < 0x80 = [n]
      | n < 0x800 = [0xC0 .|. (n `shiftR` 6), 0x80 .|. (n .&. 0x3F)]
      | n < 0x10000 = [0xE0 .|. (n `shiftR` 12), 0x80 .|. ((n `shiftR` 6) .&. 0x3F), 0x80 .|. (n .&. 0x3F)]
      | otherwise = [0xF0 .|. (n `shiftR` 18), 0x80 .|. ((n `shiftR` 12) .&. 0x3F), 0x80 .|. ((n `shiftR` 6) .&. 0x3F), 0x80 .|. (n .&. 0x3F)]
      where n = ord c

base64Encode :: String -> String
base64Encode s = go (utf8Bytes s)
  where
    tbl = ['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "+/"
    at i = tbl !! (i .&. 63)
    go (a : b : c : rest) =
      let n = (a `shiftL` 16) .|. (b `shiftL` 8) .|. c
      in [at (n `shiftR` 18), at (n `shiftR` 12), at (n `shiftR` 6), at n] ++ go rest
    go [a, b] =
      let n = (a `shiftL` 16) .|. (b `shiftL` 8)
      in [at (n `shiftR` 18), at (n `shiftR` 12), at (n `shiftR` 6), '=']
    go [a] =
      let n = a `shiftL` 16
      in [at (n `shiftR` 18), at (n `shiftR` 12), '=', '=']
    go [] = []

-- The decoded form, as decodeURIComponent reads it: the escapes are UTF-8
-- octets, and a malformed escape or sequence has no decoded form.
percentDecode :: String -> Maybe String
percentDecode = go []
  where
    go acc ('%' : a : b : rest)
      | isHexDigit a && isHexDigit b = go ((digitToInt a * 16 + digitToInt b) : acc) rest
    go _ ('%' : _) = Nothing
    go acc (c : rest) = go (reverse (utf8Bytes [c]) ++ acc) rest
    go acc [] = utf8Decode (reverse acc)

-- Strict UTF-8: an overlong, surrogate, out-of-range or truncated sequence
-- is Nothing.
utf8Decode :: [Int] -> Maybe String
utf8Decode [] = Just []
utf8Decode (b : rest)
  | b < 0x80 = (chr b :) <$> utf8Decode rest
  | b >= 0xC2 && b < 0xE0 = multi 1 (b .&. 0x1F) 0x80
  | b >= 0xE0 && b < 0xF0 = multi 2 (b .&. 0x0F) 0x800
  | b >= 0xF0 && b < 0xF5 = multi 3 (b .&. 0x07) 0x10000
  | otherwise = Nothing
  where
    multi n lead lo = case splitAt n rest of
      (cs, more) | length cs == n && all (\c -> c .&. 0xC0 == 0x80) cs ->
        let cp = foldl (\a c -> (a `shiftL` 6) .|. (c .&. 0x3F)) lead cs
        in if cp < lo || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF) then Nothing
           else (chr cp :) <$> utf8Decode more
      _ -> Nothing

-- The encoded forms a value travels in.
cleanForms :: String -> IO [String]
cleanForms value = do
  pe <- escurlS value
  js <- jsonEncode False Nothing (Str value)
  let jsIn = if length js >= 2 then init (tail js) else js
  pure (nub (filter (/= "") [value, base64Encode value, pe, jsIn]))

-- One update of the list, which every call on the client adds to: a value that
-- another thread adds meanwhile stays in it.
cleanAddCfg :: Value -> Value -> IO ()
cleanAddCfg cfg value = do
  minLen <- cfgInt cfg "min" 4
  case value of
    Str s | length s >= minLen -> do
      forms <- cleanForms s
      valuesV <- getp cfg "values"
      case valuesV of
        VList r -> atomicModifyIORef' r $ \cur ->
          let have = [x | Str x <- cur]
              new = [f | f <- forms, length f >= minLen, f `notElem` have]
          in (if null new then cur else map Str (sortBy (comparing (Down . length)) (have ++ new)), ())
        _ -> pure ()
    _ -> pure ()

cleanAddUtil :: Context -> Value -> IO ()
cleanAddUtil ctx value = do cfg <- cleanConfigOf ctx; cleanAddCfg cfg value

-- The hint is compared as a difference: 2 * hint overflows for a large one.
maskValue :: CleanRule -> String -> String
maskValue r value =
  let h = crHint r
      n = length value
  in if h > 0 && n - h > h then crMask r ++ drop (n - h) value else crMask r

cleanStr :: CleanRule -> String -> String
cleanStr r = \text -> foldl swap text (crValues r)
  where swap out v = if v `isInfixOf` out then strReplaceAll out v (maskValue r v) else out

sensitiveKey :: [String] -> Value -> Bool
sensitiveKey keys key = case key of
  Str k -> let nk = normkey k in any (`isInfixOf` nk) keys
  _ -> False

cleanKeyUtil :: Context -> Value -> IO Bool
cleanKeyUtil ctx key = do cfg <- cleanConfigOf ctx; keys <- cfgStrings cfg "keys"; pure (sensitiveKey keys key)

-- A live body of this call that is bytes, and its type. A response read as
-- text does not say how many bytes it was, so it is not sized.
data BinaryBody = BinaryBody { bbLive :: [String], bbType :: Maybe String, bbSized :: Bool }

-- The request body of a point the model marks binary, and a response body
-- that is bytes. A VStr shorter than the registry accepts is not told from
-- ordinary text.
binaryBodies :: Context -> Value -> IO [BinaryBody]
binaryBodies ctx cfg = do
  minLen <- cfgInt cfg "min" 4
  let live vs = [s | Str s <- vs, minLen <= length s]
      known t = if null t then Nothing else Just t
  point <- readIORef (cPoint ctx)
  body <- getp point "body"
  kind <- getStrD body "kind" ""
  binary <- getp body "binary"
  media <- getStrD body "media" ""
  specV <- readIORef (cSpec ctx)
  specBody <- case specV of VMap _ -> getp specV "body"; _ -> pure VNoval
  reqdata <- readIORef (cReqdata ctx)
  raw <- case reqdata of VMap _ -> getp reqdata "$body"; _ -> pure VNoval
  let sent = [BinaryBody (live [specBody, raw]) (known media) True | kind == "raw", isTrueV binary]
  -- The body is a string here, so an encoded multipart body, and a form body
  -- that carries a file, are told by the point's kind.
  fieldsV <- getp body "fields"
  fields <- case fieldsV of VList _ -> listItems fieldsV; _ -> pure []
  files <- or <$> mapM (fmap isTrueV . flip getp "binary") fields
  encoded <- if kind == "multipart" || (kind == "form" && files)
    then do
      sentHeaders <- case specV of VMap _ -> getp specV "headers"; _ -> pure VNoval
      ctype <- headerText sentHeaders "content-type"
      pure [BinaryBody (live [specBody]) (known ctype) True]
    else pure []
  responseV <- readIORef (cResponse ctx)
  answered <- case responseV of
    VMap _ -> do
      rheaders <- getp responseV "headers"
      ctype <- headerText rheaders "content-type"
      bytes <- isBinaryResponse point ctype
      if bytes
        then do
          rbody <- getp responseV "body"
          pure [BinaryBody (live [rbody]) (known ctype) False]
        else pure []
    _ -> pure []
  pure (filter (not . null . bbLive) (sent ++ encoded ++ answered))

-- Bytes are described, never copied: the kind, and the size and
-- media type where they are known. A VStr is the only carrier here, and it
-- is bytes only as a live body.
describeBinary :: [BinaryBody] -> String -> IO (Maybe Value)
describeBinary bins s = case filter ((s `elem`) . bbLive) bins of
  (b : _) -> Just <$> jo ([("binary$", Str "bytes")]
                          ++ [("size", vint (length (utf8Bytes s))) | bbSized b]
                          ++ [("type", Str t) | Just t <- [bbType b]])
  [] -> pure Nothing

-- A node already on the path down: struct nodes are reference-stable, so
-- the IORef is the identity.
data Seen = SeenL (IORef [Value]) | SeenM (IORef [(T.Text, Value)])

instance Eq Seen where
  SeenL a == SeenL b = a == b
  SeenM a == SeenM b = a == b
  _ == _ = False

-- A masked plain-data copy: functions dropped, cycles cut, and nothing
-- shared with the live value, whose spec must stay raw.
snapshot :: CleanRule -> [BinaryBody] -> Value -> Int -> [Seen] -> Value -> IO Value
snapshot r bins key depth seen v = case v of
  VNoval -> pure v
  VNull -> pure v
  Str s
    | sensitive -> pure (Str (maskValue r s))
    | otherwise -> maybe (Str (cleanStr r s)) id <$> describeBinary bins s
  VFunc _ -> pure VNoval
  VList ref -> node (SeenL ref) $ do
    its <- readIORef ref
    xs <- mapM (\(i, x) -> snapshot r bins (vint i) (depth + 1) (SeenL ref : seen) x) (zip [0 :: Int ..] its)
    mkList xs
  VMap ref -> node (SeenM ref) $ do
    es <- readMap ref
    es' <- mapM (\(k, x) -> do y <- snapshot r bins (Str k) (depth + 1) (SeenM ref : seen) x; pure (k, y))
                [(k, x) | (k, x) <- es, not (isfunc x)]
    mkMap (cleanNames r es')
  _ -> pure (if sensitive then Str (crMask r) else v)
  where
    sensitive = sensitiveKey (crKeys r) key
    node s body
      | depth >= cleanMaxDepth || s `elem` seen = pure (Str cleanCircular)
      | sensitive = pure (Str (crMask r))
      | otherwise = body

-- A registered value used as a property name is masked like any other
-- string; names that mask alike take a counter, so none is lost.
cleanNames :: CleanRule -> [(String, Value)] -> [(String, Value)]
cleanNames r = reverse . foldl add []
  where
    add out (k, v) =
      let name = cleanStr r k
          taken n = any ((== n) . fst) out
          bump i = let n = name ++ "#" ++ show i in if taken n then bump (i + 1) else n
      in (if name == k || not (taken name) then name else bump (1 :: Int), v) : out

-- Every scalar under a sensitive name, at any depth and of any shape: a
-- credential mistyped as a map or a number is still a credential, and the
-- validation error that rejects it quotes it.
cleanAddSensitiveCfg :: Value -> Value -> IO ()
cleanAddSensitiveCfg = cleanAddSensitiveFrom False

-- Under a sensitive name from the start: every scalar of the value is registered.
cleanAddSensitiveFrom :: Bool -> Value -> Value -> IO ()
cleanAddSensitiveFrom under0 cfg v0 = do
  keys <- cfgStrings cfg "keys"
  let go under depth seen v
        | depth >= cleanMaxDepth = pure ()
        | otherwise = case v of
            Str _ -> when under (cleanAddCfg cfg v)
            VNum _ -> when under (cleanAddCfg cfg . Str =<< wireText v)
            VList ref | SeenL ref `notElem` seen -> do
              its <- readIORef ref
              mapM_ (go under (depth + 1) (SeenL ref : seen)) its
            VMap ref | SeenM ref `notElem` seen -> do
              es <- readMap ref
              mapM_ (\(k, x) -> go (under || sensitiveKey keys (Str k)) (depth + 1) (SeenM ref : seen) x) es
            _ -> pure ()
  go under0 (0 :: Int) [] v0

cleanAddSensitiveUtil :: Context -> Value -> IO ()
cleanAddSensitiveUtil ctx v = do cfg <- cleanConfigOf ctx; cleanAddSensitiveCfg cfg v

-- A shallow copy of a map without the named keys; the values are shared.
withoutKeys :: [String] -> Value -> IO Value
withoutKeys ks v = case v of
  VMap ref -> do es <- readMap ref; mkMap [(k, x) | (k, x) <- es, k `notElem` ks]
  _ -> pure v

-- A copy of a map without the value at a path; only the maps on the way are copied.
withoutPath :: Value -> [String] -> IO Value
withoutPath v@(VMap ref) (key : rest) = do
  es <- readMap ref
  case lookup key es of
    Nothing -> pure v
    Just _ | null rest -> mkMap [(k, x) | (k, x) <- es, k /= key]
    Just inner -> do
      inner' <- withoutPath inner rest
      mkMap [(k, if k == key then inner' else x) | (k, x) <- es]
withoutPath v _ = pure v

-- The keys directly under the feature map name features, not fields: `secrets`
-- is a feature, and its settings are not secrets for sitting under its name.
-- A feature's entity block holds seeded records and rbac's rules name entities
-- and ops, never a credential, and the clean settings are skipped wherever the
-- model places them.
addSensitiveOptions :: Value -> Value -> IO ()
addSensitiveOptions cfg opts = do
  let fkeys = oeKeys (optionEntry "feature")
      skip = fkeys : ["clean"] : map (oeKeys . optionEntry . ("clean." ++)) cleanSettings
      settings name v = cleanAddSensitiveCfg cfg =<<
        withoutKeys ("entity" : ["rules" | "rbac" == name]) v
      named v = do n <- getp v "name"; pure (case n of Str s -> s; _ -> "")
  rest <- foldM withoutPath opts skip
  cleanAddSensitiveCfg cfg rest
  feature <- walkKeys opts fkeys
  case feature of
    VMap ref -> readIORef ref >>= mapM_ (\(k, v) -> settings (T.unpack k) v)
    VList ref -> readIORef ref >>= mapM_ (\v -> named v >>= \n -> settings n v)
    _ -> cleanAddSensitiveCfg cfg feature

-- A credential is one by its record, wherever the model moves it.
addSecrets :: Value -> Value -> IO ()
addSecrets cfg opts = forM_ [e | e <- optionEntries, oeActive e, oeSecret e] $ \e ->
  cleanAddSensitiveFrom True cfg =<< walkKeys opts (oeKeys e)

cleanWithCfg :: Value -> Value -> IO Value
cleanWithCfg cfg v = do
  r <- cleanRule cfg
  if crActive r then snapshot r [] VNoval 0 [] v else pure v

cleanUtil :: Context -> Value -> IO Value
cleanUtil ctx v = do
  cfg <- cleanConfigOf ctx
  r <- cleanRule cfg
  case v of
    _ | not (crActive r) -> pure v
    VStr _ -> snapshot r [] VNoval 0 [] v
    _ -> do bins <- binaryBodies ctx cfg; snapshot r bins VNoval 0 [] v

-- The caller holds its own reference to the explain map, so the cleaned
-- copy is written into that node rather than swapped in beside it.
overwriteMap :: Value -> Value -> IO ()
overwriteMap (VMap dst) (VMap src) = readIORef src >>= writeIORef dst
overwriteMap _ _ = pure ()

cleanExplain :: Context -> IO ()
cleanExplain ctx = do
  ctrl <- readIORef (cCtrl ctx)
  explain <- getp ctrl "explain"
  case explain of
    VMap _ -> do
      cleaned <- cleanUtil ctx explain
      overwriteMap explain cleaned
      active <- crActive <$> (cleanRule =<< cleanConfigOf ctx)
      result <- getp explain "result"
      case result of
        -- With clean off it shares the data the entity holds.
        VMap _ | not active -> setp explain "result" =<< clone result
        _ -> pure ()
    _ -> pure ()

-- The serialised context leaves the pipeline (a logger, an error dump), so
-- it is cleaned; the live fields stay raw for the pipeline's own use.
contextToValue :: Context -> IO Value
contextToValue ctx = do
  op <- readIORef (cOp ctx)
  opm <- jo [("entity", Str (opEntity op)), ("name", Str (opName op)), ("input", Str (opInput op))]
  spec <- readIORef (cSpec ctx)
  result <- readIORef (cResult ctx)
  response <- readIORef (cResponse ctx)
  meta <- readIORef (cMeta ctx)
  ment <- readIORef (cEntity ctx)
  record <- jo [ ("id", Str (cId ctx)), ("op", opm), ("spec", spec)
               , ("entity", maybe VNoval (Str . eName) ment)
               , ("result", result), ("response", response), ("meta", meta) ]
  cleanUtil ctx record

-- ----- make_error / done -----

makeErrorUtil :: Context -> Maybe Value -> IO Value
makeErrorUtil ctx merr = do
  op <- readIORef (cOp ctx)
  let opname0 = opName op
      opname = if opname0 == "" || opname0 == "_" then "unknown operation" else opname0
  resultV <- readIORef (cResult ctx)
  result <- case resultV of VMap _ -> pure resultV; _ -> newResult =<< emptyMap
  setp result "ok" (VBool False)
  err <- case merr of
    Just e -> pure e
    Nothing -> do
      re <- getp result "err"; isE <- isErr re
      if isE then pure re else mkErr "unknown" "unknown error"
  em <- errMsg err
  msgV <- cleanUtil ctx (Str ("ProjectNameSDK: " ++ opname ++ ": " ++ em))
  let msg = vstring msgV
  setp result "err" VNoval
  ctrl <- readIORef (cCtrl ctx)
  -- The stage errors reach here without passing done, so the explain record
  -- is cleaned on this path too.
  cleanExplain ctx
  explain <- getp ctrl "explain"
  case explain of
    VMap _ -> do e2 <- jo [("message", Str msg)]; setp explain "err" e2
    _ -> pure ()
  ecode <- cleanUtil ctx . Str =<< errCode err
  -- Cleaned COPIES: masking them can never mask the pipeline's own request.
  rv <- cleanUtil ctx =<< resultToValue result
  specV <- readIORef (cSpec ctx)
  sv <- case specV of VMap _ -> cleanUtil ctx =<< specToValue specV; _ -> pure VNoval
  status <- getp result "status"
  sdkErr <- jo [ ("__sdkerr__", VBool True), ("code", ecode), ("message", Str msg)
               , ("status", vint (toInt status)), ("result", rv), ("spec", sv) ]
  setp ctrl "err" sdkErr
  -- Fire PreUnexpected so observability features (metrics, telemetry, audit,
  -- debug) close/record error paths that never reach PreDone (e.g. a PrePoint
  -- rbac short-circuit). Fires after ctrl err is set so hooks can read the
  -- error; features guard against double-recording when PreDone already fired.
  scratchSet ctx unexpectedFiredKey (VBool True)
  featureHookUtil ctx "PreUnexpected"
  thr <- getp ctrl "throw"
  case thr of
    VBool False -> getp result "resdata"
    _ -> throwIO (SdkException sdkErr)

-- Set as makeError fires PreUnexpected, which fires once per operation.
unexpectedFiredKey :: String
unexpectedFiredKey = "__unexpected_fired__"

doneUtil :: Context -> IO Value
doneUtil ctx = do
  cleanExplain ctx
  ctrl <- readIORef (cCtrl ctx)
  explain <- getp ctrl "explain"
  case explain of
    VMap _ -> do
      er <- getp explain "result"
      case er of VMap _ -> delp er "err"; _ -> pure ()
    _ -> pure ()
  resultV <- readIORef (cResult ctx)
  case resultV of
    VMap _ -> do
      ok <- getp resultV "ok"
      if isTrueV ok then getp resultV "resdata" else makeErrorUtil ctx Nothing
    _ -> makeErrorUtil ctx Nothing

-- ----- feature utilities -----

featureHookUtil :: Context -> String -> IO ()
featureHookUtil ctx name = do
  mcl <- readIORef (cClient ctx)
  case mcl of
    Nothing -> pure ()
    Just cl -> do fs <- readIORef (clFeatures cl); mapM_ (\f -> fHook f name ctx) fs

featureAddUtil :: Context -> Feature -> IO ()
featureAddUtil ctx f = do
  cl <- cc ctx
  fopts <- readIORef (fOptions f)
  let posOpt k = do
        v <- case fopts of VMap _ -> getp fopts k; _ -> pure VNoval
        pure (case v of Str s -> Just s; _ -> Nothing)
  before <- posOpt "__before__"
  after <- posOpt "__after__"
  replace <- posOpt "__replace__"
  feats <- readIORef (clFeatures cl)
  let hasPos = before /= Nothing || after /= Nothing || replace /= Nothing
      go _ [] = Nothing
      go acc (ef : rest)
        | before == Just (fName ef) = Just (reverse acc ++ (f : ef : rest))
        | after == Just (fName ef) = Just (reverse acc ++ (ef : f : rest))
        | replace == Just (fName ef) = Just (reverse acc ++ (f : rest))
        | otherwise = go (ef : acc) rest
      positioned = if hasPos then go [] feats else Nothing
  case positioned of
    Just l -> writeIORef (clFeatures cl) l
    Nothing -> writeIORef (clFeatures cl) (feats ++ [f])

featureInitUtil :: Context -> Feature -> IO ()
featureInitUtil ctx f = do
  fopts <- featureOptions ctx (fName f)
  active <- getp fopts "active"
  when (isTrueV active) (fInit f ctx fopts)

-- ----- prepare / param -----

-- The API definition is authoritative: a POST-only or PATCH-based API
-- exposes `update` as POST or PATCH, not the PUT the op name implies. Only
-- fall back to the op-name convention when the point has no method.
prepareMethodUtil :: Context -> IO String
prepareMethodUtil ctx = do
  point <- readIORef (cPoint ctx)
  pm <- getp point "method"
  case pm of
    Str m | not (null m) -> pure (map toUpper m)
    _ -> do
      op <- readIORef (cOp ctx)
      pure $ case opName op of
        "create" -> "POST"; "update" -> "PUT"; "load" -> "GET"
        "list" -> "GET"; "remove" -> "DELETE"; "patch" -> "PATCH"
        -- NO CATCH-ALL GET. The ts reference returns methodMap[key], which is
        -- undefined for an op the map does not name — the request is then
        -- rejected rather than silently issued. A `_ -> "GET"` here turned
        -- every unrecognised op into a GET, which is both a divergence from
        -- the corpus (which expects no method for opname "bad") and the more
        -- dangerous of the two behaviours: a mistyped or unsupported op
        -- quietly fetched. Found by the primary corpus on its first run.
        _ -> ""

prepareHeadersUtil :: Context -> IO Value
prepareHeadersUtil ctx = do
  own <- headerTexts =<< option ctx (optionEntry "headers")

  -- A call's own headers replace the client's of the same name, whatever its case.
  call <- callHeaders ctx
  case call of
    VMap _ -> do
      cleanAddSensitiveUtil ctx =<< jo [("headers", call)]
      names <- keysof call
      forM_ names $ \name -> do
        dropHeaders own [lowerS name]
        v <- getpropRaw call name
        unless (isNullish v) (setp own name v)
    _ -> pure ()

  point <- readIORef (cPoint ctx)
  out <- mediaHeaders point own

  -- A header argument replaces a default of the same name, whatever its case.
  hargs <- callArgs ctx "header"
  forM_ hargs $ \(_, wire, val) -> when (not (isNullish val)) $ do
    let key = lowerS wire
    dropHeaders out [key]
    setp out key . Str =<< headerValue key val

  -- A cookie argument travels in the cookie header, form serialized and
  -- percent-encoded, replacing a same-named cookie the caller's headers send.
  cargs <- callArgs ctx "cookie"
  let sent = filter (\(_, _, val) -> not (isNullish val)) cargs
  when (not (null sent)) $ do
    names <- fmap concat $ mapM (\(_, wire, val) -> case val of
      VMap _ -> keysof val >>= mapM escurlS
      _ -> pure [wire]) sent
    kept <- sentCookies out names
    pairs <- mapM (\(_, wire, val) -> cookiePair wire val) sent
    setCookies out (kept ++ filter (/= "") pairs)

  -- One cookie header goes out, however often the caller spells its name.
  spelled <- filter ((== "cookie") . lowerS) <$> keysof out
  when (1 < length spelled) (setCookies out =<< sentCookies out [])

  pure out

-- The headers a call passes itself, as the text that goes out.
callHeaders :: Context -> IO Value
callHeaders ctx = do
  ctrl <- readIORef (cCtrl ctx)
  call <- case ctrl of VMap _ -> getp ctrl "headers"; _ -> pure VNoval
  case call of VMap _ -> headerTexts call; _ -> pure VNoval

-- A null stays, since it drops the client's header of its name.
headerTexts :: Value -> IO Value
headerTexts headers = do
  names <- case headers of VMap _ -> keysof headers; _ -> pure []
  jo =<< mapM (\name -> do
    val <- getpropRaw headers name
    (,) name <$> (if isNullish val then pure val else Str <$> headerValue name val)) names

headerValue :: String -> Value -> IO String
headerValue name val =
  intercalate (if "cookie" == lowerS name then "; " else ",") <$> simpleItems val

-- The simple style of a path or a header: a list's items, or a map's names and
-- values in turn.
simpleItems :: Value -> IO [String]
simpleItems val = case val of
  VMap _ -> fmap concat . mapM (\(k, v) -> (\text -> [k, text]) <$> wireText v) =<< heldPairs val
  VList _ -> mapM wireText . filter (not . isNullish) =<< listItems val
  _ -> if isNullish val then pure [] else (: []) <$> wireText val

-- The text that goes out: a list or a map as its JSON text, unless it holds
-- itself. Struct's own gives a large number an exponent.
wireText :: Value -> IO String
wireText val = case val of
  VNum _ -> pure (vstring val)
  _ | isnode val -> hasCycle val >>= \endless -> (if endless then stringify else jsonifyCompact) val
    | otherwise -> stringify val

-- Removes the headers of these lower-case names, however each is spelled.
dropHeaders :: Value -> [String] -> IO ()
dropHeaders headers names = case headers of
  VMap _ -> keysof headers >>= mapM_ (delp headers) . filter ((`elem` names) . lowerS)
  _ -> pure ()

-- The names a map holds a value for, each with it.
heldPairs :: Value -> IO [(String, Value)]
heldPairs bag = case bag of
  VMap _ -> do
    ks <- keysof bag
    vals <- mapM (getpropRaw bag) ks
    pure [(k, v) | (k, v) <- zip ks vals, not (isNullish v)]
  _ -> pure []

-- The control of a direct call, with the headers it passes beside it over the
-- control's own.
directCtrl :: Value -> IO Value
directCtrl fetchargs = do
  given <- toMap <$> getp fetchargs "ctrl"
  ctrl <- case given of VMap _ -> pure given; _ -> emptyMap
  call <- getp fetchargs "headers"
  case call of
    VMap _ -> do
      out <- copyMap ctrl
      headers <- copyMap =<< getp ctrl "headers"
      names <- keysof call
      dropHeaders headers (map lowerS names)
      forM_ names $ \name -> getpropRaw call name >>= setp headers name
      setp out "headers" headers
      pure out
    _ -> pure ctrl

-- A name after the place it is sent in. A header's has no case; a cookie's
-- and a query parameter's have one.
placed :: String -> String -> (String, String)
placed at name = (at, if "header" == at then lowerS name else name)

parted :: String -> (String, String)
parted pair = let (name, rest) = break (== '=') pair in (trimWs name, trimWs (drop 1 rest))

unescaped :: String -> String
unescaped text = maybe text id (percentDecode text)

pathQuery :: Value -> [(String, String)]
pathQuery path = case path of
  Str p | (_, query, _) <- partUrl p ->
    [ (unescaped name, val) | pair <- splitOnChar '&' (drop 1 query), not (null pair)
    , let (name, val) = parted pair ]
  _ -> []

cookieNames :: [String] -> [(String, String)]
cookieNames = map (placed "cookie" . fst . parted)

namesIn :: Value -> Value -> Value -> IO [(String, String)]
namesIn headers query path = do
  held <- heldPairs headers
  cookies <- sentCookies headers []
  asked <- heldPairs query
  pure (map (placed "header" . fst) held ++ cookieNames cookies
    ++ map (placed "query" . fst) (asked ++ [(name, Str val) | (name, val) <- pathQuery path]))

-- The names a call passes itself: in its headers, in the header and cookie
-- arguments its operation declares, and in the query of a direct call or of
-- the path. A query argument gives way to the client's credential: the types
-- name it, so a call may pass a placeholder there.
ownNames :: Context -> IO [(String, String)]
ownNames ctx = do
  let given kind = filter (\(_, _, val) -> not (isNullish val)) <$> callArgs ctx kind
      under key m = case m of VMap _ -> getp m key; _ -> pure VNoval
  hargs <- given "header"
  cookies <- mapM (\(_, wire, val) -> cookiePair wire val) =<< given "cookie"
  call <- callHeaders ctx
  direct <- under "direct" =<< readIORef (cOut ctx)
  query <- under "query" direct
  asked <- under "path" direct
  path <- if isNullish asked then under "orig" =<< readIORef (cPoint ctx) else pure asked
  names <- namesIn call query path
  pure ([placed "header" wire | (_, wire, _) <- hargs]
    ++ cookieNames (cookieKeep (intercalate ";" cookies) []) ++ names)

-- The names under which a request carries what the caller wrote.
sentNames :: Value -> IO [(String, String)]
sentNames specV = do
  headers <- getp specV "headers"
  query <- getp specV "query"
  path <- getp specV "path"
  namesIn headers query path

trimWs :: String -> String
trimWs = dropWhileEnd isSpace . dropWhile isSpace

lowerS :: String -> String
lowerS = map toLower

-- The form style of a cookie parameter: a list repeats the name, a map sends
-- its own keys, and every value is percent-encoded.
cookiePair :: String -> Value -> IO String
cookiePair wire val = do
  let esc v = wireText v >>= escurlS
  pairs <- case val of
    VList _ -> do
      xs <- listItems val
      mapM (\x -> do e <- esc x; pure (wire ++ "=" ++ e)) xs
    VMap _ -> do
      ks <- keysof val
      mapM (\k -> do v <- getp val k; e <- esc v; ek <- escurlS k; pure (ek ++ "=" ++ e)) ks
    _ -> do e <- esc val; pure [wire ++ "=" ++ e]
  pure (intercalate "; " pairs)

-- The caller's cookie pieces with the named cookies removed: a cookie is one
-- `;`-delimited piece, whatever its value holds.
cookieKeep :: String -> [String] -> [String]
cookieKeep header names =
  [ cookie | piece <- splitOnChar ';' header, let cookie = trimWs piece
  , cookie /= "", trimWs (takeWhile (/= '=') cookie) `notElem` names ]

-- The cookies these headers send, however the header is spelled, less the
-- named ones.
sentCookies :: Value -> [String] -> IO [String]
sentCookies headers names = do
  held <- heldPairs headers
  pure (concat [cookieKeep s names | (k, Str s) <- held, "cookie" == lowerS k])

setCookies :: Value -> [String] -> IO ()
setCookies headers cookies = do
  dropHeaders headers ["cookie"]
  unless (null cookies) (setp headers "cookie" (Str (intercalate "; " cookies)))

-- A media type without its parameters, in small letters.
mediaOf :: String -> String
mediaOf = lowerS . trimWs . takeWhile (/= ';')

isJsonMedia :: String -> Bool
isJsonMedia t =
  let media = mediaOf t
  in media == "application/json" || media == "text/json" || "+json" `isSuffixOf` media

-- Text is no declared type, text/*, or a structured text format; any other
-- type is bytes.
isTextMedia :: String -> Bool
isTextMedia t =
  let media = mediaOf t
  in null media || "text/" `isPrefixOf` media
       || any (`isInfixOf` media)
            ["json", "xml", "html", "javascript", "ecmascript", "yaml", "urlencoded", "graphql"]

-- A response whose body is bytes: by the model, or by the type it declares.
isBinaryResponse :: Value -> String -> IO Bool
isBinaryResponse point ctype = do
  binary <- getpathS point "response.binary"
  pure (isTrueV binary || not (isTextMedia ctype))

-- A server's event stream: text, and no record. A 204 or a 304 has no body.
isEventStream :: Int -> Value -> IO Bool
isEventStream status headers = do
  ctype <- headerText headers "content-type"
  pure (status < 400 && status `notElem` [204, 304] && "text/event-stream" == mediaOf ctype)

-- The declared JSON type alone, else every declared type in model order; nothing without a body.
acceptOf :: Value -> IO (Maybe String)
acceptOf point = do
  res <- getp point "response"
  media <- getStrD res "media" ""
  kind <- getStrD res "kind" ""
  altsV <- getp res "alternatives"
  alts <- case altsV of VList _ -> listItems altsV; _ -> pure []
  ms <- mapM (\a -> getStrD a "media" "") alts
  pure (if media == "" then Nothing
        else if kind == "json" then Just media
        else Just (intercalate ", " (media : filter (/= "") ms)))

hasHeader :: Value -> String -> IO Bool
hasHeader headers name = any ((== name) . lowerS) <$> keysof headers

-- A caller's accept wins. A declared request type replaces each JSON
-- content-type, the SDK default, and leaves any other the caller set.
mediaHeaders :: Value -> Value -> IO Value
mediaHeaders point headers = do
  accept <- acceptOf point
  hasAccept <- hasHeader headers "accept"
  case accept of
    Just a | not hasAccept -> setp headers "accept" (Str a)
    _ -> pure ()
  body <- getp point "body"
  kind <- getStrD body "kind" ""
  media <- getStrD body "media" ""
  when ((kind == "raw" || kind == "json") && media /= "") $ do
    ks <- keysof headers
    forM_ ks $ \k -> when (lowerS k == "content-type") $ do
      v <- getp headers k
      when (isJsonMedia (vstring v)) (delp headers k)
    hasCT <- hasHeader headers "content-type"
    when (not hasCT) (setp headers "content-type" (Str media))
  pure headers

paramUtil :: Context -> Value -> IO Value
paramUtil ctx paramdef = do
  point <- readIORef (cPoint ctx)
  specV <- readIORef (cSpec ctx)
  mtch <- readIORef (cMatch ctx)
  reqmatch <- readIORef (cReqmatch ctx)
  key <- case paramdef of Str s -> pure s; _ -> getStrD paramdef "name" ""
  akey <- pointAlias point key
  v1 <- getp reqmatch key
  v2 <- if isNoval v1 then getp mtch key else pure v1
  when (isNoval v2 && not (null akey)) $
    case specV of
      VMap _ -> do sa <- getp specV "alias"; setp sa akey (Str key)
      _ -> pure ()
  paramValue ctx point key

pointAlias :: Value -> String -> IO String
pointAlias point key = do
  aliasV <- case point of VMap _ -> getp point "alias"; _ -> pure VNoval
  case aliasV of VMap _ -> getStrD aliasV key ""; _ -> pure ""

-- The value the call or its entity gives a point's parameter, under its name
-- or the point's alias for it, else the client's default for a declared one.
paramValue :: Context -> Value -> String -> IO Value
paramValue ctx point key = do
  mtch <- readIORef (cMatch ctx)
  reqmatch <- readIORef (cReqmatch ctx)
  dat <- readIORef (cData ctx)
  reqdata <- readIORef (cReqdata ctx)
  akey <- pointAlias point key
  let orElse v act = if isNoval v then act else pure v
  v1 <- getp reqmatch key
  v2 <- orElse v1 (getp mtch key)
  v3 <- if isNoval v2 && not (null akey) then getp reqmatch akey else pure v2
  v4 <- orElse v3 (getp reqdata key)
  v5 <- orElse v4 (getp dat key)
  v6 <- if isNoval v5 && not (null akey)
    then do a <- getp reqdata akey; orElse a (getp dat akey)
    else pure v5
  orElse v6 $ do
    defs <- argDefs point "params"
    found <- filterM (\pd -> case pd of
      VMap _ -> (== key) <$> getStrD pd "name" ""
      _ -> pure False) defs
    case found of
      (pd : _) -> do orig <- getStrD pd "orig" ""; paramDefault ctx key orig
      [] -> pure VNoval

-- The client's params option for a parameter, under the model's name for it,
-- else the API's.
paramDefault :: Context -> String -> String -> IO Value
paramDefault ctx name orig = do
  params <- option ctx (optionEntry "params")
  case params of
    VMap _ -> do
      v <- getp params name
      if isNoval v && not (null orig) then getp params orig else pure v
    _ -> pure VNoval

-- The model's names, sorted, for a name the API gives a path parameter, from
-- every point the config declares.
modelNames :: Context -> String -> IO [String]
modelNames ctx orig = do
  config <- readIORef (cConfig ctx)
  let members v = case v of
        VMap _ -> keysof v >>= mapM (getp v)
        _ -> pure []
      under key v = case v of
        VMap _ -> getp v key >>= members
        _ -> pure []
  entities <- under "entity" config
  ops <- concat <$> mapM (under "op") entities
  points <- concat <$> mapM (\op -> case op of
    VMap _ -> do pl <- getp op "points"; case pl of VList _ -> listItems pl; _ -> pure []
    _ -> pure []) ops
  defs <- concat <$> mapM (\pt -> case pt of VMap _ -> argDefs pt "params"; _ -> pure []) points
  names <- concat <$> mapM (\pd -> case pd of
    VMap _ -> do
      name <- getStrD pd "name" ""
      o <- getStrD pd "orig" ""
      pure [name | name /= "", o == orig]
    _ -> pure []) defs
  pure (sortBy compare (nub names))

-- The client's params option for a placeholder of a direct call's path, which
-- has no point to name its parameter: under the first model name the API's
-- name stands for, in sorted order, that the option holds, else the API's.
directDefault :: Context -> String -> IO Value
directDefault ctx name = modelNames ctx name >>= go
  where
    go [] = paramDefault ctx name ""
    go (model : rest) = do
      v <- paramDefault ctx model ""
      if isNullish v then go rest else pure v

withQuery :: String -> String -> String
withQuery path given
  | null text = path
  | otherwise = route ++ query ++ sep ++ text ++ fragment
  where
    text = case given of { (lead : rest) | lead `elem` "?&" -> rest; _ -> given }
    (route, query, fragment) = partUrl path
    sep | null query = "?"
        | last query `elem` "?&" = ""
        | otherwise = "&"

-- A raw request's arguments as the pipeline reads them: its path takes a query
-- given as text. One that holds no names is refused.
directArgs :: Value -> IO Value
directArgs fetchargs = do
  let refused why = throwIO . SdkException =<< mkErr "request_args_invalid" ("raw request: " ++ why)
      named v = case v of { VMap _ -> True; _ -> isNullish v }
  unless (named fetchargs) $ refused ("takes a map of arguments, got " ++ kindOf fetchargs)
  args <- copyMap fetchargs
  asked <- getp args "query"
  case asked of
    Str text -> do
      path <- getStrD args "path" ""
      setp args "path" (Str (withQuery path text))
      setp args "query" VNull
    _ -> pure ()
  forM_ ["headers", "query", "params"] $ \name -> do
    v <- getp args name
    unless (named v) $ refused (show name ++ " takes names with their values, got " ++ kindOf v)
  pure args

-- A direct call's path parameters: the call's own, and the client's params
-- option for each other placeholder its path names.
directParams :: Context -> String -> Value -> IO Value
directParams ctx path params = do
  out <- emptyMap
  case params of
    VMap _ -> keysof params >>= mapM_ (\k -> getp params k >>= setp out k)
    _ -> pure ()
  forM_ [name | Just name <- map placeholderName (placeholders path)] $ \name -> do
    given <- getp out name
    when (isNullish given) $ do
      v <- directDefault ctx name
      unless (isNullish v) (setp out name v)
  pure out

-- The names of a point's path parameters, from its args.params.
pointParamNames :: Value -> IO [String]
pointParamNames point = do
  defs <- argDefs point "params"
  fmap concat $ mapM (\pd -> case pd of
    Str s -> pure [s]
    VMap _ -> do nm <- getStrD pd "name" ""; pure [nm | nm /= ""]
    _ -> pure []) defs

-- A declared header, cookie or query argument of the point: the name it
-- travels under, and the value the call passes in its match or data.
callArgs :: Context -> String -> IO [(String, String, Value)]
callArgs ctx kind = do
  point <- readIORef (cPoint ctx)
  defs <- argDefs point kind
  reqmatch <- readIORef (cReqmatch ctx)
  reqdata <- readIORef (cReqdata ctx)
  fmap concat $ mapM (\ad -> do
    name <- getStrD ad "name" ""
    if name == "" then pure [] else do
      orig <- getStrD ad "orig" ""
      mv <- getp reqmatch name
      val <- if isNullish mv then getp reqdata name else pure mv
      pure [(name, if orig == "" then name else orig, val)]) defs

argDefs :: Value -> String -> IO [Value]
argDefs point kind = do
  args <- getp point "args"
  al <- case args of VMap _ -> getp args kind; _ -> pure VNoval
  case al of VList _ -> listItems al; _ -> pure []

prepareParamsUtil :: Context -> IO Value
prepareParamsUtil ctx = do
  point <- readIORef (cPoint ctx)
  args <- getp point "args"
  params <- case args of
    VMap _ -> do p <- getp args "params"; case p of VList _ -> listItems p; _ -> pure []
    _ -> pure []
  out <- emptyMap
  u <- cu ctx
  pfn <- readIORef (uParam u)
  forM_ params $ \pd -> do
    v <- pfn ctx pd
    when (not (isNoval v)) $
      case pd of
        VMap _ -> do nm <- getStrD pd "name" ""; when (nm /= "") (setp out nm v)
        _ -> pure ()
  pure out

preparePathUtil :: Context -> IO String
preparePathUtil ctx = do
  point <- readIORef (cPoint ctx)
  p <- getp point "parts"
  parts <- case p of VList _ -> pure p; _ -> emptyList
  join_ parts

prepareQueryUtil :: Context -> IO Value
prepareQueryUtil ctx = do
  point <- readIORef (cPoint ctx)
  rmV <- readIORef (cReqmatch ctx)
  reqmatch <- case rmV of VMap _ -> pure rmV; _ -> emptyMap
  pl <- getp point "params"
  params <- case pl of VList _ -> listItems pl; _ -> pure []
  let argNames kind = argDefs point kind >>= mapM (\d -> getStrD d "name" "")

  -- A path parameter travels in the path. The generated config lists them as
  -- args.params, which prepareParams reads; params is the older list of names.
  aparams <- argNames "params"
  let inpath = [s | Str s <- params] ++ aparams

  -- A query parameter travels under the name the definition gives it, its
  -- orig, which the model may have renamed for the caller.
  qdefs <- argDefs point "query"
  wires <- mapM (\d -> do n <- getStrD d "name" ""; o <- getStrD d "orig" ""; pure (n, o)) qdefs
  let declared = [n | (n, _) <- wires, n /= ""]
      wireOf k = case [o | (n, o) <- wires, n == k, o /= ""] of (o : _) -> o; [] -> k

  -- A header or cookie argument travels in the headers, and a field the point's
  -- body declares in the body, unless a query parameter shares its name.
  hnames <- argNames "header"
  cnames <- argNames "cookie"
  fields <- pointFields point
  let elsewhere = filter (`notElem` declared) (hnames ++ cnames ++ fields)

  out <- emptyMap
  ks <- keysof reqmatch
  forM_ ks $ \k -> do
    v <- getp reqmatch k
    when (not (isNullish v) && k /= "$action" && k `notElem` inpath && k `notElem` elsewhere)
      (setp out (wireOf k) v)

  -- A create or update passes its query arguments in its data, and the
  -- client's params option gives one the call does not.
  qargs <- callArgs ctx "query"
  forM_ qargs $ \(name, wire, val) -> when (name `notElem` inpath) $ do
    sent <- getp out wire
    v <- if isNullish val && isNullish sent then paramDefault ctx name wire else pure val
    when (not (isNullish v)) (setp out wire v)
  pure out

pointFields :: Value -> IO [String]
pointFields point = do
  fl <- getp point "fields"
  items <- case fl of VList _ -> listItems fl; _ -> pure []
  pure [s | Str s <- items]

prepareBodyUtil :: Context -> IO Value
prepareBodyUtil ctx = do
  op <- readIORef (cOp ctx)
  point <- readIORef (cPoint ctx)
  declared <- getp point "body"
  kind <- getStrD declared "kind" ""
  body <- if opInput op /= "data" then do
      fields <- pointFields point
      if null fields then pure VNoval else matchBody ctx fields
    else if kind == "raw"
      then readIORef (cReqdata ctx) >>= \rd -> getp rd "$body"
      else transformRequestUtil ctx
  -- Where the definition declares no body, one goes out only where the call
  -- gives more than the operation's arguments.
  unused <- if kind == "none" then isempty body else pure False
  pure (if unused then VNoval else body)

-- A list, load or remove routed to a method with a body sends the match
-- fields that body declares, never a path parameter, and never a header,
-- cookie or query argument the body does not also declare as a field.
matchBody :: Context -> [String] -> IO Value
matchBody ctx fields = do
  point <- readIORef (cPoint ctx)
  pl <- getp point "params"
  params <- case pl of VList _ -> listItems pl; _ -> pure []
  pnames <- argDefs point "params" >>= mapM (\d -> getStrD d "name" "")
  routedArgs <- forM ["header", "cookie", "query"] $ \kind -> do
    defs <- argDefs point kind
    concat <$> forM defs (\d -> do
      f <- getp d "field"
      if isTrueV f then pure [] else (: []) <$> getStrD d "name" "")
  let routed = [p | Str p <- params] ++ pnames ++ concat routedArgs
  rmV <- readIORef (cReqmatch ctx)
  body <- emptyMap
  forM_ fields $ \name -> do
    v <- case rmV of VMap _ -> getp rmV name; _ -> pure VNoval
    when (not (isNullish v) && name /= "$action" && name `notElem` routed) (setp body name v)
  pure body

-- ------------------------------------------------------------------
-- graphql (transport)
--
-- GraphQL transport. API-INDEPENDENT: every GraphQL SDK this generator
-- produces uses this code unchanged. The API-specific part — which
-- operations exist and what each one's document is — is model data, computed
-- once by apidef and emitted into Config.
--
-- Two jobs:
--
--   graphqlBodyUtil   — build { query, variables } for a point, binding the
--                       op's arguments to the document's declared variables.
--
--   graphqlErrorsUtil — lift a GraphQL failure into an SDK error. GraphQL
--                       reports failures as a top-level `errors` array under
--                       HTTP 200, so the status-driven path in resultBasic
--                       never sees them.
-- ------------------------------------------------------------------

-- Content type every GraphQL-over-HTTP request uses.
graphqlContentType :: String
graphqlContentType = "application/json"

-- What a server calls an error's kind, less its separators, by the SDK's code.
graphqlKinds :: [(String, [String])]
graphqlKinds =
  [ ("request_notfound", ["NOTFOUND"])
  , ("request_auth", ["AUTH", "FORBIDDEN", "ACCESSDENIED", "INSUFFICIENTSCOPES"])
  , ("request_ratelimit", ["RATELIMIT", "TOOMANY", "THROTTLED"])
  , ("request_invalid", ["BADUSERINPUT", "VALIDATION", "INVALID"]) ]

-- A server names the kind in `extensions.code`, in `extensions.type` or beside
-- the message in `type`; the first of them that says one listed above decides.
graphqlErrorCode :: Value -> IO String
graphqlErrorCode gqlerr = do
  ext <- getp gqlerr "extensions"
  kinds <- sequence [getStrD ext "code" "", getStrD ext "type" "", getStrD gqlerr "type" ""]
  pure (case [ code | kind <- kinds
                    , let said = [c | c <- map toUpper kind, c `elem` (['A' .. 'Z'] ++ ['0' .. '9'])]
                    , (code, names) <- graphqlKinds, any (`isInfixOf` said) names ] of
    code : _ -> code
    [] -> "request_graphql")

-- Build the request body for a GraphQL point.
--
-- Variables come from the op's own arguments: a named variable binds to the
-- like-named argument (`from`), and the input-object variable (empty `from`)
-- takes the rest of the request data — which is what makes a generated
-- create/update call look exactly like its REST equivalent.
graphqlBodyUtil :: Context -> IO Value
graphqlBodyUtil ctx = do
  point <- readIORef (cPoint ctx)
  gql <- getp point "graphql"
  case gql of
    VMap _ -> do
      -- reqmatch/reqdata hold the caller's arguments for THIS call;
      -- data/match hold the entity's current state. Which pair depends on
      -- whether the op takes match or data input. A named variable falls
      -- back to the current state, so updating a loaded entity with just
      -- {title} still binds the stored id the mutation requires.
      op <- readIORef (cOp ctx)
      let datainput = opInput op == "data"
      rsV <- readIORef (if datainput then cReqdata ctx else cReqmatch ctx)
      dsV <- readIORef (if datainput then cData ctx else cMatch ctx)
      reqsrc <- case rsV of VMap _ -> pure rsV; _ -> emptyMap
      datasrc <- case dsV of VMap _ -> pure dsV; _ -> emptyMap
      variables <- emptyMap
      vl <- getp gql "vars"
      varlist <- case vl of VList _ -> listItems vl; _ -> pure []
      froms <- mapM (\spec -> getStrD spec "from" "") varlist
      forM_ varlist $ \spec -> case spec of
        VMap _ -> do
          name <- getStrD spec "name" ""
          from <- getStrD spec "from" ""
          when (not (null name)) $
            if null from
              then do
                -- The input object IS the request body, less the action
                -- selector, an SDK-side point discriminator, and each name
                -- another variable takes.
                body <- emptyMap
                ks <- keysof reqsrc
                forM_ ks $ \k -> when (k `notElem` "$action" : froms) $ do
                  v <- getp reqsrc k
                  setp body k v
                setp variables name body
              else do
                -- Only send variables the caller actually supplied: sending
                -- an explicit null would clear a field on many APIs.
                v0 <- getp reqsrc from
                val <- if isNullish v0 then getp datasrc from else pure v0
                when (not (isNullish val)) (setp variables name val)
        _ -> pure ()
      doc <- getp gql "doc"
      jo [("query", doc), ("variables", variables)]
    _ -> pure VNoval

-- Inspect a decoded GraphQL response body and record a failure when the
-- server reported one. Returns True when an error was recorded.
--
-- Partial data (`data` alongside `errors`) is treated as failure: the REST
-- surface has no partial-success concept, and silently returning half an
-- object would be worse than failing.
graphqlErrorsUtil :: Context -> IO Bool
graphqlErrorsUtil ctx = do
  resultV <- readIORef (cResult ctx)
  point <- readIORef (cPoint ctx)
  kind <- getStrD point "kind" ""
  case resultV of
    VMap _ | kind == "graphql" -> do
      body <- getp resultV "body"
      ev <- getp body "errors"
      errors <- case ev of VList _ -> listItems ev; _ -> pure []
      if null errors
        then pure False
        else do
          let firsterr = head errors
              n = length errors
          m0 <- getStrD firsterr "message" ""
          let m1 = if null m0 then "graphql error" else m0
              msg = if 1 < n then m1 ++ " (+" ++ show (n - 1) ++ " more)" else m1
          code <- graphqlErrorCode firsterr
          e <- mkErr code ("graphql: " ++ msg)
          setp resultV "err" e
          setp resultV "ok" (VBool False)
          pure True
    _ -> pure False

-- The API's first set: a config that declares none is an SDK configured
-- with authentication off.
firstSet :: Context -> IO Value
firstSet ctx = do
  cfg <- readIORef (cConfig ctx)
  firstOf =<< getp cfg "sets"

-- Whether the config declares a set, without which no credential is placed.
authDeclared :: Context -> IO Bool
authDeclared ctx = not . null <$> (setSchemes =<< firstSet ctx)

-- A path into a scheme; nothing where there is no scheme.
schemeAt :: Value -> String -> IO Value
schemeAt scheme path = case scheme of VMap _ -> getpathS scheme path; _ -> pure VNoval

prepareAuthUtil :: Context -> UResult
prepareAuthUtil ctx = do
  specV <- readIORef (cSpec ctx)
  first <- setSchemes =<< firstSet ctx
  case specV of
    -- A config that declares no set is an SDK configured with authentication
    -- off: it places no credential and clears none.
    VMap _ | null first -> pure (specV, Nothing)
    VMap _ -> do
      set <- declaredSet ctx
      schemes <- setSchemes set
      headers <- getp specV "headers"
      let lone = 1 == length schemes
      off <- (\v -> case v of VBool False -> True; _ -> False) <$> option ctx (optionEntry "auth.active")
      own <- ownNames ctx
      -- What a call passes itself under the scheme's name is its credential.
      let ownCarries scheme = any (`elem` own) <$> schemeNames ctx [scheme] lone
      -- A client with auth switched off sends no credential, and is marked
      -- before its set is read.
      lacking0 <- if off then filterM (fmap not . ownCarries) schemes else pure []
      done <- foldM (\st scheme -> do
          kind <- vstring <$> getp scheme "kind"
          signs <- if "hmac" == kind then isTrueV <$> featureOption ctx "hmac" "active" else pure False
          carries <- ownCarries scheme
          let lacks feature = st { asMarked = True, asLacking = asLacking st ++ [scheme]
                                 , asFeature = maybe feature Just (asFeature st) }
          -- The hmac feature writes the signature on each attempt, after this step.
          if signs then pure st { asSigned = True }
          else if carries then pure st { asMarked = True }
          else if "hmac" == kind then pure (lacks (Just "hmac"))
          else do
            at <- schemePlacement ctx scheme lone
            cred <- schemeCredential ctx scheme (plWhere at)
            case cred of
              Nothing -> do
                -- The secrets feature refreshes a token where the caller holds none.
                refreshes <- (\f -> "secrets" == vstring f) <$> getp scheme "feature"
                pure (lacks (if refreshes then Just "secrets" else Nothing))
              Just c -> do
                -- A raw credential (empty prefix, e.g. an apiKey scheme) goes in
                -- as-is; only a non-empty prefix (Bearer/Basic/OAuth) is space-joined.
                let value = if "header" == plWhere at && not (null (plPrefix at))
                      then plPrefix at ++ " " ++ c else c
                pure st { asMarked = True, asSends = asSends st ++ [(at, value)] })
        AuthStep { asMarked = off, asSigned = False, asSends = [], asLacking = lacking0, asFeature = Nothing }
        (if off then [] else schemes)
      when (asSigned done || not (null (asSends done))) $ do
        query <- getp specV "query"
        mapM_ (delp query) =<< dropCaller ctx headers own (asLacking done)
      -- What the caller set carries, read before the credentials go in.
      registerCaller ctx specV own
      carried <- sentNames specV
      forM_ (asSends done) $ \(at, value) ->
        placeCredential specV (plWhere at) (plName at) value
      when (asMarked done) (credentialMark ctx set (asLacking done) carried (asFeature done))
      pure (specV, Nothing)
    _ -> do e <- mkErr "auth_no_spec" "Expected context spec property to be defined."; pure (VNoval, Just e)

-- What prepareAuthUtil found of the schemes read so far: whether one is its to
-- mark, whether one signs, what it sends where, those it lacks a credential
-- for, and the feature the first of them needed.
data AuthStep = AuthStep
  { asMarked :: Bool, asSigned :: Bool, asSends :: [(Placement, String)]
  , asLacking :: [Value], asFeature :: Maybe String }

data Placement = Placement { plWhere :: String, plDeclared :: String, plName :: String, plPrefix :: String }

-- Where a scheme sends its credential, and under what name. A set of one
-- scheme takes the client's auth.name and auth.prefix options, beneath which
-- make_options sets the scheme's own.
schemePlacement :: Context -> Value -> Bool -> IO Placement
schemePlacement ctx scheme lone = do
  inV <- schemeAt scheme "auth.in"
  nameV <- schemeAt scheme "auth.name"
  asked <- if lone then option ctx (optionEntry "auth.name") else pure VNoval
  prefixV <- if lone then option ctx (optionEntry "auth.prefix") else schemeAt scheme "auth.prefix"
  let at = case inV of
        Str s | lowerS s `elem` ["query", "cookie"] -> lowerS s
        _ -> "header"
      fold n = if "header" == at then lowerS n else n
      declared = fold (case nameV of Str s | not (null s) -> s; _ -> "Authorization")
  pure Placement
    { plWhere = at, plDeclared = declared
    , plName = case asked of Str s | not (null s) -> fold s; _ -> declared
    , plPrefix = case prefixV of Str p -> p; _ -> "" }

-- The names the schemes send a credential under, each after its place: the
-- declared one and the client's own; a signature's header, which the hmac
-- feature writes.
schemeNames :: Context -> [Value] -> Bool -> IO [(String, String)]
schemeNames ctx schemes lone = fmap concat $ forM schemes $ \scheme -> do
  kind <- vstring <$> getp scheme "kind"
  if "hmac" == kind
    then do
      header <- schemeAt scheme "hmac.header"
      pure [placed "header" n | Str n <- [header], not (null n)]
    else do
      at <- schemePlacement ctx scheme lone
      pure [(plWhere at, plDeclared at), (plWhere at, plName at)]

-- The names these schemes and the client's own set send a credential under.
namesWith :: Context -> [Value] -> IO [(String, String)]
namesWith ctx schemes = do
  set <- setSchemes =<< declaredSet ctx
  (++) <$> schemeNames ctx schemes False <*> schemeNames ctx set (1 == length set)

-- The names any set of the API sends a credential under.
credentialNames :: Context -> IO [(String, String)]
credentialNames ctx = do
  cfg <- readIORef (cConfig ctx)
  every <- mapM setSchemes =<< valueList =<< getp cfg "sets"
  namesWith ctx (concat every)

-- What a scheme sends: the option its kind binds. The secrets feature places
-- what it resolves at the transport, after this step.
schemeCredential :: Context -> Value -> String -> IO (Maybe String)
schemeCredential ctx scheme at = do
  kind <- vstring <$> getp scheme "kind"
  cred <- slotOption ctx scheme Nothing
  let given v = case v of Str s | not (null s) -> Just s; _ -> Nothing
  -- HTTP Basic joins the user and the password, base64-encoded; it is a
  -- header scheme, and the password may be empty (RFC 7617).
  if "basic" /= kind || "header" /= at then pure (given cred) else case given cred of
    Nothing -> pure Nothing
    Just user -> do
      pass <- slotOption ctx scheme (Just "pass")
      let b64 = base64Encode (user ++ ":" ++ vstring pass)
      -- The joined, encoded pair is a wire form neither credential's own
      -- registration covers.
      cleanAddUtil ctx (Str b64)
      pure (Just b64)

-- Beside a credential of the client's, what the caller set under a scheme's
-- name stays only where the call passes it or its scheme lacks a credential.
-- Takes the rest out of the headers, and returns the query parameters that go.
dropCaller :: Context -> Value -> [(String, String)] -> [Value] -> IO [String]
dropCaller ctx headers own lacking = do
  first <- setSchemes =<< firstSet ctx
  set <- setSchemes =<< declaredSet ctx
  kept <- (own ++) <$> schemeNames ctx lacking (1 == length set)
  names <- filter (`notElem` kept) <$> namesWith ctx first
  let sentIn at = [name | (place, name) <- names, at == place]
  dropHeaders headers (sentIn "header")
  every <- sentCookies headers []
  cookies <- sentCookies headers (sentIn "cookie")
  when (length cookies < length every) (setCookies headers cookies)
  pure (sentIn "query")

registerNamed :: Context -> [(String, String)] -> (String, String) -> [Value] -> IO ()
registerNamed ctx names name vals = when (name `elem` names) $
  forM_ (filter (not . isNullish) vals) $ \v -> cleanAddUtil ctx . Str =<< wireText v

-- A value the caller sends under a scheme's name is a credential: a redirect
-- to another origin and a cleaned copy drop only what the registry knows. A
-- parameter the call does not pass itself may yet give way to what the secrets
-- feature resolves, so that feature registers those it leaves.
registerCaller :: Context -> Value -> [(String, String)] -> IO ()
registerCaller ctx specV own = do
  names <- credentialNames ctx
  headers <- getp specV "headers"
  held <- heldPairs headers
  forM_ held $ \(k, v) -> registerNamed ctx names (placed "header" k) [v]
  cookies <- map parted <$> sentCookies headers []
  forM_ cookies $ \(k, v) -> registerNamed ctx names (placed "cookie" k) [Str v, Str (unescaped v)]
  resolves <- isTrueV <$> featureOption ctx "secrets" "active"
  asked <- heldPairs =<< getp specV "query"
  forM_ [(placed "query" k, v) | (k, v) <- asked, not resolves || placed "query" k `elem` own] $
    \(name, v) -> registerNamed ctx names name [v]
  path <- getp specV "path"
  registerQuery ctx path =<< getp specV "params"

-- Registers what the query of a URL or a path carries under a scheme's name.
registerQuery :: Context -> Value -> Value -> IO ()
registerQuery ctx url params = do
  names <- credentialNames ctx
  forM_ (pathQuery url) $ \(name, val) -> do
    vals <- case (placeholderName val, params) of
      (Just key, VMap _) -> pure <$> getp params key
      _ -> pure [Str val, Str (unescaped val)]
    registerNamed ctx names (placed "query" name) vals

-- Whether the set's credential went onto this request, kept on the call's
-- context for the error a 401 or 403 becomes, with the feature it needed and
-- lacked. A scheme this step did not place counts as sent where what the
-- caller set carries it, and with every one so carried there is no mark.
-- None where the secrets or station feature places the credential, later and
-- perhaps on another thread.
credentialMark :: Context -> Value -> [Value] -> [(String, String)] -> Maybe String -> IO ()
credentialMark ctx set lacking carried feature = do
  secrets <- SdkOption.secretsActive ctx
  unless secrets $ do
    schemes <- setSchemes set
    let lone = 1 == length schemes
    missing <- filterM (\s -> not . any (`elem` carried) <$> schemeNames ctx [s] lone) lacking
    out <- readIORef (cOut ctx)
    if null missing
      then when (null lacking) (setp out "credential" =<< jo [("sent", VBool True)])
      else do
        needs <- map optionPath <$> (valueStrings =<< getp set "option")
        theirs <- concat <$> mapM (\s -> do
            slot <- getp s "slot"
            ids <- case slot of VMap _ -> keysof slot >>= mapM (getp slot); _ -> pure []
            pure [optionPath i | Str i <- ids]) missing
        active <- option ctx (optionEntry "auth.active")
        unset <- filterM (\need -> if need `notElem` theirs then pure False else do
            v <- optionAt ctx need
            pure (case v of Str s -> null s; _ -> True)) needs
        needsL <- ja (map Str needs)
        unsetL <- ja (map Str unset)
        mark <- jo ([ ("sent", VBool False), ("off", VBool (case active of VBool False -> True; _ -> False))
                    , ("needs", needsL), ("unset", unsetL) ] ++ [("feature", Str f) | Just f <- [feature]])
        setp out "credential" mark

valueStrings :: Value -> IO [String]
valueStrings v = case v of
  VList ref -> do xs <- readIORef ref; pure [s | Str s <- xs]
  _ -> pure []

-- Sets the credential under a name. A cookie has no header of its own: the
-- credential is one name=value piece of the cookie header, beside the
-- caller's other cookies.
placeCredential :: Value -> String -> String -> String -> IO ()
placeCredential specV at name val = do
  headers <- getp specV "headers"
  query <- getp specV "query"
  case (at, headers, query) of
    ("query", _, VMap _) -> setp query name (Str val)
    ("query", _, _) -> pure ()
    ("cookie", VMap _, _) -> do
      cookies <- sentCookies headers [name]
      setCookies headers (cookies ++ [name ++ "=" ++ val])
    (_, VMap _, _) -> do
      dropHeaders headers [lowerS name]
      setp headers name (Str val)
    _ -> pure ()

-- ----- transforms / result helpers -----

-- The path of a transform that is one plain path: it reads a value and shapes
-- none, so its reader takes the value as it stands.
formPath :: Value -> Maybe String
formPath form = case form of
  Str ('`' : rest) | not (null rest), last rest == '`', plain (init rest) -> Just (init rest)
  _ -> Nothing
  where plain path = not (any (`elem` "`$") path) && not (any null (splitOnChar '.' path))

transformRequestUtil :: Context -> IO Value
transformRequestUtil ctx = do
  specV <- readIORef (cSpec ctx)
  case specV of VMap _ -> setp specV "step" (Str "reqform"); _ -> pure ()
  point <- readIORef (cPoint ctx)
  routed <- routedArgNames ctx
  reqdata <- readIORef (cReqdata ctx) >>= \rd -> omitKeys rd routed
  tr <- toMap <$> getp point "transform"
  out <- case tr of
    VMap _ -> do
      reqform <- getp tr "req"
      case reqform of
        VNoval -> pure reqdata
        _ -> do
          input <- jo [("reqdata", reqdata)]
          -- A copy, since a step or a hook may write into the body.
          maybe (transform INone input reqform) (\path -> clone =<< getpathS input path) (formPath reqform)
    _ -> pure reqdata
  omitKeys out ["$action"]

-- A header, cookie or query argument travels where prepareHeaders or
-- prepareQuery sends it, and a `path` one in the URL, so the body is built
-- from the request data without it, unless the point marks it as a field the
-- body keeps.
routedArgNames :: Context -> IO [String]
routedArgNames ctx = do
  args <- mapM (callArgs ctx) ["header", "cookie", "query", "path"]
  fields <- fieldArgNames ctx
  pure [name | (name, _, _) <- concat args, name `notElem` fields]

fieldArgNames :: Context -> IO [String]
fieldArgNames ctx = do
  point <- readIORef (cPoint ctx)
  defs <- concat <$> mapM (argDefs point) ["header", "cookie", "query"]
  fmap concat $ mapM (\ad -> do
    name <- getStrD ad "name" ""
    field <- getp ad "field"
    pure [name | isTrueV field]) defs

omitKeys :: Value -> [String] -> IO Value
omitKeys v names = case v of
  VMap _ -> do
    ks <- keysof v
    let hit = filter (`elem` names) ks
    if null hit then pure v else do
      c <- clone v
      forM_ hit (delp c)
      pure c
  _ -> pure v

transformResponseUtil :: Context -> IO Value
transformResponseUtil ctx = do
  specV <- readIORef (cSpec ctx)
  case specV of VMap _ -> setp specV "step" (Str "resform"); _ -> pure ()
  resultV <- readIORef (cResult ctx)
  case resultV of
    VMap _ -> do
      ok <- getp resultV "ok"
      events <- isEventRecord ctx resultV
      if not (isTrueV ok) then pure VNoval
      else if events then do
        body <- getp resultV "body"
        setp resultV "resdata" body
        pure body
      else do
        point <- readIORef (cPoint ctx)
        tr <- toMap <$> getp point "transform"
        case tr of
          VMap _ -> do
            resform <- getp tr "res"
            case resform of
              VNoval -> pure VNoval
              _ -> do
                status <- getp resultV "status"
                st <- getp resultV "statusText"
                hdr <- getp resultV "headers"
                body <- getp resultV "body"
                errv <- getp resultV "err"
                isE <- isErr errv
                errOut <- if isE then do m <- getp errv "message"; jo [("message", m)] else pure VNoval
                resdata <- getp resultV "resdata"
                resmatch <- getp resultV "resmatch"
                input <- jo [ ("ok", ok), ("status", status), ("statusText", st)
                            , ("headers", hdr), ("body", body), ("err", errOut)
                            , ("resdata", resdata), ("resmatch", resmatch) ]
                rd <- maybe (transform INone input resform) (getpathS input) (formPath resform)
                setp resultV "resdata" rd
                pure rd
          _ -> pure VNoval
    _ -> pure VNoval

resultBasicUtil :: Context -> IO ()
resultBasicUtil ctx = do
  responseV <- readIORef (cResponse ctx)
  resultV <- readIORef (cResult ctx)
  case (responseV, resultV) of
    (VMap _, VMap _) -> do
      st <- getp responseV "status"
      stt <- getp responseV "statusText"
      setp resultV "status" st
      setp resultV "statusText" stt
      let status = toInt st
          sttext = case stt of Str s -> s; _ -> ""
      if status >= 400
        then do
          hint <- credentialHint ctx status
          let msg = "request: " ++ show status ++ ": " ++ sttext ++ hint
          prev <- getp resultV "err"
          isE <- isErr prev
          if isE
            then do pm <- errMsg prev; e <- mkErr "request_status" (pm ++ ": " ++ msg); setp resultV "err" e
            else do e <- mkErr "request_status" msg; setp resultV "err" e
        else do
          re <- getp responseV "err"
          isE <- isErr re
          when isE (setp resultV "err" re)
    _ -> pure ()

-- A 401 or 403 to a request the auth step marked as sent without a
-- credential names the options the set takes that the client has not set,
-- and the feature it needed and lacked, or says auth is switched off. No
-- mark, no hint.
credentialHint :: Context -> Int -> IO String
credentialHint ctx status = do
  out <- readIORef (cOut ctx)
  mark <- getp out "credential"
  case mark of
    VMap _ -> do
      sentV <- getp mark "sent"
      offV <- getp mark "off"
      needs <- valueStrings =<< getp mark "needs"
      unset <- valueStrings =<< getp mark "unset"
      featureV <- getp mark "feature"
      let unsent = case sentV of VBool False -> True; _ -> False
          lastAt = length unset - 1
          named = if 1 < lastAt
            then intercalate ", " (take lastAt unset) ++ " and " ++ unset !! lastAt
            else intercalate " and " unset
          missing = ["the " ++ named ++ (if 1 < length unset then " options are" else " option is") ++
                      " not set" | not (null unset)]
            ++ ["the " ++ f ++ " feature is not active" | Str f <- [featureV]]
      pure $ if status `notElem` [401, 403] || not unsent || null needs then ""
        else if isTrueV offV then ": auth is switched off for this client"
        else if null missing then ""
        else ": " ++ intercalate (if 1 < length unset then ", and " else " and ") missing
    _ -> pure ""

resultBodyUtil :: Context -> IO ()
resultBodyUtil ctx = do
  responseV <- readIORef (cResponse ctx)
  resultV <- readIORef (cResult ctx)
  case (responseV, resultV) of
    (VMap _, VMap _) -> do
      status <- toInt <$> getp resultV "status"
      headers <- getp resultV "headers"
      failed <- getp resultV "err"
      broken <- isErr failed
      text <- getp responseV "body"
      jsn <- getp responseV "json"
      held <- hasBody responseV
      events <- case text of
        VStr _ | held && not broken -> isEventAnswer ctx status headers
        _ -> pure False
      out <- attempted $ case text of
        VStr whole | events -> Just <$> readEvents ctx whole responseV
        _ | held && isCallable jsn -> Just <$> callJson jsn
          | otherwise -> pure Nothing
      unread <- isTrueV <$> getp responseV "unreadable"
      specV <- readIORef (cSpec ctx)
      sent <- case specV of VMap _ -> getp specV "headers"; _ -> pure VNoval
      case out of
        Left raised -> setp resultV "err" =<< bodyError ctx status headers text sent failed raised
        Right body -> do
          forM_ body (setp resultV "body")
          when (unread && not events) $
            setp resultV "err" =<< unreadableBody ctx status headers text sent failed
    _ -> pure ()

-- An event stream where the model gives JSON. A list keeps its error: a
-- stream is no list of records.
isEventAnswer :: Context -> Int -> Value -> IO Bool
isEventAnswer ctx status headers = do
  op <- readIORef (cOp ctx)
  point <- readIORef (cPoint ctx)
  kind <- getpathS point "response.kind"
  if "list" == opName op || "raw" == vstring kind then pure False else isEventStream status headers

-- An event stream's text as the record. JSON sent under this type is read as
-- JSON.
readEvents :: Context -> T.Text -> Value -> IO Value
readEvents ctx whole responseV = do
  refuseLong ctx whole =<< getp responseV "headers"
  jsn <- getp responseV "json"
  out <- attempted (if isCallable jsn then callJson jsn else pure VNoval)
  record <- case out of
    Left raised | not (isJsonError raised) -> throwIO raised
    _ -> pure (either (const VNoval) id out)
  if isNullish record then jo [("$body", VStr whole)] else pure record

-- Whether the record is an event stream's text, which no response transform
-- reads.
isEventRecord :: Context -> Value -> IO Bool
isEventRecord ctx resultV = do
  body <- getp resultV "body"
  text <- getp body "$body"
  case text of
    VStr _ -> do
      responseV <- readIORef (cResponse ctx)
      status <- toInt <$> getp resultV "status"
      isEventAnswer ctx status =<< getp responseV "headers"
    _ -> pure False

-- The most bytes of an event stream that a call takes.
maxBuffer :: Context -> IO Integer
maxBuffer ctx = do
  let entry = optionEntry "limit.buffer"
      whole v = case v of
        VNum n | 0 <= n && n <= 9007199254740991 && n == fromInteger (truncate n) -> Just (truncate n)
        _ -> Nothing
  given <- option ctx entry
  case whole given of
    Just n -> pure n
    Nothing -> fromMaybe 16777216 . whole <$> (flip walkKeys (oeKeys entry) =<< optSpec)

-- Refuses a text past the bound: by its stated length, else by its bytes.
refuseLong :: Context -> T.Text -> Value -> IO ()
refuseLong ctx text headers = do
  most <- maxBuffer ctx
  stated <- trimWs <$> headerText headers "content-length"
  let past = [n | not (null stated), all isDigit stated, let n = read stated :: Integer, most < n]
      width c | c < '\x80' = 1
              | c < '\x800' = 2
              | c < '\x10000' = 3
              | otherwise = 4
      long = most < T.foldl' (\n c -> n + width c) 0 text
  when (long || not (null past)) $ do
    e <- mkErr "response_too_large" ("response: body "
      ++ (case past of n : _ -> "of " ++ show n ++ " bytes exceeds"; [] -> "is longer than")
      ++ " " ++ optionPath "limit.buffer" ++ " (" ++ show most ++ " bytes)")
    throwIO (SdkException e)

-- An action's outcome. An exception sent from another thread is thrown on.
attempted :: IO a -> IO (Either SomeException a)
attempted act = do
  out <- try act
  case out of
    Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
    _ -> pure out

-- What reading a body raised, as a call reports it.
bodyError :: Context -> Int -> Value -> Value -> Value -> Value -> SomeException -> IO Value
bodyError ctx status headers text sent failed raised = do
  broken <- isErr failed
  if isJsonError raised
    then unreadableBody ctx status headers text sent failed
    else if broken then pure failed else readError status headers raised

-- Whether a transport's json failed at its text. The exception of a JSON
-- library is of a type, or of a module, named for JSON.
isJsonError :: SomeException -> Bool
isJsonError (SomeException e) = any (`isInfixOf` named) ["json", "aeson"]
  where
    from = typeRepTyCon (typeOf e)
    named = lowerS (tyConModule from ++ "." ++ tyConName from)

-- A body that stopped before its end, named by the failure's type alone: its
-- message can carry a value. An error the SDK coded itself stands.
readError :: Int -> Value -> SomeException -> IO Value
readError status headers raised@(SomeException e) = do
  own <- case fromException raised of
    Just (SdkException v) -> do known <- isErr v; pure [v | known]
    Nothing -> pure []
  ctype <- headerText headers "content-type"
  case own of
    v : _ -> pure v
    [] -> mkErr "response_body_read" ("response: body could not be read ("
      ++ tyConName (typeRepTyCon (typeOf e)) ++ ") (HTTP " ++ show status ++ ", content-type "
      ++ (if null ctype then "none" else ctype) ++ ")")

previewLength :: Int
previewLength = 160

-- A body that is not JSON. An HTTP failure keeps its own error, with the
-- response described; otherwise the code tells a wrong content type from
-- malformed JSON.
unreadableBody :: Context -> Int -> Value -> Value -> Value -> Value -> IO Value
unreadableBody ctx status headers text sent failed = do
  ctype <- headerText headers "content-type"
  agent <- headerText sent "user-agent" >>= cleanText ctx
  point <- readIORef (cPoint ctx)
  -- Only text is quoted: bytes are a file's, by the model or by their type.
  bytes <- isBinaryResponse point ctype
  preview <- case text of
    VNoval -> pure ""
    VNull -> pure ""
    _ | bytes -> pure ""
    _ -> (", body: " ++) <$> bodyPreview ctx text
  let detail = "HTTP " ++ show status ++ ", content-type " ++ (if null ctype then "none" else ctype)
        ++ ", user-agent " ++ (if null agent then "transport default" else agent) ++ preview
  isE <- isErr failed
  if isE
    then do
      m <- errMsg failed
      setp failed "message" (Str (m ++ " (" ++ detail ++ ")"))
      pure failed
    else if null ctype || "json" `isInfixOf` lowerS ctype
      then mkErr "response_json_invalid" ("response: body is not valid JSON (" ++ detail ++ ")")
      else mkErr "response_content_type" ("response: expected JSON, got " ++ ctype ++ " (" ++ detail ++ ")")

headerText :: Value -> String -> IO String
headerText headers name = case headers of
  VMap _ -> do
    ks <- keysof headers
    case filter (\k -> lowerS k == name) ks of
      (k : _) -> getp headers k >>= stringify
      [] -> pure ""
  _ -> pure ""

cleanText :: Context -> String -> IO String
cleanText ctx s = do
  v <- cleanUtil ctx (Str s)
  pure (case v of Str c -> c; _ -> s)

-- Cleaned whole: a secret the bound would split could leave its prefix.
bodyPreview :: Context -> Value -> IO String
bodyPreview ctx text = do
  raw <- stringify text
  flat <- cleanText ctx (unwords (words raw))
  pure (if length flat > previewLength then take previewLength flat ++ "..." else flat)

resultHeadersUtil :: Context -> IO ()
resultHeadersUtil ctx = do
  resultV <- readIORef (cResult ctx)
  case resultV of
    VMap _ -> do
      responseV <- readIORef (cResponse ctx)
      case responseV of
        VMap _ -> do
          h <- getp responseV "headers"
          case h of VMap _ -> setp resultV "headers" h; _ -> do em <- emptyMap; setp resultV "headers" em
        _ -> do em <- emptyMap; setp resultV "headers" em
    _ -> pure ()

-- ----- make_* pipeline stages -----

-- The custom action a call names: `$action` in its own request argument,
-- never in a response.
opAction :: Context -> IO (Maybe String)
opAction ctx = do
  op <- readIORef (cOp ctx)
  req <- readIORef (if opInput op == "data" then cReqdata ctx else cReqmatch ctx)
  action <- case req of VMap _ -> getp req "$action"; _ -> pure VNoval
  pure (case action of Str s | s /= "" -> Just s; _ -> Nothing)

-- The keys an operation is looked up and filed by, most specific first:
-- `<entity>.<op>:<action>`, `<entity>.<op>`, `<op>`, `*`.
opKeys :: Context -> IO [String]
opKeys ctx = do
  op <- readIORef (cOp ctx)
  ment <- readIORef (cEntity ctx)
  action <- opAction ctx
  let name = if null (opName op) then "_" else opName op
      entity = case (opEntity op, ment) of
        (en, _) | en /= "" -> en
        (_, Just e) | eName e /= "" -> eName e
        _ -> "_"
      base = entity ++ "." ++ name
  pure (maybe [] (\a -> [base ++ ":" ++ a]) action ++ [base, name, "*"])

-- The name a call is filed under for a consumer to read: its first key, with
-- the caller's action cleaned as the field `action` of a record, so a key name
-- masks it as well as a registered value.
opFileKey :: Context -> IO String
opFileKey ctx = do
  action <- opAction ctx
  keys <- opKeys ctx
  case action of
    Nothing -> pure (head keys)
    Just a -> do
      cleaned <- flip getp "action" =<< cleanUtil ctx =<< jo [("action", Str a)]
      pure (keys !! 1 ++ ":" ++ (case cleaned of Str s -> s; _ -> a))

makePointUtil :: Context -> UResult
makePointUtil ctx = do
  out <- readIORef (cOut ctx)
  pre <- getp out "point"
  isE <- isErr pre
  if isE then pure (VNoval, Just pre)
  else case pre of
    VMap _ -> do writeIORef (cPoint ctx) pre; pure (pre, Nothing)
    _ -> do
      op <- readIORef (cOp ctx)
      allowop <- option ctx derivedAllowop
      allowOp <- allowText =<< option ctx (optionEntry "allow.op")
      keys <- opKeys ctx
      action <- opAction ctx
      allowed <- or <$> mapM (allows allowop) keys
      if not allowed
        then do
          e <- mkErr "point_op_allow"
                 ("Operation \"" ++ opName op ++ maybe "" (':' :) action
                    ++ "\" not allowed by SDK option " ++ optionPath "allow.op" ++ " value: \""
                    ++ allowOp ++ "\"")
          pure (VNoval, Just e)
        else do
          pts <- listItems (opPoints op)
          (reqsel, sel) <- if opInput op == "data"
            then (,) <$> readIORef (cReqdata ctx) <*> readIORef (cData ctx)
            else (,) <$> readIORef (cReqmatch ctx) <*> readIORef (cMatch ctx)
          reqAction <- getp reqsel "$action"
          let pointAction pt = do
                selectDef <- toMap <$> getp pt "select"
                getp selectDef "$action"
              -- A path parameter is present wherever param finds it.
              presentIn sources pt key = do
                pnames <- pointParamNames pt
                if key `elem` pnames
                  then not . isNoval <$> paramValue ctx pt key
                  else not . all isNoval <$> mapM (`getp` key) sources
              present = presentIn [reqsel, sel]
          -- A lone point still needs the call's action to agree with its own;
          -- the selection below refuses a mismatch either way.
          loneAgrees <- case pts of
            [single] -> valEqScalar reqAction <$> pointAction single
            _ -> pure False
          case pts of
            [] -> do e <- mkErr "point_no_points" ("Operation \"" ++ opName op ++ "\" has no endpoint definitions."); pure (VNoval, Just e)
            [single] | loneAgrees -> do writeIORef (cPoint ctx) single; pure (single, Nothing)
            _ -> do
              let isFound pt = do
                    selectDef <- toMap <$> getp pt "select"
                    existOk <- case selectDef of
                      VMap _ -> do
                        exist <- getp selectDef "exist"
                        case exist of
                          VList _ -> do
                            eks <- listItems exist
                            let chk found ek = if not found then pure False
                                  else present pt (vstring ek)
                            foldMB True chk eks
                          _ -> pure True
                      _ -> pure True
                    if not existOk then pure False
                    else do
                      selectAction <- getp selectDef "$action"
                      pure (valEqScalar reqAction selectAction)
                  -- Whether the call gives what another point asks for beyond
                  -- all this one does.
                  outdone pt = do
                    selectDef <- toMap <$> getp pt "select"
                    beyond <- case selectDef of VMap _ -> getp selectDef "unless"; _ -> pure VNoval
                    case beyond of
                      VList _ -> fmap or . mapM (givesAll pt) =<< listItems beyond
                      _ -> pure False
                  givesAll pt names = case names of
                    VList _ -> fmap and . mapM (presentIn [reqsel] pt . vstring) =<< listItems names
                    _ -> pure False
                  -- How many of a point's path parameters the call's own
                  -- argument names, under the name or the point's alias.
                  named pt = do
                    pnames <- pointParamNames pt
                    hits <- mapM (\nm -> do
                      v <- getp reqsel nm
                      akey <- pointAlias pt nm
                      av <- if null akey then pure VNoval else getp reqsel akey
                      pure (not (isNoval v && isNoval av))) pnames
                    pure (length (filter id hits))
                  -- Of the points the call satisfies, the one whose path it
                  -- names most closely; the first of equals.
                  findMatch = go Nothing
                    where go best [] = pure (fmap snd best)
                          go best (pt : rest) = do
                            f <- isFound pt
                            passed <- if f then outdone pt else pure True
                            if passed then go best rest else do
                              score <- named pt
                              case best of
                                Just (b, _) | score <= b -> go best rest
                                _ -> go (Just (score, pt)) rest
                  -- A record route ends in the record's identifier
                  -- (/boards/{id}); a cross-reference that also returns the
                  -- entity ends in the relationship's name
                  -- (/posts/{id}/author). That, then fewest segments, tells
                  -- the entity's own route from a cross-reference. The same
                  -- rule runs at generation time, in helpers/opShape.ts —
                  -- both sides must move together.
                  ptsLen pt = do
                    parts <- getp pt "parts"
                    case parts of
                      VList _ -> length <$> listItems parts
                      _ -> pure (0 :: Int)
                  terminalParam pt = do
                    parts <- getp pt "parts"
                    case parts of
                      VList _ -> do
                        items <- listItems parts
                        pure (case reverse items of
                                (lastp : _) -> case vstring lastp of
                                                 ('{' : _) -> True
                                                 _ -> False
                                [] -> False)
                      _ -> pure False
                  betterOwn cand best = do
                    ct <- terminalParam cand
                    bt <- terminalParam best
                    if ct /= bt
                      then pure ct
                      else do
                        cl <- ptsLen cand
                        bl <- ptsLen best
                        pure (cl < bl)
                  ownPoint [] = pure VNoval
                  ownPoint (p0 : rest0) = go p0 rest0
                    where go best [] = pure best
                          go best (c : cs) = do
                            b <- betterOwn c best
                            go (if b then c else best) cs
                  -- The path parameters of a point that neither the call nor
                  -- the entity gives a value for, looked up as param does.
                  unfilled pt = do
                    parts <- getp pt "parts"
                    items <- case parts of VList _ -> listItems parts; _ -> pure []
                    let names = [nm | Just nm <- map (placeholderName . vstring) items]
                    filterM (\nm -> isNoval <$> paramValue ctx pt nm) names
                  -- The fields the points' select.exist lists that neither
                  -- the call nor the entity holds, each named once.
                  absent cands = fmap (nub . concat) $ mapM (\pt -> do
                    selectDef <- toMap <$> getp pt "select"
                    exist <- case selectDef of VMap _ -> getp selectDef "exist"; _ -> pure VNoval
                    eks <- case exist of VList _ -> listItems exist; _ -> pure []
                    filterM (fmap not . present pt) (map vstring eks)) cands
                  failWith code msg = do e <- mkErr code msg; pure (VNoval, Just e)
                  choose pt = do writeIORef (cPoint ctx) pt; pure (pt, Nothing)
                  invalid = failWith "point_action_invalid" ("Operation \"" ++ opName op ++ "\" action \"" ++ vstring reqAction ++ "\" is not valid.")
              matched <- findMatch pts
              case matched of
                Just chosen -> do
                  chosenAction <- pointAction chosen
                  if not (isNoval reqAction) && not (valEqScalar reqAction chosenAction)
                    then invalid
                    else choose chosen
                Nothing
                  | not (isNoval reqAction) -> do
                      acting <- filterM (\pt -> valEqScalar reqAction <$> pointAction pt) pts
                      if null acting then invalid else do
                        missing <- absent acting
                        failWith "point_no_match" ("Operation \"" ++ opName op ++ "\" action \"" ++ vstring reqAction ++
                          "\" has no endpoint whose required fields are all given (missing: " ++ intercalate ", " missing ++ ").")
                  | otherwise -> do
                      -- A call without an action falls back to a point without
                      -- one, as generation does, and only to a route the call
                      -- can fill.
                      plain <- filterM (\pt -> valEqScalar VNoval <$> pointAction pt) pts
                      fillable <- filterM (fmap null . unfilled) plain
                      if null plain
                        then failWith "point_action_required" ("Operation \"" ++ opName op ++ "\" has only action endpoints; pass $action to choose one.")
                      else if null fillable
                        then do
                          missing <- unfilled =<< ownPoint plain
                          failWith "point_no_match" ("Operation \"" ++ opName op ++
                            "\" has no endpoint whose path parameters are all given (missing: " ++ intercalate ", " missing ++ ").")
                      else choose =<< ownPoint fillable

-- The parameter name a path part holds, where the part is a whole placeholder.
placeholderName :: String -> Maybe String
placeholderName ('{' : rest)
  | not (null rest) && last rest == '}' && not (null name) && all (`notElem` "{}/") name = Just name
  where name = init rest
placeholderName _ = Nothing

foldMB :: Bool -> (Bool -> a -> IO Bool) -> [a] -> IO Bool
foldMB acc _ [] = pure acc
foldMB acc f (x : xs) = do acc' <- f acc x; foldMB acc' f xs

makeSpecUtil :: Context -> UResult
makeSpecUtil ctx = do
  out <- readIORef (cOut ctx)
  pre <- getp out "spec"
  isE <- isErr pre
  if isE then pure (VNoval, Just pre)
  else case pre of
    VMap _ -> do writeIORef (cSpec ctx) pre; pure (pre, Nothing)
    _ -> do
      base <- optionString ctx "base"
      prefix <- optionString ctx "path.prefix"
      suffix <- optionString ctx "path.suffix"
      point <- readIORef (cPoint ctx)
      p <- getp point "parts"
      parts <- case p of VList _ -> pure p; _ -> emptyList
      specm <- jo [("base", Str base), ("prefix", Str prefix), ("parts", parts), ("suffix", Str suffix), ("step", Str "start")]
      sp <- newSpec specm
      writeIORef (cSpec ctx) sp
      method <- prepareMethodUtil ctx
      setp sp "method" (Str method)
      allowmethod <- option ctx derivedAllowmethod
      allowMethod <- allowText =<< option ctx (optionEntry "allow.method")
      allowedM <- allows allowmethod method
      if not allowedM
        then do e <- mkErr "spec_method_allow" ("Method \"" ++ method ++ "\" not allowed by SDK option " ++ optionPath "allow.method" ++ " value: \"" ++ allowMethod ++ "\""); pure (VNoval, Just e)
        else do
          params <- prepareParamsUtil ctx; setp sp "params" params
          query <- prepareQueryUtil ctx; setp sp "query" query
          headers <- prepareHeadersUtil ctx; setp sp "headers" headers
          kind <- getStrD point "kind" ""
          if kind == "graphql"
            -- GraphQL addresses one endpoint: no path parts, no query string,
            -- and the body carries the operation. prepareBody is skipped
            -- deliberately — it only emits a body for data-input ops, whereas
            -- every GraphQL op posts one, including load/list/remove.
            then do
              body <- graphqlBodyUtil ctx; setp sp "body" body
              setp sp "path" (Str "")
              -- prepareQuery already copied the op's match arguments into the
              -- query string. Those same values are bound as operation
              -- variables, so leaving them would send /graphql?id=i1.
              emptyq <- emptyMap; setp sp "query" emptyq
              setp headers "content-type" (Str graphqlContentType)
            else do
              body <- prepareBodyUtil ctx; setp sp "body" body
              path <- preparePathUtil ctx; setp sp "path" (Str path)
          ctrl <- readIORef (cCtrl ctx)
          explain <- getp ctrl "explain"
          case explain of { VMap _ -> do { snap <- specToValue sp; setp explain "spec" snap }; _ -> pure () }
          -- Whatever prepareAuth sets in the query, under whichever name, is a
          -- credential, and so is what the caller sends under a scheme's name.
          before <- do q <- getp sp "query"; ks <- keysof q; mapM (\k -> (,) k <$> getp q k) ks
          (sp2, merr) <- prepareAuthUtil ctx
          case merr of
            Just e -> pure (VNoval, Just e)
            Nothing -> do
              q2 <- getp sp2 "query"
              ks2 <- case q2 of VMap _ -> keysof q2; _ -> pure []
              names <- credentialNames ctx
              authq <- filterM (\k -> do
                v <- getp q2 k
                pure (placed "query" k `elem` names || maybe True (not . (`valEqScalar` v)) (lookup k before))) ks2
              setp sp2 "authquery" =<< ja (map Str authq)
              writeIORef (cSpec ctx) sp2; pure (sp2, Nothing)

makeUrlUtil :: Context -> UResult
makeUrlUtil ctx = do
  specV <- readIORef (cSpec ctx)
  resultV <- readIORef (cResult ctx)
  case specV of
    VMap _ -> case resultV of
      VMap _ -> do
        base <- getStrD specV "base" ""
        prefix <- getStrD specV "prefix" ""
        path <- getStrD specV "path" ""
        suffix <- getStrD specV "suffix" ""
        followed <- isTrueV <$> getp specV "followed"
        -- join merges a // that a path's own query or a followed link holds,
        -- and where the base has no origin, a path that starts with // names
        -- a host.
        let (route, _, _) = partUrl path
            tail0 = drop (length route) path
            (lead, rest) = span (== '/') route
            linked = base ++ "/" ++ (if null base then "" else drop 1 lead) ++ rest
        joined <- if followed then pure linked
                  else join_ =<< ja [Str base, Str prefix, Str route, Str suffix]
        -- A route that ends in a slash keeps it, and so does a path given to
        -- direct. A followed link keeps its own ending, whatever the route's.
        -- A host with no path takes one.
        point <- readIORef (cPoint ctx)
        orig <- if followed then pure "" else getStrD point "orig" ""
        let (origRoute, _, _) = partUrl orig
            slashed = ("/" `isSuffixOf`)
            ended | any slashed [origRoute, route] && null suffix && not (slashed joined) = joined ++ "/"
                  | otherwise = joined
            url0 | hostAlone ended = ended ++ "/"
                 | otherwise = ended
        resmatch <- emptyMap
        params <- getp specV "params"
        pks <- keysof params
        sent <- filter (not . null . snd) <$> mapM (\k ->
          (,) k <$> (mapM escurlS =<< simpleItems =<< getp params k)) pks
        forM_ sent $ \(k, _) -> setp resmatch k =<< getp params k
        let texts = [(k, intercalate "," parts) | (k, parts) <- sent]
            fill text = foldl (\acc (k, enc) -> strReplaceAll acc ("{" ++ k ++ "}") enc) text texts
            (url1, tail1) = (fill url0, fill tail0)
            -- A whole . or .. in the route is a dot segment, which moves the request to another one.
            dots = [(k, text) | (k, text) <- texts, text `elem` [".", ".."], ("{" ++ k ++ "}") `isInfixOf` url0]
        -- A placeholder left in the route would send the request to the wrong route.
        -- The base's own placeholders are server variables, resolved with the options.
        let base' = dropWhileEnd (== '/') base
            unbased = if base' `isPrefixOf` url1 then drop (length base') url1 else url1
            unfilled = placeholders (unbased ++ tail1)
            refusal = case dots of
              (k, text) : _ -> Just ("url_param_invalid", "URL path parameter " ++ k ++ " cannot be \"" ++ text ++ "\".")
              [] | null unfilled -> Nothing
                 | otherwise -> Just ("url_param_missing", "URL path has no value for " ++ intercalate ", " unfilled ++ ".")
        case refusal of
          Just (code, msg) -> do e <- mkErr code msg; pure (Str "", Just e)
          Nothing -> do
            query <- getp specV "query"
            qks <- keysof query
            -- Sent with the request, never recorded as the entity's match.
            aqV <- getp specV "authquery"
            authq <- case aqV of { VList _ -> do { its <- listItems aqV; pure [x | Str x <- its] }; _ -> pure [] }
            let (_, own, fragment) = partUrl tail1
                sep0 | null own = "?"
                     | last own `elem` "?&" = ""
                     | otherwise = "&"
            (url2, _) <- foldMS2 (url1 ++ own, sep0) qks $ \(u, qsep) k -> do
              v <- getp query k
              if isNoval v then pure (u, qsep)
              else do
                -- A followed link's names go out as it holds them, declared or not.
                pairs <- queryPairs (if followed then VNoval else point) k v
                when (k `notElem` authq) (setp resmatch k v)
                pure (foldl (\(acc, sep) p -> (acc ++ sep ++ p, "&")) (u, qsep) pairs)
            setp resultV "resmatch" resmatch
            pure (Str (url2 ++ fragment), Nothing)
      _ -> do e <- mkErr "url_no_result" "Expected context result property to be defined."; pure (Str "", Just e)
    _ -> do e <- mkErr "url_no_spec" "Expected context spec property to be defined."; pure (Str "", Just e)

-- A URL's or a path's route, its query with the ?, and its fragment with the #.
partUrl :: String -> (String, String, String)
partUrl url = (route, query, fragment)
  where
    (before, fragment) = break (== '#') url
    (route, query) = break (== '?') before

-- An origin with nothing after its host.
hostAlone :: String -> Bool
hostAlone url = case break (== ':') url of
  (scheme, ':' : '/' : '/' : rest) -> not (null scheme) && not (any (`elem` "/?#") rest)
  _ -> False

queryDelimiter :: String -> String
queryDelimiter "spaceDelimited" = "%20"
queryDelimiter "pipeDelimited" = "%7C"
queryDelimiter "tabDelimited" = "%09"
queryDelimiter _ = ","

-- A value as the pairs that brackets send: a map's under each name, a list's
-- under [] where every item is plain, else under its position. A null sends
-- nothing, nor does a function, and a value that holds itself stays one.
deepPairs :: String -> Value -> IO [(String, Value)]
deepPairs name val = do
  endless <- if isnode val then hasCycle val else pure False
  case val of
    _ | endless -> pure [(name, val)]
    VMap _ -> mapEntries val >>= under
    VList _ -> do
      flat <- isFlat val
      items <- listItems val
      under (zip (if flat then repeat "" else map show [0 :: Int ..]) items)
    VFunc _ -> pure []
    _ -> pure [(name, val) | not (isNullish val)]
  where under = fmap concat . mapM (\(at, item) -> deepPairs (name ++ "[" ++ at ++ "]") item)

-- What a name of a deepObject's map holds: a list of plain values is one text,
-- with commas, and a null an empty one.
deepHeld :: Value -> IO Value
deepHeld val
  | isNullish val = pure (Str "")
  | otherwise = isFlat val >>= \flat -> if not flat then pure val else do
      texts <- simpleItems val
      pure (if null texts then VNoval else Str (intercalate "," texts))

-- A query value as its parameter's style and explode send it, where OpenAPI's
-- default is form and exploded. An empty list or map sends nothing.
queryPairs :: Value -> String -> Value -> IO [String]
queryPairs point key val = do
  let esc v = if isNullish v then pure "" else escurlS =<< wireText v
      pair n v = do en <- escurlS n; ev <- esc v; pure (en ++ "=" ++ ev)
  entries <- case val of
    VList _ -> Just . map (\v -> (Nothing, v)) <$> listItems val
    VMap _ -> do
      ks <- keysof val
      vals <- mapM (getp val) ks
      pure (Just (zip (map Just ks) vals))
    _ -> pure Nothing
  case entries of
    Nothing -> (: []) <$> pair key val
    Just es -> do
      defs <- argDefs point "query"
      let matches field d = case d of
            VMap _ -> (== key) <$> getStrD d field ""
            _ -> pure False
      byOrig <- filterM (matches "orig") defs
      byName <- filterM (matches "name") defs
      let arg = case byOrig ++ byName of
            (a : _) -> a
            [] -> VNoval
      styleV <- case arg of
        VMap _ -> getp arg "style"
        _ -> pure VNoval
      explodeV <- case arg of
        VMap _ -> getp arg "explode"
        _ -> pure VNoval
      let style = case styleV of
            Str s -> s
            _ -> "form"
          explode = case explodeV of
            VBool b -> b
            _ -> style == "form"
          isMap = case val of
            VMap _ -> True
            _ -> False
          name = maybe key id
      if style == "deepObject"
        then do
          held <- if not isMap then deepPairs key val else
            concat <$> mapM (\(k, v) -> deepHeld v >>= deepPairs (key ++ "[" ++ name k ++ "]")) es
          mapM (uncurry pair) held
        else if explode
          then mapM (\(k, v) -> pair (name k) v) es
          else do
            parts <- concat <$> mapM (\(k, v) -> case k of
              Just n -> do en <- escurlS n; ev <- esc v; pure [en, ev]
              Nothing -> (: []) <$> esc v) es
            if null parts
              then pure []
              else do
                ek <- escurlS key
                pure [ek ++ "=" ++ intercalate (queryDelimiter style) parts]

-- Whether a value is a list that holds no list or map.
isFlat :: Value -> IO Bool
isFlat val = case val of VList _ -> not . any isnode <$> listItems val; _ -> pure False

-- Each {name} in the text whose name holds no brace or slash.
placeholders :: String -> [String]
placeholders ('{' : rest) = case break (`elem` "{}/") rest of
  (name, '}' : more) | not (null name) -> ("{" ++ name ++ "}") : placeholders more
  _ -> placeholders rest
placeholders (_ : rest) = placeholders rest
placeholders [] = []

foldMS2 :: (b, c) -> [a] -> ((b, c) -> a -> IO (b, c)) -> IO (b, c)
foldMS2 z xs f = go z xs where go acc [] = pure acc; go acc (y : ys) = do acc' <- f acc y; go acc' ys

makeFetchDefUtil :: Context -> UResult
makeFetchDefUtil ctx = do
  specV <- readIORef (cSpec ctx)
  case specV of
    VMap _ -> do
      resultV <- readIORef (cResult ctx)
      case resultV of VMap _ -> pure (); _ -> do r <- newResult =<< emptyMap; writeIORef (cResult ctx) r
      setp specV "step" (Str "prepare")
      (urlV, merr) <- makeUrlUtil ctx
      case merr of
        Just e -> pure (VNoval, Just e)
        Nothing -> do
          let url = vstring urlV
          setp specV "url" (Str url)
          dropUnusedType ctx specV
          method <- getStrD specV "method" "GET"
          headers <- getp specV "headers"
          fetchdef <- jo [("url", Str url), ("method", Str method), ("headers", headers)]
          body <- getp specV "body"
          declared <- flip getp "body" =<< readIORef (cPoint ctx)
          kind <- getStrD declared "kind" ""
          -- A text goes as given unless the point declares a JSON body, and a
          -- stream always does. Any other value is JSON, a number's own text.
          let encode = case body of { VStr _ -> kind == "json"; VNum _ -> True; VBool _ -> True; _ -> isnode body }
          case body of
            VNoval -> pure ()
            _ | encode -> setp fetchdef "body" . Str =<< jsonifyCompact body
              | otherwise -> setp fetchdef "body" body
          pure (fetchdef, Nothing)
    _ -> do e <- mkErr "fetchdef_no_spec" "Expected context spec property to be defined."; pure (VNoval, Just e)

-- A server may refuse a content type without a body. None does for a GET or a
-- HEAD, which keep the client's, and a call that passes a type itself keeps it.
dropUnusedType :: Context -> Value -> IO ()
dropUnusedType ctx specV = do
  body <- getp specV "body"
  method <- getStrD specV "method" ""
  when (isNullish body && method `notElem` ["GET", "HEAD"]) $ do
    own <- ownNames ctx
    headers <- getp specV "headers"
    unless (placed "header" "content-type" `elem` own) (dropHeaders headers ["content-type"])

-- What a transport throws is carried as an error it returns. An exception
-- sent from another thread, such as a timeout around the call, is thrown on.
carried :: Either SomeException (Value, Maybe Value) -> IO (Value, Maybe Value)
carried (Right out) = pure out
carried (Left e)
  | Just (SomeAsyncException _) <- fromException e = throwIO e
  | Just (SdkException ev) <- fromException e = do
      known <- isErr ev
      err <- if known then pure ev else mkErr "request_fetch" =<< errMsg ev
      pure (VNoval, Just err)
  | otherwise = do
      err <- mkErr "request_fetch" (displayException e)
      pure (VNoval, Just err)

makeRequestUtil :: Context -> UResult
makeRequestUtil ctx = do
  out <- readIORef (cOut ctx)
  pre <- getp out "request"
  isE <- isErr pre
  if isE then pure (VNoval, Just pre)
  else case pre of
    VMap _ -> pure (pre, Nothing)
    _ -> do
      response0 <- newResponse =<< emptyMap
      result <- newResult =<< emptyMap
      writeIORef (cResult ctx) result
      specV <- readIORef (cSpec ctx)
      case specV of
        VMap _ -> do
          (fetchdef, merr) <- makeFetchDefUtil ctx
          case merr of
            Just e -> do
              setp response0 "err" e
              writeIORef (cResponse ctx) response0
              setp specV "step" (Str "postrequest")
              pure (response0, Nothing)
            Nothing -> do
              ctrl <- readIORef (cCtrl ctx)
              explain <- getp ctrl "explain"
              case explain of VMap _ -> setp explain "fetchdef" fetchdef; _ -> pure ()
              setp specV "step" (Str "prerequest")
              url <- getStrD fetchdef "url" ""
              u <- cu ctx
              fetcher <- readIORef (uFetcher u)
              (fetched, fetchErr) <- carried =<< try (fetcher ctx url fetchdef)
              response <- case fetchErr of
                Just fe -> do setp response0 "err" fe; pure response0
                Nothing ->
                  if isNoval fetched || isNullV fetched
                    then do r <- newResponse =<< emptyMap; e <- mkErr "request_no_response" "response: undefined"; setp r "err" e; pure r
                    else case fetched of
                      VMap _ -> newResponse fetched
                      _ -> do setp response0 "err" =<< mkErr "request_invalid_response" "response: invalid type"; pure response0
              setp specV "step" (Str "postrequest")
              writeIORef (cResponse ctx) response
              pure (response, Nothing)
        _ -> do e <- mkErr "request_no_spec" "Expected context spec property to be defined."; pure (VNoval, Just e)

isNullV :: Value -> Bool
isNullV VNull = True
isNullV _ = False

makeResponseUtil :: Context -> UResult
makeResponseUtil ctx = do
  out <- readIORef (cOut ctx)
  pre <- getp out "response"
  isE <- isErr pre
  if isE then pure (VNoval, Just pre)
  else case pre of
    VMap _ -> pure (pre, Nothing)
    _ -> do
      specV <- readIORef (cSpec ctx)
      responseV <- readIORef (cResponse ctx)
      resultV <- readIORef (cResult ctx)
      case specV of
        VMap _ -> case responseV of
          VMap _ -> case resultV of
            VMap _ -> do
              setp specV "step" (Str "response")
              resultBasicUtil ctx; resultHeadersUtil ctx; resultBodyUtil ctx
              -- GraphQL reports failures as a top-level `errors` array under
              -- HTTP 200, so resultBasic's status check never sees them. Lift
              -- them here, before the response transform tries to unwrap data
              -- that is not there.
              _ <- graphqlErrorsUtil ctx
              _ <- transformResponseUtil ctx
              errv <- getp resultV "err"
              isErrR <- isErr errv
              when (not isErrR) (setp resultV "ok" (VBool True))
              ctrl <- readIORef (cCtrl ctx)
              explain <- getp ctrl "explain"
              case explain of { VMap _ -> do { snap <- resultToValue resultV; setp explain "result" snap }; _ -> pure () }
              pure (responseV, Nothing)
            _ -> do e <- mkErr "response_no_result" "Expected context result property to be defined."; pure (VNoval, Just e)
          _ -> do e <- mkErr "response_no_response" "Expected context response property to be defined."; pure (VNoval, Just e)
        _ -> do e <- mkErr "response_no_spec" "Expected context spec property to be defined."; pure (VNoval, Just e)

makeResultUtil :: Context -> UResult
makeResultUtil ctx = do
  out <- readIORef (cOut ctx)
  pre <- getp out "result"
  isE <- isErr pre
  if isE then pure (VNoval, Just pre)
  else case pre of
    VMap _ -> pure (pre, Nothing)
    _ -> do
      op <- readIORef (cOp ctx)
      specV <- readIORef (cSpec ctx)
      resultV <- readIORef (cResult ctx)
      case specV of
        VMap _ -> case resultV of
          VMap _ -> do
            setp specV "step" (Str "result")
            _ <- transformResponseUtil ctx
            -- A Value has no slot for an entity, so the operation makes one of
            -- each record that a list holds.
            when (opName op == "list") $ do
              resdata <- getp resultV "resdata"
              case resdata of
                VList _ -> pure ()
                _ -> setp resultV "resdata" =<< emptyList
            ctrl <- readIORef (cCtrl ctx)
            explain <- getp ctrl "explain"
            case explain of { VMap _ -> do { snap <- resultToValue resultV; setp explain "result" snap }; _ -> pure () }
            pure (resultV, Nothing)
          _ -> do e <- mkErr "result_no_result" "Expected context result property to be defined."; pure (VNoval, Just e)
        _ -> do e <- mkErr "result_no_spec" "Expected context spec property to be defined."; pure (VNoval, Just e)

-- ----- fetcher (innermost transport) -----

fetcherUtil :: Context -> String -> Value -> IO (Value, Maybe Value)
fetcherUtil ctx fullurl fetchdef = do
  cl <- cc ctx
  mode <- readIORef (clMode cl)
  if mode /= "live"
    then do e <- mkErr "fetch_mode_block" ("Request blocked by mode: \"" ++ mode ++ "\" (URL was: \"" ++ fullurl ++ "\")"); pure (VNoval, Just e)
    else do
      testActive <- featureOption ctx "test" "active"
      if isTrueV testActive
        then do e <- mkErr "fetch_test_block" ("Request blocked as test feature is active (URL was: \"" ++ fullurl ++ "\")"); pure (VNoval, Just e)
        else do
          sysFetch <- option ctx (optionEntry "system.fetch")
          -- No transport of its own: the refusal comes before
          -- fetch_no_transport; a supplied fetch is the caller's.
          refused <- if isNullish sysFetch then getOnlyRefusal fullurl fetchdef else pure Nothing
          case (refused, sysFetch) of
            (Just e, _) -> pure (VNoval, Just e)
            (_, VFunc _) -> do
              argsL <- ja [Str fullurl, fetchdef]
              out <- callVfn sysFetch argsL
              errStr <- getStr out "__err__"
              case errStr of
                Just msg -> do e <- mkErr "fetch_system" msg; pure (VNoval, Just e)
                Nothing -> pure (out, Nothing)
            (_, VNoval) -> noTransport
            (_, VNull) -> noTransport
            _ -> do e <- mkErr "fetch_invalid" (optionPath "system.fetch" ++ " is not a valid function"); pure (VNoval, Just e)
  where
    noTransport = do
      e <- mkErr "fetch_no_transport"
        ("No live HTTP transport in this build; provide options." ++ optionPath "system.fetch" ++ ".")
      pure (VNoval, Just e)

-- A GET-only live run refuses any other method before it is sent. The error
-- names the path alone: the query can carry a credential.
getOnlyRefusal :: String -> Value -> IO (Maybe Value)
getOnlyRefusal fullurl fetchdef = do
  guard <- lookupEnv "VOXGIG_GETONLY_GUARD"
  method <- upper <$> getStrD fetchdef "method" "GET"
  if Just "TRUE" /= guard || "GET" == method then pure Nothing else do
    let rest = case breakAfter "://" fullurl of
          Just after -> dropWhile (`notElem` "/?#") after
          Nothing -> fullurl
        path = takeWhile (`notElem` "?#") rest
    Just <$> mkErr "fetch_getonly_block"
      ("[GET-ONLY GUARD] blocked " ++ method ++ " " ++ (if null path then "/" else path))
  where
    breakAfter pat str = go str
      where go [] = Nothing
            go xs@(_ : more) = if pat `isPrefixOf` xs then Just (drop (length pat) xs) else go more

-- ------------------------------------------------------------------
-- make_options
-- ------------------------------------------------------------------

-- The secrets and station features supply the credential at the transport,
-- after the construction check and the auth step.
secretsActive :: Value -> IO Bool
secretsActive opts = or <$> mapM (\name -> isTrueV <$> featureOptionIn opts name "active") ["secrets", "station"]

-- A value as a caller passes it at a path: `{ a: { b: value } }`.
passed :: String -> String -> String
passed path value = foldr (\key inner -> "{ " ++ key ++ ": " ++ inner ++ " }") value (splitPath path)

isTrueB :: Value -> Bool
isTrueB v = case v of VBool True -> True; _ -> False

findM :: (a -> IO Bool) -> [a] -> IO (Maybe a)
findM _ [] = pure Nothing
findM p (x : xs) = do yes <- p x; if yes then pure (Just x) else findM p xs

valueList :: Value -> IO [Value]
valueList v = case v of VList _ -> listItems v; _ -> pure []

makeOptionsUtil :: Context -> IO Value
makeOptionsUtil ctx = do
  optionsV <- readIORef (cOptions ctx)
  given <- case optionsV of VMap _ -> pure optionsV; _ -> emptyMap
  optsC <- clone given
  opts0 <- case optsC of VMap _ -> pure optsC; _ -> emptyMap
  configV <- readIORef (cConfig ctx)
  config <- case configV of VMap _ -> pure configV; _ -> emptyMap
  cfgoptsV <- toMap <$> getp config "options"
  -- A copy: overlay writes into the map beneath.
  cfgopts0 <- case cfgoptsV of VMap _ -> clone cfgoptsV; _ -> emptyMap
  mnV <- getpathS config "main.name"
  let sdkname = case mnV of Str s | not (null s) -> s; _ -> "SDK"
  -- Registered BEFORE validation, so refusing a mistyped credential is clean too.
  dflts <- cleanDefaults
  cleanopts <- clone dflts
  forM_ [cfgopts0, opts0] $ \layer -> forM_ cleanSettings $ \key -> do
    v <- readAt layer ("clean." ++ key)
    d <- getp dflts key
    unless (isNoval v || kindOf v /= kindOf d) (setp cleanopts key =<< clone v)
  cleancfg <- makeCleanConfig cleanopts
  addSensitiveOptions cleancfg opts0
  cvals <- concat <$> mapM (\m -> cleanValues =<< readAt m "clean.values") [cfgopts0, opts0]
  forM_ (map Str cvals) (cleanAddCfg cleancfg)
  let refuse code msg = do
        r <- cleanRule cleancfg
        e <- mkErr code (cleanStr r msg)
        throwIO (SdkException e)
      fkeys = oeKeys (optionEntry "feature")
  -- Feature add-order. The feature option may be given as an ordered LIST of
  -- {name, active, ...opts} entries (list position = add order) or a
  -- {name => {opts}} map. Normalize a list to a map (so merge/validate/init
  -- are unchanged) and remember the explicit order.
  featureRaw <- walkKeys opts0 fkeys
  explicitOrder <- case featureRaw of
    VList ref -> do
      entries <- readIORef ref
      fmap' <- emptyMap
      order <- fmap concat $ mapM (\entry -> case entry of
        VMap _ -> do
          nm <- getp entry "name"
          case nm of
            Str name -> do
              fopts <- clone entry
              _ <- delprop fopts (Str "name")
              setp fmap' name fopts
              pure [name]
            _ -> pure []
        _ -> pure []) entries
      placeAt opts0 fkeys fmap'
      pure order
    _ -> pure []
  addSecrets cleancfg opts0
  -- Refused before validation: an option in a former form, at a former path,
  -- retired, or a credential no scheme reads, saying why.
  refused <- refusedOption opts0
  forM_ refused $ \r -> refuse (rfCode r) (sdkname ++ ": the " ++ rfAt r ++ " option " ++ rfText r)
  cfgfeature <- getp config "feature"
  -- Either switch puts the client in test mode; the mock transport is on
  -- unless the caller switched the feature off itself.
  testOn <- isTrueB <$> readAt opts0 "test.active"
  testFeature <- case cfgfeature of VMap _ -> getp cfgfeature "test"; _ -> pure VNoval
  let testAt = splitPath (featurePath "test" "active")
  testSet <- isSetAt opts0 testAt
  when (testOn && not (isNoval testFeature) && not testSet) (placeAt opts0 testAt (VBool True))
  -- The chosen set's auth options and exchange sit beneath the caller's, as
  -- the primary's do. A set of several schemes places each where the API
  -- declares it.
  chosen <- chooseSet refuse config given opts0 cfgopts0 sdkname
  let set = maybe VNoval chSet chosen
  (config1, cfgopts) <- case set of
    VMap _ -> do
      schemes <- setSchemes set
      setname <- vstring <$> getp set "name"
      let lone = case schemes of [s] -> Just s; _ -> Nothing
      placed <- case lone of
        Just _ -> pure Nothing
        Nothing -> findM (\key -> do
          v <- readAt given ("auth." ++ key)
          pure (case v of VNoval -> False; VNull -> False; Str "" -> False; _ -> True)) ["prefix", "name"]
      forM_ placed $ \key -> refuse "set_placement" (sdkname ++ ": the auth set '" ++ setname ++
        "' places each of its schemes where the API declares it, so it takes no " ++
        optionPath ("auth." ++ key) ++ " option")
      secretname <- walkKeys opts0 (splitPath (featurePath "secrets" "name"))
      secretsDef <- case cfgfeature of VMap _ -> getp cfgfeature "secrets"; _ -> pure VNoval
      case (lone, secretsDef, secretname) of
        (Nothing, VMap _, Str named) | not (null named) ->
          () <$ refuse "secrets_name" (sdkname ++ ": the auth set '" ++ setname ++
            "' asks the secrets feature for each of its credentials by its option's id, so it takes no " ++
            featurePath "secrets" "name" ++ " option")
        _ -> pure ()
      loneAuth <- maybe (pure VNoval) (`getp` "auth") lone
      cfgopts1 <- case (lone, loneAuth) of
        (Nothing, _) -> schemeAuth cfgopts0 =<< emptyMap
        (Just _, VMap _) -> schemeAuth cfgopts0 loneAuth
        _ -> pure cfgopts0
      setExchange config cfgopts1 set
    _ -> pure (config, cfgopts0)
  givenFeature <- walkKeys opts0 fkeys
  fdefaults <- (\cfg -> featureDefaults cfg [opts0, cfgopts] givenFeature) =<< getp config1 "feature"
  case fdefaults of
    VMap _ -> placeAt opts0 fkeys fdefaults
    _ -> pure ()
  customUtils <- readAt opts0 "utility"
  case customUtils of
    VMap _ -> do
      mu <- readIORef (cUtility ctx)
      case mu of
        Just u -> do ks <- keysof customUtils; forM_ ks $ \k -> do v <- getp customUtils k; c <- readIORef (uCustom u); setp c k v
        Nothing -> pure ()
    _ -> pure ()
  sysFetch <- readAt opts0 "system.fetch"
  -- A header of the caller's replaces the default of its name in any case.
  callers <- readAt opts0 "headers"
  beneath0 <- readAt cfgopts "headers"
  dropHeaders beneath0 =<< (case callers of VMap _ -> map lowerS <$> keysof callers; _ -> pure [])
  merged <- overlay cfgopts opts0
  forM_ [(e, d) | e <- optionEntries, oeActive e, Just d <- [oeDefault e]] $ \(e, d) -> do
    isSet <- isSetAt merged (oeKeys e)
    unless isSet (placeAt merged (oeKeys e) =<< buildCV d)
  addSecrets cleancfg merged
  let check :: Bool -> IO (Either StructError Value)
      check inner = try . validate INone merged =<< givenOptspec inner merged
  -- A refusal lists the alternatives of its slot, so they stay whole for it.
  checked <- either (const (check False)) (pure . Right) =<< check True
  validated <- case checked of
    Right v -> pure v
    Left (StructError m) -> refuse "options_invalid" m
  opts <- case validated of VMap _ -> pure validated; _ -> emptyMap
  unless (isNoval sysFetch) (placeAt opts (oeKeys (optionEntry "system.fetch")) sysFetch)
  authoff <- (\v -> case v of VBool False -> True; _ -> False) <$> readAt opts "auth.active"
  testmode <- (\a b -> isTrueB a || isTrueB b) <$> readAt opts "test.active" <*> readAt opts "feature.test.active"
  -- A feature's option is asked for only where that feature is on.
  unless testmode $ do
    unset <- filterM (\e -> do
        v <- walkKeys opts (oeKeys e)
        on <- maybe (pure True) (\name -> isTrueV <$> featureOptionIn opts name "active") (oeFeature e)
        pure (on && (case v of VNoval -> True; VNull -> True; Str "" -> True; _ -> False)))
      (filter oeRequired optionEntries)
    case unset of
      (e : _) -> refuse "option_required" (sdkname ++ ": the " ++ oePath e ++ " option is required")
      [] -> pure ()
  -- A server named by the caller gives the base URL, unless the caller gave
  -- one, and its variables' defaults, beneath the caller's.
  named <- readAt given "server.name"
  givenbase <- readAt given "base"
  variables <- case named of
    Str name -> do
      servers <- valueList =<< getp config "servers"
      found <- findM (\srv -> (\n -> vstring n == name) <$> getp srv "name") servers
      case found of
        Nothing -> do
          declared <- mapM (\srv -> vstring <$> getp srv "name") servers
          refuse "server_unknown" (sdkname ++ ": no server is named '" ++ name ++
            "': the API declares " ++ (if null servers then "none" else intercalate ", " declared))
        Just srv -> do
          case givenbase of
            Str b | not (null b) -> pure ()
            _ -> placeAt opts (oeKeys (optionEntry "base")) =<< getp srv "url"
          defaults <- getp srv "variables"
          beneath <- case defaults of VMap _ -> clone defaults; _ -> emptyMap
          vars <- overlay beneath =<< readAt given "server.variable"
          placeAt opts (oeKeys (optionEntry "server.variable")) vars
          pure vars
    _ -> readAt opts "server.variable"
  baseV <- readAt opts "base"
  case baseV of
    Str base | '{' `elem` base -> do
      let word c = isAsciiUpper c || isAsciiLower c || isDigit c || '_' == c
          resolve [] = pure []
          resolve ('{' : rest) =
            let (name, tail') = span word rest
            in case tail' of
                 ('}' : more) | not (null name) -> do
                   valV <- case variables of VMap _ -> getp variables name; _ -> pure VNoval
                   let val = case valV of Str s -> s; _ -> ""
                   sub <- if not (null val)
                     then pure val
                     else if testmode
                       then pure ("test-" ++ name)
                       else refuse "server_var_required" (sdkname ++ ": the server variable '" ++
                         name ++ "' is required: the API base URL is '" ++ base ++ "' \x2014 pass " ++
                         passed (optionPath "server.variable") ("{ " ++ name ++ ": '...' }") ++
                         " in the SDK options")
                   (sub ++) <$> resolve more
                 _ -> ('{' :) <$> resolve rest
          resolve (c : rest) = (c :) <$> resolve rest
      resolved <- resolve base
      placeAt opts (oeKeys (optionEntry "base")) (Str resolved)
    _ -> pure ()
  -- An active feature is one this SDK generates or an extend instance carries.
  generated <- sort <$> (case cfgfeature of VMap _ -> keysof cfgfeature; _ -> pure [])
  extended <- mapM (\f -> vstring <$> getp f "name") =<< valueList =<< readAt opts "extend"
  fmapV <- walkKeys opts fkeys
  listed <- case fmapV of VMap _ -> keysof fmapV; _ -> pure []
  unknown <- findM (\n -> do
      on <- isTrueB <$> walkKeys fmapV [n, "active"]
      pure (on && n `notElem` generated && n `notElem` extended)) (sort listed)
  forM_ unknown $ \n -> refuse "feature_unknown" (sdkname ++ ": no feature is named '" ++ n ++
    "': the SDK generates " ++ (if null generated then "none" else intercalate ", " generated))
  -- Where the project requires its credential, a client is refused without
  -- the chosen set's, unless auth is off, the client is in test mode, or the
  -- secrets or station feature supplies it later. With none chosen, every set
  -- is named.
  required <- filterM (\s -> not . null <$> (valueList =<< getp s "credential"))
    =<< valueList =<< getp config "sets"
  credential <- case set of
    VMap _ -> map optionPath <$> (valueStrings =<< getp set "credential")
    _ -> valueStrings =<< getp config "credential"
  missing <- filterM (\path -> do
      v <- walkKeys opts (splitPath path)
      pure (case v of Str s -> null s; _ -> True)) credential
  secrets <- secretsActive opts
  when (not (null missing) && not authoff && not testmode && not secrets) $ do
    eachSet <- mapM (\s -> do
        ids <- valueStrings =<< getp s "credential"
        pure (intercalate " and " ["`" ++ optionPath i ++ "`" | i <- ids])) required
    () <$ refuse "auth_required" (sdkname ++ ": the API requires a credential: " ++
      (if Just "first" == fmap chBy chosen && 1 < length required
        then "set " ++ intercalate ", or " eachSet
        else "set the " ++ intercalate " and " missing ++ " option" ++
          (if 1 < length missing then "s" else "")) ++
      ", or, for a client that calls only endpoints needing no credential, set " ++
      optionPath "auth.active" ++ " to false")
  when (not (isNoval set) && not authoff) $ do
    sname <- vstring <$> getp set "name"
    placeAt opts (oeKeys (optionEntry "auth.scheme")) (Str sname)
    signs <- findM (\s -> (\k -> "hmac" == vstring k) <$> getp s "kind") =<< setSchemes set
    setCredential <- valueList =<< getp set "credential"
    hmacOn <- isTrueB <$> readAt opts "feature.hmac.active"
    case signs of
      Just signer | not (null setCredential) && not testmode && not hmacOn -> do
        signerName <- vstring <$> getp signer "name"
        () <$ refuse "hmac_inactive" (sdkname ++ ": the auth scheme '" ++ signerName ++
          "' signs every request, and the hmac feature that signs " ++
          (if "hmac" `elem` generated
            then "is not active: set " ++ featurePath "hmac" "active" ++ ", or"
            else "is not in this SDK:") ++
          " choose another scheme with " ++ optionPath "auth.scheme")
      _ -> pure ()
  -- Names an explicit list order leaves out follow it test-first, then
  -- sorted, so the outcome is deterministic and `test` is the base transport
  -- of a map. A feature this SDK generates is placed too where its switch
  -- sits outside the map.
  switched <- filterM (\n -> isTrueB <$> readAt opts ("feature." ++ n ++ ".active"))
    (filter (`notElem` listed) generated)
  let rest = sort (filter (`notElem` explicitOrder) (listed ++ switched))
      tested = if "test" `elem` rest then "test" : filter (/= "test") rest else rest
      unstationed = filter (/= "station") tested
      (front, back) = splitAt (maybe 0 (+ 1) (elemIndex "test" unstationed)) unstationed
      featureOrder = explicitOrder ++
        (if "station" `elem` tested then front ++ ["station"] ++ back else tested)
  -- Beside the options, not in them: the options are handed to callers.
  writeIORef (cCleancfg ctx) cleancfg
  -- Again over the merged result: the config's own defaults can carry one.
  addSensitiveOptions cleancfg opts
  -- Last, once the options are final: each is read here, once, by its path.
  allowmethod <- allowSet =<< readAt opts "allow.method"
  allowop <- allowSet =<< readAt opts "allow.op"
  held <- if isNoval set || authoff then pure VNoval else clone set
  table <- makeOptionTable opts featureOrder testmode held allowmethod allowop
  writeIORef (cOptable ctx) (Just table)
  pure opts

-- The over values on base, which it changes: maps merge at every depth, and
-- anything else, a list among them, replaces what is beneath it.
overlay :: Value -> Value -> IO Value
overlay base over = case (base, over) of
  (VMap _, VMap _) -> do
    ks <- keysof over
    forM_ ks $ \k -> do
      b <- getpropRaw base k
      o <- getpropRaw over k
      setp base k =<< overlay b o
    pure base
  (_, VNoval) -> pure base
  _ -> pure over

-- A copy of the config's options with the primary's auth options replaced by
-- the scheme's, each at its option's path.
schemeAuth :: Value -> Value -> IO Value
schemeAuth cfgopts auth = do
  out <- clone cfgopts
  forM_ ["prefix", "name"] $ \key -> do
    v <- getp auth key
    let keys = oeKeys (optionEntry ("auth." ++ key))
    case v of
      VNoval -> unplaceAt out keys
      _ -> placeAt out keys v
  pure out

-- What a client chose: its set, and whether by name, by its values, or as the first.
data Chosen = Chosen { chSet :: Value, chBy :: String }

-- The set the caller names, else the server in use's, else the first whose
-- every credential has a value, else the first.
chooseSet :: (String -> String -> IO Value) -> Value -> Value -> Value -> Value -> String -> IO (Maybe Chosen)
chooseSet refuse config given opts cfgopts sdkname = do
  sets <- valueList =<< getp config "sets"
  active <- readAt given "auth.active"
  case (active, sets) of
    (VBool False, _) -> pure Nothing
    (_, []) -> pure Nothing
    (_, firstSet' : _) -> do
      servers <- valueList =<< getp config "servers"
      named <- readAt given "server.name"
      givenbase <- readAt given "base"
      server <- case named of
        Str n -> findM (\srv -> (\v -> vstring v == n) <$> getp srv "name") servers
        _ -> pure (case givenbase of
          Str b | not (null b) -> Nothing
          _ -> case servers of (srv : _) -> Just srv; [] -> Nothing)
      asked <- readAt given "auth.scheme"
      serverSet <- maybe (pure VNoval) (`getp` "set") server
      serverScheme <- maybe (pure VNoval) (`getp` "scheme") server
      let fromServer = case serverSet of
            Str s -> s
            _ | isNullish serverSet -> case serverScheme of Str s -> s; _ -> ""
            _ -> ""
          name = case asked of Str a | not (null a) -> a; _ -> fromServer
      if not (null name) then (\s -> Just (Chosen s "name")) <$> namedSet refuse sets name sdkname else do
        let value idV = case idV of
              Str oid -> do
                let keys = splitPath (optionPath oid)
                mine <- walkKeys opts keys
                v <- if isNullish mine then walkKeys cfgopts keys else pure mine
                pure (case v of Str s -> not (null s); _ -> False)
              _ -> pure False
        met <- findM (\set -> allM (schemeMet value) =<< setSchemes set) sets
        pure (Just (maybe (Chosen firstSet' "first") (`Chosen` "met") met))

allM :: (a -> IO Bool) -> [a] -> IO Bool
allM p = foldM (\acc x -> if acc then p x else pure False) True

-- A scheme has what it sends with: every slot's credential, or for a kind
-- that refreshes its token, the token or what refreshes it.
schemeMet :: (Value -> IO Bool) -> Value -> IO Bool
schemeMet value scheme = do
  slot <- getp scheme "slot"
  kind <- vstring <$> getp scheme "kind"
  let at k = case slot of VMap _ -> getp slot k >>= value; _ -> pure False
  case kind of
    "client" -> do
      token <- at "token"
      if token then pure True else (&&) <$> at "id" <*> at "secret"
    "refresh" -> (||) <$> at "token" <*> at "refresh"
    _ -> case slot of
      VMap _ -> allM (\k -> getp slot k >>= value) =<< keysof slot
      _ -> pure True

-- A set by its name, its schemes' names joined by + in any order, else the
-- set a declared scheme, or a kind only one scheme has, is sent alone in.
namedSet :: (String -> String -> IO Value) -> [Value] -> String -> String -> IO Value
namedSet refuse sets name sdkname = do
  let key n = intercalate "+" (sort (splitOnChar '+' n))
  names <- mapM (\s -> vstring <$> getp s "name") sets
  case [s | (s, n) <- zip sets names, key name == key n] of
    (found : _) -> pure found
    [] -> do
      held <- mapM (mapM (\s -> (,) <$> (vstring <$> getp s "name") <*> (vstring <$> getp s "kind"))
        <=< setSchemes) sets
      let schemes = concat held
          kinded = nub [n | (n, k) <- schemes, k == name]
          scheme = if name `elem` map fst schemes then Just name
            else case kinded of [k] -> Just k; _ -> Nothing
          holding ns = [n | (n, hs) <- zip names held, any ((`elem` ns) . fst) hs]
      case scheme of
        Just sc -> case [s | (s, hs) <- zip sets held, map fst hs == [sc]] of
          (alone : _) -> pure alone
          [] -> do
            let sending = holding [sc]
            refuse "scheme_unknown" (sdkname ++ ": no set sends the auth scheme '" ++ sc ++
              "' alone: name " ++ (if 1 == length sending then "the set " else "one of the sets ") ++
              intercalate ", " ["'" ++ n ++ "'" | n <- sending])
        Nothing | 1 < length kinded ->
          refuse "scheme_ambiguous" (sdkname ++ ": the API declares " ++ show (length kinded) ++
            " '" ++ name ++ "' schemes: name one of " ++ intercalate ", " (holding kinded))
        Nothing -> do
          let declared = filter (not . null) names
          refuse "scheme_unknown" (sdkname ++ ": no auth scheme is named '" ++ name ++
            "': the API declares " ++ (if null declared then "none" else intercalate ", " declared))

-- The chosen set's exchange in the feature's options, where the model's hold
-- the primary's. A key bound to an option of its own goes to that option.
setExchange :: Value -> Value -> Value -> IO (Value, Value)
setExchange config cfgopts set = do
  exchanges <- mapM (\s -> (,) s <$> getp s "exchange") =<< setSchemes set
  feature <- getp config "feature"
  secrets <- case feature of VMap _ -> getp feature "secrets"; _ -> pure VNoval
  fopts <- case secrets of VMap _ -> getp secrets "options"; _ -> pure VNoval
  case ([sx | sx@(_, VMap _) <- exchanges], fopts) of
    ((scheme, exchange) : _, VMap _) -> do
      let block = featurePath "secrets" "exchange"
      own <- emptyMap
      placed <- clone cfgopts
      keys <- keysof exchange
      scopeV <- getpathS scheme "slot.scope"
      forM_ keys $ \k -> do
        v <- clone =<< getp exchange k
        let at = case (k, scopeV) of
              ("scope", Str bound) -> optionPath bound
              _ -> featurePath "secrets" ("exchange." ++ k)
        if block ++ "." ++ k == at then setp own k v else placeAt placed (splitPath at) v
      beneath <- clone =<< getp fopts "exchange"
      beneathMap <- case beneath of VMap _ -> pure beneath; _ -> emptyMap
      options <- copyMap fopts
      setp options "exchange" =<< overlay beneathMap own
      secrets' <- copyMap secrets
      setp secrets' "options" options
      feature' <- copyMap feature
      setp feature' "secrets" secrets'
      config' <- copyMap config
      setp config' "feature" feature'
      pure (config', placed)
    _ -> pure (config, cfgopts)

-- The option spec, with a slot left open where the options leave it unset. An
-- unset option passes its slot as it is, and the struct port runs every
-- alternative of a slot as a validation of its own. `inner` opens the unset
-- slots inside those alternatives too.
givenOptspec :: Bool -> Value -> IO Value
givenOptspec inner opts = do
  whole <- optSpec
  whole <$ open whole opts
  where
    open spec given = case spec of
      VMap _ -> do
        names <- filter (not . isPrefixOf "`$") <$> keysof spec
        forM_ names $ \k -> do
          slot <- getpropRaw spec k
          value <- getpropRaw given k
          parts <- valueList slot
          case parts of
            Str "`$NOF`" : count : alts
              | not (isNoval value) -> when inner (forM_ alts (`open` value))
              | not (null [() | Str "`$NIL`" <- alts]) -> do
                  lo <- getpropRaw count "min"; n <- size count
                  when (1 == n && vstring lo == "1") (setp spec k (Str "`$ANY`"))
            _ -> open slot value
      _ -> pure ()

-- Whether a feature starts: its switch may sit outside the feature map.
starts :: String -> Value -> [Value] -> IO Bool
starts name dflt layers = do
  switches <- mapM (`walkKeys` splitPath (featurePath name "active")) layers
  own <- getp dflt "active"
  pure (case filter (not . isNullish) (switches ++ [own]) of on : _ -> isTrueB on; [] -> False)

-- The model's options for a feature sit beneath the caller's.
featureDefaults :: Value -> [Value] -> Value -> IO Value
featureDefaults cfgfeature layers feature = case feature of
  VMap _ -> do out <- copyMap feature; fill out; pure out
  VNoval -> fromNothing
  VNull -> fromNothing
  _ -> pure feature
  where
    fromNothing = do
      out <- emptyMap
      fill out
      n <- keysof out
      pure (if null n then feature else out)
    fill out = do
      names <- case cfgfeature of VMap _ -> keysof cfgfeature; _ -> pure []
      forM_ names $ \name -> do
        dflt <- flip getpathS "options" =<< getp cfgfeature name
        given <- getpropRaw out name
        usable <- if isNullish given then starts name dflt layers else pure (ismap given)
        when (ismap dflt && usable) $ do
          beneath <- clone dflt
          setp out name =<< overlay beneath given

-- ------------------------------------------------------------------
-- struct api exposure (utility.struct)
-- ------------------------------------------------------------------

structApiInstance :: StructApi
structApiInstance = StructApi
  { sGetprop = getprop
  , sSetprop = setprop
  , sGetpath = getpath INone
  , sGetelem = getelem
  , sClone = clone
  , sMerge = \l -> mkList l >>= merge
  , sItems = items
  , sKeysof = keysof
  , sSize = size
  , sIsempty = isempty
  , sStringify = stringify
  , sJsonify = jsonifyCompact
  , sEscurl = escurlS . vstring
  , sEscre = escreS . vstring
  , sTransform = transform INone
  , sValidate = validate INone
  , sSelect = select
  , sWalk = \fn v -> walk (Just fn) Nothing VNoval v
  }

-- ------------------------------------------------------------------
-- utility construction
-- ------------------------------------------------------------------

newUtility :: IO Utility
newUtility = do
  custom <- newIORef =<< emptyMap
  fetcher <- newIORef fetcherUtil
  param <- newIORef paramUtil
  pure Utility { uCustom = custom, uStruct = structApiInstance, uFetcher = fetcher, uParam = param }

copyUtility :: Utility -> IO Utility
copyUtility src = do
  f <- readIORef (uFetcher src)
  p <- readIORef (uParam src)
  fetcher <- newIORef f
  param <- newIORef p
  srcCustom <- readIORef (uCustom src)
  custom <- emptyMap
  case srcCustom of
    VMap _ -> do ks <- keysof srcCustom; forM_ ks $ \k -> do v <- getp srcCustom k; setp custom k v
    _ -> pure ()
  customR <- newIORef custom
  pure Utility { uCustom = customR, uStruct = uStruct src, uFetcher = fetcher, uParam = param }

-- struct join helper: join parts with "/" as a URL path
join_ :: Value -> IO String
join_ arr = join arr (Str "/") True
