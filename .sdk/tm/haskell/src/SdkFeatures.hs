-- ProjectName SDK features + API-agnostic client helpers.
--
-- The 18 pipeline features (base/test/log + the 15 enterprise features) and
-- the transport they wrap, plus make_client_base / direct / prepare / test and
-- the generic (config-driven) entity constructor. Each feature is built by an
-- IO constructor that allocates IORefs for its mutable state and returns a
-- `Feature` whose init/hook closures observe and mutate the shared pipeline
-- state. Transport-wrapping features re-bind the mutable `uFetcher` cell so
-- later inits sit outermost.

{-# LANGUAGE PatternSynonyms #-}
module SdkFeatures where

import Control.Concurrent (newMVar, threadDelay, withMVar)
import Control.Exception
  ( SomeAsyncException, SomeException, displayException, fromException, throwIO
  , toException, try )
import Control.Monad (filterM, foldM, forM, forM_, unless, when, zipWithM, (<=<))
import Data.Bits ((.&.), (.|.), rotateL, shiftL, xor)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, toLower)
import Data.IORef
import Data.List (dropWhileEnd, find, isPrefixOf, nub, partition, sort)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import Numeric (showHex)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)

import VoxgigStruct
  ( Value (..), pattern Str, InjArg (..), emptyList, emptyMap, mkList
  , getprop, setprop, delprop, keysof, listItems, mapEntries
  , clone, merge, transform, select, size, isempty, ismap, isnode, isNoval, isNullish
  , stringify, vint, walk )
import SdkTypes
import SdkHelpers
import SdkJson (jsonRead)
import SdkOption hiding (secretsActive)
import SdkRuntime

-- ------------------------------------------------------------------
-- clock / option readers
-- ------------------------------------------------------------------

defaultNowMs :: IO Double
defaultNowMs = (* 1000) . realToFrac <$> getPOSIXTime

realSleep :: Double -> IO ()
realSleep ms = when (ms > 0) (threadDelay (round (ms * 1000)))

optNum :: Value -> String -> Double -> IO Double
optNum opts k d = do v <- getp opts k; pure (case v of VNum n -> n; _ -> d)

optInt :: Value -> String -> Int -> IO Int
optInt opts k d = do v <- getp opts k; pure (case v of VNum n -> truncate n; _ -> d)

optStr :: Value -> String -> String -> IO String
optStr = getStrD

optActive :: Value -> IO Bool
optActive opts = isTrueV <$> getp opts "active"

optStrList :: Value -> String -> [String] -> IO [String]
optStrList opts k d = do
  v <- getp opts k
  case v of { VList _ -> do { its <- listItems v; pure [s | Str s <- its] }; _ -> pure d }

nowOf :: Value -> IO Double
nowOf opts = do
  v <- getp opts "now"
  case v of
    VFunc _ -> do r <- callVfn v VNoval; pure (case r of VNum n -> n; _ -> 0)
    _ -> defaultNowMs

sleepOf :: Value -> Double -> IO ()
sleepOf opts ms = when (ms > 0) $ do
  v <- getp opts "sleep"
  case v of VFunc _ -> () <$ callVfn v (VNum ms); _ -> realSleep ms

toOptsMap :: Value -> IO Value
toOptsMap opts = case toMap opts of VMap _ -> pure opts; _ -> emptyMap

-- ------------------------------------------------------------------
-- small helpers
-- ------------------------------------------------------------------

endsWith :: String -> String -> Bool
endsWith s suf = length s >= length suf && drop (length s - length suf) s == suf

stripLeadDot :: String -> String
stripLeadDot ('.' : r) = r
stripLeadDot s = s

urlHost :: String -> String
urlHost url = case findScheme 0 of
  Just start -> takeWhile (\c -> c /= '/' && c /= ':') (drop start url)
  Nothing -> url
  where
    n = length url
    findScheme i
      | i + 3 > n = Nothing
      | take 3 (drop i url) == "://" = Just (i + 3)
      | otherwise = findScheme (i + 1)

featureBase :: IO (IORef Bool, IORef Value)
featureBase = do active <- newIORef True; fopts <- newIORef VNoval; pure (active, fopts)

-- A callback a feature reports to never changes the outcome of the call it
-- reports on.
quietly :: IO () -> IO ()
quietly act = do
  r <- try act
  case r of
    Right () -> pure ()
    Left e | isAsyncException e -> throwIO e
           | otherwise -> pure ()

-- The names of the headers that features write anew for each call.
percall :: Context -> IO [String]
percall ctx = map vstring <$> (listItems =<< scratchGet ctx "percall")

addPercall :: Context -> [String] -> IO ()
addPercall ctx names = do
  held <- percall ctx
  scratchSet ctx "percall" =<< ja (map Str (held ++ names))

-- ------------------------------------------------------------------
-- base / log
-- ------------------------------------------------------------------

baseFeature :: IO Feature
baseFeature = do
  (active, fopts) <- featureBase
  pure Feature { fName = "base", fVersion = "0.0.1", fActive = active, fOptions = fopts
               , fInit = \_ _ -> pure (), fHook = \_ _ -> pure () }

-- An unknown name is read as info.
logLevel :: String -> Int
logLevel name = case name of
  "trace" -> 10
  "debug" -> 20
  "warn" -> 40
  "error" -> 50
  "fatal" -> 60
  "silent" -> 70
  _ -> 30

-- A log line leaves the pipeline, so it is cleaned: the spec after auth holds
-- the credential, and a logger prints what it is handed. Every hook logs at
-- info: a supplied `logger` (a struct function) takes each record whatever the
-- level, and without one a line goes to stderr where `level` lets it through.
logFeature :: IO Feature
logFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let logHooks = [ "PostConstruct", "PostConstructEntity", "SetData", "GetData", "SetMatch"
                 , "GetMatch", "PrePoint", "PreSpec", "PreRequest", "PreResponse", "PreResult" ]
      hookFn name ctx = do
        a <- readIORef active
        opts <- readIORef options
        logger <- getp opts "logger"
        level <- optStr opts "level" "info"
        op <- opName <$> readIORef (cOp ctx)
        spec <- readIORef (cSpec ctx)
        when (a && name `elem` logHooks) $
          if isCallable logger
            then do
              cv <- contextToValue ctx
              record <- jo [("hook", Str name), ("op", Str op), ("spec", spec), ("ctx", cv)]
              () <$ (callVfn logger =<< cleanUtil ctx record)
            else when (logLevel level <= logLevel "info") $ do
              route <- unwords . filter (not . null) <$> mapM (\k -> getStrD spec k "") ["method", "path"]
              line <- cleanUtil ctx (Str ("name=log hook=" ++ name ++ " op=" ++ op ++ " spec=" ++ route))
              quietly (hPutStrLn stderr (vstring line))
      initFn _ opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a
  pure Feature { fName = "log", fVersion = "0.0.1", fActive = active, fOptions = fopts
               , fInit = initFn, fHook = hookFn }

-- ------------------------------------------------------------------
-- retry
-- ------------------------------------------------------------------

retryFeature :: IO Feature
retryFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let statuses = do
        opts <- readIORef options; v <- getp opts "statuses"
        case v of { VList _ -> do { its <- listItems v; pure [truncate n | VNum n <- its] }; _ -> pure [408, 425, 429, 500, 502, 503, 504] }
      retryAfterOf resV = case resV of
        VMap _ -> do
          h <- getp resV "headers"
          case h of
            VMap _ -> do
              ra <- headerCI h "retry-after"
              case ra of
                VNoval -> pure Nothing; VNull -> pure Nothing
                _ -> retryAfterMs (vstring ra) <$> defaultNowMs
            _ -> pure Nothing
        _ -> pure Nothing
      -- The SDK's own refusals: another attempt would be refused the same way.
      refused err = (`elem` [ "fetch_getonly_block", "fetch_invalid", "fetch_mode_block"
                            , "fetch_no_transport", "fetch_test_block", "request_aborted" ]) <$> errCode err
      retryable out = case out of
        Left e | isAsyncException e -> pure False
               | Just (SdkException err) <- fromException e -> not <$> refused err
               | otherwise -> pure True
        Right (_, Just err) -> not <$> refused err
        Right (resV, _) | isNoval resV -> pure True
                        | otherwise -> do st <- getp resV "status"; sts <- statuses; pure (case st of { VNum n -> truncate n `elem` sts; _ -> False })
      backoff resV attempt = do
        opts <- readIORef options
        minDelay <- optNum opts "minDelay" 50; maxDelay <- optNum opts "maxDelay" 2000; factor <- optNum opts "factor" 2
        ra <- retryAfterOf resV
        case ra of
          Just r -> pure (min maxDelay r)
          Nothing -> do
            let base = minDelay * (factor ^^ attempt)
            jv <- getp opts "jitter"
            jitter <- case jv of VBool False -> pure 0; _ -> do j <- randInt (max 1 (round minDelay)); pure (fromIntegral j)
            pure (min maxDelay (base + jitter))
      track ctx attempt out wait = do
        cl <- cc ctx; bucket <- trackBucket cl "retry" (do rs <- emptyList; jo [("attempts", VNum 0), ("retries", rs)])
        bumpNum bucket "attempts" 1
        status <- either (const (pure VNoval)) ((`getp` "status") . fst) out
        failed <- either (fmap (: []) . thrownText) (mapM errMsg . maybeToList . snd) out
        record <- cleanUtil ctx =<< jo ([("attempt", vint attempt)] ++ [("status", status) | VNum _ <- [status]]
          ++ [("error", Str msg) | msg <- failed] ++ [("wait", VNum wait)])
        opts <- readIORef options
        retries <- getp bucket "retries"; appendList retries record
        trimList retries =<< optInt opts "max" 1000
      thrownText e = case fromException e of Just (SdkException err) -> errMsg err; Nothing -> pure (displayException e)
      withRetry ctx url fd inner = do
        opts <- readIORef options
        retries <- optInt opts "retries" 2
        let loop attempt = do
              out <- try (inner ctx url fd)
              ret <- retryable out
              -- What the last attempt threw is thrown on, as it came.
              if not ret || attempt >= retries then either throwIO pure out
              else do w <- backoff (either (const VNoval) fst out) attempt; track ctx (attempt + 1) out w; sleepOf opts w; loop (attempt + 1)
        loop 0
      initFn ctx opts = do
        om <- toOptsMap opts; writeIORef options om
        a <- optActive opts; writeIORef active a
        when a $ do u <- cu ctx; inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\c ur f -> withRetry c ur f inner)
  pure Feature { fName = "retry", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = \_ _ -> pure () }

-- RFC 9110: a whole number of seconds, or an IMF-fixdate; anything else is
-- Nothing, and the computed backoff applies.
retryAfterMs :: String -> Double -> Maybe Double
retryAfterMs value now
  | not (null s) && all isDigit s = Just (read s * 1000)
  | otherwise = (\at -> max 0 (at - now)) <$> imfFixdate s
  where
    blank c = ' ' == c || '\t' == c
    s = dropWhileEnd blank (dropWhile blank value)

-- `Sun, 06 Nov 1994 08:49:37 GMT` as epoch milliseconds.
imfFixdate :: String -> Maybe Double
imfFixdate s
  | 29 == length s
  , slice 0 3 `elem` ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
  , ", " == slice 3 5, " " == slice 7 8, " " == slice 11 12, " " == slice 16 17
  , ":" == slice 19 20, ":" == slice 22 23, " GMT" == slice 25 29
  , Just month <- lookup (slice 8 11) (zip months [1 ..])
  , all isDigit (slice 5 7 ++ slice 12 16 ++ slice 17 19 ++ slice 20 22 ++ slice 23 25)
  , let day = num 5 7; hour = num 17 19; minute = num 20 22; sec = num 23 25
  , day >= 1 && day <= 31 && hour <= 23 && minute <= 59 && sec <= 60
  = Just (fromIntegral ((daysFromCivil (num 12 16) month 1 + day - 1) * 86400
                        + hour * 3600 + minute * 60 + sec) * 1000)
  | otherwise = Nothing
  where
    slice a b = take (b - a) (drop a s)
    num a b = read (slice a b) :: Integer
    months = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

-- Days from 1970-01-01 to a proleptic Gregorian date.
daysFromCivil :: Integer -> Integer -> Integer -> Integer
daysFromCivil y0 m d = era * 146097 + doe - 719468
  where
    y = if m <= 2 then y0 - 1 else y0
    era = (if y >= 0 then y else y - 399) `div` 400
    yoe = y - era * 400
    doy = (153 * ((m + 9) `mod` 12) + 2) `div` 5 + d - 1
    doe = yoe * 365 + yoe `div` 4 - yoe `div` 100 + doy

-- ------------------------------------------------------------------
-- timeout
-- ------------------------------------------------------------------

timeoutFeature :: IO Feature
timeoutFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let track ctx ms = do cl <- cc ctx; bucket <- trackBucket cl "timeout" (jo [("count", VNum 0), ("ms", VNum ms)]); bumpNum bucket "count" 1
      withTimeout ctx url fd inner = do
        opts <- readIORef options
        ms <- optNum opts "ms" 30000
        if ms <= 0 then inner ctx url fd
        else do
          fdC <- clone fd
          fd2 <- case fdC of VMap _ -> pure fdC; _ -> emptyMap
          setp fd2 "timeout" (VNum ms)
          start <- nowOf opts
          (res, err) <- inner ctx url fd2
          whole <- if isJust err then pure res else readAhead res
          now <- nowOf opts
          let elapsed = now - start
          if elapsed > ms
            then do track ctx ms; e <- mkErr "timeout" ("Request exceeded timeout of " ++ show (truncate ms :: Int) ++ "ms"); pure (VNoval, Just e)
            else pure (whole, err)
      initFn ctx opts = do
        om <- toOptsMap opts; writeIORef options om
        a <- optActive opts; writeIORef active a
        when a $ do u <- cu ctx; inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\c ur f -> withTimeout c ur f inner)
  pure Feature { fName = "timeout", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = \_ _ -> pure () }

-- An answer whose body has been read: its json gives, or raises, again what it
-- did the once.
readAhead :: Value -> IO Value
readAhead res = do
  json <- getp res "json"
  held <- if isCallable json then hasBody res else pure False
  if not held then pure res else do
    out <- attempted (callJson json)
    again <- copyMap res
    setp again "json" (vfunc0 (either throwIO pure out))
    pure again

-- ------------------------------------------------------------------
-- ratelimit
-- ------------------------------------------------------------------

ratelimitFeature :: IO Feature
ratelimitFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  -- The tokens left and when they were counted, updated as one.
  bucketR <- newIORef (0 :: Double, 0 :: Double)
  let rateOf = do opts <- readIORef options; v <- getp opts "rate"; pure (case v of VNum n | n /= 0 -> n; _ -> 5)
      burstOf = do opts <- readIORef options; v <- getp opts "burst"; case v of VNum n -> pure n; _ -> rateOf
      track ctx wait = do cl <- cc ctx; bucket <- trackBucket cl "ratelimit" (jo [("throttled", VNum 0), ("waitMs", VNum 0)]); bumpNum bucket "throttled" 1; bumpNum bucket "waitMs" wait
      -- The token is taken before the wait: a negative count is the calls
      -- already queued, so overlapping calls pace in turn.
      acquire ctx = do
        opts <- readIORef options
        r <- rateOf; b <- burstOf
        now <- nowOf opts
        left <- atomicModifyIORef' bucketR (\(tk, lst) ->
          let tk' = min b (tk + ((now - lst) / 1000) * r) - 1 in ((tk', now), tk'))
        when (left < 0) $ do
          let waitMs = fromIntegral (ceiling ((negate left / r) * 1000) :: Int)
          track ctx waitMs; sleepOf opts waitMs
      initFn ctx opts = do
        om <- toOptsMap opts; writeIORef options om
        a <- optActive opts; writeIORef active a
        when a $ do
          b <- burstOf
          n0 <- nowOf =<< readIORef options; writeIORef bucketR (b, n0)
          u <- cu ctx; inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\c ur f -> do acquire c; inner c ur f)
  pure Feature { fName = "ratelimit", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = \_ _ -> pure () }

-- ------------------------------------------------------------------
-- cache
-- ------------------------------------------------------------------

-- What an entry keeps of an answer: its text, and a copy of the values where
-- reading the text does not give them.
data CacheSnapshot = CacheSnapshot
  { cnPlain :: [(String, Value)], cnHeaders :: Value, cnText :: Maybe T.Text
  , cnEmpty :: Bool, cnValues :: Maybe Value }

data CacheEntry = CacheEntry
  { ceExpiry :: Double, ceScope :: String, ceSize :: Int, ceSnapshot :: CacheSnapshot }

-- The entries by key, oldest first, and the total of their sizes.
data CacheHeld = CacheHeld { chEntries :: ![(String, CacheEntry)], chSize :: !Int }

cacheFeature :: IO Feature
cacheFeature = cacheFeatureOver =<< newIORef (CacheHeld [] 0)

cacheFeatureOver :: IORef CacheHeld -> IO Feature
cacheFeatureOver store = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  secret <- newIORef ([] :: [Int])
  let track ctx kind = do cl <- cc ctx; bucket <- trackBucket cl "cache" (jo [("hit", VNum 0), ("miss", VNum 0), ("bypass", VNum 0)]); bumpNum bucket kind 1
      change f = atomicModifyIORef' store (\held -> (f held, ()))
      bounds = do
        opts <- readIORef options
        sizes <- getp opts "size"
        (,) <$> optInt opts "max" 256 <*> optNum sizes "max" 33554432
      -- Any text is over the bound where the store may hold no entry.
      over size = do (most, bytes) <- bounds; pure (most < 1 || bytes < fromIntegral (size :: Int))
      -- A body the transport could not read as JSON passes through, for the
      -- operation to report. One that declares another type than JSON, or is
      -- too long, passes by unread.
      storable res = do
        status <- getp res "status"
        unread <- isTrueV <$> getp res "unreadable"
        ctype <- (`headerText` "content-type") =<< getp res "headers"
        body <- getp res "body"
        long <- case body of VStr text -> over (T.length text); _ -> pure False
        pure (not unread && not long && (null ctype || isJsonMedia ctype)
          && case status of VNum n -> n >= 200 && n < 300; _ -> False)
      snapshot res = do
        plain <- forM ["status", "statusText", "url"] $ \k -> (,) k <$> getp res k
        given <- getp res "headers"
        headers <- emptyMap
        mapEntries given >>= mapM_ (\(k, v) -> setp headers (lower k) v)
        body <- getp res "body"
        full <- hasBody res
        pure CacheSnapshot { cnPlain = plain, cnHeaders = headers, cnEmpty = not full, cnValues = Nothing
                           , cnText = case body of VStr text -> Just text; _ -> Nothing }
      -- The snapshot with its body, and the body of this answer. It keeps the
      -- text alone where reading it gives what the answer's json gave.
      hold snap given = do
        body <- cacheBody snap
        same <- cacheSame body given
        if same then pure (snap, body) else do
          values <- clone given
          let kept = snap { cnValues = Just values }
          (,) kept <$> cacheBody kept
      -- A replay offers no text the original did not.
      replay snap body = do
        headers <- clone (cnHeaders snap)
        out <- jo (cnPlain snap ++ [ ("headers", headers), ("json", jsonThunk body)
          , ("body", if cnEmpty snap then VNull else maybe VNoval VStr (cnText snap)) ])
        pure (out, Nothing)
      -- A header that a feature writes anew for each call is no part of the
      -- request.
      digest ctx headers = do
        anew <- percall ctx
        pairs <- mapEntries headers
        key <- readIORef secret
        kept <- sort <$> mapM (\(k, v) -> (,) (lower k) <$> headerValue k v)
          [(k, v) | (k, v) <- pairs, k `notElem` anew, not (isNullish v)]
        pure (hex64 (siphash24 key (utf8Bytes (concatMap (\(k, v) -> k ++ ":" ++ v ++ "\n") kept))))
      -- A write drops its own path, what lies under it and its parent listing.
      invalidate url = do
        let path = urlScope url
            collection = urlParent path
        change (cacheDrop (\_ entry -> scopeUnder (ceScope entry) path || ceScope entry == collection))
      through ctx url fd inner = do
        opts <- readIORef options
        meth <- (\v -> case v of Str s -> upper s; _ -> "GET") <$> getp fd "method"
        methods <- map upper <$> optStrList opts "methods" ["GET"]
        if meth `notElem` methods
          then if meth `elem` ["GET", "HEAD"] then inner ctx url fd else do
            r <- try (inner ctx url fd)
            invalidate url
            either (\e -> throwIO (e :: SomeException)) pure r
        else do
          hd <- digest ctx =<< getp fd "headers"
          let key = meth ++ " " ++ url ++ " " ++ hd
          now <- nowOf opts
          hit <- atomicModifyIORef' store $ \held -> case lookup key (chEntries held) of
            Just entry | ceExpiry entry > now -> (held, Just (ceSnapshot entry))
            _ -> (cacheDrop (\k _ -> k == key) held, Nothing)
          case hit of
            Just snap -> do track ctx "hit"; replay snap =<< cacheBody snap
            Nothing -> doMiss ctx url fd inner opts key now
      doMiss ctx url fd inner opts key now = do
        (res, err) <- inner ctx url fd
        ok <- if isJust err then pure False else storable res
        ttl0 <- optNum opts "ttl" 5000
        ttl <- if ok then flip cacheLifetime ttl0 =<< getp res "headers" else pure 0
        if ttl <= 0 then do track ctx "bypass"; pure (res, err) else do
          json <- getp res "json"
          full <- hasBody res
          out <- attempted (if full && isCallable json then callJson json else pure VNoval)
          case out of
            -- Not stored: the operation meets the failure.
            Left failed -> do
              track ctx "bypass"
              again <- copyMap res
              setp again "json" (vfunc0 (throwIO failed))
              pure (again, Nothing)
            Right given -> do
              (snap, body) <- flip hold given =<< snapshot res
              size <- cacheSize snap
              long <- over size
              if long then track ctx "bypass" else do
                (most, bytes) <- bounds
                change (cachePut most bytes key (CacheEntry (now + ttl) (urlScope url) size snap))
                track ctx "miss"
              replay snap body
      initFn ctx opts = do
        om <- toOptsMap opts; writeIORef options om
        a <- optActive opts; writeIORef active a
        when a $ do
          writeIORef store (CacheHeld [] 0)
          writeIORef secret =<< randomBytes 16
          u <- cu ctx; inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\c ur f -> through c ur f inner)
  pure Feature { fName = "cache", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = \_ _ -> pure () }

-- A body of one answer's own. A blank text has no values.
cacheBody :: CacheSnapshot -> IO Value
cacheBody snap = case (cnValues snap, cnText snap) of
  (Just values, _) -> clone values
  (_, Just text) | not (T.null (T.strip text)) -> orNoval (jsonRead text)
  _ -> pure VNoval

-- Whether two bodies are the same in kind, in value and in order. What the
-- reader never makes is not the same.
cacheSame :: Value -> Value -> IO Bool
cacheSame a b = case (a, b) of
  (VNoval, VNoval) -> pure True
  (VNull, VNull) -> pure True
  (VBool x, VBool y) -> pure (x == y)
  (VNum x, VNum y) -> pure (x == y && isNegativeZero x == isNegativeZero y)
  (VStr x, VStr y) -> pure (x == y)
  (VList _, VList _) -> do xs <- listItems a; ys <- listItems b; alike xs ys
  (VMap _, VMap _) -> do
    xs <- mapEntries a; ys <- mapEntries b
    if map fst xs /= map fst ys then pure False else alike (map snd xs) (map snd ys)
  _ -> pure False
  where alike xs ys = if length xs /= length ys then pure False else and <$> zipWithM cacheSame xs ys

cacheSize :: CacheSnapshot -> IO Int
cacheSize snap = do
  values <- maybe (pure 0) (fmap length . jsonifyCompact) (cnValues snap)
  pure (maybe 0 T.length (cnText snap) + values)

cacheDrop :: (String -> CacheEntry -> Bool) -> CacheHeld -> CacheHeld
cacheDrop gone (CacheHeld entries size) = CacheHeld kept (size - sum (map (ceSize . snd) lost))
  where (lost, kept) = partition (uncurry gone) entries

-- An entry in place of the one under its key, once the oldest have made room.
cachePut :: Int -> Double -> String -> CacheEntry -> CacheHeld -> CacheHeld
cachePut most bytes key entry held = CacheHeld (chEntries roomy ++ [(key, entry)]) (chSize roomy + ceSize entry)
  where
    roomy = room (cacheDrop (\k _ -> k == key) held)
    room (CacheHeld ((_, oldest) : rest) size)
      | most <= length rest + 1 || bytes < fromIntegral (size + ceSize entry) = room (CacheHeld rest (size - ceSize oldest))
    room full = full

-- The configured ttl, capped by the response's Cache-Control; zero when the
-- response may not be stored.
cacheLifetime :: Value -> Double -> IO Double
cacheLifetime headers ttl = do
  control <- case headers of VMap _ -> (lower . vstring) <$> headerCI headers "cache-control"; _ -> pure ""
  pure (go ttl (map strip (splitOnChar ',' control)))
  where
    go life [] = life
    go life (d : ds)
      | d `elem` ["no-store", "private", "no-cache"] = 0
      | Just secs <- maxAge d = go (min life (secs * 1000)) ds
      | otherwise = go life ds
    maxAge d = case splitAt 7 d of
      ("max-age", rest) -> case dropWhile (== ' ') rest of
        ('=' : v) ->
          let digits = filter (/= '"') (dropWhile (== ' ') v)
          in if not (null digits) && all isDigit digits && unquoted (dropWhile (== ' ') v)
               then Just (read digits :: Double) else Nothing
        _ -> Nothing
      _ -> Nothing
    unquoted v = case v of
      ('"' : r) -> not (null r) && last r == '"' && '"' `notElem` init r
      _ -> '"' `notElem` v

urlScope :: String -> String
urlScope url = dropWhileEnd (== '/') (takeWhile (`notElem` "?#") url)

urlParent :: String -> String
urlParent scope = case breakOn "://" scope of
  Nothing -> cut 0
  Just after -> case break (== '/') after of
    (_, []) -> scope
    (host, _) -> cut (length scope - length after + length host)
  where
    cut root = let at = lastSlash in take (if at < root then root else at) scope
    lastSlash = case [i | (i, c) <- zip [0 ..] scope, c == '/'] of [] -> 0; is -> last is
    breakOn pat str = go str
      where go [] = Nothing
            go xs@(_ : more) = if pat `isPrefixOf` xs then Just (drop (length pat) xs) else go more

scopeUnder :: String -> String -> Bool
scopeUnder scope prefix = scope == prefix || (prefix ++ "/") `isPrefixOf` scope

-- Haskell's boot libraries have no HMAC: SipHash-2-4 under a random
-- per-client key separates header sets within one store without holding a
-- header value. It is not a cryptographic commitment.
siphash24 :: [Int] -> [Int] -> Word64
siphash24 key bytes = ra `xor` rb `xor` rc `xor` rd
  where
    le64 :: [Int] -> Word64
    le64 = foldr (\b acc -> fromIntegral b .|. (acc `shiftL` 8)) 0
    k0 = le64 (take 8 key)
    k1 = le64 (take 8 (drop 8 key))
    start = (0x736f6d6570736575 `xor` k0, 0x646f72616e646f6d `xor` k1,
             0x6c7967656e657261 `xor` k0, 0x7465646279746573 `xor` k1)
    sipround (a, b, c, d) =
      let a1 = a + b; b1 = rotateL b 13 `xor` a1; a2 = rotateL a1 32
          c1 = c + d; d1 = rotateL d 16 `xor` c1
          a3 = a2 + d1; d2 = rotateL d1 21 `xor` a3
          c2 = c1 + b1; b2 = rotateL b1 17 `xor` c2; c3 = rotateL c2 32
      in (a3, b2, c3, d2)
    compress (a, b, c, d) m =
      let (a', b', c', d') = sipround (sipround (a, b, c, d `xor` m)) in (a' `xor` m, b', c', d')
    len = length bytes
    full = len - len `mod` 8
    blocks = chunk (take full bytes)
    chunk [] = []
    chunk xs = le64 (take 8 xs) : chunk (drop 8 xs)
    final = (fromIntegral (len .&. 0xff) `shiftL` 56) .|. le64 (drop full bytes)
    (fa, fb, fc, fd) = compress (foldl compress start blocks) final
    (ra, rb, rc, rd) = iterate sipround (fa, fb, fc `xor` 0xff, fd) !! 4

hex64 :: Word64 -> String
hex64 w = let h = showHex w "" in replicate (16 - length h) '0' ++ h

-- ------------------------------------------------------------------
-- idempotency
-- ------------------------------------------------------------------

idempotencyFeature :: IO Feature
idempotencyFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let genkey = do opts <- readIORef options; v <- getp opts "keygen"; case v of VFunc _ -> vstring <$> callVfn v VNoval; _ -> randomHex 24
      mutating ctx = do
        opts <- readIORef options
        methods <- map upper <$> optStrList opts "methods" ["POST", "PUT", "PATCH", "DELETE"]
        specV <- readIORef (cSpec ctx)
        meth <- case specV of VMap _ -> upper <$> getStrD specV "method" ""; _ -> pure ""
        if meth /= "" && meth `elem` methods then pure True
        else do op <- readIORef (cOp ctx); ops <- optStrList opts "ops" ["create", "update", "remove"]; pure (opName op `elem` ops)
      hookFn name ctx = do
        a <- readIORef active
        when (name == "PreRequest" && a) $ do
          specV <- readIORef (cSpec ctx)
          case specV of
            VMap _ -> do
              mut <- mutating ctx
              when mut $ do
                opts <- readIORef options
                header <- optStr opts "header" "Idempotency-Key"
                hdrs <- getp specV "headers"
                existing <- headerCI hdrs header
                when (isNoval existing) $ do
                  key <- genkey
                  setp hdrs header (Str key)
                  cl <- cc ctx
                  bucket <- trackBucket cl "idempotency" (jo [("issued", VNum 0), ("last", VNoval)])
                  bumpNum bucket "issued" 1; setp bucket "last" (Str key)
            _ -> pure ()
      initFn _ opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a
  pure Feature { fName = "idempotency", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

-- ------------------------------------------------------------------
-- rbac (PrePoint short-circuit)
-- ------------------------------------------------------------------

rbacFeature :: IO Feature
rbacFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  perms <- newIORef ([] :: [String])
  let track ctx required allowed = do
        cl <- cc ctx
        bucket <- trackBucket cl "rbac" (jo [("allowed", VNum 0), ("denied", VNum 0), ("last", VNoval)])
        bumpNum bucket (if allowed then "allowed" else "denied") 1
        op <- readIORef (cOp ctx)
        action <- opAction ctx
        lastM <- jo ([("required", Str required), ("allowed", VBool allowed), ("op", Str (opName op))]
                     ++ maybe [] (\a -> [("action", Str a)]) action)
        setp bucket "last" =<< cleanUtil ctx lastM
      requiredOf ctx = do
        opts <- readIORef options
        rulesV <- getp opts "rules"
        let rules = case rulesV of { VMap _ -> rulesV; _ -> VNoval }
            ruleFor [] = pure Nothing
            ruleFor (k : ks) = do
              v <- getp rules k
              case v of VNoval -> ruleFor ks; VNull -> ruleFor ks; _ -> pure (Just (vstring v))
        ruleFor =<< opKeys ctx
      reject ctx req = do
        track ctx req False
        op <- readIORef (cOp ctx)
        action <- opAction ctx
        let opname = (if opName op /= "" && opName op /= "_" then opName op else "?") ++ maybe "" (':' :) action
        e <- mkErr "rbac_denied" ("Permission \"" ++ req ++ "\" required for operation \"" ++ opname ++ "\"")
        out <- readIORef (cOut ctx); setp out "point" e
      hookFn name ctx = do
        a <- readIORef active
        when (name == "PrePoint" && a) $ do
          mreq <- requiredOf ctx
          case mreq of
            Nothing -> do opts <- readIORef options; d <- getp opts "deny"; when (isTrueV d) (reject ctx "<default-deny>")
            Just req -> do ps <- readIORef perms; if "*" `elem` ps || req `elem` ps then track ctx req True else reject ctx req
      initFn _ opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a; pl <- optStrList om "permissions" []; writeIORef perms pl
  pure Feature { fName = "rbac", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

-- ------------------------------------------------------------------
-- metrics
-- ------------------------------------------------------------------

metricsFeature :: IO Feature
metricsFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let metrics ctx = do cl <- cc ctx; trackBucket cl "metrics" (do tot <- jo [("count", VNum 0), ("ok", VNum 0), ("err", VNum 0), ("totalMs", VNum 0), ("maxMs", VNum 0)]; ops <- emptyMap; jo [("total", tot), ("ops", ops)])
      bump b ok dur = do bumpNum b "count" 1; bumpNum b (if ok then "ok" else "err") 1; bumpNum b "totalMs" dur; changeNum b "maxMs" (max dur)
      record ctx ok = do
        startV <- scratchGet ctx "metrics_start"
        case startV of
          VNum start -> do
            scratchDel ctx "metrics_start"
            opts <- readIORef options; now <- nowOf opts
            let dur = max 0 (now - start)
            m <- metrics ctx; key <- opFileKey ctx
            ops <- getp m "ops"
            opb <- bucketAt ops key (jo [("count", VNum 0), ("ok", VNum 0), ("err", VNum 0), ("totalMs", VNum 0), ("maxMs", VNum 0)])
            tot <- getp m "total"; bump tot ok dur; bump opb ok dur
            sink <- getp opts "sink"
            case sink of VFunc _ -> quietly (do c <- cleanUtil ctx m; () <$ callVfn sink c); _ -> pure ()
          _ -> pure ()
      hookFn name ctx = do
        a <- readIORef active
        when a $ case name of
          "PrePoint" -> do opts <- readIORef options; now <- nowOf opts; scratchSet ctx "metrics_start" (VNum now)
          "PreDone" -> do ok <- resultOk ctx; record ctx ok
          "PreUnexpected" -> record ctx False
          _ -> pure ()
      initFn ctx opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a; _ <- metrics ctx; pure ()
  pure Feature { fName = "metrics", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

resultOk :: Context -> IO Bool
resultOk ctx = do
  rv <- readIORef (cResult ctx)
  case rv of
    VMap _ -> do ok <- getp rv "ok"; err <- getp rv "err"; isE <- isErr err; pure (isTrueV ok && not isE)
    _ -> pure False

-- ------------------------------------------------------------------
-- telemetry
-- ------------------------------------------------------------------

telemetryFeature :: IO Feature
telemetryFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let telemetry ctx = do cl <- cc ctx; trackBucket cl "telemetry" (do sp <- emptyList; jo [("spans", sp), ("active", VNum 0)])
      genId kind = do
        opts <- readIORef options; v <- getp opts "idgen"
        case v of
          VFunc _ -> vstring <$> callVfn v (Str kind)
          _ -> randomHex (if kind == "trace" then 32 else 16)
      close ctx ok = do
        spanV <- scratchGet ctx "telemetry_span"
        case spanV of
          VMap _ -> do
            scratchDel ctx "telemetry_span"
            opts <- readIORef options; end <- nowOf opts
            setp spanV "end" (VNum end)
            start <- getp spanV "start"; let s = case start of { VNum n -> n; _ -> 0 }
            setp spanV "durationMs" (VNum (max 0 (end - s)))
            setp spanV "ok" (VBool ok)
            out <- cleanUtil ctx spanV
            t <- telemetry ctx; bumpNum t "active" (-1)
            spans <- getp t "spans"; appendList spans out
            trimList spans =<< optInt opts "max" 1000
            expv <- getp opts "exporter"; case expv of VFunc _ -> quietly (() <$ callVfn expv out); _ -> pure ()
          _ -> pure ()
      hookFn name ctx = do
        a <- readIORef active
        when a $ case name of
          "PrePoint" -> do
            op <- readIORef (cOp ctx)
            let entity = if opEntity op /= "" then opEntity op else "_"
                opname = if opName op /= "" then opName op else "_"
            tid <- genId "trace"; sid <- genId "span"; opts <- readIORef options; now <- nowOf opts
            span0 <- jo [("traceId", Str tid), ("spanId", Str sid), ("name", Str (entity ++ "." ++ opname)), ("start", VNum now), ("end", VNoval), ("durationMs", VNoval), ("ok", VNoval)]
            scratchSet ctx "telemetry_span" span0
            t <- telemetry ctx; bumpNum t "active" 1
          "PreRequest" -> do
            spanV <- scratchGet ctx "telemetry_span"; specV <- readIORef (cSpec ctx)
            case (spanV, specV) of
              (VMap _, VMap _) -> do
                opts <- readIORef options; hopt <- getp opts "headers"; let hget k d = case hopt of { VMap _ -> getStrD hopt k d; _ -> pure d }
                hdrs <- getp specV "headers"
                th <- hget "trace" "X-Trace-Id"; tid <- getp spanV "traceId"; setp hdrs th tid
                sh <- hget "span" "X-Span-Id"; sid <- getp spanV "spanId"; setp hdrs sh sid
                ph <- hget "parent" "traceparent"; setp hdrs ph (Str ("00-" ++ vstring tid ++ "-" ++ vstring sid ++ "-01"))
                addPercall ctx [th, sh, ph]
              _ -> pure ()
          "PreDone" -> do ok <- resultOk ctx; close ctx ok
          "PreUnexpected" -> close ctx False
          _ -> pure ()
      initFn ctx opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a; _ <- telemetry ctx; pure ()
  pure Feature { fName = "telemetry", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

pad4 :: Int -> String
pad4 n = let s = showHexLower n in replicate (max 0 (4 - length s)) '0' ++ s

showHexLower :: Int -> String
showHexLower 0 = "0"
showHexLower n = go n ""
  where go 0 acc = acc
        go x acc = go (x `div` 16) (hexDigit (x `mod` 16) : acc)
        hexDigit d = "0123456789abcdef" !! d

appendList :: Value -> Value -> IO ()
appendList lst v = case lst of VList r -> atomicModifyIORef' r (\its -> (its ++ [v], ())); _ -> pure ()

nextOf :: IORef Int -> IO Int
nextOf r = atomicModifyIORef' r (\n -> (n + 1, n + 1))

-- ------------------------------------------------------------------
-- debug
-- ------------------------------------------------------------------

debugFeature :: IO Feature
debugFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let debug ctx = do cl <- cc ctx; trackBucket cl "debug" (do es <- emptyList; jo [("entries", es)])
      -- The core clean rules apply (clean.keys, every registered value); the
      -- feature's own `redact` list ADDS header names on top of them.
      redact ctx headers = case headers of
        VMap _ -> do
          opts <- readIORef options
          patterns <- map lower <$> optStrList opts "redact" []
          out <- emptyMap; ks <- keysof headers
          forM_ ks $ \k -> if lower k `elem` patterns then setp out k (Str "[redacted]") else do v <- getp headers k; setp out k v
          cleanUtil ctx out
        _ -> emptyMap
      finish ctx ok = do
        entryV <- scratchGet ctx "debug_entry"
        case entryV of
          VMap _ -> do
            scratchDel ctx "debug_entry"
            opts <- readIORef options
            rv <- readIORef (cResult ctx); rok <- case rv of VMap _ -> isTrueV <$> getp rv "ok"; _ -> pure True
            setp entryV "ok" (VBool (ok && rok))
            now <- nowOf opts; start <- getp entryV "start"; let s = case start of { VNum n -> n; _ -> 0 }
            setp entryV "durationMs" (VNum (max 0 (now - s)))
            st <- getp entryV "status"
            case st of VNoval -> case rv of { VMap _ -> do { rs <- getp rv "status"; setp entryV "status" rs }; _ -> pure () }; _ -> pure ()
            -- The whole entry leaves through the buffer and the callback: the
            -- url and the error message can carry a query credential the
            -- header mask never saw.
            cleaned <- cleanUtil ctx entryV
            d <- debug ctx; buf <- getp d "entries"; appendList buf cleaned
            mx <- optInt opts "max" 100
            trimList buf mx
            oe <- getp opts "onEntry"; case oe of VFunc _ -> quietly (() <$ callVfn oe cleaned); _ -> pure ()
          _ -> pure ()
      hookFn name ctx = do
        a <- readIORef active
        when a $ case name of
          "PreRequest" -> do
            op <- readIORef (cOp ctx)
            let opname = (if opEntity op /= "" then opEntity op else "_") ++ "." ++ (if opName op /= "" then opName op else "_")
            specV <- readIORef (cSpec ctx)
            opts <- readIORef options; now <- nowOf opts
            (methodV, urlV, hdrs) <- case specV of
              VMap _ -> do m <- getp specV "method"; u0 <- getStrD specV "url" ""; p0 <- getStrD specV "path" ""; h <- getp specV "headers"; pure (m, Str (if u0 /= "" then u0 else p0), h)
              _ -> pure (VNoval, VNoval, VNoval)
            rh <- redact ctx hdrs
            entry <- jo [("op", Str opname), ("method", methodV), ("url", urlV), ("headers", rh), ("start", VNum now), ("status", VNoval), ("ok", VNoval), ("durationMs", VNoval), ("error", VNoval)]
            scratchSet ctx "debug_entry" entry
          "PreResponse" -> do
            entryV <- scratchGet ctx "debug_entry"
            case entryV of
              VMap _ -> do
                respV <- readIORef (cResponse ctx)
                case respV of VMap _ -> do { rs <- getp respV "status"; setp entryV "status" rs }; _ -> pure ()
                u0 <- getp entryV "url"
                case u0 of
                  VNoval -> setUrlFromSpec ctx entryV
                  Str "" -> setUrlFromSpec ctx entryV
                  _ -> pure ()
              _ -> pure ()
          "PreDone" -> finish ctx True
          "PreUnexpected" -> do
            entryV <- scratchGet ctx "debug_entry"
            case entryV of
              VMap _ -> do ctrl <- readIORef (cCtrl ctx); err <- getp ctrl "err"; isE <- isErr err; when isE (do m <- errMsg err; setp entryV "error" (Str m))
              _ -> pure ()
            finish ctx False
          _ -> pure ()
      setUrlFromSpec ctx entryV = do specV <- readIORef (cSpec ctx); case specV of { VMap _ -> do { u <- getStrD specV "url" ""; when (u /= "") (setp entryV "url" (Str u)) }; _ -> pure () }
      initFn ctx opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a; _ <- debug ctx; pure ()
  pure Feature { fName = "debug", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

trimList :: Value -> Int -> IO ()
trimList lst mx = case lst of
  VList r -> atomicModifyIORef' r (\its -> (drop (length its - mx) its, ()))
  _ -> pure ()

-- ------------------------------------------------------------------
-- audit
-- ------------------------------------------------------------------

auditFeature :: IO Feature
auditFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  seqR <- newIORef (0 :: Int)
  let audit ctx = do cl <- cc ctx; trackBucket cl "audit" (do rs <- emptyList; jo [("records", rs)])
      emit ctx outcome = do
        seenV <- scratchGet ctx "audit_seen"
        case seenV of
          VBool True -> pure ()
          _ -> do
            scratchSet ctx "audit_seen" (VBool True)
            sq <- nextOf seqR
            opts <- readIORef options
            ctrl <- readIORef (cCtrl ctx); ac <- getp ctrl "actor"
            actor <- case ac of
              VNoval -> do a2 <- getp opts "actor"; case a2 of VNoval -> pure (Str "anonymous"); VNull -> pure (Str "anonymous"); _ -> pure a2
              VNull -> do a2 <- getp opts "actor"; case a2 of VNoval -> pure (Str "anonymous"); VNull -> pure (Str "anonymous"); _ -> pure a2
              _ -> pure ac
            now <- nowOf opts; op <- readIORef (cOp ctx)
            rv <- readIORef (cResult ctx); statusV <- case rv of VMap _ -> getp rv "status"; _ -> pure VNoval
            action <- opAction ctx
            record <- cleanUtil ctx =<< jo
                         ([ ("seq", vint sq), ("ts", VNum now), ("actor", actor)
                          , ("entity", Str (if opEntity op /= "" then opEntity op else "_"))
                          , ("op", Str (if opName op /= "" then opName op else "_"))
                          , ("outcome", Str outcome), ("status", statusV), ("correlationId", Str (cId ctx)) ]
                          ++ maybe [] (\a -> [("action", Str a)]) action)
            a <- audit ctx; recs <- getp a "records"; appendList recs record
            mx <- optInt opts "max" 1000; trimList recs mx
            sink <- getp opts "sink"; case sink of VFunc _ -> quietly (() <$ callVfn sink record); _ -> pure ()
      hookFn name ctx = do
        a <- readIORef active
        when a $ case name of
          "PreDone" -> do ok <- resultOk ctx; emit ctx (if ok then "ok" else "error")
          "PreUnexpected" -> emit ctx "error"
          _ -> pure ()
      initFn ctx opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a; writeIORef seqR 0; _ <- audit ctx; pure ()
  pure Feature { fName = "audit", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

-- ------------------------------------------------------------------
-- clienttrack
-- ------------------------------------------------------------------

clienttrackFeature :: IO Feature
clienttrackFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  session <- newIORef ""
  requests <- newIORef (0 :: Int)
  let nameOf = do opts <- readIORef options; nm <- optStr opts "clientName" "ProjectName-SDK"; ver <- optStr opts "clientVersion" "0.0.1"; pure (nm ++ "/" ++ ver)
      genId kind = do
        opts <- readIORef options; v <- getp opts "idgen"
        case v of VFunc _ -> vstring <$> callVfn v (Str kind); _ -> ((take 1 kind ++ "-") ++) <$> randomHex 18
      setNC headers hname val = do e <- headerCI headers hname; when (isNoval e) (setp headers hname (Str val))
      hookFn name ctx = do
        a <- readIORef active
        when a $ case name of
          "PostConstruct" -> do
            opts <- readIORef options; sid <- getStrD opts "sessionId" ""
            s <- if sid /= "" then pure sid else genId "session"
            writeIORef session s
            cl <- cc ctx; nm <- nameOf; tk <- jo [("session", Str s), ("requests", VNum 0), ("clientName", Str nm)]; trackSet cl "clienttrack" tk
          "PreRequest" -> do
            specV <- readIORef (cSpec ctx)
            case specV of
              VMap _ -> do
                s0 <- readIORef session
                s <- if s0 == "" then do opts <- readIORef options; sid <- getStrD opts "sessionId" ""; s' <- if sid /= "" then pure sid else genId "session"; writeIORef session s'; pure s' else pure s0
                opts <- readIORef options; hopt <- getp opts "headers"; let hget k d = case hopt of { VMap _ -> getStrD hopt k d; _ -> pure d }
                reqCount <- nextOf requests
                rid <- genId "request"; nm <- nameOf
                hdrs <- getp specV "headers"
                agentH <- hget "agent" "User-Agent"; setNC hdrs agentH nm
                clientH <- hget "client" "X-Client-Id"; setNC hdrs clientH s
                reqH <- hget "request" "X-Request-Id"; setp hdrs reqH (Str rid)
                addPercall ctx [reqH]
                cl <- cc ctx
                bucket <- trackBucket cl "clienttrack" (jo [("session", Str s), ("requests", VNum 0), ("clientName", Str nm)])
                changeNum bucket "requests" (max (fromIntegral reqCount)); setp bucket "lastRequestId" (Str rid)
              _ -> pure ()
          _ -> pure ()
      initFn _ opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a; writeIORef requests 0
  pure Feature { fName = "clienttrack", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

-- ------------------------------------------------------------------
-- paging
-- ------------------------------------------------------------------

pagingFeature :: IO Feature
pagingFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let hookFn name ctx = do
        a <- readIORef active
        opts <- readIORef options
        ops <- optStrList opts "ops" ["list"]
        op <- readIORef (cOp ctx)
        when (a && opName op `elem` ops) $ case name of
          "PreRequest" -> do
            spec <- readIORef (cSpec ctx)
            when (ismap spec) (pagingAsk opts ctx spec)
          "PreResult" -> do
            result <- readIORef (cResult ctx)
            when (ismap result) (pagingRead opts ctx result False)
          -- Only now are the records of a page unwrapped. One without any ends
          -- a scroll.
          "PreDone" -> do
            result <- readIORef (cResult ctx)
            paging <- getp result "paging"
            records <- getp result "resdata"
            count <- case records of VList _ -> length <$> listItems records; _ -> pure 1
            when (ismap paging && count == 0) (pagingRead opts ctx result True)
          _ -> pure ()
      initFn _ opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a
  pure Feature { fName = "paging", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

-- What the next page can be asked for with, best first.
pagingParts :: [String]
pagingParts = ["cursor", "next", "nextPage"]

-- The places of a next page in a body. A body with one of them, even an empty
-- one, says there whether a page follows, and its counts are not read.
pagingPlaces :: [String]
pagingPlaces = [ "next", "cursor", "nextCursor", "next_cursor", "nextPage", "next_page"
               , "hasMore", "has_more" ]

pagingPages :: [String]
pagingPages = [ "totalPages", "total_pages", "pageCount", "page_count", "lastPage", "last_page"
              , "numPages", "num_pages", "pages" ]

pagingSizes :: [String]
pagingSizes = [ "pageSize", "page_size", "perPage", "per_page", "itemsPerPage", "items_per_page"
              , "limit" ]

pagingAsk :: Value -> Context -> Value -> IO ()
pagingAsk opts ctx spec = do
  point <- readIORef (cPoint ctx)
  ctrl <- readIORef (cCtrl ctx)
  paging <- toMap <$> getp ctrl "paging"
  -- GraphQL paginates through operation VARIABLES, not the query string. This
  -- hook runs after makeSpec, so spec.body already holds the { query,
  -- variables } envelope, and before makeFetchDef serialises it.
  graphql <- pagingGraphql point
  if graphql then graphqlPreRequest opts spec point paging else do
    base <- getStrD spec "base" ""
    order <- pagingOrder opts point
    asked <- flip filterM order $ \part -> do
      v <- getp paging part
      pure (case v of
        Str link | part == "next" -> not (linkForeign link base)
        _ -> part /= "next" && not (isNullish v))
    case take 1 asked of
      ["cursor"] -> do
        name <- pagingParam opts point "cursor"
        place <- pagingPlace spec point name
        getp paging "cursor" >>= setp place name
      ["next"] -> getp paging "next" >>= followLink spec . vstring
      _ -> do
        -- A record written back by PreResult holds the page just fetched as
        -- `page` and the one to fetch as `nextPage`, so nextPage wins.
        held <- mapM (getp paging) ["nextPage", "page"]
        start <- pagingFirst opts point
        name <- pagingParam opts point "nextPage"
        pagingFill spec point name (firstGiven (held ++ [start]))
    limitParam <- pagingParam opts point "limit"
    getp opts "limit" >>= pagingFill spec point limitParam

pagingRead :: Value -> Context -> Value -> Bool -> IO ()
pagingRead opts ctx result noRecords = do
  point <- readIORef (cPoint ctx)
  spec <- readIORef (cSpec ctx)
  body <- getp result "body"
  bodyKeys <- case body of VMap _ -> map fst <$> mapEntries body; _ -> pure []
  sent <- getp result "headers" >>= mapEntries
  headers <- jo [(lower k, v) | (k, v) <- sent]
  status <- getp result "status"
  resdata <- getp result "resdata"
  answer <- jo [("status", status), ("headers", headers), ("body", body), ("resdata", resdata)]

  -- A part of a page the model finds in the answer is read at its path alone.
  form <- pagingForm point
  let formed = fmap (not . isNullish) . getp form
      found part = getp form part >>= pagingAt answer
  ownCursor <- formed "cursor"
  ownNext <- formed "next"
  ownMore <- formed "more"

  page <- pagingNum <$> getp headers "x-page"
  stated <- pagingNum <$> getp headers "x-total-count"
  total <- if isNoval stated then pagingNum . pagingMark <$> found "total" else pure stated
  numbered <- pagingNext . pagingNum <$> getp headers "x-next-page"
  linked <- maybe VNoval (pagingMark . Str) . linkNext . vstring <$> getp headers "link"

  -- Relay connections carry the cursor in pageInfo, at the path the model
  -- recorded for this op.
  gqlpage <- getpathS point "graphql.page"
  (endCursor, hasNextPage) <- if not (ismap gqlpage && ismap body) then pure (VNoval, VNoval) else do
    -- `connpath` locates the connection object inside the response envelope
    -- (data.<field>); the cursor and more paths are relative to it.
    sub <- getp gqlpage "connpath" >>= pagingAt body
    let conn = if isNullish sub then body else sub
    (,) <$> (pagingMark <$> (getp gqlpage "cursor" >>= pagingAt conn))
        <*> (getp gqlpage "more" >>= pagingAt conn)

  -- A `next` is a link, the number of a page, a cursor, or whether one follows.
  mode <- optStr opts "next" "auto"
  held <- if ownNext then found "next" else getp body "next"
  next <- pagingCursor opts point held
  href <- pagingLink mode held
  byNumber <- pagingByNumber opts point
  let counted = byNumber && isJust (pagingWhole next)
      link1 | isNullish href = linked
            | ownNext = href
            | otherwise = firstGiven [linked, href]
      number1 = if isNullish href && counted then firstGiven [numbered, pagingNum next] else numbered
      cursor1 = if isNullish href && not counted then firstGiven [next, endCursor] else endCursor

  -- Beside a next cursor, even an empty one, `cursor` names the page at hand.
  let beside = filter (`elem` bodyKeys) ["nextCursor", "next_cursor"]
  cursors <- forM (if null beside then ["cursor"] else ["nextCursor", "next_cursor"]) $ \k ->
    getp body k >>= pagingCursor opts point
  cursor2 <- if ownCursor then found "cursor" >>= pagingCursor opts point
             else pure (firstGiven (cursors ++ [cursor1]))

  onward <- mapM (getp body) ["nextPage", "next_page"]
  hrefs <- mapM (pagingLink mode) onward
  let number = firstGiven (map pagingNext onward)
      along = if isJust (pagingWhole number) then VNoval else firstGiven hrefs
      number2 = if isNullish along then firstGiven [number1, number] else number1
      link2 = if ownNext then link1 else firstGiven [link1, along]

  -- Whether another page follows, where the answer states it.
  flags <- if ownMore then (: []) <$> found "more"
           else (held :) <$> mapM (getp body) ["has_more", "hasMore"]
  let explicitMore = listToMaybe (reverse [b | VBool b <- hasNextPage : flags])

  -- A link to another origin is recorded, never followed.
  base <- if ismap spec then getStrD spec "base" "" else optionString ctx "base"
  url <- getStrD spec "url" ""
  let resolved = case link2 of Str link -> Str (resolveLink link url); _ -> link2
      foreignTo = linkForeign (vstring resolved) base

  -- An unchanged cursor is no next one where no record came with it, or where
  -- the link that was followed held it.
  followed <- isTrueV <$> getp spec "followed"
  repeated <- pagingSame opts ctx "cursor" cursor2
  let cursor3 = if (noRecords || followed) && repeated then VNoval else cursor2

  paging <- jo
    [ ("page", page), ("totalCount", total), ("nextPage", number2)
    , ("next", if foreignTo then VNoval else resolved), ("cursor", cursor3)
    , ("foreign", if foreignTo then resolved else VNoval), ("hasMore", VBool False) ]

  -- What the server states wins over what a cursor implies: a last page normally
  -- carries both an end cursor and `hasNextPage: false`.
  let offered = any (not . isNullish) [resolved, cursor3, number2]
  counts <- if offered || noRecords then pure False else pagingCounts opts ctx answer total
  when (fromMaybe (offered || counts) explicitMore) $ do
    unless offered $ pagingPageAfter opts ctx >>= setp paging "nextPage" . maybe VNoval VNum
    pagingAdvance opts ctx paging

  setp result "paging" paging
  -- The caller's own paging map is refilled in place, so the control passed in
  -- carries the record once the call returns.
  ctrl <- readIORef (cCtrl ctx)
  own <- getp ctrl "paging"
  if ismap own then clone paging >>= overwriteMap own else setp ctrl "paging" paging
  cl <- cc ctx
  jo [("last", paging)] >>= trackSet cl "paging"

-- An empty name reads as the default.
pagingName :: Value -> String -> String -> IO String
pagingName opts key dflt = (\name -> if null name then dflt else name) <$> optStr opts key dflt

pagingGraphql :: Value -> IO Bool
pagingGraphql point = (== "graphql") <$> getStrD point "kind" ""

-- Where the model says a list on this point puts the parts of a page.
pagingForm :: Value -> IO Value
pagingForm point = getpathS point "transform.page"

-- What a node holds at a path the model writes, between backticks or bare. The
-- last name can hold dots, as `@odata.nextLink` does.
pagingAt :: Value -> Value -> IO Value
pagingAt node path = go node (filter (/= '`') (vstring path))
  where
    go _ "" = pure VNoval
    go held rest = do
      found <- getp held rest
      case break (== '.') rest of
        (name, '.' : beneath) | isNullish found -> do sub <- getp held name; go sub beneath
        _ -> pure found

firstGiven :: [Value] -> Value
firstGiven = fromMaybe VNoval . find (not . isNullish)

-- A link, a page number or a count is text or a number. A last page often holds
-- blank text where the others hold a cursor.
pagingMark :: Value -> Value
pagingMark v = case v of
  VNum _ -> v
  Str s | not (all isSpace s) -> v
  _ -> VNoval

-- What stands for a next page. A scan that is over holds 0 there.
pagingNext :: Value -> Value
pagingNext v = if vstring v == "0" then VNoval else pagingMark v

pagingNum :: Value -> Value
pagingNum v = case reads (dropWhileEnd isSpace (vstring v)) :: [(Double, String)] of
  [(n, "")] | not (isNaN n || isInfinite n) -> VNum n
  _ -> VNoval

-- A whole number, or text of digits alone.
pagingWhole :: Value -> Maybe Double
pagingWhole v = case pagingNum v of
  VNum n | all isDigit (vstring v) -> Just n
  _ -> Nothing

pagingInBody :: Value -> String -> IO Bool
pagingInBody point name = elem name <$> pointFields point

pagingDeclares :: Value -> String -> IO Bool
pagingDeclares point name = do
  inBody <- pagingInBody point name
  lists <- mapM (getpathS point) ["args.query", "graphql.vars"]
  args <- concat <$> mapM (\l -> case l of VList _ -> listItems l; _ -> pure []) lists
  names <- forM args $ \arg -> mapM (getp arg) ["name", "orig"]
  pure (inBody || name `elem` [n | Str n <- concat names])

-- What a route calls a part: an option's name for it, else the model's.
pagingParam :: Value -> Value -> String -> IO String
pagingParam opts point part = do
  graphql <- pagingGraphql point
  if graphql && part == "cursor" then pagingName opts "afterVar" "after" else do
    let kind = if part == "nextPage" then "page" else part
    param <- pagingForm point >>= flip getp "param"
    pagingName param kind kind >>= pagingName opts (kind ++ "Param")

pagingStart :: Value -> Value -> IO Double
pagingStart opts point = do
  form <- pagingForm point
  optNum form "start" 1 >>= optNum opts "startPage"

-- The link a value holds. HAL writes one as an object.
pagingLink :: String -> Value -> IO Value
pagingLink mode v = case v of
  VMap _ -> do
    texts <- mapM (getp v) ["href", "url", "uri"]
    pure (firstGiven [pagingMark t | t@(Str _) <- texts])
  _ -> pure (let next = pagingNext v in if isLink mode next then next else VNoval)

-- Text or a number, and a map or a list too where the body carries it.
pagingCursor :: Value -> Value -> Value -> IO Value
pagingCursor opts point v
  | isnode v = do
      none <- isempty v
      carried <- pagingInBody point =<< pagingParam opts point "cursor"
      pure (if carried && not none then v else VNoval)
  | otherwise = pure (pagingNext v)

-- Whether a number in `next` is that of a page: the route takes one, and no
-- cursor.
pagingByNumber :: Value -> Value -> IO Bool
pagingByNumber opts point = do
  mode <- optStr opts "next" "auto"
  paged <- pagingDeclares point =<< pagingParam opts point "nextPage"
  cursored <- pagingDeclares point =<< pagingParam opts point "cursor"
  pure (mode /= "cursor" && paged && not cursored)

-- The parts a route can be asked with, best first. A link holds its own
-- request, and a server may ignore a name that its route does not declare.
pagingOrder :: Value -> Value -> IO [String]
pagingOrder opts point = do
  let known part = if part == "next" then pure True
                   else pagingDeclares point =<< pagingParam opts point part
  graphql <- pagingGraphql point
  declared <- filterM known (if graphql then ["cursor"] else pagingParts)
  pure (declared ++ [part | not graphql, part <- pagingParts, part `notElem` declared])

-- Whether following a link would send the request just answered once more. One
-- that names no origin is on the base's own.
pagingRepeats :: Value -> Value -> Value -> String -> IO Bool
pagingRepeats opts point spec link = do
  url <- getStrD spec "url" ""
  limit <- getp opts "limit"
  limitParam <- pagingParam opts point "limit"
  auth <- authNames spec
  let asked text =
        let (path, pairs) = splitLink text
            origin = urlOrigin text
            sized = [(limitParam, vstring limit) | not (isNullish limit), limitParam `notElem` map fst pairs]
        in ( if null origin then urlOrigin url else origin, dropWhile (== '/') path
           , sort (filter ((`notElem` auth) . fst) (sized ++ pairs)) )
  pure (not (null url) && asked url == asked link)

pagingAsked :: Value -> Context -> String -> IO Value
pagingAsked opts ctx part = do
  point <- readIORef (cPoint ctx)
  spec <- readIORef (cSpec ctx)
  name <- pagingParam opts point part
  body <- getp spec "body"
  graphql <- pagingGraphql point
  inBody <- pagingInBody point name
  place <- if graphql then getp body "variables"
           else if inBody && isnode body then pure body
           else getp spec "query"
  getp place name

-- Whether a part holds what the request just answered was asked for with.
pagingSame :: Value -> Context -> String -> Value -> IO Bool
pagingSame opts ctx part v
  | isNullish v = pure False
  | part == "next" = do
      point <- readIORef (cPoint ctx)
      spec <- readIORef (cSpec ctx)
      pagingRepeats opts point spec (vstring v)
  | otherwise = do
      was <- pagingAsked opts ctx part
      -- A cursor that is a map is the same one in any order of its names.
      let text x = if isnode x then stringify x else wireText x
      if isNullish was then pure False else (==) <$> text was <*> text v

-- The walk goes on with the first part that asks for something new, else with
-- the cursor of a scroll. A part that comes before it leaves the record.
pagingAdvance :: Value -> Context -> Value -> IO ()
pagingAdvance opts ctx paging = do
  point <- readIORef (cPoint ctx)
  order <- pagingOrder opts point
  held <- filterM (fmap (not . isNullish) . getp paging) order
  fresh <- filterM (\part -> getp paging part >>= fmap not . pagingSame opts ctx part) held
  scroll <- filterM (pagingDeclares point <=< pagingParam opts point) (filter (== "cursor") held)
  let chosen = take 1 (fresh ++ scroll)
  setp paging "hasMore" (VBool (not (null chosen)))
  if null chosen then setp paging "unreachable" (VBool True)
    else forM_ (takeWhile (`notElem` chosen) order) $ \part -> setp paging part VNoval

-- The page after the one asked for, on a route that takes a page number.
pagingPageAfter :: Value -> Context -> IO (Maybe Double)
pagingPageAfter opts ctx = do
  point <- readIORef (cPoint ctx)
  graphql <- pagingGraphql point
  declared <- pagingDeclares point =<< pagingParam opts point "nextPage"
  asked <- pagingNum <$> pagingAsked opts ctx "nextPage"
  pure (case asked of VNum n | declared && not graphql -> Just (n + 1); _ -> Nothing)

-- Whether the counts in an answer leave a page after this one: the number of
-- pages, else a page's size and the total.
pagingCounts :: Value -> Context -> Value -> Value -> IO Bool
pagingCounts opts ctx answer total = do
  point <- readIORef (cPoint ctx)
  form <- pagingForm point
  headers <- getp answer "headers"
  body <- getp answer "body"
  keys <- case body of VMap _ -> map fst <$> mapEntries body; _ -> pure []
  named <- mapM (getp form) ["cursor", "next", "more"]
  sent <- mapM (getp headers) ["link", "x-next-page"]
  after <- pagingPageAfter opts ctx
  start <- pagingStart opts point
  let stated = any (not . isNullish) (named ++ sent) || any (`elem` keys) pagingPlaces
      count part names = do
        path <- getp form part
        vals <- if isNullish path then mapM (getp body) names else (: []) <$> pagingAt answer path
        pure (listToMaybe (mapMaybe pagingWhole vals))
  pages <- count "pages" pagingPages
  size <- count "size" pagingSizes
  pure (case (fmap (subtract start) after, pages, size, total) of
    _ | stated -> False
    (Just asked, Just n, _, _) -> asked < n
    (Just asked, _, Just n, VNum t) -> 0 < n && asked * n < t
    _ -> False)

-- The number that asks for the first page, where the route declares one or an
-- option does. Else none, as a server may refuse what it does not declare.
pagingFirst :: Value -> Value -> IO Value
pagingFirst opts point = do
  paged <- pagingDeclares point =<< pagingParam opts point "nextPage"
  cursored <- pagingDeclares point =<< pagingParam opts point "cursor"
  answered <- pagingForm point >>= flip getp "cursor"
  set <- mapM (getp opts) ["pageParam", "startPage"]
  start <- pagingStart opts point
  let byOption = any (not . isNullish) set && not cursored && isNullish answered
  pure (if paged || byOption then VNum start else VNoval)

-- Where a name travels: in the body where the route's body declares it, else in
-- the query.
pagingPlace :: Value -> Value -> String -> IO Value
pagingPlace spec point name = do
  inBody <- pagingInBody point name
  body <- getp spec "body"
  if inBody && isNullish body then madeAt "body"
    else if inBody && ismap body then pure body
    else do
      query <- getp spec "query"
      if ismap query then pure query else madeAt "query"
  where madeAt key = do m <- emptyMap; setp spec key m; pure m

pagingFill :: Value -> Value -> String -> Value -> IO ()
pagingFill spec point name v = do
  place <- pagingPlace spec point name
  was <- getp place name
  when (isNullish was && not (isNullish v)) (setp place name v)

-- The target of a Link header's rel="next" entry.
linkNext :: String -> Maybe String
linkNext s = case dropWhile (/= '<') s of
  [] -> Nothing
  (_ : after) -> case break (== '>') after of
    (inner, '>' : tl) | not (null inner) && relNext (dropWhile isSpace tl) -> Just inner
    _ -> linkNext after
  where
    relNext (';' : t) = let low = map toLower (dropWhile isSpace t)
                        in "rel=next" `isPrefixOf` low || "rel=\"next" `isPrefixOf` low
    relNext _ = False

-- Under the `next` option's default, a URL or an absolute path is a link and
-- anything else a cursor; `cursor` and `url` pin the reading.
isLink :: String -> Value -> Bool
isLink mode v = case v of
  Str s -> mode == "url" || (mode /= "cursor" && (not (null (urlOrigin s)) || "/" `isPrefixOf` s))
  _ -> False

-- The scheme and authority of an absolute URL, lower-cased; "" for any other
-- text.
urlOrigin :: String -> String
urlOrigin = map toLower . originOf

originOf :: String -> String
originOf s = case span schemeChar s of
  (sch@(c : _), ':' : '/' : '/' : rest) | isAlpha c -> sch ++ "://" ++ takeWhile (`notElem` "/?#") rest
  _ -> ""
  where schemeChar ch = isAlphaNum ch || ch `elem` "+.-"

hasScheme :: String -> Bool
hasScheme s = case span (\ch -> isAlphaNum ch || ch `elem` "+.-") s of
  ((c : _), ':' : _) -> isAlpha c
  _ -> False

linkForeign :: String -> String -> Bool
linkForeign link base = let o = urlOrigin link in not (null o) && o /= urlOrigin base

splitQuery :: String -> (String, Maybe String)
splitQuery s = case break (== '?') s of
  (p, '?' : q) -> (p, Just q)
  (p, _) -> (p, Nothing)

-- RFC 3986 reference resolution against the URL of the request that returned
-- the link. A link on that URL's origin comes back as its path and query; an
-- absolute link is left as the server wrote it.
resolveLink :: String -> String -> String
resolveLink link url
  | null url || hasScheme link = link
  | otherwise =
      let base = if null (originOf url)
                   then "http://placeholder.invalid" ++ (if "/" `isPrefixOf` url then "" else "/") ++ url
                   else url
          origin = originOf base
          scheme = takeWhile (/= ':') base
          (bpath, bquery) = splitQuery (takeWhile (/= '#') (drop (length origin) base))
          ref = takeWhile (/= '#') link
          (rpath, rquery) = splitQuery ref
          q = maybe "" ('?' :)
          full
            | "//" `isPrefixOf` ref = scheme ++ ":" ++ ref
            | null rpath = origin ++ bpath ++ q (maybe bquery Just rquery)
            | "/" `isPrefixOf` rpath = origin ++ removeDots rpath ++ q rquery
            | otherwise = origin ++ removeDots (mergePath bpath rpath) ++ q rquery
          (fpath, fquery) = splitQuery (drop (length (originOf full)) full)
      in if urlOrigin full == urlOrigin base
           then (if null fpath then "/" else fpath) ++ q fquery
           else full
  where
    mergePath bpath rpath
      | null bpath = '/' : rpath
      | otherwise = reverse (dropWhile (/= '/') (reverse bpath)) ++ rpath

-- RFC 3986 section 5.2.4.
removeDots :: String -> String
removeDots = go ""
  where
    go out "" = out
    go out inp
      | "../" `isPrefixOf` inp = go out (drop 3 inp)
      | "./" `isPrefixOf` inp = go out (drop 2 inp)
      | "/./" `isPrefixOf` inp = go out (drop 2 inp)
      | inp == "/." = go out "/"
      | "/../" `isPrefixOf` inp = go (dropLast out) (drop 3 inp)
      | inp == "/.." = go (dropLast out) "/"
      | inp == "." || inp == ".." = go out ""
      | otherwise =
          let (lead, r) = if "/" `isPrefixOf` inp then ("/", drop 1 inp) else ("", inp)
              (seg, rest) = break (== '/') r
          in go (out ++ lead ++ seg) rest
    dropLast out = reverse (drop 1 (dropWhile (/= '/') (reverse out)))

-- A URL's path as it is written, and the pairs of its query decoded.
splitLink :: String -> (String, [(String, String)])
splitLink url = (path, map decoded (filter (not . null) (splitOnChar '&' (fromMaybe "" query))))
  where
    (path, query) = splitQuery (takeWhile (/= '#') (drop (length (originOf url)) url))
    decoded pair = let (k, v) = break (== '=') pair in (unescape k, unescape (drop 1 v))
    unescape t = fromMaybe t (percentDecode (map (\c -> if '+' == c then ' ' else c) t))

-- The query parameters that carry the credential.
authNames :: Value -> IO [String]
authNames spec = do
  names <- getp spec "authquery"
  case names of VList _ -> (\its -> [x | Str x <- its]) <$> listItems names; _ -> pure []

-- The request goes to the link's path and query, on the SDK's own origin,
-- keeping the credential's query parameters. A name that the link repeats holds
-- a list.
followLink :: Value -> String -> IO ()
followLink spec link = do
  let (path, pairs) = splitLink link
  base <- getStrD spec "base" ""
  query <- emptyMap
  forM_ pairs $ \(k, v) -> do
    held <- getp query k
    setp query k =<< case held of
      VNoval -> pure (Str v)
      VList _ -> listItems held >>= \before -> ja (before ++ [Str v])
      _ -> ja [held, Str v]
  was <- getp spec "query"
  auth <- authNames spec
  forM_ auth $ \k -> getp was k >>= setp query k
  setp spec "base" (Str (originOf base))
  setp spec "prefix" (Str "")
  setp spec "path" (Str path)
  setp spec "suffix" (Str "")
  setp spec "followed" (VBool True)
  setp spec "query" query

-- Relay pagination: the cursor is the `after` variable (or whatever the model
-- named it), and the page size is `first`.
graphqlPreRequest :: Value -> Value -> Value -> Value -> IO ()
graphqlPreRequest opts specV point paging = do
  body <- getp specV "body"
  case body of
    VMap _ -> do
      vv <- getp body "variables"
      variables <- case vv of
        VMap _ -> pure vv
        _ -> do m <- emptyMap; setp body "variables" m; pure m

      afterVar <- pagingName opts "afterVar" "after"
      firstVar <- pagingName opts "firstVar" "first"

      -- Only bind variables the operation actually declares, or the server
      -- rejects the document.
      vl <- getpathS point "graphql.vars"
      varlist <- case vl of VList _ -> listItems vl; _ -> pure []
      declared <- mapM (\v -> getStrD v "name" "") varlist

      cur <- case paging of VMap _ -> getp paging "cursor"; _ -> pure VNoval
      when (not (isNullish cur) && afterVar `elem` declared) $
        setp variables afterVar cur

      lim <- getp opts "limit"
      existing <- getp variables firstVar
      when (not (isNullish lim) && isNullish existing && firstVar `elem` declared) $
        setp variables firstVar lim
    _ -> pure ()

-- ------------------------------------------------------------------
-- cost
-- ------------------------------------------------------------------

-- Prices every transport ATTEMPT and commits the spend once per OPERATION.
-- Cost must sit inside the cache, or a cached response is charged for money
-- that was never spent.
costFeature :: IO Feature
costFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  seqR <- newIORef (0 :: Int)
  settling <- newMVar ()
  let pendingKey = "cost_pending"
      numD v = case v of VNum n -> n; _ -> 0
      numOfV v = case v of
        VNum n -> Just n
        Str s -> case reads (strip s) :: [(Double, String)] of [(x, "")] -> Just x; _ -> Nothing
        _ -> Nothing
      truthy v = case v of
        VNoval -> False; VNull -> False; VBool b -> b; Str s -> not (null s); VNum n -> n /= 0; _ -> True
      perUnitOf = do opts <- readIORef options; optNum opts "perUnit" 0
      costOf ctx = do cl <- cc ctx; trackGet cl "cost"
      newPending = jo [ ("attempts", VNum 0), ("amount", VNum 0), ("reported", VNum 0)
                      , ("estimated", VNum 0), ("source", Str "none"), ("piped", VBool False) ]
      pendingOf ctx = do
        p <- scratchGet ctx pendingKey
        case p of VMap _ -> pure p; _ -> do np <- newPending; scratchSet ctx pendingKey np; pure np
      headerNum res name = case res of
        VMap _ -> do
          h <- getp res "headers"
          case h of VMap _ -> numOfV <$> headerCI h name; _ -> pure Nothing
        _ -> pure Nothing
      -- The rate table is keyed as rbac's rules are.
      rateOf ctx = do
        opts <- readIORef options
        rates <- getp opts "rates"
        let firstRate [] = pure Nothing
            firstRate (k : ks) = do
              v <- getp rates k
              case v of VNum n -> pure (Just n); _ -> firstRate ks
        case rates of
          VMap _ -> firstRate =<< opKeys ctx
          _ -> pure Nothing
      priceOf ctx res = do
        opts <- readIORef options
        hname <- optStr opts "header" ""
        hv <- if null hname then pure Nothing else headerNum res hname
        pu <- perUnitOf
        case hv of
          Just v -> pure (v * pu, "header")
          Nothing -> do
            r <- rateOf ctx
            case r of
              Just rate -> pure (rate, "table")
              Nothing -> do
                unit <- optNum opts "unit" 0
                pure (if unit /= 0 then (unit, "unit") else (0, "none"))
      -- Read from the parsed result, because the response body is one-shot.
      bodyOf ctx = do
        opts <- readIORef options
        path <- optStr opts "path" ""
        rv <- readIORef (cResult ctx)
        body <- case rv of VMap _ -> getp rv "body"; _ -> pure VNoval
        let readable = case body of VMap _ -> True; VList _ -> True; _ -> False
        if null path || not readable then pure Nothing else do
          v <- getpathS body path
          pu <- perUnitOf
          pure ((* pu) <$> numOfV v)
      bump bucket key amount = do
        b <- bucketAt bucket key (jo [("calls", VNum 0), ("amount", VNum 0)])
        bumpNum b "calls" 1; bumpNum b "amount" amount
      spend cost amount reported estimated = do
        total <- getp cost "total"
        bumpNum total "amount" amount; bumpNum total "reported" reported; bumpNum total "estimated" estimated
        budget <- getp cost "budget"
        lim <- numD <$> getp budget "limit"
        -- One call at a time, so the last to write it has read every amount.
        withMVar settling $ \() -> do
          spent <- numD <$> getp total "amount"
          setp budget "spent" (VNum spent)
          setp budget "remaining" (VNum (if lim > 0 then max 0 (lim - spent) else 0))
          when (lim > 0 && spent >= lim) (setp budget "exceeded" (VBool True))
      commit ctx pending key entity opname action = do
        cost <- costOf ctx
        amt <- numD <$> getp pending "amount"
        rep <- numD <$> getp pending "reported"
        est <- numD <$> getp pending "estimated"
        src <- getp pending "source"
        -- A body figure prices the whole call, so it replaces the per-attempt
        -- estimate, and being server-stated it is all reported.
        body <- bodyOf ctx
        let (amount, reported, estimated, source) = case body of
              Just b -> (b, b, 0, Str "body")
              Nothing -> (amt, rep, est, src)
        spend cost amount reported estimated
        opts <- readIORef options
        ctrl <- readIORef (cCtrl ctx)
        ca <- case ctrl of VMap _ -> getp ctrl "actor"; _ -> pure VNoval
        oa <- getp opts "actor"
        let actor = case [a | a <- [ca, oa], truthy a] of (a : _) -> a; [] -> Str "anonymous"
        total <- getp cost "total"; bumpNum total "calls" 1
        ops <- getp cost "ops"; bump ops key amount
        actors <- getp cost "actors"; bump actors (vstring actor) amount
        sq <- nextOf seqR
        attempts <- getp pending "attempts"
        currency <- getp cost "currency"
        record <- cleanUtil ctx =<< jo
                    ([ ("seq", vint sq), ("entity", Str entity), ("op", Str opname)
                    , ("actor", actor), ("amount", VNum amount), ("currency", currency)
                    , ("source", source), ("attempts", attempts) ]
                    ++ maybe [] (\a -> [("action", Str a)]) action)
        setp cost "last" record
        sink <- getp opts "sink"
        case sink of VFunc _ -> quietly (() <$ callVfn sink record); _ -> pure ()
      -- A failing attempt still costs: under retry, a run of transport
      -- failures would otherwise be free and a deny budget could not stop it.
      charge ctx url fd inner = do
        r <- try (inner ctx url fd) :: IO (Either SomeException (Value, Maybe Value))
        let res = either (const VNoval) fst r
        answered <- getStrD res "url" ""
        -- Another server's answer states no price of this API's.
        (amount, source) <- priceOf ctx (if linkForeign answered url then VNoval else res)
        pending <- pendingOf ctx
        bumpNum pending "attempts" 1
        bumpNum pending "amount" amount
        bumpNum pending (if source == "header" then "reported" else "estimated") amount
        setp pending "source" (Str source)
        cost <- costOf ctx
        total <- getp cost "total"; bumpNum total "attempts" 1
        -- direct and graphql run no hooks, so PreDone never commits for them.
        piped <- getp pending "piped"
        unless (isTrueV piped) $ do commit ctx pending "_.direct" "_" "direct" Nothing; scratchDel ctx pendingKey
        either throwIO pure r
      -- Once per call, by whichever of PreDone and PreUnexpected runs first. A
      -- call that failed having made no attempt never reached the network.
      finish ctx done = do
        pending <- scratchGet ctx pendingKey
        case pending of
          VMap _ -> do
            scratchDel ctx pendingKey
            attempts <- numD <$> getp pending "attempts"
            when (done || attempts > 0) $ do
              op <- readIORef (cOp ctx)
              let orUnder s = if null s then "_" else s
              key <- opFileKey ctx
              action <- opAction ctx
              commit ctx pending key (orUnder (opEntity op)) (orUnder (opName op)) action
          _ -> pure ()
      gate ctx = do
        pending <- pendingOf ctx
        setp pending "piped" (VBool True)
        opts <- readIORef options
        lim <- optNum opts "budget" 0
        when (lim > 0) $ do
          cost <- costOf ctx
          spent <- numD <$> getpathS cost "total.amount"
          when (spent >= lim) $ do
            budget <- getp cost "budget"; setp budget "exceeded" (VBool True)
            onBudget <- optStr opts "onBudget" "warn"
            when (onBudget == "deny") $ do
              cur <- getStrD cost "currency" "USD"
              e <- mkErr "cost_budget" ("Cost budget of " ++ numToStr lim ++ " " ++ cur
                                         ++ " is spent (" ++ numToStr spent ++ " " ++ cur ++ " used)")
              out <- readIORef (cOut ctx); setp out "point" e
      hookFn name ctx = do
        a <- readIORef active
        when a $ case name of
          "PrePoint" -> gate ctx
          "PreDone" -> finish ctx True
          "PreUnexpected" -> finish ctx False
          _ -> pure ()
      initFn ctx opts = do
        om <- toOptsMap opts; writeIORef options om
        a <- optActive opts; writeIORef active a
        writeIORef seqR 0
        lim <- optNum om "budget" 0
        cur <- optStr om "currency" "USD"
        cl <- cc ctx
        _ <- trackBucket cl "cost" (do
          total <- jo [ ("calls", VNum 0), ("attempts", VNum 0), ("amount", VNum 0)
                      , ("reported", VNum 0), ("estimated", VNum 0) ]
          ops <- emptyMap; actors <- emptyMap
          budget <- jo [ ("limit", VNum lim), ("spent", VNum 0), ("remaining", VNum lim)
                       , ("exceeded", VBool False) ]
          jo [ ("currency", Str (if null cur then "USD" else cur)), ("total", total), ("ops", ops)
             , ("actors", actors), ("budget", budget), ("last", VNoval) ])
        when a $ do u <- cu ctx; inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\c ur f -> charge c ur f inner)
  pure Feature { fName = "cost", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

-- ------------------------------------------------------------------
-- streaming
-- ------------------------------------------------------------------

streamingFeature :: IO Feature
streamingFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  let streamable ctx = do opts <- readIORef options; ops <- optStrList opts "ops" ["list"]; op <- readIORef (cOp ctx); pure (opName op `elem` ops)
      iterate_ result = do
        opts <- readIORef options
        chunkDelay <- optNum opts "chunkDelay" 0
        chunkSize <- optInt opts "chunkSize" 0
        resdata <- getp result "resdata"
        items0 <- case resdata of VList _ -> listItems resdata; _ -> pure []
        if chunkSize > 0
          then do
            let go [] = pure []
                go xs = do { let { (h, t) = splitAt chunkSize xs }; when (chunkDelay > 0) (sleepOf opts chunkDelay); hl <- mkList h; rest <- go t; pure (hl : rest) }
            go items0
          else mapM (\item -> do when (chunkDelay > 0) (sleepOf opts chunkDelay); pure item) items0
      hookFn name ctx = do
        a <- readIORef active; s <- streamable ctx
        when (name == "PreResult" && a && s) $ do
          rv <- readIORef (cResult ctx)
          failed <- case rv of VMap _ -> isErr =<< getp rv "err"; _ -> pure True
          -- A failed result keeps no stream, so the entity's stream raises its error.
          case rv of
            VMap _ | not failed -> do
              setp rv "streaming" (VBool True)
              let streamFn = VFunc (\_ _ _ _ -> do items0 <- iterate_ rv; mkList items0)
              setp rv "stream" streamFn
              cl <- cc ctx; bucket <- trackBucket cl "streaming" (jo [("opened", VNum 0)]); bumpNum bucket "opened" 1
            _ -> pure ()
      initFn _ opts = do om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a
  pure Feature { fName = "streaming", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = hookFn }

-- ------------------------------------------------------------------
-- proxy
-- ------------------------------------------------------------------

proxyFeature :: IO Feature
proxyFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  purl <- newIORef VNoval
  noproxy <- newIORef ([] :: [String])
  let track ctx = do cl <- cc ctx; pv <- readIORef purl; pvc <- cleanUtil ctx pv; bucket <- trackBucket cl "proxy" (jo [("routed", VNum 0), ("url", pvc)]); bumpNum bucket "routed" 1
      -- A proxy URL may carry credentials as userinfo, from the option or the
      -- environment, and neither is under a sensitive key name.
      registerUserinfo ctx = do
        pv <- readIORef purl
        case pv of
          Str url -> do
            let afterScheme = case breakOn "://" url of Just rest -> rest; Nothing -> url
                authority = takeWhile (/= '/') afterScheme
            when ('@' `elem` authority) $ do
              let info = reverse (drop 1 (dropWhile (/= '@') (reverse authority)))
                  (user, pass0) = break (== ':') info
                  parts = user : (case pass0 of (_ : p) -> [p]; [] -> [])
              forM_ parts $ \part -> when (part /= "") $ do
                cleanAddUtil ctx (Str part)
                forM_ (percentDecode part) (cleanAddUtil ctx . Str)
          _ -> pure ()
      breakOn pat s = go s
        where go [] = Nothing
              go xs@(_ : rest) = if take (length pat) xs == pat then Just (drop (length pat) xs) else go rest
      -- An empty `url`, the model's default, is no proxy.
      unset v = case v of Str "" -> True; _ -> isNullish v
      bypass url = do np <- readIORef noproxy; if null np then pure False else do { let { host = urlHost url }; pure (any (\p -> p == "*" || host == p || endsWith host ("." ++ stripLeadDot p)) np) }
      route ctx url fd = do
        pv <- readIORef purl
        byp <- bypass url
        if unset pv || byp then pure fd
        else do
          fdC <- clone fd; out <- case fdC of VMap _ -> pure fdC; _ -> emptyMap
          setp out "proxy" pv
          proxies <- jo [("http", pv), ("https", pv)]; setp out "proxies" proxies
          opts <- readIORef options; agent <- getp opts "agent"
          case agent of { VFunc _ -> do { argsL <- ja [pv, Str url]; made <- callVfn agent argsL; setp out "dispatcher" made; setp out "agent" made }; _ -> pure () }
          track ctx; pure out
      initFn ctx opts = do
        om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a
        when a $ do
          pv <- getp om "url"; writeIORef purl pv
          npV <- getp om "noProxy"
          npList0 <- case npV of
            VList _ -> do its <- listItems npV; pure [s | Str s <- its]
            Str s -> pure (filter (/= "") (map strip (splitOnChar ',' s)))
            _ -> pure []
          npListRef <- newIORef npList0
          fromEnv <- getp om "fromEnv"
          when (isTrueV fromEnv) $ do
            pcur <- readIORef purl
            when (unset pcur) $ do
              mv <- firstEnv ["HTTPS_PROXY", "https_proxy", "HTTP_PROXY", "http_proxy"]
              case mv of Just v -> writeIORef purl (Str v); Nothing -> pure ()
            npc <- readIORef npListRef
            when (null npc) $ do
              mv <- firstEnv ["NO_PROXY", "no_proxy"]
              case mv of Just v -> writeIORef npListRef (filter (/= "") (map strip (splitOnChar ',' v))); Nothing -> pure ()
          npFinal <- readIORef npListRef; writeIORef noproxy npFinal
          registerUserinfo ctx
          u <- cu ctx; inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\c ur f -> do f2 <- route c ur f; inner c ur f2)
  pure Feature { fName = "proxy", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = \_ _ -> pure () }

firstEnv :: [String] -> IO (Maybe String)
firstEnv [] = pure Nothing
firstEnv (k : ks) = do mv <- lookupEnv k; case mv of Just v | v /= "" -> pure (Just v); _ -> firstEnv ks

-- ------------------------------------------------------------------
-- netsim (feature)
-- ------------------------------------------------------------------

netsimFeature :: IO Feature
netsimFeature = do
  (active, fopts) <- featureBase
  options <- newIORef =<< emptyMap
  calls <- newIORef (0 :: Int)
  seedR <- newIORef (1 :: Int)
  let randD = atomicModifyIORef' seedR (\s -> let s' = (s * 1103515245 + 12345) .&. 0x7fffffff in (s', fromIntegral s' / fromIntegral (0x7fffffff :: Int)))
      pickLatency = do
        opts <- readIORef options; lat <- getp opts "latency"
        case lat of
          VNoval -> pure 0; VNull -> pure 0
          VNum n -> pure (if n < 0 then 0 else n)
          VMap _ -> do { mn <- optInt lat "min" 0; mxv <- getp lat "max"; let { mx = case mxv of { VNum k -> truncate k; _ -> mn } }; if mx <= mn then pure (fromIntegral mn) else do { r <- randD; pure (fromIntegral (mn + truncate (r * fromIntegral (mx - mn)))) } }
          _ -> pure 0
      track ctx applied = do
        cl <- cc ctx
        bucket <- trackBucket cl "netsim" (do ap <- emptyList; jo [("calls", VNum 0), ("applied", ap)])
        bumpNum bucket "calls" 1; ap <- getp bucket "applied"; appendList ap applied
        opts <- readIORef options; trimList ap =<< optInt opts "max" 1000
        ctrl <- readIORef (cCtrl ctx); explain <- getp ctrl "explain"; case explain of VMap _ -> setp explain "netsim" bucket; _ -> pure ()
      respond status dat extra = do
        out <- jo [("status", vint status), ("statusText", Str "OK"), ("json", jsonThunk dat), ("body", Str "not-used")]
        case extra of { VMap _ -> do { ks <- keysof extra; forM_ ks $ \k -> do { v <- getp extra k; setp out k v } }; _ -> pure () }
        hv <- getp out "headers"; let headers = case hv of { VMap _ -> hv; _ -> VNoval }
        headersM <- case headers of VMap _ -> pure headers; _ -> emptyMap
        lowerM <- emptyMap; hks <- keysof headersM; forM_ hks $ \k -> do v <- getp headersM k; setp lowerM (lower k) v
        setp out "headers" lowerM
        pure (out, Nothing)
      simulate ctx url fd inner = do
        opts <- readIORef options
        call <- nextOf calls
        applied <- emptyMap
        off <- getp opts "offline"
        if isTrueV off
          then do lat <- pickLatency; sleepOf opts lat; setp applied "offline" (VBool True); track ctx applied; e <- mkErr "netsim_offline" ("Simulated network offline (URL was: \"" ++ url ++ "\")"); pure (VNoval, Just e)
          else do
            errTimes <- optInt opts "errorTimes" 0
            if call <= errTimes
              then do lat <- pickLatency; sleepOf opts lat; setp applied "error" (VBool True); track ctx applied; e <- mkErr "netsim_conn" ("Simulated connection error (call " ++ show call ++ ")"); pure (VNoval, Just e)
              else do
                rlTimes <- optInt opts "rateLimitTimes" 0
                if call <= rlTimes
                  then do
                    lat <- pickLatency; sleepOf opts lat; setp applied "rateLimited" (VBool True); track ctx applied
                    ra <- getp opts "retryAfter"; let raN = case ra of { VNum n -> truncate n :: Int; _ -> 0 }
                    hdrs <- jo [("retry-after", Str (show raN))]; extra <- jo [("statusText", Str "Too Many Requests"), ("headers", hdrs)]
                    respond 429 VNoval extra
                  else do
                    failStatusV <- getp opts "failStatus"; let failStatus = case failStatusV of { VNum n -> truncate n :: Int; _ -> 503 }
                    failEvery <- optInt opts "failEvery" 0
                    failRate <- optNum opts "failRate" 0
                    failTimes <- optInt opts "failTimes" 0
                    r <- randD
                    let failByCount = call <= failTimes
                        failByEvery = failEvery > 0 && call `mod` failEvery == 0
                        failByRate = failRate > 0 && r < failRate
                    if failByCount || failByEvery || failByRate
                      then do lat <- pickLatency; sleepOf opts lat; setp applied "failStatus" (vint failStatus); track ctx applied; extra <- jo [("statusText", Str "Simulated Failure")]; respond failStatus VNoval extra
                      else do lat <- pickLatency; setp applied "latency" (VNum lat); track ctx applied; sleepOf opts lat; inner ctx url fd
      initFn ctx opts = do
        om <- toOptsMap opts; writeIORef options om; a <- optActive opts; writeIORef active a
        sd <- getp om "seed"; writeIORef seedR (case sd of VNum n | truncate n /= (0 :: Int) -> truncate n; _ -> 1)
        when a $ do u <- cu ctx; inner <- readIORef (uFetcher u); writeIORef (uFetcher u) (\c ur f -> simulate c ur f inner)
  pure Feature { fName = "netsim", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = \_ _ -> pure () }

-- ------------------------------------------------------------------
-- test feature (in-memory mock transport + optional net simulation)
-- ------------------------------------------------------------------

-- The key a list's response transform
-- ["`$EACH`", "body", {"`$MERGE`": "`.<key>`"}] reads each item's record
-- under.
itemEnvelopeKey :: Value -> IO (Maybe String)
itemEnvelopeKey restf = do
  spec <- listItems restf
  case spec of
    [Str "`$EACH`", Str "body", m] -> do
      merge <- getp m "`$MERGE`"
      pure $ case merge of
        Str s | length s > 3, take 2 s == "`.", last s == '`' ->
          let key = take (length s - 3) (drop 2 s)
          in if any (`elem` ".`$") key then Nothing else Just key
        _ -> Nothing
    _ -> pure Nothing

-- THE MOCK HAS TO AGREE WITH THE MODEL. A point carrying
-- `transform.res: `body.item`` describes an API that answers {"item": {...}},
-- and a list read by the transform above answers items of {"<key>": {...}}.
-- Returning the bare payload gives the response transform nothing to read.
-- A string transform `body.<a>.<b>` answers {"<a>": {"<b>": ...}}.
mockEnvelope :: Context -> Value -> IO Value
mockEnvelope fctx dat
  | isNullish dat = pure dat
  | otherwise = do
      point <- readIORef (cPoint fctx)
      tm <- getp point "transform"
      restf <- getp tm "res"
      key <- itemEnvelopeKey restf
      case (key, dat, restf) of
        (Just k, VList _, _) -> do { its <- listItems dat; ja =<< mapM (\i -> jo [(k, i)]) its }
        (_, _, Str s)
          | length s > 7, take 6 s == "`body.", last s == '`'
          , let inner = take (length s - 7) (drop 6 s)
          , not (null inner) -> foldM (\acc seg -> jo [(seg, acc)]) dat (reverse (splitOnChar '.' inner))
        _ -> pure dat

-- The keys besides `id` a record is found by: the entity's declared identity
-- field, then its route's parameter for the record.
ownIdFields :: Value -> String -> IO [String]
ownIdFields cfg entname = do
  declared <- getpathS cfg ("entity." ++ entname ++ ".id.field")
  route <- routeIdField cfg entname
  let own = case declared of Str f | f /= "" && f /= "id" -> f; _ -> route
  pure (filter (/= "id") (nub [own, route]))

-- A seeded record's key, under `id` and each other name it is found by. A seed
-- that says what its route's parameter holds keeps it.
seedKey :: Value -> String -> Value -> Value -> IO ()
seedKey cfg entname key record = do
  setp record "id" key
  declared <- vstring <$> getpathS cfg ("entity." ++ entname ++ ".id.field")
  own <- ownIdFields cfg entname
  forM_ own $ \field -> do
    held <- getp record field
    when (isNullish held || declared == field) (setp record field key)

-- An id is compared as text: the call or the record may hold it as a number.
-- A number is itself as well, since struct writes a large one with an exponent.
idForms :: Value -> IO [Value]
idForms v
  | not (null text) && all isDigit text = (: [v | VNum _ <- [v]]) <$> jo [("`$LIKE`", Str ("^" ++ text ++ "$"))]
  | otherwise = pure (v : [Str text | VNum _ <- [v]])
  where text = vstring v

actionOf :: Value -> IO Value
actionOf point = getp point "select" >>= flip getp "$action"

-- An operation's own endpoints: those no action names, or all where each has one.
ownPoints :: Value -> IO [Value]
ownPoints listed = do
  points <- case listed of VList _ -> filter ismap <$> listItems listed; _ -> pure []
  plain <- filterM (fmap isNullish . actionOf) points
  pure (if null plain then points else plain)

routeIdField :: Value -> String -> IO String
routeIdField cfg entname = go ["load", "remove", "update", "patch"] ""
  where
    go [] fallback = pure (if null fallback then "id" else fallback)
    go (opname : rest) fallback = do
      points <- ownPoints =<< getpathS cfg ("entity." ++ entname ++ ".op." ++ opname ++ ".points")
      shapes <- mapM (\pt -> do
        ps <- getp pt "parts"
        parts <- case ps of VList _ -> map vstring <$> listItems ps; _ -> pure []
        pure (pt, parts)) points
      let term parts = case reverse parts of (l : _) -> "{" `isPrefixOf` l; [] -> False
          better (_, c) (_, b) = if term c /= term b then term c else length c < length b
          best = case shapes of
            (sh : more) -> Just (foldl (\b cand -> if better cand b then cand else b) sh more)
            [] -> Nothing
          parts = maybe [] snd best
          inner s = take (length s - 2) (drop 1 s)
      case reverse parts of
        (l : _) | "{" `isPrefixOf` l -> pure (inner l)
        _ -> do
          -- A route ending in a literal can still be keyed by a lone required
          -- query parameter (GET /result?trace_id=).
          qv <- maybe (pure VNoval) (\(pt, _) -> getpathS pt "args.query") best
          query <- case qv of VList _ -> filter ismap <$> listItems qv; _ -> pure []
          reqd <- filterM (\q -> isTrueV <$> getp q "reqd") query
          case reqd of
            [q] -> getStrD q "name" ""
            _ -> go rest (if null fallback
              then case [inner p | p <- reverse parts, "{" `isPrefixOf` p] of (p : _) -> p; [] -> ""
              else fallback)

testFeature :: IO Feature
testFeature = do
  (active, fopts) <- featureBase
  -- Held while the store is read or changed, so each call finds it whole.
  answering <- newMVar ()
  let respondM fctx status dat extra = do
        payload <- mockEnvelope fctx dat
        out <- jo [("status", vint status), ("statusText", Str "OK"), ("json", jsonThunk payload), ("body", Str "not-used")]
        case extra of { Just e@(VMap _) -> do { ks <- keysof e; forM_ ks $ \k -> do { v <- getp e k; setp out k v } }; _ -> pure () }
        pure (out, Nothing)
      missed fctx = respondM fctx 404 VNoval . Just =<< jo [("statusText", Str "Not found")]
      buildArgs fctx op args = do
        let opname = opName op
        ment <- readIORef (cEntity fctx); let entname = maybe "_" eName ment
        cfg <- readIORef (cConfig fctx)
        -- The entity's own endpoint, as makePoint falls back to: one that no
        -- action names, then a terminal `{param}`, which marks a record route,
        -- then the shallower path.
        pts <- ownPoints =<< getpathS cfg ("entity." ++ entname ++ ".op." ++ opname ++ ".points")
        shapes <- mapM (\pt -> do
          ps <- getp pt "parts"
          parts <- case ps of VList _ -> listItems ps; _ -> pure []
          let term = case reverse parts of (Str l : _) -> "{" `isPrefixOf` l; _ -> False
          pure (pt, term, length parts)) pts
        let better (_, t1, n1) (_, t2, n2) = if t1 /= t2 then t1 else n1 < n2
            pick best cand = if better cand best then cand else best
            point = case shapes of (sh : rest) -> (\(pt, _, _) -> pt) (foldl pick sh rest); [] -> VNoval
        reqdTrue <- jo [("reqd", VBool True)]
        eachSpec <- ja [Str "`$EACH`", Str "", Str "`$KEY.name`"]
        reqd <- fmap concat $ mapM (\kind -> do
          -- select marks what it walks, and the point is the config's.
          defs <- clone =<< getpathS point ("args." ++ kind)
          sel <- select defs reqdTrue
          names <- transform INone sel eachSpec
          case names of { VList _ -> do { its <- listItems names; pure [x | Str x <- its] }; _ -> pure [] }) ["params", "query"]
        idfrom <- getpathS cfg ("entity." ++ entname ++ ".id.from")
        given <- case args of VMap _ -> keysof args; _ -> pure []
        -- With no id in the call, the entity's held id (or composite parts)
        -- stands in.
        argid <- case args of VMap _ -> getp args "id"; _ -> pure VNoval
        held <- if not (isNullish argid) then pure [] else do
          partsV <- getpathS cfg ("entity." ++ entname ++ ".id.parts")
          parts <- case partsV of
            VList _ -> do its <- listItems partsV; pure (map vstring its)
            _ -> pure (if opname == "list" then [] else ["id"])
          mv <- readIORef (cMatch fctx); dv <- readIORef (cData fctx)
          fmap concat $ mapM (\pname -> do
            inMatch <- case mv of VMap _ -> getp mv pname; _ -> pure VNoval
            inData <- case dv of VMap _ -> getp dv pname; _ -> pure VNoval
            pure [pname | pname `notElem` given, not (isNullish inMatch && isNullish inData)]) parts
        qandRef <- newIORef []
        forM_ (given ++ held) $ \key ->
          when (key == "id" || key `elem` reqd) $ do
            u <- cu fctx; pfn <- readIORef (uParam u); v <- pfn fctx (Str key)
            unless (isNullish v) $ do
              kaV <- case opAlias op of VMap _ -> getp (opAlias op) key; _ -> pure VNoval
              kfV <- case idfrom of VMap _ -> getp idfrom key; _ -> pure VNoval
              forms <- idForms v
              orItems <- forM forms $ \form -> do
                plain <- jo [(key, form)]
                alias <- case kaV of Str ka -> (: []) <$> jo [(ka, form)]; _ -> pure []
                -- An ALTERNATIVE, never a replacement: a seed may keep the
                -- part flat or where `id.from` locates it.
                nested <- case kfV of
                  Str kf | kf /= key -> (: []) <$> foldM (\acc seg -> jo [(seg, acc)]) form (reverse (splitOnChar '.' kf))
                  _ -> pure []
                pure (plain : alias ++ nested)
              orList <- ja (concat orItems)
              orMap <- jo [("`$OR`", orList)]
              modifyIORef qandRef (++ [orMap])
        qand <- readIORef qandRef; qandL <- ja qand
        q <- jo [("`$AND`", qandL)]
        ctrl <- readIORef (cCtrl fctx); explain <- getp ctrl "explain"
        case explain of { VMap _ -> do { tq <- jo [("query", q)]; setp explain "test" tq }; _ -> pure () }
        pure q
      -- The stored records a call means. The route it took may ask for more than
      -- the one buildArgs reads, or take it from the entity. Most seeds name no
      -- parent, so that rules out only a record that holds another value.
      matching fctx op entmap args = do
        found <- buildArgs fctx op args >>= select entmap >>= listItems
        point <- readIORef (cPoint fctx)
        action <- actionOf point
        if not (ismap point && isNullish action) then pure found else do
          cfg <- readIORef (cConfig fctx)
          idfrom <- getpathS cfg ("entity." ++ opEntity op ++ ".id.from")
          needs <- fmap concat $ forM ["params", "query"] $ \kind -> do
            defs <- argDefs point kind
            fmap concat $ forM defs $ \arg -> do
              name <- getStrD arg "name" ""
              reqd <- isTrueV <$> getp arg "reqd"
              val <- if kind == "query" then getp args name else paramValue fctx point name
              pure [(name, vstring val) | reqd, name /= "id", not (isNullish val)]
          let agrees ent (name, text) = do
                place <- getp idfrom name
                held <- sequence [getp ent name, case place of Str p -> getpathS ent p; _ -> pure VNoval]
                let texts = [vstring v | v <- held, not (isNullish v), not (isnode v)]
                pure (null texts || text `elem` texts)
          filterM (\ent -> and <$> mapM (agrees ent) needs) found
      -- The record the mock keeps, without `$body`, which is for the wire
      -- alone, `$action`, and a name given no value, under which `select`
      -- finds no record.
      recordOf fctx = do
        rd <- readIORef (cReqdata fctx)
        given <- case rd of VMap _ -> mapEntries rd; _ -> pure []
        jo [(key, val) | (key, val) <- given, key `notElem` ["$body", "$action"], not (isNoval val)]
      -- Writes what a call gives into a stored record: a map name by name, a list whole.
      takeOver held given = mapEntries given >>= mapM_ (\(key, val) -> do
        old <- getp held key
        if ismap val && ismap old then takeOver old val else setp held key val)
      makeMock entity = \fctx _url _fd -> withMVar answering $ \() -> do
        op <- readIORef (cOp fctx)
        entmapV <- getp entity (opEntity op)
        -- A record created for an entity nothing seeded is kept for the next call.
        entmap <- case entmapV of
          VMap _ -> pure entmapV
          _ -> do { unseeded <- emptyMap; setp entity (opEntity op) unseeded; pure unseeded }
        case opName op of
          "load" -> do
            found <- readIORef (cReqmatch fctx) >>= matching fctx op entmap
            case found of
              [] -> missed fctx
              (ent : _) -> do delp ent "$KEY"; c <- clone ent; respondM fctx 200 c Nothing
          "list" -> do
            found <- readIORef (cReqmatch fctx) >>= matching fctx op entmap
            forM_ found $ \ent -> delp ent "$KEY"
            c <- ja found >>= clone
            respondM fctx 200 c Nothing
          opn | opn `elem` ["update", "patch"] -> do
            -- Found as a load finds its record, never another one.
            record <- clone =<< recordOf fctx
            found <- matching fctx op entmap record
            case found of
              [] -> missed fctx
              (ent : _) -> do
                takeOver ent record
                delp ent "$KEY"; c <- clone ent; respondM fctx 200 c Nothing
          "remove" -> do
            found <- readIORef (cReqmatch fctx) >>= matching fctx op entmap
            action <- readIORef (cPoint fctx) >>= actionOf
            -- An action has an endpoint of its own, which leaves the record.
            when (isNullish action) $
              forM_ (take 1 found) $ \ent -> getp ent "id" >>= delprop entmap
            respondM fctx 200 VNoval Nothing
          "create" -> do
            made <- clone =<< recordOf fctx
            _ <- buildArgs fctx op made
            u <- cu fctx; pfn <- readIORef (uParam u); eidV <- pfn fctx (Str "id")
            eid <- if isNullish eidV then Str <$> randomHex 16 else pure eidV
            action <- readIORef (cPoint fctx) >>= actionOf
            stored <- if isNullish action then pure VNoval else getp entmap (vstring eid)
            ent <- case stored of VMap _ -> stored <$ takeOver stored made; _ -> pure made
            setp ent "id" eid
            -- A record created during the run is found by the same keys the
            -- seeded ones are.
            cfg <- readIORef (cConfig fctx)
            own <- ownIdFields cfg (opEntity op)
            forM_ own $ \field -> do
              held <- getp ent field
              when (isNullish held) (setp ent field eid)
            setp entmap (vstring eid) ent
            delp ent "$KEY"; c <- clone ent; respondM fctx 200 c Nothing
          _ -> respondM fctx 404 VNoval . Just =<< jo [("statusText", Str "Unknown operation")]
      makeNetsim net inner = do
        netcalls <- newIORef (0 :: Int)
        let pickLat = do
              lat <- getp net "latency"
              case lat of
                VNoval -> pure 0; VNull -> pure 0
                VNum n -> pure (if n < 0 then 0 else n)
                VMap _ -> do { mn <- optInt lat "min" 0; mxv <- getp lat "max"; let { mx = case mxv of { VNum k -> truncate k; _ -> mn } }; pure (if mx <= mn then fromIntegral mn else fromIntegral (mn + ((mx - mn) `div` 2))) }
                _ -> pure 0
            sleepN ms = when (ms > 0) $ do s <- getp net "sleep"; case s of VFunc _ -> () <$ callVfn s (VNum ms); _ -> realSleep ms
        pure $ \fctx url fd -> do
          call <- nextOf netcalls
          off <- getp net "offline"
          if isTrueV off then do lat <- pickLat; sleepN lat; e <- mkErr "netsim_offline" ("Simulated network offline (URL was: \"" ++ url ++ "\")"); pure (VNoval, Just e)
          else do
            errTimes <- optInt net "errorTimes" 0
            if call <= errTimes then do lat <- pickLat; sleepN lat; e <- mkErr "netsim_conn" ("Simulated connection error (call " ++ show call ++ ")"); pure (VNoval, Just e)
            else do
              failTimes <- optInt net "failTimes" 0
              if call <= failTimes then do lat <- pickLat; sleepN lat; failStatusV <- getp net "failStatus"; let { fs = case failStatusV of { VNum n -> truncate n :: Int; _ -> 503 } }; hdrs <- emptyMap; out <- jo [("status", vint fs), ("statusText", Str "Simulated Failure"), ("body", Str "not-used"), ("json", jsonThunk VNoval), ("headers", hdrs)]; pure (out, Nothing)
              else do lat <- pickLat; sleepN lat; inner fctx url fd
      initFn ctx opts = do
        entityV <- getp opts "entity"; entity <- case entityV of VMap _ -> pure entityV; _ -> emptyMap
        cl <- cc ctx; writeIORef (clMode cl) "test"
        cfg <- readIORef (cConfig ctx)
        let walkFn key v _parent path = do
              d <- size path
              when (d == 2 && ismap v && not (isNullish key)) $ do
                names <- listItems path
                case names of (Str entname : _) -> seedKey cfg entname key v; _ -> pure ()
              pure v
        _ <- walk (Just walkFn) Nothing VNoval entity
        let mock = makeMock entity
        u <- cu ctx
        net <- getp opts "net"
        case net of VMap _ -> do { ns <- makeNetsim net mock; writeIORef (uFetcher u) ns }; _ -> writeIORef (uFetcher u) mock
  pure Feature { fName = "test", fVersion = "0.0.1", fActive = active, fOptions = fopts, fInit = initFn, fHook = \_ _ -> pure () }

-- ------------------------------------------------------------------
-- client construction + direct + prepare + test
-- ------------------------------------------------------------------

makeClientBase :: Value -> (String -> IO Feature) -> Value -> IO Client
makeClientBase config makeFeature options = do
  utility <- newUtility
  modeR <- newIORef "live"; featsR <- newIORef []; optsR <- newIORef VNoval; heldR <- newIORef VNoval
  rootR <- newIORef Nothing; trackR <- newIORef =<< emptyMap
  let client = Client { clMode = modeR, clFeatures = featsR, clOptions = optsR, clHeld = heldR, clUtility = utility, clRootctx = rootR, clTrack = trackR, clConfig = config, clMakeFeature = makeFeature }
  rootopts <- case options of VNoval -> emptyMap; _ -> pure options
  sh <- emptyMap
  rootctx <- makeContextImpl (defaultCtxSpec { csClient = Just client, csUtility = Just utility, csConfig = Just config, csOptions = Just rootopts, csShared = Just sh }) Nothing
  writeIORef rootR (Just rootctx)
  opts <- makeOptionsUtil rootctx
  -- The client keeps the map it reads private: what a caller can reach holds a copy.
  writeIORef heldR opts
  writeIORef optsR =<< clone opts
  writeIORef (cOptions rootctx) =<< clone opts
  ta <- featureOption rootctx "test" "active"
  when (isTrueV ta) (writeIORef modeR "test")
  -- Add features in the resolved order (makeOptions records an explicit array
  -- order, else defaults to test-first). Ordering matters: the `test` feature
  -- installs the base mock transport and the features whose model declares
  -- `transport: 'wrap'` wrap whatever is current, so `test` must be added
  -- before them to sit at the base of the wrapper chain.
  orderV <- option rootctx derivedFeatureorder
  order <- case orderV of VList ref -> readIORef ref; _ -> pure []
  forM_ order $ \fnameV -> case fnameV of
    Str fname -> do
      a <- featureOption rootctx fname "active"
      when (isTrueV a) $ do ftr <- makeFeature fname; featureAddUtil rootctx ftr
    _ -> pure ()
  feats <- readIORef featsR
  forM_ feats (featureInitUtil rootctx)
  featureHookUtil rootctx "PostConstruct"
  pure client

prepare :: Client -> Value -> IO Value
prepare client fetchargs = do
  let u = clUtility client
  fa <- directArgs fetchargs
  ctrl <- directCtrl fa
  root <- readIORef (clRootctx client)
  ctx <- makeContextImpl (defaultCtxSpec { csOpname = Just "prepare", csCtrl = Just ctrl }) root
  recordDirect ctx fa
  path <- getStrD fa "path" ""
  given <- getStrD fa "method" "GET"
  let method = upper (if null given then "GET" else given)
  allowmethod <- option ctx derivedAllowmethod
  allowed <- allows allowmethod method
  unless allowed $ do
    amv <- allowText =<< option ctx (optionEntry "allow.method")
    e <- mkErr "spec_method_allow" ("Method \"" ++ method ++ "\" not allowed by SDK option "
      ++ optionPath "allow.method" ++ " value: \"" ++ amv ++ "\"")
    throwIO (SdkException e)
  params <- directParams ctx path =<< getp fa "params"
  -- A query of its own: the caller's map never holds the credential.
  query <- copyMap =<< getp fa "query"
  headers <- prepareHeadersUtil ctx
  base <- optionString ctx "base"; prefix <- optionString ctx "path.prefix"; suffix <- optionString ctx "path.suffix"
  body <- getp fa "body"
  specm <- jo [("base", Str base), ("prefix", Str prefix), ("suffix", Str suffix), ("path", Str path), ("method", Str method), ("params", params), ("query", query), ("headers", headers), ("body", body), ("step", Str "start")]
  sp <- newSpec specm
  writeIORef (cSpec ctx) sp
  (_, merr) <- prepareAuthUtil ctx
  case merr of Just e -> throwIO (SdkException e); Nothing -> pure ()
  (fd, merr2) <- makeFetchDefUtil ctx
  case merr2 of Just e -> throwIO (SdkException e); Nothing -> pure fd

-- What a direct call sends in its URL, for the steps that ask what the call
-- passes itself.
recordDirect :: Context -> Value -> IO ()
recordDirect ctx fa = do
  query <- getp fa "query"
  path <- getp fa "path"
  out <- readIORef (cOut ctx)
  setp out "direct" =<< jo [("query", query), ("path", path)]

-- An option of the client, from the table its root context carries.
clientOption :: Client -> OptionEntry -> IO Value
clientOption client e = maybe (pure VNoval) (`option` e) =<< readIORef (clRootctx client)

-- Is this raw-access op permitted by the SDK's allow.op option?
opAllowed :: Client -> String -> IO Bool
opAllowed client op = do
  set <- clientOption client derivedAllowop
  allows set op

opDenied :: Client -> String -> IO Value
opDenied client op = do
  a <- allowText =<< clientOption client (optionEntry "allow.op")
  jo [ ("ok", VBool False)
     , ("err", Str ("ProjectNameSDK: " ++ op ++ ": operation not allowed by"
                     ++ " SDK option " ++ optionPath "allow.op" ++ " value: \"" ++ a ++ "\"")) ]

-- Raw endpoint access is operator-controllable, like every entity op.
-- Blocking it means denying BOTH the 'direct' and 'graphql' tokens, since
-- either one reaches the same endpoint.
direct :: Client -> Value -> IO Value
direct client fetchargs = do
  allowed <- opAllowed client "direct"
  if not allowed then opDenied client "direct" else rawRequest client fetchargs

-- Raw GraphQL access: the pressure valve that makes the generated surface's
-- deliberate omissions (per-call selection sets, typed filter builders,
-- batching, subscriptions) livable — the whole schema stays reachable.
--
-- Thin wrapper over the same prepare/fetch path direct uses, with the one
-- thing raw direct cannot do for GraphQL: a GraphQL failure rides HTTP 200 as
-- a top-level `errors` array, so status alone would report a failed query as
-- ok.
--
-- NOTE: like direct, this bypasses the feature pipeline: no feature hook runs
-- on this path.
graphql :: Client -> String -> Value -> Value -> IO Value
graphql client query variables ctrl = do
  allowed <- opAllowed client "graphql"
  if not allowed then opDenied client "graphql" else do
    vars <- case variables of VMap _ -> pure variables; _ -> emptyMap
    ctl <- case ctrl of VMap _ -> pure ctrl; _ -> emptyMap
    headers <- jo [("content-type", Str "application/json")]
    body <- jo [("query", Str query), ("variables", vars)]
    fa <- jo [ ("method", Str "POST"), ("headers", headers)
             , ("body", body), ("ctrl", ctl) ]
    res <- rawRequest client fa

    -- Errors are read BEFORE any status check: a GraphQL parse or validation
    -- failure comes back as HTTP 400 carrying the standard { errors: [...] }
    -- body, and the raw path represents a non-2xx as ok:False with no err —
    -- so returning early on status would discard the server's own
    -- diagnostics, which are the only useful part of that response.
    ev <- getpathS res "data.errors"
    errors <- case ev of VList _ -> listItems ev; _ -> pure []
    case errors of
      [] -> pure res
      (firsterr : _) -> do
        m0 <- getStrD firsterr "message" ""
        code <- graphqlErrorCode firsterr
        e <- mkErr code ("ProjectNameSDK: graphql: " ++ (if null m0 then "graphql error" else m0))
        setp e "status" =<< getp res "status"
        root <- readIORef (clRootctx client)
        cleaned <- maybe pure cleanUtil root =<< errToValue e
        setp res "ok" (VBool False)
        setp res "err" cleaned
        setp res "graphql" ev
        pure res

-- Ungated request path shared by direct and graphql, each of which checks its
-- own allow.op token first. Separate, rather than a flag on fetchargs: a
-- caller-supplied marker would let anyone opt straight back out of the gate
-- by passing it.
rawRequest :: Client -> Value -> IO Value
rawRequest client fetchargs = do
  let u = clUtility client
  res <- try $ do
    args <- directArgs fetchargs
    def <- prepare client args
    pure (args, def)
  case res of
    Left (SdkException e) -> do ev <- errToValue e; jo [("ok", VBool False), ("err", ev)]
    Right (fa, fetchdef) -> do
      ctrl <- directCtrl fa
      root <- readIORef (clRootctx client)
      ctx <- makeContextImpl (defaultCtxSpec { csOpname = Just "direct", csCtrl = Just ctrl }) root
      recordDirect ctx fa
      url <- getStrD fetchdef "url" ""
      fetcher <- readIORef (uFetcher u)
      -- A throw, from the transport or a caller's system.fetch, leaves through
      -- the operation's catch path and is returned like a transport error.
      attempt <- try $ do
        (fetched, ferr) <- fetcher ctx url fetchdef
        case ferr of
          -- Returned rather than thrown, so cleaned here as makeError would.
          Just fe -> do ev <- cleanUtil ctx =<< errToValue fe; jo [("ok", VBool False), ("err", ev)]
          Nothing ->
            if isNoval fetched || isNullV fetched
              then do e <- mkErr "direct_no_response" "response: undefined"; ev <- errToValue e; jo [("ok", VBool False), ("err", ev)]
              else case fetched of
                VMap _ -> do
                  st <- getp fetched "status"; let status = toInt st
                  headersV <- getp fetched "headers"; headers <- case headersV of VMap _ -> pure headersV; _ -> emptyMap
                  empty <- noBody status headers
                  held <- hasBody fetched
                  jf <- getp fetched "json"
                  out <- attempted (if held && not empty && isCallable jf then callJson jf else pure VNoval)
                  unread <- isTrueV <$> getp fetched "unreadable"
                  body <- getp fetched "body"
                  binary <- isBinaryResponse VNoval =<< headerText headers "content-type"
                  stream <- isEventStream status headers
                  let served = status >= 200 && status < 300
                      record = either (const VNoval) id out
                      events = stream && either isJsonError (const True) out
                        && (case body of VStr _ -> True; _ -> False)
                      -- Bytes are not text: decoding them would invent characters.
                      text = case (binary, empty, body) of
                        (True, _, _) -> []
                        (_, True, _) -> [("text", Str "")]
                        (_, _, VStr _) -> [("text", body)]
                        _ -> []
                      fields = [ ("status", vint status), ("headers", headers)
                               , ("data", if events && isNullish record then body else record) ] ++ text
                  if empty || events || (either (const False) (const True) out && not unread)
                    then jo (("ok", VBool served) : fields)
                    else do
                      stt <- getStrD fetched "statusText" ""
                      failed <- if served then pure VNoval
                        else mkErr "request_status" ("request: " ++ show status ++ ": " ++ stt)
                      sent <- getp fetchdef "headers"
                      e <- either (bodyError ctx status headers body sent failed)
                        (const (unreadableBody ctx status headers body sent failed)) out
                      setp e "status" (vint status)
                      ev <- cleanUtil ctx =<< errToValue e
                      jo ([("ok", VBool False)] ++ fields ++ [("err", ev)])
                _ -> do e <- mkErr "direct_invalid" "invalid response type"; ev <- errToValue e; jo [("ok", VBool False), ("err", ev)]
      case attempt of
        Right out -> pure out
        Left e -> do
          cleaned <- cleanUnexpected ctx e
          case fromException cleaned of
            Just (SdkException ev) -> do ev' <- errToValue ev; jo [("ok", VBool False), ("err", ev')]
            Nothing -> throwIO cleaned

orNoval :: IO Value -> IO Value
orNoval act = either (const VNoval) id <$> attempted act

isAsyncException :: SomeException -> Bool
isAsyncException e = isJust (fromException e :: Maybe SomeAsyncException)

sdkTest :: Value -> (String -> IO Feature) -> Value -> Value -> IO Client
sdkTest config makeFeature testopts sdkopts = do
  so0 <- case sdkopts of VNoval -> emptyMap; _ -> pure sdkopts
  soC <- clone so0; sdkopts' <- case soC of VMap _ -> pure soC; _ -> emptyMap
  to0 <- case testopts of VNoval -> emptyMap; _ -> pure testopts
  toC <- clone to0; testopts' <- case toC of VMap _ -> pure toC; _ -> emptyMap
  setp testopts' "active" (VBool True)
  fresh <- emptyMap
  placeAt sdkopts' (oeKeys (optionEntry "feature") ++ ["test"]) fresh
  ks <- keysof testopts'
  forM_ ks $ \k -> placeAt sdkopts' (splitPath (featurePath "test" k)) =<< getp testopts' k
  sdk <- makeClientBase config makeFeature sdkopts'
  writeIORef (clMode sdk) "test"
  pure sdk

-- ------------------------------------------------------------------
-- generic entity (config-driven)
-- ------------------------------------------------------------------

runOpPipeline :: Context -> IO () -> IO Value
runOpPipeline ctx postDone = withLateDone ctx VNoval $ \predone ->
  runOpStages ctx predone (postDone >> doneUtil ctx)

-- An operation's stages, with PreDone on every exit, as a `finally` runs: a
-- refusal, a failed step or a throw leaves before it, so it runs late, after
-- PreUnexpected. Under `throw: false` a throw resolves to `nothing`.
withLateDone :: Context -> a -> (IORef Bool -> IO a) -> IO a
withLateDone ctx nothing body = do
  predone <- newIORef False
  r <- try (body predone)
  out <- case r of
    Right v -> pure (Right v)
    Left e -> maybe (Right nothing) Left <$> (raised ctx =<< unexpectedOnce ctx e)
  pd <- readIORef predone
  unless pd (lateDone ctx)
  either throwIO pure out

-- An error that escaped the stages fires PreUnexpected, unless makeError
-- already has; what the hook throws replaces it.
unexpectedOnce :: Context -> SomeException -> IO SomeException
unexpectedOnce ctx e
  | isAsyncException e = pure e
  | otherwise = do
      ce <- cleanUnexpected ctx e
      fired <- scratchGet ctx unexpectedFiredKey
      case fired of
        VBool True -> pure ce
        _ -> do
          case fromException ce of
            Just (SdkException ev) -> do ctrl <- readIORef (cCtrl ctx); setp ctrl "err" ev
            Nothing -> pure ()
          scratchSet ctx unexpectedFiredKey (VBool True)
          hr <- try (featureHookUtil ctx "PreUnexpected")
          case hr of
            Right () -> pure ce
            Left he -> cleanUnexpected ctx he

-- PreDone on an exit that left before it. What the hook throws leaves
-- cleaned, in place of the error already on its way out.
lateDone :: Context -> IO ()
lateDone ctx = do
  r <- try (featureHookUtil ctx "PreDone")
  either (\e -> mapM_ throwIO =<< raised ctx =<< cleanUnexpected ctx e) pure r

-- What an operation raises of a cleaned error that escaped it: the error is
-- left on `ctrl.err`, and `throw: false` raises nothing.
raised :: Context -> SomeException -> IO (Maybe SomeException)
raised ctx e
  | isAsyncException e = pure (Just e)
  | otherwise = do
      ctrl <- readIORef (cCtrl ctx)
      forM_ (fromException e) $ \(SdkException ev) -> setp ctrl "err" ev
      thr <- getp ctrl "throw"
      pure (case thr of VBool False -> Nothing; _ -> Just e)

-- An error a hook, the fetcher or a parser threw never passed through
-- makeError, whose own error and explain record are already clean.
cleanUnexpected :: Context -> SomeException -> IO SomeException
cleanUnexpected ctx e
  | isAsyncException e = pure e
  | Just (SdkException ev) <- fromException e = do
      ctrl <- readIORef (cCtrl ctx)
      made <- getp ctrl "err"
      if sameNode made ev then pure e else do
        cleanExplain ctx
        toException . SdkException <$> cleanUtil ctx ev
  | otherwise = do
      cleanExplain ctx
      m <- cleanUtil ctx (Str (displayException e))
      toException . SdkException <$> mkErr "unexpected" (vstring m)
  where
    sameNode (VMap a) (VMap b) = a == b
    sameNode _ _ = False

-- The stages, then `finish`, which hands back what the operation resolves to.
runOpStages :: Context -> IORef Bool -> IO Value -> IO Value
runOpStages ctx predone finish = do
  let fh n = featureHookUtil ctx n
      setOut k v = do out <- readIORef (cOut ctx); setp out k v
  fh "PrePoint"
  (point, e1) <- makePointUtil ctx
  case e1 of
    Just e -> makeErrorUtil ctx (Just e)
    Nothing -> do
      setOut "point" point
      fh "PreSpec"
      (spec, e2) <- makeSpecUtil ctx
      case e2 of
        Just e -> makeErrorUtil ctx (Just e)
        Nothing -> do
          setOut "spec" spec
          fh "PreRequest"
          (resp, e3) <- makeRequestUtil ctx
          case e3 of
            Just e -> makeErrorUtil ctx (Just e)
            Nothing -> do
              setOut "request" resp
              fh "PreResponse"
              (resp2, e4) <- makeResponseUtil ctx
              case e4 of
                Just e -> makeErrorUtil ctx (Just e)
                Nothing -> do
                  setOut "response" resp2
                  fh "PreResult"
                  (result, e5) <- makeResultUtil ctx
                  case e5 of
                    Just e -> makeErrorUtil ctx (Just e)
                    Nothing -> do
                      setOut "result" result
                      writeIORef predone True
                      fh "PreDone"
                      finish

-- Truncate a materialised stream when the signal fn returns true (checked
-- before each element, mirroring an async iterator's per-yield cancellation).
streamTakeUntil :: Value -> [Value] -> IO [Value]
streamTakeUntil _ [] = pure []
streamTakeUntil sig (x : xs) = do
  r <- callVfn sig VNoval
  if isTrueV r then pure [] else do rest <- streamTakeUntil sig xs; pure (x : rest)

makeEntity :: Client -> String -> Value -> IO Entity
makeEntity client name entopts = do
  entopts' <- case entopts of VMap _ -> pure entopts; _ -> emptyMap
  a <- getBool entopts' "active"
  case a of Just False -> pure (); _ -> setp entopts' "active" (VBool True)
  utility <- copyUtility (clUtility client)
  dataR <- newIORef =<< emptyMap
  matchR <- newIORef =<< emptyMap
  deletedR <- newIORef False
  entctxR <- newIORef Nothing
  let entCtx = do m <- readIORef entctxR; case m of Just c -> pure c; Nothing -> error "entity context not initialised"
      setDataFrom rv = do
        resdata <- getp rv "resdata"
        when (not (isNoval resdata) && not (isNullV resdata)) $ writeIORef dataR =<< case toMap resdata of { VMap _ -> pure resdata; _ -> emptyMap }
      setMatchFrom rv = do resmatch <- getp rv "resmatch"; case resmatch of VMap _ -> writeIORef matchR resmatch; _ -> pure ()
      mkOp opname inputKind reqval ctrl postDone = do
        ec <- entCtx
        mv <- readIORef matchR; dv <- readIORef dataR
        mC <- clone mv; dC <- clone dv
        ctrlM <- case toMap ctrl of VMap _ -> pure ctrl; _ -> emptyMap
        let base = defaultCtxSpec { csOpname = Just opname, csCtrl = Just ctrlM, csMatch = Just mC, csData = Just dC }
            cspec = if inputKind == "data" then base { csReqdata = Just reqval } else base { csReqmatch = Just reqval }
        ctx <- makeContextImpl cspec (Just ec)
        out <- runOpPipeline ctx (postDone ctx)
        leaveErr ctx ctrlM
        pure out
      -- A context copies its control, and a call under `throw: false` returns:
      -- the caller reads the error on the map it passed.
      leaveErr ctx ctrl = do
        err <- (`getp` "err") =<< readIORef (cCtrl ctx)
        unless (isNoval err) (setp ctrl "err" err)
      postLoad ctx = do rv <- readIORef (cResult ctx); case rv of VMap _ -> do { setMatchFrom rv; setDataFrom rv }; _ -> pure ()
      postList ctx = do rv <- readIORef (cResult ctx); case rv of VMap _ -> setMatchFrom rv; _ -> pure ()
      postCreate ctx = do rv <- readIORef (cResult ctx); case rv of VMap _ -> setDataFrom rv; _ -> pure ()
      postUpdate = postLoad
      -- A removed entity keeps its data but is no longer a live record.
      postRemove ctx = do
        postLoad ctx
        ok <- (`getp` "ok") =<< readIORef (cResult ctx)
        when (isTrueV ok) (writeIORef deletedR True)
  let ent = Entity
        { eName = name, eClient = client, eUtility = utility, eEntopts = entopts'
        , eData = dataR, eMatch = matchR, eEntctx = entctxR
        , eMake = do o <- clone entopts'; makeEntity client name o
        , eDataSet = \d -> writeIORef dataR =<< clone d
        , eDataGet = clone =<< readIORef dataR
        -- Ops resolve to the ENTITY (see SdkTypes). mkOp still runs the whole
        -- pipeline and throws SdkException on failure; with throwing disabled
        -- it returns the error payload, which an IO Entity cannot carry, so
        -- that path resolves to the entity too and the caller reads ctrl.err
        -- — the mechanism the no-throw mode documents anyway.
        , eLoad = \rm ctrl -> mkOp "load" "match" rm ctrl postLoad >> pure ent
        , eList = \rm ctrl -> do
            out <- mkOp "list" "match" rm ctrl postList
            -- `list` resolves to one ENTITY per record. makeResult cannot
            -- build them — it works in Value — so this does.
            case out of
              VList _ -> do
                items <- listItems out
                mapM (\entry -> do
                        e <- eMake ent
                        case entry of VMap _ -> writeIORef (eData e) entry; _ -> pure ()
                        pure e) items
              _ -> pure []
        , eCreate = \rd ctrl -> mkOp "create" "data" rd ctrl postCreate >> pure ent
        , eUpdate = \rd ctrl -> mkOp "update" "data" rd ctrl postUpdate >> pure ent
        , ePatch = \rd ctrl -> mkOp "patch" "data" rd ctrl postUpdate >> pure ent
        , eRemove = \rm ctrl -> mkOp "remove" "match" rm ctrl postRemove >> pure ent
        , eDeleted = deletedR
        , eMarkDeleted = writeIORef deletedR True
        -- Streaming operation. Runs `action` through the full pipeline and
        -- returns a lazy list of result items, so the streaming feature's
        -- incremental output is reachable (a normal op call materialises the
        -- whole result). When the streaming feature is active the result
        -- carries a stream closure and this yields from it (honouring
        -- chunkSize); otherwise it falls back to the materialised items, so
        -- stream always yields. callopts: ctrl (per-call pipeline control)
        -- and signal (a 0-arity fn -> Bool; stop when true).
        , eStream = \action args callopts -> do
            ec <- entCtx
            coV <- case toMap callopts of VMap _ -> pure callopts; _ -> emptyMap
            ctrlV <- getp coV "ctrl"
            ctrl <- case toMap ctrlV of VMap _ -> pure ctrlV; _ -> emptyMap
            setp ctrl "stream" coV
            mv <- readIORef matchR; dv <- readIORef dataR
            mC <- clone mv; dC <- clone dv
            reqmatch <- case toMap args of VMap _ -> pure args; _ -> emptyMap
            let cspec = defaultCtxSpec { csOpname = Just action, csCtrl = Just ctrl, csMatch = Just mC, csData = Just dC, csReqmatch = Just reqmatch }
            ctx <- makeContextImpl cspec (Just ec)
            -- The stream is read inside the operation's catch path: a feature's
            -- stream that fails leaves cleaned, like any other failure.
            items <- withLateDone ctx [] $ \predone -> do
              out <- runOpStages ctx predone $ do
                sf <- (`getp` "stream") =<< readIORef (cResult ctx)
                case sf of
                  -- done does not run on this path, so its record is cleaned here.
                  VFunc _ -> cleanExplain ctx >> callVfn sf VNoval
                  _ -> doneUtil ctx
              raw <- case out of
                VList _ -> listItems out
                _ -> pure [out | not (isNullish out)]
              sig <- getp coV "signal"
              case sig of
                VFunc _ -> streamTakeUntil sig raw
                _ -> pure raw
            leaveErr ctx ctrl
            pure items
        }
  root <- readIORef (clRootctx client)
  entctx <- makeContextImpl (defaultCtxSpec { csEntity = Just ent, csEntopts = Just entopts' }) root
  featureHookUtil entctx "PostConstructEntity"
  writeIORef entctxR (Just entctx)
  pure ent

-- public entity data/match accessors (fire hooks)
entityData :: Entity -> Maybe Value -> IO Value
entityData ent margs = do
  case margs of
    Just arg | not (isNoval arg) && not (isNullV arg) -> do
      c <- clone arg; m <- case toMap c of { VMap _ -> pure c; _ -> emptyMap }
      writeIORef (eData ent) m
      ec <- entCtxOf ent; featureHookUtil ec "SetData"
    _ -> pure ()
  ec <- entCtxOf ent; featureHookUtil ec "GetData"
  d <- readIORef (eData ent); clone d

entityMatch :: Entity -> Maybe Value -> IO Value
entityMatch ent margs = do
  case margs of
    Just arg | not (isNoval arg) && not (isNullV arg) -> do
      c <- clone arg; m <- case toMap c of { VMap _ -> pure c; _ -> emptyMap }
      writeIORef (eMatch ent) m
      ec <- entCtxOf ent; featureHookUtil ec "SetMatch"
    _ -> pure ()
  ec <- entCtxOf ent; featureHookUtil ec "GetMatch"
  m <- readIORef (eMatch ent); clone m

entCtxOf :: Entity -> IO Context
entCtxOf ent = do m <- readIORef (eEntctx ent); case m of Just c -> pure c; Nothing -> error "entity context not initialised"
