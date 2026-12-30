-- ProjectName SDK secrets feature: the API credential through a vendored
-- @voxgig/sekreto provider chain, and the access-token exchange some APIs
-- require on top of it. The go feature's contract, seam for seam.
--
-- The options the client's set binds keep their meaning: they are the FIRST
-- store in the chain (a store named `options`, holding each value under its
-- record's own name), so an explicit value wins by sekreto's first-hit rule.
-- The chain is asked once for each record the set reads. The feature wraps
-- the transport and writes each resolved credential into each request
-- there, as prepareAuth would; nothing is written back into the options.
--
-- A provider MISS lets the request go; a provider ERROR, a chain that could
-- not be built and a malformed `providers` entry refuse it. The wrapper is
-- installed before the chain is built, so an init failure fails closed.
--
-- With `exchange` on, the chain resolves a refresh token (or, under the
-- client credentials grant, `client.id` and `client.secret`) that refreshes
-- the access token each request carries, through the client's base transport.
-- A status in `exchange.statuses` refreshes it and retries once, a token
-- given with `expires_in` is refreshed again a minute early, and test mode
-- refreshes nothing.

{-# LANGUAGE PatternSynonyms #-}
module SecretsFeature (secretsFeature, featurePlugins) where

import Control.Exception (SomeException, displayException, fromException, throwIO, toException, try)
import Control.Monad (foldM, forM, forM_, join, unless, when)
import Data.Char (isDigit, isSpace, toUpper)
import Data.IORef
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Numeric (showHex)

import VoxgigStruct (Value (..), pattern Str, keysof, listItems, readMap)
import SdkTypes
import SdkHelpers
import SdkRuntime
  ( authDeclared, base64Encode, cleanAddUtil, dropCaller, dropHeaders, escurlS, fetcherUtil, findM
  , getOnlyRefusal, ownNames, partUrl, registerQuery, schemeNames, sentCookies, setCookies, utf8Bytes )
import SdkOption
  ( byId, configOption, declaredSet, featureOption, featurePath, optionEntry, optionPath, setSchemes
  , slotId )
import SdkFeatures
  ( clientOption, defaultNowMs, featureBase, hasScheme, isAsyncException, optActive, optInt, optStr
  , orNoval, originOf, resolveLink, toOptsMap, urlOrigin )
import SdkJson (jsonRead)
import Defs (Definition)
import Provider (SekretoError (..), forced)
import qualified Provider as KP
import Providers (ProviderSpec (..), emptyspec, providerplugin, specof)
import qualified Sekreto as K
import qualified Value as P
-- #SecretsPluginImports

-- The values given in code, each under its record's own name: two records
-- that meet as environment names keep a value each.
givenKind :: String
givenKind = "options"

givenPlugin :: [(String, String)] -> Definition
givenPlugin given = providerplugin givenKind $ \_ -> pure KP.Provider
  { KP.lookupsecret = \name -> pure (Map.lookup name held), KP.describe = givenKind }
  where held = Map.fromList given

-- The `def: haskell:` entries of the active plugin groups. A kind not passed
-- here is unknown to the chain, so the model's groups are the vocabulary.
featurePlugins :: [Definition]
featurePlugins =
  [
-- #SecretsPluginDefs
  ]

data Exchange = Exchange
  { xGrant    :: String
  , xPath     :: String
  , xUrl      :: String
  , xMethod   :: String
  , xRequest  :: String
  , xResponse :: String
  , xScope    :: String
  , xStatuses :: [Int]
  , xRetries  :: Int
  , xRedirect :: String
  }

grantClient, clientId, clientSecret, notAProvider :: String
grantClient = "client_credentials"
clientId = "client.id"
clientSecret = "client.secret"
notAProvider = "sekreto: not a provider or a provider spec: "

-- Milliseconds, as the timeout feature writes it: that wrapper is above this
-- call.
exchangeTimeout :: Double
exchangeTimeout = 30000

redirectMax :: Int
redirectMax = 5

refusal :: String -> IO Value
refusal = mkErr "secrets_refused"

whyOf :: SomeException -> String
whyOf e = case fromException e of
  Just (SekretoError m) -> m
  Nothing -> displayException e

statusOf :: Value -> IO Int
statusOf res = case res of
  VMap _ -> do st <- getp res "status"; pure (case st of VNum n -> truncate n; _ -> 0)
  _ -> pure 0

-- A 307 or 308 that stays on the exchange's own origin; a 301, 302 or 303
-- would drop the token from the request.
moved :: String -> String -> Value -> IO (Maybe String)
moved url cur res = do
  st <- statusOf res
  if 307 /= st && 308 /= st then pure Nothing else do
    hs <- getp res "headers"
    locV <- case hs of VMap _ -> headerCI hs "location"; _ -> pure VNoval
    case locV of
      Str loc | not (null loc) -> do
        let next = resolveLink loc cur
            full = if hasScheme next then next else originOf cur ++ next
        pure (if urlOrigin full == urlOrigin url then Just full else Nothing)
      _ -> pure Nothing

-- When a refreshed token is renewed: a minute early, never within a second of
-- the refresh, and 0 (never) without `expires_in`.
expiry :: Value -> IO Double
expiry v = do
  let secs = case v of
        VNum n -> n
        Str s -> let t = trimS s in if not (null t) && all isDigit t then read t else 0
        _ -> 0
  if not (secs > 0) then pure 0 else do
    now <- defaultNowMs
    pure (now + max 1 (secs - 60) * 1000)
  where trimS = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- application/x-www-form-urlencoded: the grant is chosen at run time, and the
-- form codec ships only with a model whose points send a form body.
formPart :: String -> String
formPart = concatMap enc . utf8Bytes
  where
    enc b
      | unreserved b = [toEnum b]
      | 32 == b = "+"
      | otherwise = '%' : pad (map toUpper (showHex b ""))
    unreserved b = (b >= 48 && b <= 57) || (b >= 65 && b <= 90) || (b >= 97 && b <= 122)
      || b `elem` [42, 45, 46, 95]
    pad h = if length h < 2 then '0' : h else h

trimEndSlashes, trimStartSlashes :: String -> String
trimEndSlashes = reverse . dropWhile ('/' ==) . reverse
trimStartSlashes = dropWhile ('/' ==)

-- A `providers` entry that is not a spec, for the refusal. Never a credential.
render :: Value -> IO String
render v = case v of
  Str s -> pure s
  VNum n -> pure (numToStr n)
  VBool b -> pure (if b then "true" else "false")
  VNull -> pure "null"
  VNoval -> pure "undefined"
  _ -> jsonifyCompact v

toPlugin :: Value -> IO P.Value
toPlugin v = case v of
  VBool b -> pure (P.VBool b)
  VNum n -> pure (P.VNum n)
  Str s -> pure (P.VStr s)
  VList r -> P.VList <$> (mapM toPlugin =<< readIORef r)
  VMap r -> P.VMap <$> (mapM (\(k, x) -> (,) k <$> toPlugin x) =<< readMap r)
  _ -> pure P.VNull

responseBody :: Value -> IO Value
responseBody res = case res of
  VMap _ -> do
    jf <- getp res "json"
    case jf of
      VFunc _ -> orNoval (callJson jf)
      _ -> do
        b <- getp res "body"
        case b of
          VStr t -> orNoval (jsonRead t)
          _ -> pure b
  _ -> pure VNoval

-- Every value the feature resolves or refreshes is a secret the SDK handles.
register :: Client -> String -> IO ()
register cl s = unless (null s) $ do
  mroot <- readIORef (clRootctx cl)
  forM_ mroot (\root -> cleanAddUtil root (Str s))

-- prepareAuth's decision: auth the config declares, not switched off by the caller.
authOn :: Client -> IO Bool
authOn cl = do
  declared <- maybe (pure False) authDeclared =<< readIORef (clRootctx cl)
  a <- clientOption cl (optionEntry "auth.active")
  pure (declared && case a of VBool False -> False; _ -> True)

-- The client's set, as prepareAuth reads it, whether or not auth is off.
clientSet :: Client -> IO Value
clientSet cl = maybe (pure VNoval) declaredSet =<< readIORef (clRootctx cl)

-- An option of the client by its record's id; "" where it is not a string.
idString :: Client -> Maybe String -> IO String
idString cl mid = case mid of
  Nothing -> pure ""
  Just oid -> do
    v <- clientOption cl (optionEntry oid)
    pure (case v of Str s -> s; _ -> "")

schemeName :: Value -> IO String
schemeName scheme = case scheme of VMap _ -> vstring <$> getp scheme "name"; _ -> pure ""

-- The scheme that refreshes its token through this feature.
refreshesToken :: Value -> IO Bool
refreshesToken scheme = case scheme of
  VMap _ -> (\f -> "secrets" == vstring f) <$> getp scheme "feature"
  _ -> pure False

-- The records of the scheme the exchange refreshes for: none where it
-- refreshes none.
refresherSlot :: Value -> String -> IO (Maybe String)
refresherSlot target key = do
  refreshes <- refreshesToken target
  if not refreshes then pure Nothing else do
    v <- getpathS target ("slot." ++ key)
    pure (case v of Str s -> Just s; _ -> Nothing)

-- Where the caller sets a record, else the feature's own option.
recordPath :: Maybe String -> String -> String
recordPath mid key = case mid of
  Just oid | Map.member oid byId -> optionPath oid
  _ -> featurePath "secrets" key

-- A string option of the client; "" where it is not a string.
clientString :: Client -> String -> IO String
clientString cl oid = do
  v <- clientOption cl (optionEntry oid)
  pure (case v of Str s -> s; _ -> "")

-- A scheme's credential on this request, as prepareAuth builds it, where the
-- scheme places it: a header, the query of the URL sent, or the cookie. The
-- URL comes back, holding the token in its query where the scheme places it
-- there. A set of one scheme takes the client's auth.name and auth.prefix, a
-- set of several its declared ones; under Basic `pass` is the other half. With
-- auth off it touches nothing.
reauth :: Client -> Bool -> String -> Value -> String -> Value -> String -> IO String
reauth cl lone pass scheme url fetchdef token = do
  headers <- getp fetchdef "headers"
  on <- authOn cl
  if not on then pure url
  else do
    kind <- getp scheme "kind"
    inV <- case scheme of VMap _ -> getpathS scheme "auth.in"; _ -> pure VNoval
    declaredV <- case scheme of VMap _ -> getpathS scheme "auth.name"; _ -> pure VNoval
    nameV <- if lone then clientOption cl (optionEntry "auth.name") else pure VNoval
    prefixV <- if lone then clientOption cl (optionEntry "auth.prefix")
      else case scheme of VMap _ -> getpathS scheme "auth.prefix"; _ -> pure VNoval
    let name = case (nameV, declaredV) of
          (Str s, _) | not (null s) -> s
          (_, Str s) | not (null s) -> s
          _ -> "Authorization"
        place = case inV of
          Str s | lower s `elem` ["query", "cookie"] -> lower s
          _ -> "header"
        pfx = case prefixV of Str s -> s; _ -> ""
    case (place, headers) of
      ("query", _) -> requery url name (Just token)
      ("cookie", VMap _) -> do
        cookies <- sentCookies headers [name]
        setCookies headers (cookies ++ [name ++ "=" ++ token])
        pure url
      (_, VMap _) -> do
        value <- if Str "basic" `strIs` kind
          then do
            let pair = base64Encode (token ++ ":" ++ pass)
            register cl pair
            pure pair
          else pure token
        dropHeaders headers [lower name]
        setp headers (lower name) (Str (if null pfx then value else pfx ++ " " ++ value))
        pure url
      _ -> pure url
  where strIs want got = case (want, got) of (Str a, Str b) -> a == b; _ -> False

-- The URL with the credential's pair in its query, as makeUrl writes one,
-- holding the token in place of what stood there, or with no token no pair.
requery :: String -> String -> Maybe String -> IO String
requery url name token = do
  key <- escurlS name
  vals <- mapM escurlS (maybe [] pure token)
  let (base, query, fragment) = partUrl url
      pairs = if length query < 2 then [] else splitOn '&' (drop 1 query)
      named pair = key == takeWhile (/= '=') pair
      kept = filter (not . named) pairs
      (before, after) = splitAt (length (takeWhile (not . named) pairs)) kept
      written = before ++ [key ++ "=" ++ val | val <- vals] ++ after
  pure (if isNothing token && not (any named pairs) then url
        else base ++ (if null written then "" else "?" ++ intercalate "&" written) ++ fragment)
  where
    splitOn c str = case break (== c) str of
      (a, []) -> [a]
      (a, _ : more) -> a : splitOn c more

spent :: Exchange -> Value -> IO Bool
spent x res = do st <- statusOf res; pure (st `elem` xStatuses x)

secretsFeature :: IO Feature
secretsFeature = do
  (active, fopts) <- featureBase
  initerrR <- newIORef (Nothing :: Maybe String)
  sekR <- newIORef (Nothing :: Maybe K.Sekreto)
  -- Held here and written per request, never into the options.
  credR <- newIORef ""
  -- A success stands while caching is on; a failure or a miss never settles.
  settledR <- newIORef False
  refreshR <- newIORef ""
  clientidR <- newIORef ""
  clientsecretR <- newIORef ""
  renewatR <- newIORef (0 :: Double)
  exchangeR <- newIORef (Nothing :: Maybe Exchange)
  nameR <- newIORef ""
  cacheR <- newIORef True
  -- The client's set, each scheme placed where prepareAuth places it. A
  -- refreshed token goes to the scheme that refreshes its token, else to the
  -- set's first that sends a credential.
  schemesR <- newIORef ([] :: [Value])
  targetR <- newIORef VNoval
  loneR <- newIORef True
  tokenidR <- newIORef (Nothing :: Maybe String)
  -- Each record the chain is asked for, by id, with the name it is asked by;
  -- those a scheme sends as its credential; and what the chain resolved.
  namesR <- newIORef ([] :: [(String, String)])
  sendsR <- newIORef ([] :: [String])
  heldR <- newIORef (Map.empty :: Map.Map String (Maybe String))
  refreshnameR <- newIORef ""
  clientnamesR <- newIORef (clientId, clientSecret)

  let bucket cl = trackBucket cl "secrets" (jo [("refreshes", VNum 0)])

      -- What the chain resolved for a record, else the option.
      heldString cl mid = do
        held <- readIORef heldR
        case join (flip Map.lookup held =<< mid) of
          Just v -> pure v
          Nothing -> idString cl mid

      -- A scheme's credential, placed as prepareAuth places it.
      placeAs cl scheme u f token = do
        lone <- readIORef loneR
        pass <- heldString cl =<< slotId scheme (Just "pass")
        reauth cl lone pass scheme u f token

      -- RFC 6749 2.3.1: each half form-encoded before the pair is joined.
      clientpair cl = do
        cid <- readIORef clientidR
        csec <- readIORef clientsecretR
        let pair = base64Encode (formPart cid ++ ":" ++ formPart csec)
        register cl pair
        pure pair

      refreshNow cl = do
        mx <- readIORef exchangeR
        case mx of
          Nothing -> Left <$> refusal "secrets: exchange is not active"
          Just x -> do
            mode <- readIORef (clMode cl)
            if "live" /= mode
              then do
                let token = "test-" ++ xResponse x
                writeIORef credR token
                register cl token
                b <- bucket cl
                bumpNum b "refreshes" 1
                pure (Right token)
              else do
                let grant = grantClient == xGrant x
                -- Each named by the option the caller sets it with.
                target <- readIORef targetR
                missing <- if grant
                  then do
                    cid <- readIORef clientidR
                    csec <- readIORef clientsecretR
                    (idName, secName) <- readIORef clientnamesR
                    sid <- refresherSlot target "id"
                    ssec <- refresherSlot target "secret"
                    pure (case [(n, at) | (v, n, at) <- [ (cid, idName, recordPath sid "exchange.clientid")
                                                        , (csec, secName, recordPath ssec "exchange.clientsecret") ], null v] of
                      ((n, at) : _) -> Just ("secrets: no client credentials: the provider chain has no '" ++ n ++
                        "', and " ++ at ++ " is unset")
                      [] -> Nothing)
                  else do
                    rt <- readIORef refreshR
                    nm <- readIORef nameR
                    rn <- readIORef refreshnameR
                    srefresh <- refresherSlot target "refresh"
                    pure (if null rt
                      then Just ("secrets: no refresh token: the provider chain has no '" ++ rn ++
                        (if not (null nm) && nm /= rn then "' or '" ++ nm else "") ++
                        "', and " ++ recordPath srefresh "exchange.refresh" ++ " is unset")
                      else Nothing)
                case missing of
                  Just m -> Left <$> refusal m
                  Nothing -> refreshOnce cl x grant

      refreshOnce cl x grant = do
        userBase <- clientString cl "base"
        base <- if not (null userBase) then pure userBase else do
          mroot <- readIORef (clRootctx cl)
          co <- maybe (pure VNoval) (`configOption` optionEntry "base") mroot
          pure (case co of Str s -> s; _ -> "")
        let url = if not (null (xUrl x)) then xUrl x
                  else trimEndSlashes base ++ "/" ++ trimStartSlashes (xPath x)
        headers <- if grant
          then do
            pair <- clientpair cl
            jo [ ("content-type", Str "application/x-www-form-urlencoded")
               , ("authorization", Str ("Basic " ++ pair)) ]
          else jo [("content-type", Str "application/json")]
        -- Serialised from a map, never concatenated: a token carrying a quote
        -- arrives as that value.
        body <- if grant
          then pure (Str ("grant_type=" ++ grantClient ++
            (if null (xScope x) then "" else "&scope=" ++ formPart (xScope x))))
          else do
            rt <- readIORef refreshR
            m <- jo [(xRequest x, Str rt)]
            Str <$> jsonifyCompact m
        fetchdef <- jo [ ("url", Str url), ("method", Str (xMethod x)), ("headers", headers)
                       , ("body", body), ("redirect", Str "manual")
                       , ("timeout", VNum exchangeTimeout) ]
        b <- bucket cl
        bumpNum b "refreshes" 1
        mroot <- readIORef (clRootctx cl)
        case mroot of
          Nothing -> Left <$> refusal ("secrets: no client to send the exchange from " ++ url)
          Just root -> do
            let send u = do setp fetchdef "url" (Str u); fetcherUtil root u fetchdef
                follow cur out n
                  | n >= redirectMax = pure out
                  | otherwise = case out of
                      (_, Just _) -> pure out
                      (res, Nothing) -> do
                        next <- moved url cur res
                        case next of
                          Nothing -> pure out
                          Just nxt -> do out' <- send nxt; follow nxt out' (n + 1)
            first <- send url
            out <- if "same-origin" == xRedirect x then follow url first (0 :: Int) else pure first
            case out of
              (_, Just e) -> pure (Left e)
              (res, Nothing) -> do
                st <- statusOf res
                if st < 200 || st >= 300
                  then Left <$> refusal ("secrets: token exchange failed: " ++ show st ++ " from " ++ url)
                  else do
                    parsed <- responseBody res
                    tokV <- case parsed of VMap _ -> getp parsed (xResponse x); _ -> pure VNoval
                    case tokV of
                      Str token | not (null token) -> do
                        writeIORef credR token
                        register cl token
                        expV <- getp parsed "expires_in"
                        writeIORef renewatR =<< expiry expV
                        pure (Right token)
                      _ -> Left <$> refusal ("secrets: token exchange returned no '" ++ xResponse x ++
                        "' field from " ++ url)

      -- The value or a miss; a provider's error, or a GET-only refusal kept as
      -- the guard's own error.
      lookupS cl sek name = do
        r <- try (K.tryget sek name >>= traverse forced) :: IO (Either SomeException (Maybe String))
        case r of
          Right found -> do forM_ found (register cl); pure (Right found)
          Left e
            | isAsyncException e -> throwIO e
            | Just (SdkException ev) <- fromException e -> pure (Left ev)
            | otherwise -> Left <$> refusal (whyOf e)

      -- A held access token is used before one is refreshed. The resolution
      -- settles only where every credential the set sends was found.
      hold cl hit = do
        cred <- readIORef credR
        r <- if not (null cred) then pure Nothing else do
          given <- idString cl =<< readIORef tokenidR
          if not (null given)
            then do writeIORef credR given; pure Nothing
            else either Just (const Nothing) <$> refreshNow cl
        case r of
          Just e -> pure (Just e)
          Nothing -> do writeIORef settledR hit; pure Nothing

      resolveonce cl sek = do
        -- Each record the set reads, once; a credential each scheme sends
        -- decides the hit.
        names <- readIORef namesR
        sends <- readIORef sendsR
        asked <- foldM (\acc (oid, nm) -> case acc of
            Left e -> pure (Left e)
            Right hit -> do
              r <- lookupS cl sek nm
              case r of
                Left e -> pure (Left e)
                Right found -> do
                  modifyIORef heldR (Map.insert oid found)
                  pure (Right (hit && not (oid `elem` sends && isNothing found))))
          (Right True) names
        mx <- readIORef exchangeR
        case (asked, mx) of
          (Left e, _) -> pure (Just e)
          (Right hit, Just x) | grantClient == xGrant x -> do
            (idName, secName) <- readIORef clientnamesR
            r1 <- lookupS cl sek idName
            case r1 of
              Left e -> pure (Just e)
              Right cid -> do
                writeIORef clientidR (fromMaybe "" cid)
                r2 <- lookupS cl sek secName
                case r2 of
                  Left e -> pure (Just e)
                  Right csec -> do writeIORef clientsecretR (fromMaybe "" csec); hold cl hit
          -- An uncached miss after a hit is a revocation: the old value stops
          -- going out.
          (Right hit, Nothing) -> do
            tokenid <- readIORef tokenidR
            held <- readIORef heldR
            writeIORef credR (fromMaybe "" (join (flip Map.lookup held =<< tokenid)))
            writeIORef settledR hit
            pure Nothing
          -- A refresh token is asked for by its record's id, else by the
          -- credential's name. A missing one is not fatal: a held access
          -- token may still serve, and the API decides.
          (Right hit, Just _) -> do
            rn <- readIORef refreshnameR
            nm <- readIORef nameR
            r <- lookupS cl sek rn
            found <- case r of
              Right Nothing | not (null nm) && nm /= rn -> lookupS cl sek nm
              _ -> pure r
            case found of
              Left e -> pure (Just e)
              Right f -> do
                writeIORef refreshR (fromMaybe "" f)
                hold cl hit

      -- A failed renewal leaves the held token for the API to judge.
      renew cl = do
        due <- readIORef renewatR
        now <- defaultNowMs
        when (0 /= due && now >= due) (() <$ refreshNow cl)

      resolve cl = do
        msek <- readIORef sekR
        on <- authOn cl
        case msek of
          Just sek | on -> do
            cache <- readIORef cacheR
            settled <- readIORef settledR
            r <- if cache && settled then pure Nothing else resolveonce cl sek
            case r of
              Just e -> pure (Just e)
              Nothing -> do renew cl; pure Nothing
          _ -> pure Nothing

      -- Whether what a call passes itself holds a scheme's credential.
      owns ctx own scheme = case scheme of
        VMap _ -> do
          lone <- readIORef loneR
          any (`elem` own) <$> schemeNames ctx [scheme] lone
        _ -> pure False

      -- Writes what the chain resolved where prepareAuth places each scheme's
      -- credential, over what the caller set under a scheme's name and beside
      -- the call's own. The hmac feature reads a signing scheme's records itself.
      place cl ctx own u f = do
        signing <- isTrueV <$> featureOption ctx "hmac" "active"
        cred <- readIORef credR
        held <- readIORef heldR
        schemes <- readIORef schemesR
        targetName <- schemeName =<< readIORef targetR
        (sends, lacking) <- foldM (\(ss, lk) scheme -> do
            kind <- vstring <$> getp scheme "kind"
            sname <- schemeName scheme
            sid <- slotId scheme Nothing
            mine <- owns ctx own scheme
            let signs = "hmac" == kind
                token | signs = ""
                      | sname == targetName = cred
                      | otherwise = fromMaybe "" (join (flip Map.lookup held =<< sid))
            pure (if (signs && signing) || mine then (ss, lk)
                  else if null token then (ss, lk ++ [scheme])
                  else (ss ++ [(scheme, token)], lk)))
          ([], []) schemes
        headers <- getp f "headers"
        on <- authOn cl
        gone <- if on && not (null sends) then dropCaller ctx headers own lacking else pure []
        bare <- foldM (\url name -> requery url name Nothing) u gone
        foldM (\url (scheme, token) -> placeAs cl scheme url f token) bare sends

      -- Under `auth: null` a refusal is not an expired token, and a retry
      -- would send the credential the caller suppressed.
      withrefresh x ctx u f inner = do
        cl <- cc ctx
        on <- authOn cl
        if not on then inner ctx u f else do
          let loop attempt out used
                | attempt >= xRetries x = pure out
                | otherwise = case out of
                    (_, Just _) -> pure out
                    (res, Nothing) -> do
                      isSpent <- spent x res
                      if not isSpent then pure out else do
                        current <- readIORef credR
                        tok <- if not (null current) && current /= used then pure (Right current) else refreshNow cl
                        case tok of
                          Left _ -> pure out
                          Right token -> do
                            target <- readIORef targetR
                            at <- placeAs cl target u f token
                            out' <- inner ctx at f
                            loop (attempt + 1) out' token
          used0 <- readIORef credR
          first <- inner ctx u f
          loop (0 :: Int) first used0

      transport ctx u f inner = do
        ie <- readIORef initerrR
        case ie of
          Just msg -> do e <- refusal msg; pure (VNoval, Just e)
          Nothing -> do
            cl <- cc ctx
            own <- ownNames ctx
            lone <- readIORef loneR
            owned <- owns ctx own =<< readIORef targetR
            -- A call that passes the client's one credential itself needs none
            -- resolved or refreshed.
            if lone && owned then registerQuery ctx (Str u) VNoval >> inner ctx u f else do
              r <- resolve cl
              case r of
                Just e -> pure (VNoval, Just e)
                Nothing -> do
                  at <- place cl ctx own u f
                  registerQuery ctx (Str at) VNoval
                  mx <- readIORef exchangeR
                  case mx of
                    -- A refusal of the call's own credential is not one of an
                    -- expired token.
                    Just x | not owned -> withrefresh x ctx at f inner
                    _ -> inner ctx at f

      refuse method url = do
        fd <- jo [("method", Str method)]
        r <- getOnlyRefusal url fd
        pure (toException . SdkException <$> r)

      initFn ctx opts = do
        a <- optActive opts
        writeIORef active a
        when a $ do
          cl <- cc ctx
          om <- toOptsMap opts
          schemes <- setSchemes =<< clientSet cl
          target <- maybe (fromMaybe VNoval <$> findM (\sc -> (\k -> "hmac" /= vstring k) <$> getp sc "kind") schemes)
            pure =<< findM refreshesToken schemes
          let lone = 1 == length schemes
          tokenid <- slotId target Nothing
          writeIORef schemesR schemes
          writeIORef targetR target
          writeIORef loneR lone
          writeIORef tokenidR tokenid
          -- The provider chain is asked for each credential by its option's
          -- id, or for the one of a set of one scheme by the name the caller
          -- gives, with auth on or off. An API with none names none.
          namedS <- optStr om "name" ""
          let named = if null namedS then Nothing else Just namedS
              nameOf scheme oid = do
                sid <- slotId scheme Nothing
                pure (case named of Just n | lone && Just oid == sid -> n; _ -> oid)
          secretname <- case (target, tokenid) of
            (VMap _, Just tid) -> nameOf target tid
            _ -> pure (fromMaybe "" named)
          writeIORef nameR secretname
          -- A refresh token is asked for by its record's id, else the credential's name.
          refreshid <- refresherSlot target "refresh"
          writeIORef refreshnameR (case (refreshid, named) of
            (Just _, Just n) | lone -> n
            (Just rid, _) -> rid
            _ -> secretname)
          cacheV <- getp om "cache"
          writeIORef cacheR (case cacheV of VBool b -> b; _ -> True)

          xopts <- getp om "exchange"
          xactive <- case xopts of VMap _ -> optActive xopts; _ -> pure False
          -- A set with no scheme to place a refreshed token refreshes none.
          when (xactive && case target of VMap _ -> True; _ -> False) $ do
            grant <- getStrD xopts "grant" ""
            path <- optStr xopts "path" "auth/token"
            url <- optStr xopts "url" ""
            method <- optStr xopts "method" "POST"
            request <- optStr xopts "request" "refresh_token"
            response <- optStr xopts "response" "access_token"
            scope <- optStr xopts "scope" ""
            stV <- getp xopts "statuses"
            statuses <- case stV of
              VList _ -> do
                its <- listItems stV
                let ns = [truncate n | VNum n <- its]
                pure (if null ns then [401] else ns)
              _ -> pure [401]
            retries <- optInt xopts "retries" 1
            redirect <- getStrD xopts "redirect" ""
            writeIORef exchangeR (Just Exchange
              { xGrant = if grantClient == grant then grantClient else "refresh_token"
              , xPath = path, xUrl = url, xMethod = method, xRequest = request
              , xResponse = response, xScope = scope, xStatuses = statuses
              , xRetries = max 0 retries
              , xRedirect = if "same-origin" == redirect then "same-origin" else "refuse" })

          -- The explicit values, first in the chain. A scheme that refreshes
          -- its token is asked for that token alone, and with the exchange on,
          -- the seat belongs to what refreshes it.
          mx <- readIORef exchangeR
          targetName <- schemeName target
          schemeSeats <- fmap concat $ forM schemes $ \scheme -> do
            sname <- schemeName scheme
            if isJust mx && sname == targetName then pure [] else do
              refreshes <- refreshesToken scheme
              sid <- slotId scheme Nothing
              ids <- if refreshes then pure (maybe [] pure sid) else do
                slot <- getp scheme "slot"
                case slot of
                  VMap _ -> do ks <- keysof slot; vs <- mapM (getp slot) ks; pure [i | Str i <- vs]
                  _ -> pure []
              fmap concat $ forM ids $ \oid -> do
                known <- lookup oid <$> readIORef namesR
                if isJust known then pure [] else do
                  nm <- nameOf scheme oid
                  modifyIORef namesR (++ [(oid, nm)])
                  when (Just oid == sid) (modifyIORef sendsR (++ [oid]))
                  v <- idString cl (Just oid)
                  pure [(nm, v)]
          -- The exchange reads the records of the scheme it refreshes for,
          -- where the set has one, else the feature's own options.
          exchangeSeats <- case mx of
            Just x | grantClient == xGrant x -> do
              sid <- refresherSlot target "id"
              ssec <- refresherSlot target "secret"
              sscope <- refresherSlot target "scope"
              let names = (fromMaybe clientId sid, fromMaybe clientSecret ssec)
              writeIORef clientnamesR names
              cid <- maybe (getStrD xopts "clientid" "") (idString cl . Just) sid
              csec <- maybe (getStrD xopts "clientsecret" "") (idString cl . Just) ssec
              forM_ sscope $ \sc -> do
                scope <- idString cl (Just sc)
                writeIORef exchangeR (Just x { xScope = scope })
              pure [(fst names, cid), (snd names, csec)]
            Just _ -> do
              srefresh <- refresherSlot target "refresh"
              rt <- maybe (getStrD xopts "refresh" "") (idString cl . Just) srefresh
              rn <- readIORef refreshnameR
              pure [(rn, rt)]
            Nothing -> pure []
          let seats = schemeSeats ++ exchangeSeats
          given <- fmap concat $ forM [s | s@(_, v) <- seats, not (null v)] $ \(seat, value) -> do
            register cl value
            pure [(seat, value) | not (null seat)]
          let givenSpecs = [emptyspec { speckind = givenKind } | not (null given)]

          -- Every entry must be a spec map. Anything else is refused, never
          -- dropped: a shorter chain sends unauthenticated requests.
          provV <- getp om "providers"
          specs <- case provV of
            VList _ -> do
              its <- listItems provV
              fmap concat $ forM its $ \p -> case p of
                VMap _ -> do pv <- toPlugin p; pure [specof pv]
                other -> do m <- render other; writeIORef initerrR (Just (notAProvider ++ m)); pure []
            VNoval -> pure []
            other -> do m <- render other; writeIORef initerrR (Just (notAProvider ++ m)); pure []

          u <- cu ctx
          inner <- readIORef (uFetcher u)
          writeIORef (uFetcher u) (\c ur f -> transport c ur f inner)

          ie <- readIORef initerrR
          when (isNothing ie) $ do
            cache <- readIORef cacheR
            built <- try (K.sekreto K.emptyoptions
              { K.optplugins = givenPlugin given : featurePlugins, K.optproviders = givenSpecs ++ specs
              , K.optcache = cache, K.optrefuse = Just refuse }) :: IO (Either SomeException K.Sekreto)
            case built of
              Right s -> writeIORef sekR (Just s)
              Left e -> writeIORef initerrR (Just (whyOf e))

          ie2 <- readIORef initerrR
          forM_ ie2 $ \m -> do b <- bucket cl; setp b "initerr" (Str m)

  pure Feature { fName = "secrets", fVersion = "0.1.0", fActive = active, fOptions = fopts
               , fInit = initFn, fHook = \_ _ -> pure () }
