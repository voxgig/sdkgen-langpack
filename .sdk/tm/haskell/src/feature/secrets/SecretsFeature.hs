-- ProjectName SDK secrets feature: the API credential through a vendored
-- @voxgig/sekreto provider chain, and the access-token exchange some APIs
-- require on top of it. The go feature's contract, seam for seam.
--
-- The option the scheme binds keeps its meaning: it is the FIRST store in the
-- chain (a `memory` store named `options`), so an explicit value wins by
-- sekreto's first-hit rule. The feature wraps the transport and writes the resolved
-- credential into each request there, as prepareAuth would; nothing is
-- written back into the options.
--
-- A provider MISS lets the request go; a provider ERROR, a chain that could
-- not be built and a malformed `providers` entry refuse it. The wrapper is
-- installed before the chain is built, so an init failure fails closed.
--
-- With `exchange` on, the chain resolves a refresh token (or, under the
-- client credentials grant, `client.id` and `client.secret`) that buys the
-- access token each request carries, through the client's base transport.
-- A status in `exchange.statuses` buys another and retries once, a token
-- bought with `expires_in` is bought again a minute early, and test mode
-- buys nothing.

{-# LANGUAGE PatternSynonyms #-}
module SecretsFeature (secretsFeature, featurePlugins) where

import Control.Exception (SomeException, displayException, fromException, throwIO, toException, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Char (isDigit, isSpace, toUpper)
import Data.IORef
import Data.List (intercalate)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Numeric (showHex)

import VoxgigStruct (Value (..), pattern Str, listItems, readMap)
import SdkTypes
import SdkHelpers
import SdkRuntime
  (authDeclared, base64Encode, cleanAddUtil, cookieKeep, escurlS, fetcherUtil, getOnlyRefusal, utf8Bytes)
import SdkOption (authScheme, configOption, declaredScheme, featurePath, optionEntry, slotId, slotOption)
import SdkFeatures
  ( clientOption, defaultNowMs, featureBase, hasScheme, isAsyncException, optActive, optInt, optStr
  , orNoval, originOf, resolveLink, toOptsMap, urlOrigin )
import SdkJson (jsonRead)
import Defs (Definition)
import Provider (SekretoError (..), forced)
import Providers (ProviderSpec (..), emptyspec, specof)
import qualified Sekreto as K
import qualified Value as P
-- #SecretsPluginImports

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

-- Seconds, as the timeout feature writes it: that wrapper is above this call.
exchangeTimeout :: Double
exchangeTimeout = 30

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

-- When a bought token is renewed: a minute early, never within a second of
-- the purchase, and 0 (never) without `expires_in`.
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

-- Every value the feature resolves or buys is a secret the SDK handles.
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

-- The scheme the client authenticates with, as prepareAuth chooses it.
clientScheme :: Client -> IO Value
clientScheme cl = maybe (pure VNoval) authScheme =<< readIORef (clRootctx cl)

-- The client's scheme whether or not auth is off.
clientDeclared :: Client -> IO Value
clientDeclared cl = maybe (pure VNoval) declaredScheme =<< readIORef (clRootctx cl)

-- The option a slot of the client's scheme reads; "" where it is not a string.
slotString :: Client -> Maybe String -> IO String
slotString cl slot = do
  mroot <- readIORef (clRootctx cl)
  case mroot of
    Just root -> do
      v <- flip (slotOption root) slot =<< authScheme root
      pure (case v of Str x -> x; _ -> "")
    Nothing -> pure ""

-- A string option of the client; "" where it is not a string.
clientString :: Client -> String -> IO String
clientString cl oid = do
  v <- clientOption cl (optionEntry oid)
  pure (case v of Str s -> s; _ -> "")

-- This request's credential, as prepareAuth builds it from the scheme's
-- options, where the scheme places it: a header, the query of the URL sent,
-- or the cookie. The URL comes back, holding the token in its query where
-- the scheme places it there.
reauth :: Client -> String -> Value -> String -> IO String
reauth cl url fetchdef token = do
  headers <- getp fetchdef "headers"
  on <- authOn cl
  if not on then do
    case headers of VMap _ -> delp headers "authorization"; _ -> pure ()
    pure url
  else do
    scheme <- clientScheme cl
    kind <- getp scheme "kind"
    inV <- case scheme of VMap _ -> getpathS scheme "auth.in"; _ -> pure VNoval
    nameV <- clientOption cl (optionEntry "auth.name")
    declaredV <- maybe (pure VNoval) (`configOption` optionEntry "auth.name") =<< readIORef (clRootctx cl)
    prefixV <- clientOption cl (optionEntry "auth.prefix")
    let name = case (nameV, declaredV) of
          (Str s, _) | not (null s) -> s
          (_, Str s) | not (null s) -> s
          _ -> "Authorization"
        place = case inV of
          Str s | lower s `elem` ["query", "cookie"] -> lower s
          _ -> "header"
        pfx = case prefixV of Str s -> s; _ -> ""
    case (place, headers) of
      ("query", _) -> requery url name token
      ("cookie", VMap _) -> do
        existing <- getp headers "cookie"
        let kept = (case existing of Str s -> cookieKeep s [name]; _ -> []) ++ [name ++ "=" ++ token]
        setp headers "cookie" (Str (intercalate "; " kept))
        pure url
      (_, VMap _) -> do
        -- Under Basic the token is the user half: prepareAuth's pair.
        value <- if Str "basic" `strIs` kind
          then do
            pass <- slotString cl (Just "pass")
            let pair = base64Encode (token ++ ":" ++ pass)
            register cl pair
            pure pair
          else pure token
        setp headers (lower name) (Str (if null pfx then value else pfx ++ " " ++ value))
        pure url
      _ -> pure url
  where strIs want got = case (want, got) of (Str a, Str b) -> a == b; _ -> False

-- The URL with the credential's pair in its query, as makeUrl writes one,
-- holding the token in place of the one the API refused.
requery :: String -> String -> String -> IO String
requery url name token = do
  key <- escurlS name
  val <- escurlS token
  let (path, rest) = break (== '?') url
      pairs = if null rest then [] else splitOn '&' (drop 1 rest)
      named pair = key == takeWhile (/= '=') pair
      kept = filter (not . named) pairs
      (before, after) = splitAt (length (takeWhile (not . named) pairs)) kept
  pure (path ++ "?" ++ intercalate "&" (before ++ [key ++ "=" ++ val] ++ after))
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

  let bucket cl = trackBucket cl "secrets" (jo [("purchases", VNum 0)])

      -- RFC 6749 2.3.1: each half form-encoded before the pair is joined.
      clientpair cl = do
        cid <- readIORef clientidR
        csec <- readIORef clientsecretR
        let pair = base64Encode (formPart cid ++ ":" ++ formPart csec)
        register cl pair
        pure pair

      buy cl = do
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
                bumpNum b "purchases" 1
                pure (Right token)
              else do
                let grant = grantClient == xGrant x
                missing <- if grant
                  then do
                    cid <- readIORef clientidR
                    csec <- readIORef clientsecretR
                    pure (case [(n, o) | (v, n, o) <- [(cid, clientId, "clientid"), (csec, clientSecret, "clientsecret")], null v] of
                      ((n, o) : _) -> Just ("secrets: no client credentials: the provider chain has no '" ++ n ++
                        "', and " ++ featurePath "secrets" ("exchange." ++ o) ++ " is unset")
                      [] -> Nothing)
                  else do
                    rt <- readIORef refreshR
                    nm <- readIORef nameR
                    pure (if null rt
                      then Just ("secrets: no refresh token: the provider chain has no '" ++ nm ++
                        "', and " ++ featurePath "secrets" "exchange.refresh" ++ " is unset")
                      else Nothing)
                case missing of
                  Just m -> Left <$> refusal m
                  Nothing -> purchase cl x grant

      purchase cl x grant = do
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
        bumpNum b "purchases" 1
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

      -- A held access token is spent before one is bought.
      hold cl = do
        cred <- readIORef credR
        r <- if not (null cred) then pure Nothing else do
          given <- slotString cl Nothing
          if not (null given)
            then do writeIORef credR given; pure Nothing
            else either Just (const Nothing) <$> buy cl
        case r of
          Just e -> pure (Just e)
          Nothing -> do writeIORef settledR True; pure Nothing

      resolveonce cl sek = do
        mx <- readIORef exchangeR
        case mx of
          Just x | grantClient == xGrant x -> do
            r1 <- lookupS cl sek clientId
            case r1 of
              Left e -> pure (Just e)
              Right cid -> do
                writeIORef clientidR (fromMaybe "" cid)
                r2 <- lookupS cl sek clientSecret
                case r2 of
                  Left e -> pure (Just e)
                  Right csec -> do writeIORef clientsecretR (fromMaybe "" csec); hold cl
          _ -> do
            nm <- readIORef nameR
            r <- lookupS cl sek nm
            case (r, mx) of
              (Left e, _) -> pure (Just e)
              -- An uncached miss after a hit is a revocation: the old value
              -- stops going out.
              (Right found, Nothing) -> do
                writeIORef credR (fromMaybe "" found)
                writeIORef settledR (isJust found)
                pure Nothing
              -- A missing refresh token is not fatal: a held access token may
              -- still serve, and the API decides.
              (Right found, Just _) -> do
                writeIORef refreshR (fromMaybe "" found)
                hold cl

      -- A failed renewal leaves the held token for the API to judge.
      renew cl = do
        due <- readIORef renewatR
        now <- defaultNowMs
        when (0 /= due && now >= due) (() <$ buy cl)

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
                        tok <- if not (null current) && current /= used then pure (Right current) else buy cl
                        case tok of
                          Left _ -> pure out
                          Right token -> do
                            at <- reauth cl u f token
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
            r <- resolve cl
            case r of
              Just e -> pure (VNoval, Just e)
              Nothing -> do
                cred <- readIORef credR
                at <- if null cred then pure u else reauth cl u f cred
                mx <- readIORef exchangeR
                case mx of
                  Nothing -> inner ctx at f
                  Just x -> withrefresh x ctx at f inner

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
          -- The provider chain is asked for the credential by its option's id, which
          -- the declared scheme names with auth on or off. An API with none names none.
          named <- optStr om "name" ""
          bound <- flip slotId Nothing =<< clientDeclared cl
          let name = if null named then fromMaybe "" bound else named
          writeIORef nameR name
          cacheV <- getp om "cache"
          writeIORef cacheR (case cacheV of VBool b -> b; _ -> True)

          xopts <- getp om "exchange"
          xactive <- case xopts of VMap _ -> optActive xopts; _ -> pure False
          when xactive $ do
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

          -- The explicit values, first in the chain: the scheme's credential
          -- when the secret is the credential; `refresh` under the refresh
          -- grant; the client's pair under the client credentials grant.
          mx <- readIORef exchangeR
          seats <- case mx of
            Nothing -> do k <- slotString cl Nothing; pure [(name, k)]
            Just x | grantClient == xGrant x -> do
              cid <- getStrD xopts "clientid" ""
              csec <- getStrD xopts "clientsecret" ""
              pure [(clientId, cid), (clientSecret, csec)]
            Just _ -> do rt <- getStrD xopts "refresh" ""; pure [(name, rt)]
          given <- fmap concat $ forM [s | s@(_, v) <- seats, not (null v)] $ \(seat, value) -> do
            register cl value
            if null seat then pure [] else do
              r <- try (forced (K.envkey seat "")) :: IO (Either SomeException String)
              case r of
                Right key -> pure [(key, value)]
                Left e -> do writeIORef initerrR (Just (whyOf e)); pure []
          let memory = [emptyspec { speckind = "memory", specname = "options", specvalues = given } | not (null given)]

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
              { K.optplugins = featurePlugins, K.optproviders = memory ++ specs
              , K.optcache = cache, K.optrefuse = Just refuse }) :: IO (Either SomeException K.Sekreto)
            case built of
              Right s -> writeIORef sekR (Just s)
              Left e -> writeIORef initerrR (Just (whyOf e))

          ie2 <- readIORef initerrR
          forM_ ie2 $ \m -> do b <- bucket cl; setp b "initerr" (Str m)

  pure Feature { fName = "secrets", fVersion = "0.1.0", fActive = active, fOptions = fopts
               , fInit = initFn, fHook = \_ _ -> pure () }
