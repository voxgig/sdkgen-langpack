
import {
  cmp,
  each,
  Folder,
  File,
  Content,
  entityCollection,
  fact,
} from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { hsString, hsVarName, testGroups } from './utility_haskell'


// The canary sweep (port of the ts TestClean component): canaries in every
// credential slot, every diagnostic feature capturing into a sink, a real
// operation through every outcome, and every emitted string searched for the
// canaries and their encoded forms. The client has no reflection, so the
// candidate operations are listed at generation time.
const TestClean = cmp(function TestClean(props: any) {
  const { model } = props.ctx$
  const { target } = props

  const authFact = fact(model.main[KIT], 'auth')
  const auth = {
    suppressed: authFact.suppressed,
    where: authFact.in,
    name: 'header' === authFact.in ? authFact.name.toLowerCase() : authFact.name,
    basic: authFact.basic,
  }

  const rank: Record<string, number> = { list: 0, load: 1 }
  const opsOf = (ent: any): string[] => {
    const fn = hsVarName(ent.name)
    return Object.keys(ent.op || {})
      .filter((op) => ['list', 'load', 'create', 'update', 'patch', 'remove'].includes(op))
      .sort((a, b) => (rank[a] ?? 2) - (rank[b] ?? 2))
      .map((op) => {
        const call = 'list' === op
          ? `es <- eList ent m ctrl; pure (vint (length es))`
          : `en <- e${op.charAt(0).toUpperCase() + op.slice(1)} ent m ctrl; eDataGet en`
        const params = pointParams(ent.op[op]).map((p) => hsString(p)).join(', ')
        return `( "${ent.name}.${op}", [${params}]\n` +
          `    , (\\sdk m ctrl -> do ent <- C.${fn} sdk VNoval; ${call})\n` +
          `    , (\\sdk m co -> do ent <- C.${fn} sdk VNoval; eStream ent "${op}" m co) )`
      })
  }

  const parts = testGroups<string[]>(each(entityCollection(model))
    .filter((e: any) => false !== e.active)
    .map(opsOf))
    .map((group) => ([] as string[]).concat(...group))

  if (0 < parts.length) {
    Folder({ name: 'TClean' }, () => {
      parts.forEach((ops, i) => {
        File({ name: 'Ops' + (i + 1) + '.' + target.ext }, () => Content(opsModule(i + 1, ops)))
      })
    })
  }

  File({ name: 'TClean.' + target.ext }, () => Content(render(auth, parts.length)))
})


// The operations of a group of entities, for the sweep to call.
function opsModule(n: number, ops: string[]): string {
  return `-- Generated: the operations of a group of entities, for TClean's sweep.
module TClean.Ops${n} (ops) where

import VoxgigStruct (Value (..), vint)
import SdkTypes
import qualified SdkClient as C

ops :: [(String, [String], Client -> Value -> Value -> IO Value, Client -> Value -> Value -> IO [Value])]
ops =
${0 === ops.length ? '  []' : '  [ ' + ops.join('\n  , ') + '\n  ]'}
`
}


// Every path parameter an operation's points declare, as the generated
// config carries them (point.args.params[].name).
function pointParams(op: any): string[] {
  const vals = (x: any): any[] => null == x ? [] : Array.isArray(x) ? x : Object.values(x)
  const names: string[] = []
  for (const pt of vals(op?.points)) {
    if (null == pt || false === pt.a) continue
    for (const p of vals(pt.g?.params)) {
      if (null != p && false !== p.a && 'string' === typeof p.n && !names.includes(p.n)) {
        names.push(p.n)
      }
    }
  }
  return names
}


function render(
  auth: { suppressed: boolean, where: string, name: string, basic: boolean },
  parts: number,
): string {
  const groups = Array.from({ length: parts }, (_, i) => 'TClean.Ops' + (i + 1))
  return `-- Generated secret-redaction sweep. Every credential slot holds a canary,
-- every diagnostic feature this SDK generates captures into a sink, a real
-- operation runs through every outcome, and every string that leaves the SDK
-- is searched for the canaries and their encoded forms. The second action
-- switches clean off and requires the canary to show, so a sweep that cannot
-- see a leak fails rather than passing. A body of bytes and a response of
-- bytes are swept the same way.
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}

module TClean (tests) where

import Control.Exception (SomeException, displayException, fromException, try)
import Control.Monad (filterM, forM, forM_, when)
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.Either (isLeft)
import Data.IORef
import Data.List (intercalate, isInfixOf, isSuffixOf, nub)
import Data.Maybe (isJust)
import Numeric (showHex)

import VoxgigStruct (Value (..), pattern Str, emptyMap, isNoval, keysof, listItems, ismap, stringify, vint)
import SdkTypes
import SdkHelpers
import SdkRuntime (base64Encode, escurlS, contextToValue, utf8Bytes)
import SdkOption (optionEntries, splitPath, walkKeys)
import qualified SdkClient as C
import qualified SdkFeatures as F
import Testutil hiding (signs)
${groups.map((g) => 'import qualified ' + g + '\n').join('')}
-- Generated: the credential's wire placement is fixed when the SDK is built.
authSuppressed :: Bool
authSuppressed = ${auth.suppressed ? 'True' : 'False'}

authWhere, authName :: String
authWhere = ${hsString(auth.where ?? 'header')}
authName = ${hsString(auth.name ?? '')}

canaryApikey, canarySecret, canaryHeader, canaryValue, mask :: String
canaryApikey = "CANARY-APIKEY-k9x2m7q4p1"
canarySecret = "CANARY-SECRET-w3e8r5t2y6"
canaryHeader = "CANARY-HEADER-z1x4c7v0b3"
canaryValue = "CANARY-VALUE-n5m8b2v9c4"
mask = "[redacted]"

-- The credential as HTTP Basic sends it.
basicPair :: String
basicPair = base64Encode (canaryApikey ++ ":" ++ canarySecret)

-- The scheme a client takes where nothing chooses one.
plainScheme :: IO Value
plainScheme = schemeOf =<< emptyMap

-- The values a sweep's client registers. Where the client takes no
-- credential, nothing else registers the credential canary the scenarios quote.
cleanValues :: IO Value
cleanValues = do
  keys <- setIds =<< setOf =<< emptyMap
  ja (map Str (canaryValue : [canaryApikey | null keys]))

-- A signing scheme places no credential in the request: its signature is
-- written on the transport's own copy, which no diagnostic reads.
signs :: IO Bool
signs = do
  given <- credentialOf Nothing (Str canaryApikey) (Str canarySecret)
  kinds <- mapM (\\s -> vstring <$> getp s "kind") =<< setSchemesOf =<< setOf given
  pure (not (null kinds) && all ("hmac" ==) kinds)

-- A live client of a set that signs is refused where the project requires
-- its credential, since this SDK has no hmac feature: its options are pinned
-- to a set placing one, where the SDK declares one.
sweepable :: Value -> IO Value
sweepable opts = do
  placed <- atPath opts
  refused <- refusedUnsigned placed
  if not refused then pure opts else maybe (pure opts) atHome =<< keyed placed placingKinds

-- Every other credential record holds a canary of its own, which the client
-- registers by the record's secret flag, wherever the model moves it.
records :: IO [(String, String)]
records = do
  filled <- credentialOf Nothing (Str canaryApikey) (Str canarySecret)
  others <- filterM (\\e -> isNoval <$> walkKeys filled (splitPath (settingPath (oeId e))))
    [e | e <- optionEntries, oeActive e, oeSecret e]
  pure [ (oeId e, "CANARY-RECORD" ++ show i ++ "-" ++ filter isAlphaNum (oeId e) ++ "-q7w3e1")
       | (i, e) <- zip [0 :: Int ..] others ]

-- Every form a canary can travel in.
forms :: IO [String]
forms = do
  recs <- records
  encs <- forM ([canaryApikey, canarySecret, canaryHeader, canaryValue] ++ map snd recs) $ \\v -> do
    pe <- escurlS v
    pure [v, base64Encode v, pe]
  pure (concat encs ++ [basicPair])

type Sinks = IORef [(String, String)]

push :: Sinks -> String -> String -> IO ()
push sinks name text = modifyIORef sinks (++ [(name, text)])

pushValue :: Sinks -> String -> Value -> IO ()
pushValue sinks name v = do
  j <- jsonifyCompact v
  push sinks (name ++ ":json") j
  s <- stringify v
  push sinks (name ++ ":string") s

-- Header maps keep the caller's spelling; the assertion should not care.
headerOf :: Value -> String -> IO String
headerOf m name = do
  v <- case m of VMap _ -> headerCI m name; _ -> pure VNoval
  pure (vstring v)

leaksIn :: [String] -> String -> [String]
leaksIn fs text = filter (\`isInfixOf\` text) fs

-- The marker a body of bytes carries.
canaryContent :: String
canaryContent = "CANARY-CONTENT-b7n3v9x1c5"

-- The marker a response of bytes carries, as a transport hands it on.
canaryResponse :: String
canaryResponse = "CANARY-RESPONSE-k2m8q4w6z0"

-- Every value this SDK accepts as a raw body: a VStr holding the bytes.
carriers :: [(String, Value)]
carriers = [("VStr", Str canaryContent)]

-- The forms bytes travel in once copied: text, a list of byte values, hex,
-- base64.
contentLeaks :: String -> String -> [String]
contentLeaks marker text =
  [form | (form, found) <- [ ("text", marker \`isInfixOf\` text)
                           , ("byte values", values \`isInfixOf\` flat)
                           , ("hex", hex \`isInfixOf\` map toLower flat)
                           , ("base64", base64Encode marker \`isInfixOf\` flat) ], found]
  where
    flat = filter (not . isSpace) text
    codes = utf8Bytes marker
    values = intercalate "," (map show codes)
    hex = concatMap (\\b -> let h = showHex b "" in if length h < 2 then '0' : h else h) codes

-- Transport-shaped response; \`json\` is the thunk the result stage calls.
response :: Int -> Value -> [(String, String)] -> IO Value
response status dat headers = do
  h <- jo (("content-type", Str "application/json") : [(k, Str v) | (k, v) <- headers])
  jo [ ("status", vint status), ("statusText", Str (if status < 400 then "OK" else "ERR"))
     , ("headers", h), ("body", Str "body"), ("json", jsonThunk dat) ]

-- A response of bytes under the type it declares, as the transport hands on
-- a body it could not read as JSON.
bytesResponse :: Int -> String -> IO Value
bytesResponse status ctype = do
  h <- jo [("content-type", Str ctype)]
  jo [ ("status", vint status), ("statusText", Str (if status < 400 then "OK" else "ERR"))
     , ("headers", h), ("body", Str canaryResponse), ("json", jsonThunk VNull)
     , ("unreadable", VBool True) ]

-- A scenario answers the URL and the fetch definition it was handed.
data Scenario = Scenario { scName :: String, scRespond :: String -> Value -> IO Value }

scenarios :: [Scenario]
scenarios =
  [ Scenario "ok" (\\_ _ -> do
      d <- jo [("id", Str "i1"), ("name", Str "n1")]
      response 200 d [("x-session-token", "RESP-TOKEN-a1b2c3d4e5")])
  , Scenario "notfound" (\\_ _ -> do d <- jo [("error", Str "no such record")]; response 404 d [])
  , Scenario "server" (\\_ _ -> do d <- jo [("error", Str "boom")]; response 500 d [])
  -- The transport's failure is the map the system.fetch contract reserves
  -- for it, quoting the URL as a client library would.
  , Scenario "transport" (\\url _ -> jo [("__err__", Str ("socket hang up (URL was: \\"" ++ url ++ "\\")"))])
  , Scenario "notjson" (\\_ _ -> do
      h <- emptyMap
      jo [ ("status", vint 200), ("statusText", Str "OK"), ("headers", h)
         , ("body", Str "<html>"), ("json", jsonThunk (Str "<html>")) ])
  , thrown
  ]

-- A system.fetch that throws instead, as a client library does, quoting the key.
thrown :: Scenario
thrown = Scenario "thrown" (\\url _ ->
  ioError (userError ("refused " ++ canaryApikey ++ " (URL was: \\"" ++ url ++ "\\")")))

-- A 200 whose body is not JSON: the parser fails, quoting what it read.
unparsed :: Scenario
unparsed = Scenario "unparsed" (\\_ _ -> do
  h <- emptyMap
  jo [ ("status", vint 200), ("statusText", Str "OK"), ("headers", h), ("body", Str "<html>")
     , ("json", vfunc1 (\\_ -> ioError (userError ("Unexpected token < in JSON: " ++ canaryApikey)))) ])

hookFeature :: String -> (String -> Context -> IO ()) -> IO Feature
hookFeature name hook = do
  active <- newIORef True
  fopts <- newIORef VNoval
  pure Feature { fName = name, fVersion = "0.0.1", fActive = active
               , fOptions = fopts, fInit = \\_ _ -> pure (), fHook = hook }

-- Nothing builds the client with no clean block at all, as most callers do.
makeSdk :: Scenario -> Sinks -> Maybe [(String, Value)] -> [Feature] -> IO Client
makeSdk sc sinks cleanopts extras = do
  let capture name = vfunc1 (\\rec -> do pushValue sinks name rec; pure VNoval)
  feature <- emptyMap
  let addFeature fname extra = do
        present <- generates fname
        when present $ do fo <- jo (("active", VBool True) : extra); setp feature fname fo
  addFeature "log" [("logger", capture "log")]
  addFeature "debug" [("sink", capture "debug")]
  addFeature "audit" [("sink", capture "audit")]
  addFeature "telemetry" [("exporter", capture "telemetry")]
  addFeature "cost" [("sink", capture "cost")]
  addFeature "metrics" []
  addFeature "clienttrack" []
  values <- cleanValues
  clean <- mapM (\\more -> jo (("values", values) : more)) cleanopts
  headers <- jo [("X-Custom-Token", Str canaryHeader)]
  let fetch = vfunc1 (\\args -> do
        its <- listItems args
        scRespond sc (case its of (u : _) -> vstring u; [] -> "")
                     (case its of (_ : fd : _) -> fd; _ -> VNoval))
  sys <- jo [("fetch", fetch)]
  keys <- credentialPairs Nothing (Str canaryApikey) (Str canarySecret)
  opts <- jo =<< withCredential canaryApikey (keys ++ [ ("headers", headers), ("feature", feature), ("system", sys) ]
              ++ [("clean", cl) | Just cl <- [clean]])
  recs <- records
  forM_ recs $ \\(oid, v) -> place opts (settingPath oid) (Str v) False
  -- Captures the serialised context from inside the pipeline: what a hook
  -- author would hand to a logger.
  capFeature <- hookFeature "capture" (\\name ctx ->
    when (name \`elem\` ["PreRequest", "PreResponse", "PreUnexpected"]) $ do
      cv <- contextToValue ctx
      pushValue sinks ("ctx@" ++ name) cv)
  pinned <- sweepable opts
  extendedClient pinned (capFeature : extras)

-- A feature that throws from inside the pipeline at the named stages,
-- quoting the request it saw: an error makeError never handled.
throwFeature :: [String] -> IO Feature
throwFeature stages = hookFeature "throwhook" (\\name ctx ->
  when (name \`elem\` stages) $ do
    sp <- readIORef (cSpec ctx)
    j <- case sp of VMap _ -> jsonifyCompact sp; _ -> pure ""
    ioError (userError ("hook saw " ++ j)))

-- A stream that fails while the caller iterates it, quoting a credential.
streamThrowFeature :: IO Feature
streamThrowFeature = hookFeature "streamthrow" (\\name ctx ->
  when (name == "PreDone") $ do
    rv <- readIORef (cResult ctx)
    when (ismap rv) $
      setp rv "stream" (vfunc1 (\\_ -> ioError (userError ("stream saw " ++ canaryApikey)))))

-- A stream that succeeds, yielding the result's items.
streamOkFeature :: IO Feature
streamOkFeature = hookFeature "streamok" (\\name ctx ->
  when (name == "PreDone") $ do
    rv <- readIORef (cResult ctx)
    when (ismap rv) $ do
      rd <- getp rv "resdata"
      items <- case rd of VList _ -> pure rd; VNoval -> ja []; v -> ja [v]
      setp rv "stream" (vfunc1 (\\_ -> pure items)))

data Candidate = Candidate
  { cdName :: String, cdParams :: [String], cdRun :: Client -> Value -> Value -> IO Value
  , cdStream :: Client -> Value -> Value -> IO [Value] }

-- An operation and the match it completes with.
type Target = (Candidate, [(String, Value)])

-- Every entity operation this SDK offers, list and load first.
candidates :: [Candidate]
candidates =
  Candidate "_.none" [] (\\_ _ _ -> ioError (userError "no candidate"))
      (\\_ _ _ -> ioError (userError "no candidate"))
    : [Candidate n ps run str | (n, ps, run, str) <- concat [${groups.map((g) => g + '.ops').join(', ')}]]

-- The first operation that completes against a plain 200: with no
-- arguments, else with every path parameter its points declare filled in.
usableOp :: IO (Maybe Target)
usableOp = go [(c, m) | c <- drop 1 candidates, m <- [[], [(p, Str "p1") | p <- cdParams c]]]
  where
    go [] = pure Nothing
    go ((c, m) : rest) = do
      d <- jo [("id", Str "i1")]
      let fetch = vfunc1 (\\_ -> response 200 d [])
      sys <- jo [("fetch", fetch)]
      keys <- credentialPairs Nothing (Str canaryApikey) (Str canarySecret)
      opts <- jo =<< withCredential canaryApikey (keys ++ [("system", sys)])
      sdk <- newSdkAt =<< sweepable opts
      ctrl <- emptyMap
      mv <- jo m
      r <- try (cdRun c sdk mv ctrl) :: IO (Either SomeException Value)
      case r of
        Right _ -> pure (Just (c, m))
        Left _ -> go rest

-- The first operation with a point that sends a raw body the model marks
-- binary, with all that a call on that point needs filled in and the action
-- that selects it; with it, the media type the point declares.
binaryOp :: IO (Maybe (Target, Maybe String))
binaryOp = do
  keys <- credentialPairs Nothing (Str canaryApikey) (Str canarySecret)
  opts <- jo =<< withCredential canaryApikey keys
  sdk <- newSdkAt =<< sweepable opts
  let pointsOf cand = do
        let (entname, opname) = break (== '.') (cdName cand)
        ent <- flip getp entname =<< getp (clConfig sdk) "entity"
        flip getp "points" =<< flip getp (drop 1 opname) =<< getp ent "op"
      sendsBytes point = do
        body <- getp point "body"
        kind <- getStrD body "kind" ""
        binary <- getp body "binary"
        pure (kind == "raw" && isTrueV binary)
      go [] = pure Nothing
      go (cand : more) = do
        pointsV <- pointsOf cand
        points <- case pointsV of VList _ -> listItems pointsV; _ -> pure []
        found <- filterM sendsBytes points
        case found of
          [] -> go more
          (point : _) -> do
            paramsV <- flip getp "params" =<< getp point "args"
            params <- case paramsV of VList _ -> listItems paramsV; _ -> pure []
            names <- mapM (\\p -> getStrD p "name" "") params
            existV <- flip getp "exist" =<< getp point "select"
            exist <- case existV of VList _ -> listItems existV; _ -> pure []
            action <- flip getp "$action" =<< getp point "select"
            media <- flip getp "media" =<< getp point "body"
            let needs = nub (filter (not . null) names ++ [n | Str n <- exist])
                m = [(n, Str "p1") | n <- needs] ++ [("$action", action) | Str _ <- [action]]
            pure (Just ((cand, m), case media of Str t -> Just t; _ -> Nothing))
  go (drop 1 candidates)

noBinary :: String
noBinary = "no operation of this SDK sends a binary body; nothing to sweep"

-- Every surface of a caught exception: its print and, for the SDK's own
-- error, the value it carries.
pushException :: Sinks -> String -> SomeException -> IO Value
pushException sinks name e = do
  push sinks (name ++ ":show") (show e)
  push sinks (name ++ ":display") (displayException e)
  case fromException e of
    Just (SdkException ev) -> do pushValue sinks name ev; pure ev
    Nothing -> jo [("message", Str (show e))]

sameNode :: Value -> Value -> Bool
sameNode (VMap a) (VMap b) = a == b
sameNode _ _ = False

drive :: Client -> Target -> Value -> Sinks -> IO (Maybe Value)
drive sdk (c, m) ctrl sinks = do
  -- A caller may keep the record it passed rather than read ctrl.explain.
  held <- getp ctrl "explain"
  mv <- jo m
  r <- try (cdRun c sdk mv ctrl) :: IO (Either SomeException Value)
  err <- case r of
    Right out -> do pushValue sinks "result" out; pure Nothing
    Left e -> Just <$> pushException sinks "error" e
  ex <- getp ctrl "explain"
  case ex of VMap _ -> pushValue sinks "explain" ex; _ -> pure ()
  when (ismap held && not (sameNode held ex)) (pushValue sinks "explain:held" held)
  pure err

variants :: [(String, IO Value)]
variants =
  [ ("throw", emptyMap)
  , ("explain", do ex <- emptyMap; jo [("explain", ex)])
  , ("nothrow", do ex <- emptyMap; jo [("throw", VBool False), ("explain", ex)]) ]

-- The harness has no skip, so an unusable SDK says so and records nothing.
skipLine :: String
skipLine = "SKIP clean: no operation of this SDK completes against a plain 200; nothing to sweep"

tests :: Counters -> IO ()
tests c = do
  runAction c "clean.sweep" $ do
    mtarget <- usableOp
    case mtarget of
      Nothing -> putStrLn skipLine
      Just target -> do
        sinks <- newIORef []
        errors <- newIORef ([] :: [(String, Value)])
        explains <- newIORef ([] :: [(String, Value)])
        forM_ scenarios $ \\sc -> forM_ variants $ \\(vname, mkCtrl) -> do
          sdk <- makeSdk sc sinks (Just []) []
          ctrl <- mkCtrl
          merr <- drive sdk target ctrl sinks
          let key = scName sc ++ "/" ++ vname
          case merr of Just e -> modifyIORef errors (++ [(key, e)]); Nothing -> pure ()
          ex <- getp ctrl "explain"
          case ex of VMap _ -> modifyIORef explains (++ [(key, ex)]); _ -> pure ()
          -- The client record has no Show instance and no serialiser, so it
          -- has no default print to sweep.

        -- A credential mistyped as a map is rejected by validation, whose
        -- message quotes the value it rejected; with and without a clean block.
        bound <- slotIds =<< plainScheme
        forM_ [withClean | withClean <- [True, False], not (null bound)] $ \\withClean -> do
          mistyped <- jo [("value", Str canaryApikey)]
          keys <- credentialPairs Nothing mistyped VNoval
          cvals <- ja [Str canaryValue]
          mclean <- jo [("values", cvals)]
          mopts <- jo (keys ++ [("clean", mclean) | withClean])
          rejected <- try (newSdkAt mopts) :: IO (Either SomeException Client)
          case rejected of
            Left e -> do _ <- pushException sinks "rejected" e; pure ()
            Right _ -> check c "clean.mistyped_credential_rejected" False

        -- An error a feature hook throws, quoting the request, skips makeError,
        -- and so does the explain record it leaves behind. This catch path fires
        -- no PreUnexpected, so the 404 reaches that hook through makeError.
        forM_ [ (scenarios !! 0, ["PreResponse"]), (scenarios !! 0, ["PreResponse", "PreUnexpected"])
              , (scenarios !! 1, ["PreUnexpected"]) ] $ \\(sc, stages) -> do
          thrower <- throwFeature stages
          hooked <- makeSdk sc sinks (Just []) [thrower]
          hctrl <- do ex <- emptyMap; jo [("explain", ex)]
          hookerr <- drive hooked target hctrl sinks
          hookmsg <- maybe (pure "") (\\e -> getStrD e "message" "") hookerr
          check c ("clean.throwing_hook_fails_the_op " ++ unwords stages) ("hook saw" \`isInfixOf\` hookmsg)

        -- Iterating a stream runs inside the same catch path as the operation,
        -- and the explain record the caller passed is cleaned however it ends.
        forM_ [("stream", [streamThrowFeature]), ("stream-ok", [streamOkFeature]), ("stream-plain", [])] $
          \\(name, mkFeatures) -> do
            extra <- sequence mkFeatures
            streamed <- makeSdk (scenarios !! 0) sinks (Just []) extra
            smatch <- jo (snd target)
            explain <- emptyMap
            sctrl <- jo [("explain", explain)]
            callopts <- jo [("ctrl", sctrl)]
            streamerr <- try (cdStream (fst target) streamed smatch callopts) :: IO (Either SomeException [Value])
            either (\\e -> () <$ pushException sinks name e) (const (pure ())) streamerr
            check c ("clean." ++ name ++ " throws only when it fails") ((name == "stream") == isLeft streamerr)
            filled <- keysof explain
            check c ("clean." ++ name ++ " fills the explain record") (not (null filled))
            pushValue sinks (name ++ ":explain") explain

        -- Most callers pass no clean block; the defaults alone must mask.
        forM_ [scenarios !! 1, scenarios !! 3] $ \\sc -> do
          bare <- makeSdk sc sinks Nothing []
          bctrl <- do ex <- emptyMap; jo [("explain", ex)]
          drive bare target bctrl sinks

        -- The raw path returns its failure rather than throwing it. The key
        -- rides in the query, as a caller of an endpoint wanting it there sends it.
        rawSdk <- makeSdk (scenarios !! 3) sinks (Just []) []
        rawQuery <- jo [("api_key", Str canaryApikey)]
        raw <- F.direct rawSdk =<< jo [("path", Str "raw"), ("query", rawQuery)]
        rawOk <- getp raw "ok"
        rawErr <- getp raw "err"
        check c "clean.direct_transport_fails" (not (isTrueV rawOk) && ismap rawErr)
        pushValue sinks "direct" rawErr

        -- A system.fetch that throws fails direct() the same way.
        thrownSdk <- makeSdk thrown sinks (Just []) []
        rawThrown <- try (F.direct thrownSdk =<< jo [("path", Str "raw")]) :: IO (Either SomeException Value)
        thrownFails <- case rawThrown of
          Left e -> False <$ pushException sinks "direct-thrown" e
          Right res -> do
            tErr <- getp res "err"
            pushValue sinks "direct-thrown" tErr
            tOk <- getp res "ok"
            pure (not (isTrueV tOk) && ismap tErr)
        check c "clean.direct_thrown_fetch_fails" thrownFails

        -- A json that raises is a failure of the call, which names its kind alone.
        unparsedSdk <- makeSdk unparsed sinks (Just []) []
        rawUnparsed <- try (F.direct unparsedSdk =<< jo [("path", Str "raw")]) :: IO (Either SomeException Value)
        unparsedFails <- case rawUnparsed of
          Left e -> False <$ pushException sinks "direct-unparsed" e
          Right res -> do
            pushValue sinks "direct-unparsed" res
            uOk <- getp res "ok"
            uCode <- errCode =<< getp res "err"
            pure (not (isTrueV uOk) && uCode == "response_body_read")
        check c "clean.direct_unparsed_body_fails" unparsedFails

        fs <- forms
        swept <- readIORef sinks
        let leaked = [(n, found) | (n, t) <- swept, let found = leaksIn fs t, not (null found)]
        putStrLn ("clean: swept " ++ show (length swept) ++ " surface(s), " ++ show (length leaked) ++ " leak(s)")
        recs <- records
        putStrLn ("clean: " ++ show (length recs) ++ " other credential record(s) carried a canary"
          ++ (if null recs then "" else ": " ++ intercalate ", " (map (pathOf . fst) recs)))
        forM_ leaked $ \\(n, found) -> putStrLn ("  leak: " ++ n ++ " [" ++ intercalate ", " found ++ "]")
        check c "clean.no_leak" (null leaked)

        -- The positive half: the slot the credential travelled in is masked,
        -- and an unregistered token in a response header is masked by name.
        errs <- readIORef errors
        exps <- readIORef explains
        check c "clean.404_throws" (isJust (lookup "notfound/throw" errs))
        check c "clean.thrown_fetch_fails_the_op" (isJust (lookup "thrown/throw" errs))
        notfound <- maybe emptyMap pure (lookup "notfound/throw" errs)
        nfResult <- getp notfound "result"
        st <- case nfResult of VMap _ -> getp nfResult "status"; _ -> pure VNoval
        check c "clean.404_status" (toInt st == 404)
        nfSpec <- getp notfound "spec"
        nfHeaders <- case nfSpec of VMap _ -> getp nfSpec "headers"; _ -> pure VNoval
        nfQuery <- case nfSpec of VMap _ -> getp nfSpec "query"; _ -> pure VNoval
        slotMasked <- case authWhere of
          "query" -> (== mask) <$> headerOf nfQuery authName
          "cookie" -> (mask \`isInfixOf\`) <$> headerOf nfHeaders "cookie"
          _ -> (mask \`isSuffixOf\`) <$> headerOf nfHeaders authName
        signed <- signs
        check c "clean.credential_slot_masked" (authSuppressed || signed || slotMasked)
        custom <- headerOf nfHeaders "x-custom-token"
        check c "clean.custom_header_masked" (custom == mask)
        explained <- maybe emptyMap pure (lookup "ok/explain" exps)
        exResult <- getp explained "result"
        check c "clean.explain_has_result" (ismap exResult)
        exHeaders <- case exResult of VMap _ -> getp exResult "headers"; _ -> pure VNoval
        session <- headerOf exHeaders "x-session-token"
        check c "clean.response_token_masked" (session == mask)

  runAction c "clean.sensitivity" $ do
    mtarget <- usableOp
    case mtarget of
      Nothing -> putStrLn skipLine
      Just target -> do
        sinks <- newIORef []
        sdk <- makeSdk (scenarios !! 1) sinks (Just [("active", VBool False)]) []
        ctrl <- emptyMap
        merr <- drive sdk target ctrl sinks

        -- Explaining a failure must not cost it its error.
        quiet <- newIORef []
        esdk <- makeSdk (scenarios !! 1) quiet (Just [("active", VBool False)]) []
        ectrl <- do ex <- emptyMap; jo [("explain", ex)]
        explained <- drive esdk target ectrl quiet
        let message = maybe (pure "") (\\e -> getStrD e "message" "")
        plainMsg <- message merr
        explainedMsg <- message explained
        check c "clean.off_explain_keeps_the_error" (not (null plainMsg) && explainedMsg == plainMsg)

        fs <- forms
        swept <- readIORef sinks
        let leaked = [n | (n, t) <- swept, not (null (leaksIn fs t))]
        check c "clean.off_shows_canary" (not (null leaked))
        case merr of
          Nothing -> check c "clean.off_404_throws" False
          Just e -> do
            sp <- getp e "spec"
            text <- jsonifyCompact sp
            signed <- signs
            recs <- records
            check c "clean.off_raw_spec_carries_credential"
              (authSuppressed || signed || canaryApikey \`isInfixOf\` text || basicPair \`isInfixOf\` text
                || any ((\`isInfixOf\` text) . snd) recs)

  runAction c "clean.content" $ do
    mbinary <- binaryOp
    case mbinary of
      Nothing -> putStrLn ("SKIP clean.content: " ++ noBinary)
      Just ((cand, m), media) -> do
        sinks <- newIORef []
        sent <- newIORef ([] :: [(String, Value)])
        errors <- newIORef ([] :: [(String, Value)])
        explains <- newIORef ([] :: [(String, Value)])
        forM_ carriers $ \\(cname, carried) -> forM_ (take 4 scenarios) $ \\sc ->
          forM_ variants $ \\(vname, mkCtrl) -> do
            let key = cname ++ "/" ++ scName sc ++ "/" ++ vname
                -- The transport is where the bytes are meant to arrive, whole.
                seen = sc { scRespond = \\url fd -> do
                  body <- getp fd "body"
                  modifyIORef sent (++ [(key, body)])
                  scRespond sc url fd }
            sdk <- makeSdk seen sinks (Just []) []
            ctrl <- mkCtrl
            merr <- drive sdk (cand, m ++ [("$body", carried)]) ctrl sinks
            case merr of Just e -> modifyIORef errors (++ [(key, e)]); Nothing -> pure ()
            ex <- getp ctrl "explain"
            case ex of VMap _ -> modifyIORef explains (++ [(key, ex)]); _ -> pure ()

        swept <- readIORef sinks
        let leaked = [(n, found) | (n, t) <- swept, let found = contentLeaks canaryContent t, not (null found)]
        putStrLn ("clean: content swept " ++ show (length swept) ++ " surface(s), " ++ show (length leaked) ++ " leak(s)")
        forM_ leaked $ \\(n, found) -> putStrLn ("  leak: " ++ n ++ " [" ++ intercalate ", " found ++ "]")
        check c "clean.no_body_of_bytes_leaves_the_sdk" (null leaked)

        handed <- readIORef sent
        errs <- readIORef errors
        exps <- readIORef explains
        desc <- jo ([("binary$", Str "bytes"), ("size", vint (length (utf8Bytes canaryContent)))]
                    ++ [("type", Str t) | Just t <- [media]])
        want <- jsonifyCompact desc
        let bodyOf held = case held of
              Just v -> do sp <- getp v "spec"; jsonifyCompact =<< getp sp "body"
              Nothing -> pure "nothing"
        forM_ carriers $ \\(cname, carried) -> do
          -- The request itself is untouched: what the transport was handed is the body.
          check c ("clean.content " ++ cname ++ ": the transport was handed the body")
            (case (lookup (cname ++ "/notfound/throw") handed, carried) of
               (Just (Str h), Str b) -> h == b
               _ -> False)
          -- The positive half: where the body was, what describes it now is.
          thrown <- bodyOf (lookup (cname ++ "/notfound/throw") errs)
          check c ("clean.content " ++ cname ++ ": the thrown spec holds " ++ thrown) (thrown == want)
          explained <- bodyOf (lookup (cname ++ "/ok/explain") exps)
          check c ("clean.content " ++ cname ++ ": the explain record holds " ++ explained) (explained == want)

  runAction c "clean.content_sensitivity" $ do
    mbinary <- binaryOp
    case mbinary of
      Nothing -> putStrLn ("SKIP clean.content_sensitivity: " ++ noBinary)
      Just ((cand, m), _) -> forM_ carriers $ \\(cname, carried) -> do
        sinks <- newIORef []
        sdk <- makeSdk (scenarios !! 1) sinks (Just [("active", VBool False)]) []
        ctrl <- emptyMap
        merr <- drive sdk (cand, m ++ [("$body", carried)]) ctrl sinks
        check c ("clean.off_content " ++ cname ++ ": the 404 scenario throws") (isJust merr)
        swept <- readIORef sinks
        check c ("clean.off_content " ++ cname ++ ": with clean off, the bytes show")
          (any (not . null . contentLeaks canaryContent . snd) swept)

  runAction c "clean.response" $ do
    mtarget <- usableOp
    case mtarget of
      Nothing -> putStrLn skipLine
      Just target -> do
        sinks <- newIORef []
        errors <- newIORef ([] :: [(String, Value)])
        forM_ [200, 404, 500] $ \\status -> forM_ variants $ \\(vname, mkCtrl) -> do
          sdk <- makeSdk (Scenario "bytes" (\\_ _ -> bytesResponse status "audio/wav")) sinks (Just []) []
          ctrl <- mkCtrl
          merr <- drive sdk target ctrl sinks
          case merr of Just e -> modifyIORef errors (++ [(show status ++ "/" ++ vname, e)]); Nothing -> pure ()

        swept <- readIORef sinks
        let leaked = [(n, found) | (n, t) <- swept, let found = contentLeaks canaryResponse t, not (null found)]
        putStrLn ("clean: response swept " ++ show (length swept) ++ " surface(s), " ++ show (length leaked) ++ " leak(s)")
        forM_ leaked $ \\(n, found) -> putStrLn ("  leak: " ++ n ++ " [" ++ intercalate ", " found ++ "]")
        check c "clean.no_response_of_bytes_leaves_the_sdk" (null leaked)

        -- The failure still names what it could not read.
        errs <- readIORef errors
        code <- maybe (pure "nothing") errCode (lookup "200/throw" errs)
        message <- maybe (pure "nothing") errMsg (lookup "200/throw" errs)
        check c ("clean.response: a response of bytes fails with its own code: " ++ code)
          (code == "response_content_type")
        check c ("clean.response: the error names the type: " ++ message) ("audio/wav" \`isInfixOf\` message)

  runAction c "clean.response_sensitivity" $ do
    mtarget <- usableOp
    case mtarget of
      Nothing -> putStrLn skipLine
      Just target -> do
        sinks <- newIORef []
        sdk <- makeSdk (Scenario "bytes" (\\_ _ -> bytesResponse 200 "audio/wav")) sinks
                 (Just [("active", VBool False)]) []
        ctrl <- emptyMap
        merr <- drive sdk target ctrl sinks
        check c "clean.off_response: a response of bytes fails the operation" (isJust merr)
        swept <- readIORef sinks
        check c "clean.off_response: with clean off, the response shows"
          (any (not . null . contentLeaks canaryResponse . snd) swept)
`
}


export {
  TestClean
}
