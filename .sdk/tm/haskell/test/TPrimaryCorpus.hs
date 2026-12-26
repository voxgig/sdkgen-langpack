-- ProjectName SDK primary-utility corpus.
--
-- Drives the SHARED language-neutral corpus (../.sdk/test/test.json ->
-- "primary") through this SDK's request-shaping utilities, so the cases
-- cannot drift from the reference implementation. Each section is looked up
-- by name and executed on the VENDORED @voxgig/omni engine through
-- OmniResolver, exactly as the ts/js reference harness does.
--
-- This is what makes the target FULL tier. `TPrimaryUtility` remains beside
-- it: its hand-written cases cover utilities no corpus section reaches
-- (featureAdd/featureHook/featureInit, fetcher), and deleting them to
-- "replace with the corpus" would lose coverage rather than gain it.
--
-- Every section uses `runsetArgs`: a `ctx` entry arrives as the first
-- argument, a MAP, which the call site turns into a LIVE Context, runs the
-- utility on, and writes the observable state back into — which is what makes
-- `match: {ctx: ...}` (retargeted onto `match: {args: {"0": ...}}` by the
-- resolver, decision 3) read the POST-call state rather than a stale
-- pre-call copy.

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE PatternSynonyms #-}

module TPrimaryCorpus (tests) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, when)
import Data.Char (toLower)
import Data.IORef
import Data.Maybe (catMaybes, listToMaybe)

import qualified Omni as O
import OmniResolver

import VoxgigStruct (Value (..), pattern Str, clone, emptyMap, ismap, isNoval, isNullish, keysof, listItems)
import SdkTypes
import SdkHelpers
import SdkOption (placeAt, splitPath, walkKeys)
import SdkRuntime
import qualified SdkClient as C
import Testutil


-- A client built from a section's DEF.setup.a block. prepareAuth reads the
-- CLIENT's options, as the ts reference does via client.options(), so a
-- section's setup cannot reach it through ctx.options.
clientFor :: Runner -> String -> IO Client
clientFor r name = do
  let setup = O.getpath (runnerSpec r) [name, "DEF", "setup", "a"]
  if O.ismap setup
    -- `testSdk testopts sdkopts` — a section's setup block is SDK options
    -- (base/prefix/suffix), so it is the SECOND argument. Passing it as the
    -- first made it test options, which makeSpec never reads: every base,
    -- prefix and suffix came out empty.
    then do sv <- tostruct setup; C.testSdk VNoval sv
    else C.testSdk0


-- The options a case gives, by id or by a former path, where this SDK sets
-- them, with what makeOptions returns; an error naming an option by a former
-- name names it by today's.
translateCorpus :: Value -> IO ()
translateCorpus spec = do
  names <- if ismap spec then keysof spec else pure []
  forM_ names $ \name -> do
    section <- getp spec name
    when (ismap section) $ do
      setup <- getpathS section "DEF.setup"
      when (ismap setup) $ keysof setup >>= mapM_ (\k -> getp setup k >>= translated >>= setp setup k)
      groups <- keysof section
      forM_ groups $ \g -> do
        group <- getp section g
        set <- if ismap group then getp group "set" else pure VNoval
        kases <- case set of VList _ -> listItems set; _ -> pure []
        forM_ kases $ \kase -> when (ismap kase) $ do
          forM_ [["ctx"], ["in"], ["in", "config"]] $ \keys -> do
            holder <- walkKeys kase keys
            given <- if ismap holder then getp holder "options" else pure VNoval
            when (ismap given) (setp holder "options" =<< translated given)
          match <- getp kase "match"
          out <- if ismap match then getp match "out" else pure VNoval
          when ("makeOptions" == name && not (isNullish out)) (setp match "out" =<< translated out)
          err <- getp kase "err"
          case err of
            Str text -> setp kase "err" (Str (renamedText text))
            _ -> pure ()


-- A LIVE Context from a corpus map. This port stores spec, result and
-- response as plain `IORef Value`, so the corpus's maps go straight in —
-- no typed-record construction, unlike the ocaml and rust peers.
ctxFrom :: Client -> Value -> IO Context
ctxFrom cl ctxmap = do
  -- The corpus names the op — {"ctx": {"opname": "create"}} — and
  -- prepareMethod reads it. Hardcoding "load" made every method GET, and
  -- defaulting to it made the SDK report the wrong operation where the
  -- corpus expects "unknown operation".
  opname <- getp ctxmap "opname"
  let cs = case opname of
        Str s -> defaultCtxSpec { csOpname = Just s, csClient = Just cl
                                 , csUtility = Just (clUtility cl) }
        _ -> defaultCtxSpec { csClient = Just cl, csUtility = Just (clUtility cl) }
  root <- readIORef (clRootctx cl)
  ctx <- makeContextImpl cs root

  let put ref key = do
        v <- getp ctxmap key
        when (not (isNoval v)) (writeIORef ref v)

  put (cSpec ctx) "spec"
  put (cResult ctx) "result"

  -- The corpus writes `result.err` as a plain {"message": ...}, but `isErr`
  -- recognises an error by its `__sdkerr__` marker — so resultBasic saw no
  -- previous error and dropped the message it must PREPEND ("Foo: request:
  -- 400: BAD" came out as "request: 400: BAD"). Rebuild it as a real error.
  -- The ocaml and lua drivers do the same for the same reason.
  resv <- readIORef (cResult ctx)
  when (ismap resv) $ do
    err <- getp resv "err"
    when (ismap err) $ do
      m <- getp err "message"
      case m of
        Str msg | not (null msg) -> do e <- mkErr "" msg; setp resv "err" e
        _ -> pure ()
  put (cPoint ctx) "point"
  put (cReqdata ctx) "reqdata"
  put (cReqmatch ctx) "reqmatch"
  put (cData ctx) "data"
  put (cMatch ctx) "match"
  put (cConfig ctx) "config"
  -- A case's own options steer the context, as a hand-built one in ts.
  given <- getp ctxmap "options"
  when (not (isNoval given)) $ do
    writeIORef (cOptions ctx) given
    writeIORef (cOptable ctx) Nothing

  -- A context starts with no step output; a case may set some, such as the
  -- auth step's mark.
  outv <- getp ctxmap "out"
  when (ismap outv) $ do
    out <- readIORef (cOut ctx)
    ks <- keysof outv
    forM_ ks $ \k -> do v <- getp outv k; setp out k v

  response <- getp ctxmap "response"
  when (ismap response) $ do
    -- resultBodyUtil reads response.json and requires it to be CALLABLE;
    -- the corpus supplies a plain `body`, so wrap it, as the ocaml, lua and
    -- elixir drivers do. Without this every ctx.result.body match reads empty.
    body <- getp response "body"
    when (not (isNoval body)) $
      setp response "json" (VFunc (\_ _ _ _ -> pure body))
    -- Header names arrive from the wire in any case and the contract is
    -- lowercase; resultHeadersUtil copies them verbatim, so normalise here
    -- rather than in the utility, as the other drivers do.
    hdrs <- getp response "headers"
    when (ismap hdrs) $ do
      low <- emptyMap
      ks <- keysof hdrs
      forM_ ks $ \k -> do v <- getp hdrs k; setp low (map toLower k) v
      setp response "headers" low
    writeIORef (cResponse ctx) response

  pure ctx


-- Publish the MUTATED state back onto the corpus map the match reads. The
-- resolver retargets `match: {ctx: ...}` onto `match: {args: {"0": ...}}` and
-- writes the argument array back after the call, so this map IS what the
-- assertions read — but only for the state written here.
publish :: Value -> Context -> IO ()
publish ctxmap ctx = do
  sp <- readIORef (cSpec ctx)
  when (not (isNoval sp)) (setp ctxmap "spec" sp)
  rs <- readIORef (cResult ctx)
  when (not (isNoval rs)) (setp ctxmap "result" rs)
  rp <- readIORef (cResponse ctx)
  when (not (isNoval rp)) (setp ctxmap "response" (Str O.existsmark))


-- A `UResult` utility reports its error in the second component. Raise it, so
-- omni sees a subject failure and an `err` entry can match on the message;
-- returning it as data would make every error case read as a pass.
ures :: UResult -> IO Value
ures act = do
  (v, merr) <- act
  case merr of
    Just e | not (isNoval e) -> do
      msg <- getp e "message"
      case msg of
        Str m -> errorWithoutStackTrace m
        _ -> pure v
    _ -> pure v


-- The SDK raises `SdkException`, whose `Show` instance is the constant
-- "DemoSDK error" — the message lives in the wrapped value. omni renders an
-- unknown exception through `displayException`, so without this every `err`
-- entry matched against that constant instead of the real message. Translated
-- HERE, not in OmniResolver, because this is where `SdkTypes` is in scope.
guarded :: IO Value -> IO Value
guarded act = do
  r <- try act
  case r of
    Right v -> pure v
    Left (SdkException ev) -> do
      m <- errMsg ev
      errorWithoutStackTrace m


arg :: [Value] -> Int -> Value
arg vs i = if i < length vs then vs !! i else VNoval


-- Where a client's credential goes, as prepareAuth places it on a blank spec:
-- the first header it writes, else the first query parameter.
credential :: Client -> IO (Maybe (String, String))
credential cl = do
  root <- readIORef (clRootctx cl)
  ctx <- makeContextImpl (defaultCtxSpec { csClient = Just cl, csUtility = Just (clUtility cl) }) root
  hm <- emptyMap
  qm <- emptyMap
  writeIORef (cSpec ctx) =<< jo [("headers", hm), ("query", qm)]
  placed <- try (prepareAuthUtil ctx)
  case placed of
    Right (sp, Nothing) -> do
      found <- mapM (\place -> do
          bag <- getp sp place
          ks <- if ismap bag then keysof bag else pure []
          pure (fmap (\k -> (place, k)) (listToMaybe ks))) ["headers", "query"]
      pure (listToMaybe (catMaybes found))
    Right (_, Just _) -> pure Nothing
    Left (_ :: SomeException) -> pure Nothing


-- Rename the corpus's `headers` bag to the place the credential goes, and its
-- `authorization` key to the credential's name. Applied to the prepareAuth
-- section alone, so header assertions elsewhere are untouched.
retarget :: (String, String) -> O.Json -> O.Json
retarget cred@(place, name) node = case node of
  O.JMap kvs -> O.JMap (map entry kvs)
  O.JList xs -> O.JList (map (retarget cred) xs)
  other -> other
  where
    entry ("headers", O.JMap bag) =
      (place, O.JMap [ (if "authorization" == k then name else k, retarget cred v) | (k, v) <- bag ])
    entry (k, v) = (k, retarget cred v)


tests :: Counters -> Value -> IO ()
tests c alltests = do
  translateCorpus =<< getp alltests "primary"
  jalltests <- toomni alltests
  r <- newRunner jalltests "primary"

  cl <- C.testSdk0

  -- Sections whose first argument IS the ctx map.
  -- Every section goes through `guarded`: the bare-args ones raise the same
  -- branded exception as the ctx ones, and makeError raises it BY DESIGN.
  let runsetVals name f = runsetArgs r name (guarded . f)
      runsetCtxWith cl2 name f =
        runsetArgs r name $ \args -> do
          let ctxmap = arg args 0
          ctx <- ctxFrom cl2 ctxmap
          out <- guarded (f ctx)
          publish ctxmap ctx
          pure out
      runsetCtx name f = runsetCtxWith cl name f

  runsetCtx "done" doneUtil
  runsetCtx "makeUrl" (\ctx -> ures (makeUrlUtil ctx))
  runsetCtx "makeRequest" (\ctx -> ures (makeRequestUtil ctx) >> readIORef (cResult ctx))
  runsetCtx "makeResponse" (\ctx -> ures (makeResponseUtil ctx) >> readIORef (cResult ctx))
  runsetCtx "prepareBody" prepareBodyUtil
  runsetCtx "prepareHeaders" prepareHeadersUtil
  runsetCtx "prepareMethod" (\ctx -> do
    m <- prepareMethodUtil ctx
    pure (if null m then VNoval else Str m))
  runsetCtx "prepareParams" prepareParamsUtil
  runsetCtx "preparePath" (\ctx -> Str <$> preparePathUtil ctx)
  runsetCtx "prepareQuery" prepareQueryUtil
  runsetCtx "resultBasic" (\ctx -> resultBasicUtil ctx >> readIORef (cResult ctx))
  runsetCtx "resultBody" (\ctx -> resultBodyUtil ctx >> readIORef (cResult ctx))
  runsetCtx "resultHeaders" (\ctx -> resultHeadersUtil ctx >> readIORef (cResult ctx))
  runsetCtx "transformRequest" transformRequestUtil
  runsetCtx "transformResponse" transformResponseUtil

  -- Sections configured by their own DEF.setup block get their own client.
  clSpec <- clientFor r "makeSpec"
  runsetCtxWith clSpec "makeSpec" (\ctx -> ures (makeSpecUtil ctx))
  -- Read from the config, never from a probe: a probe that finds no
  -- credential is the regression this section exists to catch. The case
  -- sends its key as given: a scheme that encodes or signs it cannot.
  declared <- maybe (pure False) authDeclared =<< readIORef (clRootctx cl)
  setup <- tostruct (O.getpath (runnerSpec r) ["prepareAuth", "DEF", "setup", "a"])
  given <- if ismap setup then pure setup else emptyMap
  raw <- keyed given rawKinds
  placing <- keyed given placingKinds
  case (declared, raw) of
    (False, _) -> putStrLn "skip: prepareAuth (this SDK's config declares no auth, so it places no credential)"
    (True, Nothing) -> putStrLn ("skip: prepareAuth (" ++ maybe unkeyedReason (const unrawReason) placing ++ ")")
    (True, Just sdkopts) -> do
      clAuth <- C.testSdk VNoval sdkopts
      cred <- credential clAuth
      case cred of
        Nothing -> recordFail c "primary.prepareAuth: prepareAuth placed no credential in headers or query"
        Just placed -> do
          let adapt = if ("headers", "authorization") == placed then id else retarget placed
          runsetArgsWith r "prepareAuth" adapt $ \args -> do
            let ctxmap = arg args 0
            ctx <- ctxFrom clAuth ctxmap
            out <- guarded (ures (prepareAuthUtil ctx) >> readIORef (cSpec ctx))
            publish ctxmap ctx
            pure out

  -- Sections that take a bare map or explicit args rather than a ctx.
  runsetVals "makeContext" $ \args -> do
    ctx <- ctxFrom cl (arg args 0)
    op <- readIORef (cOp ctx)
    inner <- jo [ ("entity", Str (opEntity op)), ("name", Str (opName op))
                , ("input", Str (opInput op)), ("points", opPoints op) ]
    jo [("op", inner)]

  runsetVals "makeOptions" $ \args -> do
    let inv = arg args 0
    em <- emptyMap
    ctx <- ctxFrom cl em
    writeIORef (cConfig ctx) =<< getp inv "config"
    -- Test mode, so a case may leave out an option this SDK requires.
    opt <- getp inv "options"
    given <- case opt of VMap _ -> clone opt; _ -> emptyMap
    placeAt given (splitPath (pathOf "test.active")) (VBool True)
    writeIORef (cOptions ctx) given
    makeOptionsUtil ctx

  runsetVals "makeError" $ \args -> do
    let a0 = arg args 0
    ctx <- ctxFrom cl a0
    msg <- getp (arg args 1) "message"
    out <- case msg of
      Str m | not (null m) -> do
        e <- jo [("message", Str m)]
        makeErrorUtil ctx (Just e)
      _ -> makeErrorUtil ctx Nothing
    publish a0 ctx
    pure out

  runsetVals "clean" $ \args -> do
    ctx <- ctxFrom cl (arg args 0)
    cleanUtil ctx (arg args 1)

  runsetVals "operator" $ \args -> do
    op <- newOperation (arg args 0)
    jo [ ("entity", Str (opEntity op)), ("input", Str (opInput op))
       , ("name", Str (opName op)), ("points", opPoints op) ]

  -- ctxFrom resolves the op from this SDK's own config, so it is resolved
  -- here from the case's, as the context resolves it; a refusal is read as
  -- its code.
  runsetVals "makePoint" $ \args -> do
    let ctxmap = arg args 0
    ctx <- ctxFrom cl ctxmap
    config <- getp ctxmap "config"
    entname <- (\e -> getStrD e "name" "") =<< getp ctxmap "entity"
    opname <- getStrD ctxmap "opname" ""
    let input = if opname `elem` ["update", "create", "patch"] then "data" else "match"
    points <- getpathS config ("entity." ++ entname ++ ".op." ++ opname ++ ".points")
    op <- newOperation =<< jo [ ("entity", Str entname), ("name", Str opname)
                               , ("input", Str input), ("points", points) ]
    writeIORef (cOp ctx) op
    (point, merr) <- makePointUtil ctx
    case merr of
      Just e -> do code <- errCode e; jo [("code", Str code)]
      Nothing -> pure point

  runsetVals "param" $ \args -> do
    let a0 = arg args 0
    ctx <- ctxFrom cl a0
    out <- paramUtil ctx (arg args 1)
    publish a0 ctx
    pure out

  -- One counter entry per section, so a regression names the section.
  p <- runnerPass r
  f <- runnerFail r
  msgs <- runnerFailures r
  forM_ msgs (recordFail c)
  forM_ [1 .. p] (\_ -> recordPass c)
  when (f /= length msgs) (recordFail c "primary corpus: counter mismatch")
