
import type {
  ModelEntity
} from '@voxgig/apidef'

import { cmp, each, Folder, File, Content, entityCollection, flowRemoveChecked, opParams, opReachable } from '@voxgig/sdkgen'

import { hsString, hsVarName, testGroups } from './utility_haskell'
import { ReadmeExamplesTest } from './ReadmeExamplesTest_haskell'
import { TestClean } from './TestClean_haskell'


// test/SdkGenTests.hs — model-driven per-entity tests: an instance test, a
// CRUD basic-flow test driven through the in-memory mock (test mode), and a
// direct() call test against an injected system.fetch mock. Only ops the
// entity defines, and that a call without an action reaches, are exercised.
// Each group of entities has a module of its own, test/SdkGenTests/Part<n>.hs.
const Test = cmp(function Test(props: any) {
  const { model } = props.ctx$
  const { target } = props

  const entity = each(entityCollection(model))
    .filter((e: any) => false !== e.active)

  Folder({ name: 'test' }, () => {

    ReadmeExamplesTest({ target })
    TestClean({ target })

    const parts = testGroups<EntityTests>(entity.map((e: any) => entityTests(e)))

    if (0 < parts.length) {
      Folder({ name: 'SdkGenTests' }, () => {
        parts.forEach((part, i) => {
          File({ name: 'Part' + (i + 1) + '.' + target.ext }, () => {
            Content(partModule(i + 1, part))
          })
        })
      })
    }

    File({ name: 'SdkGenTests.' + target.ext }, () => {
      Content(`-- Generated model-driven entity + direct tests, a module for each group of
-- entities.

module SdkGenTests (genTests) where

import qualified TReadmeExamples
${parts.map((_, i) => `import qualified SdkGenTests.Part${i + 1}\n`).join('')}import Testutil (Counters)

genTests :: Counters -> IO ()
genTests c = do
  TReadmeExamples.tests c
${parts.map((_, i) => `  SdkGenTests.Part${i + 1}.tests c\n`).join('')}`)
    })
  })
})


function partModule(n: number, part: EntityTests[]): string {
  return `-- Generated model-driven entity + direct tests, for a group of entities.
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}

module SdkGenTests.Part${n} (tests) where

import Control.Exception (SomeException, try)
import Data.IORef

import VoxgigStruct (Value (..), pattern Str, emptyMap, keysof, ismap, islist, isNoval)
import SdkTypes
import SdkHelpers
import qualified SdkFeatures as F
import qualified SdkClient as C
import Testutil

tests :: Counters -> IO ()
tests c = do
${part.map((t) => t.calls).join('')}${part.map((t) => t.defs).join('')}`
}


// One entity's tests: the calls that run them, and their definitions.
type EntityTests = { calls: string, defs: string }

function entityTests(e: any): EntityTests {
  let calls = ''
  let defs = ''

  const fn = hsVarName(e.name)

  // A child's route names its parents, so each call gives them with its id.
  const parents = (op: string) => null == e.op?.[op] ? [] :
    [...new Set<string>(opParams(e.op[op]).map((p: any) => p.n))].filter((n) => 'id' !== n)
  const fill = (mv: string, from: string, op: string, indent: string) =>
    parents(op).map((n) => `${indent}setp ${mv} ${hsString(n)} =<< getp ${from} ${hsString(n)}\n`).join('')

  // A child's create gives its parents too, from a seeded record as list
  // does: the fixture's new records carry no parent ids.
  const createFill = parents('create').length ? `    entmap <- getp existing "${e.name}"
    rec0 <- keysof entmap >>= \\ids -> case ids of { (i : _) -> getp entmap i; [] -> emptyMap }
` + fill('d', 'rec0', 'create', '    ') : ''

  let updField = 'name'
  try {
    const nf = e.fields || {}
    const routed = new Set([...parents('update'), ...parents('patch')])
    const cand = Object.keys(nf).find((k) => k !== 'id' && !k.endsWith('$') && !routed.has(k))
    if (cand) updField = cand
  } catch (_e) { }

  // What each call gives, as the flow guard reckons it: a create sends
  // the record's fields, which the entity then holds.
  const fields: string[] = Object.values(e.fields || {}).map((f: any) => f?.n).filter(Boolean)
  const reaches = (op: string, given: string[]) =>
    null != e.op?.[op] && opReachable(e.op[op], [...given, ...parents(op)])
  const hasList = reaches('list', [])
  const hasLoad = reaches('load', ['id'])
  const hasCreate = reaches('create', fields.filter((f) => 'id' !== f))
  const hasUpdate = reaches('update', ['id', updField, ...fields])
  const hasPatch = reaches('patch', ['id', updField, ...fields])
  const hasRemove = reaches('remove', ['id', ...fields])

  const instFn = `${fn}InstanceTest`
  const basicFn = `${fn}BasicTest`
  const directFn = `${fn}DirectTest`

  calls += `  ${instFn} c\n`
  calls += `  ${basicFn} c\n`
  calls += `  ${directFn} c\n`

  defs += `
${instFn} :: Counters -> IO ()
${instFn} c = runTest c "${e.name}.instance" $ do
  sdk <- C.testSdk0
  ent <- C.${fn} sdk VNoval
  pure (eName ent == "${e.name}")

${basicFn} :: Counters -> IO ()
${basicFn} c = do
  fixture <- loadFixture "${e.Name}"
  existing <- getp fixture "existing"
  opts <- jo [("entity", existing)]
`
  if (hasList) {
    defs += `  runTest c "${e.name}.list" $ do
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    em1 <- emptyMap; em2 <- emptyMap
${parents('list').length ? `    entmap <- getp existing "${e.name}"
    rec0 <- keysof entmap >>= \\ids -> case ids of { (i : _) -> getp entmap i; [] -> emptyMap }
` + fill('em1', 'rec0', 'list', '    ') : ''}    lst <- eList ent em1 em2
    -- \`list\` resolves to one ENTITY per record; the record is reached
    -- through eDataGet.
    ok <- mapM (\\en -> ismap <$> eDataGet en) lst
    pure (all id ok)
`
  }
  if (hasLoad) {
    defs += `  runTest c "${e.name}.load" $ do
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    entmap <- getp existing "${e.name}"
    ids <- keysof entmap
    case ids of
      [] -> pure True
      (id0 : _) -> do
        m <- jo [("id", Str id0)]; ctrl <- emptyMap
${parents('load').length ? '        rec0 <- getp entmap id0\n' + fill('m', 'rec0', 'load', '        ') : ''}        loaded <- eLoad ent m ctrl
        ld <- eDataGet loaded
        lid <- getp ld "id"
        pure (ismap ld && vstring lid == id0)
`
  }
  if (hasCreate) {
    defs += `  runTest c "${e.name}.create" $ do
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    d <- newRefData fixture "${e.name}"
${createFill}    ctrl <- emptyMap
    created <- eCreate ent d ctrl
    cd <- eDataGet created
    -- The create RESULT is a map. Deliberately NOT "and it carries an id":
    -- a create response need not return one. univec's convert, embed and
    -- ephemeral_key all answer {success, data:{...}} with no id, so this
    -- target failed three entity tests the go target passes -- go asserts
    -- only that the result is a map, and that is the assertion the model
    -- actually supports.
    pure (ismap cd)
`
  }
  if (hasCreate && hasUpdate) {
    defs += `  runTest c "${e.name}.update" $ do
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    d <- newRefData fixture "${e.name}"
${createFill}    ctrl <- emptyMap
    created <- eCreate ent d ctrl
    cd <- eDataGet created
    cid <- getp cd "id"
    upd <- jo [("id", cid), (${hsString(updField)}, Str "UpdatedMark")]
${fill('upd', 'cd', 'update', '    ')}    ctrl2 <- emptyMap
    updated <- eUpdate ent upd ctrl2
    ud <- eDataGet updated
    uv <- getp ud ${hsString(updField)}
    udid <- getp ud "id"
    pure (ismap ud && vstring uv == "UpdatedMark" && vstring udid == vstring cid)
`
  }
  if (hasCreate && hasPatch) {
    defs += `  runTest c "${e.name}.patch" $ do
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    d <- newRefData fixture "${e.name}"
${createFill}    ctrl <- emptyMap
    created <- eCreate ent d ctrl
    cd <- eDataGet created
    cid <- getp cd "id"
    pat <- jo [("id", cid), (${hsString(updField)}, Str "PatchedMark")]
${fill('pat', 'cd', 'patch', '    ')}    ctrl2 <- emptyMap
    patched <- ePatch ent pat ctrl2
    pd <- eDataGet patched
    pv <- getp pd ${hsString(updField)}
    pdid <- getp pd "id"
    pure (ismap pd && vstring pv == "PatchedMark" && vstring pdid == vstring cid)
`
  }
  if (hasCreate && hasRemove) {
    // A load the remove's own match reaches shows the record there before
    // and not found after, as a flow's checked remove does.
    const removeMatch = Object.fromEntries(['id', ...parents('remove')].map((n) => [n, n]))
    const checked = flowRemoveChecked(e, { o: 'remove', m: removeMatch })
    defs += `  runTest c "${e.name}.remove" $ do
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    d <- newRefData fixture "${e.name}"
${createFill}    ctrl <- emptyMap
    created <- eCreate ent d ctrl
    cd <- eDataGet created
    cid <- getp cd "id"
    rm <- jo [("id", cid)]; ctrl2 <- emptyMap
${fill('rm', 'cd', 'remove', '    ')}${checked ? `    held <- eDataGet =<< eLoad ent rm =<< emptyMap
    hid <- getp held "id"
` : ''}    -- \`remove\` resolves to the entity, marked. It KEEPS the data it held.
    removed <- eRemove ent rm ctrl2
    gone <- readIORef (eDeleted removed)
    rd <- eDataGet removed
    rid <- getp rd "id"
${checked ? `    after <- try (eLoad ent rm =<< emptyMap) :: IO (Either SdkException Entity)
    absent <- case after of
      Left (SdkException err) -> (404 ==) . toInt <$> getpathS err "result.status"
      Right _ -> pure False
    pure (gone && vstring rid == vstring cid && vstring hid == vstring cid && absent)
` : `    pure (gone && vstring rid == vstring cid)
`}`
  }
  // An op-less entity (no list/load/create — e.g. a bare path entity)
  // appends no runTest, leaving the do-block ending on `opts <- jo [...]`
  // (a bind), which is illegal as the final statement. Terminate it.
  if (!hasList && !hasLoad && !hasCreate) {
    defs += `  pure ()\n`
  }

  defs += `
${directFn} :: Counters -> IO ()
${directFn} c = runTest c "${e.name}.direct" $ do
  calls <- newIORef (0 :: Int)
  body <- jsonifyCompact =<< jo [("id", Str "direct01")]
  let mock = VFunc (\\_ _ _ _ -> do
        modifyIORef calls (+ 1)
        d <- jo [("id", Str "direct01")]
        jo [("status", VNum 200), ("statusText", Str "OK"), ("json", jsonThunk d), ("body", Str body)])
  sys <- jo [("fetch", mock)]
  opts <- jo [("base", Str "http://localhost:8080"), ("auth", VNull), ("system", sys)]
  sdk <- newSdkAt opts
  args <- jo [("path", Str "/${e.name}/x"), ("method", Str "GET")]
  res <- F.direct sdk args
  ok <- getp res "ok"
  st <- getp res "status"
  dat <- getp res "data"
  did <- getp dat "id"
  text <- getp res "text"
  n <- readIORef calls
  pure (isTrueV ok && toInt st == 200 && vstring did == "direct01"
    && (case text of Str t -> t == body; _ -> False) && n == 1)
`

  if (hasList) {
    const streamFn = `${fn}StreamTest`
    calls += `  ${streamFn} c\n`
    defs += `
${streamFn} :: Counters -> IO ()
${streamFn} c = do
  let parentVals = [${parents('list').map((n) => `(${hsString(n)}, Str "P1")`).join(', ')}]
      mkSeed = do
        r1 <- jo ([("id", Str "S1"), ("name", Str "a")] ++ parentVals)
        r2 <- jo ([("id", Str "S2"), ("name", Str "b")] ++ parentVals)
        r3 <- jo ([("id", Str "S3"), ("name", Str "c")] ++ parentVals)
        recs <- jo [("S1", r1), ("S2", r2), ("S3", r3)]
        jo [("${e.name}", recs)]
      hasStreaming = do
        sdk0 <- C.testSdk0
        fs <- getp (clConfig sdk0) "feature"
        st <- getp fs "streaming"
        pure (not (isNoval st))
  runTest c "${e.name}.stream" $ do
    seed <- mkSeed; opts <- jo [("entity", seed)]
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    em1 <- jo parentVals
    items <- eStream ent "list" em1 VNoval
    pure (length items == 3 && (case items of (x : _) -> ismap x; [] -> False))
  runTest c "${e.name}.stream_signal" $ do
    seed <- mkSeed; opts <- jo [("entity", seed)]
    sdk <- C.testSdk opts VNoval
    ent <- C.${fn} sdk VNoval
    em1 <- jo parentVals
    n <- newIORef (0 :: Int)
    let sig = vfunc0 (do modifyIORef n (+ 1); v <- readIORef n; pure (VBool (v >= 2)))
    co <- jo [("signal", sig)]
    items <- eStream ent "list" em1 co
    pure (length items == 1)
  runTest c "${e.name}.stream_active" $ do
    hs <- hasStreaming
    if not hs then pure True else do
      seed <- mkSeed; opts <- jo [("entity", seed)]
      stg <- jo [("active", VBool True)]; strm <- jo [("streaming", stg)]; sopts <- jo [("feature", strm)]
      sdk <- testSdkAt opts sopts
      ent <- C.${fn} sdk VNoval
      em1 <- jo parentVals
      items <- eStream ent "list" em1 VNoval
      pure (length items == 3)
  runTest c "${e.name}.stream_chunk" $ do
    hs <- hasStreaming
    if not hs then pure True else do
      seed <- mkSeed; opts <- jo [("entity", seed)]
      stg <- jo [("active", VBool True), ("chunkSize", VNum 2)]; strm <- jo [("streaming", stg)]; sopts <- jo [("feature", strm)]
      sdk <- testSdkAt opts sopts
      ent <- C.${fn} sdk VNoval
      em1 <- jo parentVals
      batches <- eStream ent "list" em1 VNoval
      pure (length batches == 2)
`
  }

  return { calls, defs }
}


export {
  Test
}
