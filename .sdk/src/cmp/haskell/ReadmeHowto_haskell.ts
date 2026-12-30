
import {
  cmp, Content, pickExampleEntity, directRoute, cdTarget, entityListVar, graphqlApi, optionPath,
  ReadmeHowtoGraphql, targetFeatures,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
} from '@voxgig/apidef'

import { hsClient, hsCredential, hsString, hsTestCall, hsVarName } from './utility_haskell'

import { LANG } from './Language_haskell'


const ReadmeHowto = cmp(function ReadmeHowto(props: any) {
  const { target, ctx$: { model } } = props
  const dx = directRoute(model)
  const client = hsClient(model, target)
  const fetchClient = hsCredential(model, target, [['base', 'Str "http://localhost:8080"'],
    ['system.fetch', 'mockFetch']])
  const fetchPath = optionPath(model, 'system.fetch') ?? 'system.fetch'
  const timed = Object.values(targetFeatures(model, target)).some((f: any) => 'timeout' === f.name)
  const route = (method: string) => `  params <- jo [(${hsString(dx.param)}, Str "example")]
  args <- jo [("path", Str ${hsString(dx.path)}), ("method", Str ${hsString(method)}), ("params", params)]`

  const entity = getModelPath(model, `main.${KIT}.entity`)
  // Pick an entity with a real op (prefer a read op). primaryOp is null only
  // when NO entity exposes any op (a direct()-only SDK).
  const { entity: exampleEntity, primaryOp } = pickExampleEntity(entity)
  const eFn = exampleEntity ? hsVarName(exampleEntity.name) : 'entity'
  const testCall = exampleEntity && primaryOp ? hsTestCall(exampleEntity, primaryOp, '  ') : null
  const testArgExpr = testCall ? testCall.argExpr : 'emptyMap'

  // The op-driven test-mode line, shown only when the SDK has an entity op.
  const testModeExample = 'list' === primaryOp
    ? `  ent <- Sdk.${eFn} sdk VNoval
  arg <- ${testArgExpr}
  ctrl <- emptyMap
  -- eList returns one entity per record and raises on error;
  -- eDataGet reads each mock record.
  ${entityListVar(eFn, LANG)} <- Sdk.eList ent arg ctrl
  mapM_ (\\en -> putStrLn =<< stringify =<< Sdk.eDataGet en) ${entityListVar(eFn, LANG)}`
    : primaryOp
    ? `  ent <- Sdk.${eFn} sdk VNoval
  arg <- ${testArgExpr}
  ctrl <- emptyMap
  -- Entity ops return the entity and raise on error;
  -- eDataGet reads its mock record.
  ${eFn} <- Sdk.e${primaryOp.charAt(0).toUpperCase() + primaryOp.slice(1)} ent arg ctrl
  putStrLn =<< stringify =<< Sdk.eDataGet ${eFn}`
    : `  args <- jo [("path", Str ${hsString(dx.path)}), ("method", Str ${hsString(dx.method)})]
  result <- F.direct sdk args
  putStrLn =<< stringify result`

  if (graphqlApi(model)) {
    ReadmeHowtoGraphql({ target })
  }
  else {
    Content(`### Make a direct HTTP request

For endpoints not covered by entity accessors, use \`direct\` — it never
raises and returns a result \`Value\` you branch on via its \`ok\` field:

\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
${client.imports}import qualified SdkClient as Sdk
import qualified SdkFeatures as F
import VoxgigStruct (Value (..), pattern Str, stringify)
import SdkHelpers (jo${client.helpers}, getp)

main :: IO ()
main = do
${client.lines}${route(dx.method)}
  result <- F.direct sdk args
  ok <- getp result "ok"
  case ok of
    VBool True -> do
      status <- getp result "status"   -- e.g. VNum 200
      body <- getp result "data"       -- the response body
      putStrLn =<< stringify status
      putStrLn =<< stringify body
    _ -> do
      -- A non-2xx response carries status + data (the error body); a
      -- transport-level failure carries err instead.
      status <- getp result "status"
      err <- getp result "err"
      putStrLn =<< stringify status
      putStrLn =<< stringify err
\`\`\`

### Prepare a request without sending it

\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
${client.imports}import qualified SdkClient as Sdk
import qualified SdkFeatures as F
import VoxgigStruct (Value (..), pattern Str, stringify)
import SdkHelpers (jo${client.helpers}, getp)

main :: IO ()
main = do
${client.lines}${route(dx.method)}
  -- prepare returns the fetch definition and raises on error.
  fetchdef <- F.prepare sdk args
  url <- getp fetchdef "url"
  method <- getp fetchdef "method"
  putStrLn =<< stringify url
  putStrLn =<< stringify method
\`\`\`

`)
  }

  Content(`### Use test mode

Create a mock client for unit testing — no server required:

\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
import qualified SdkClient as Sdk
import qualified SdkFeatures as F
import VoxgigStruct (Value (..), pattern Str, emptyMap, stringify)
import SdkHelpers (jo)

main :: IO ()
main = do
${testCall ? testCall.client : '  sdk <- Sdk.testSdk0'}
${testModeExample}
\`\`\`

### Use a custom fetch function

Replace the HTTP transport with your own \`VFunc\` under \`${fetchPath}\`.
Its argument is a list of the URL and the fetch definition. It returns the
response as a map: its \`status\`, \`statusText\` and \`headers\`, its text as
\`body\`, and a \`json\` function that returns the parsed body. A \`body\` of
\`VNull\` says that there is nothing to read; without the key, the answer is
read by its \`json\`:

\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
import qualified SdkClient as Sdk
import VoxgigStruct (Value (..), pattern Str)
import SdkHelpers (jo${fetchClient.helpers}, jsonThunk)
${fetchClient.imports}
customClient :: IO Sdk.Client
customClient = do
  let mockFetch = VFunc (\\_ _ _ _ -> do
        body <- jo [("id", Str "mock01")]
        jo [("status", VNum 200), ("statusText", Str "OK"), ("json", jsonThunk body)])
${fetchClient.lines}  Sdk.newSdk opts
\`\`\`
${timed ? `
Where the \`timeout\` feature is on, the \`timeout\` of the fetch definition is
the time the request has, in milliseconds. The SDK does not interrupt your
function: a call whose answer, or its body, comes later than that fails once it
is there.
` : ''}
### Run the test suite

The generated suite runs offline, against the mock transport. This SDK
has no live tests.

\`\`\`bash
${cdTarget(target)}make test
\`\`\`

`)

})


export {
  ReadmeHowto
}
