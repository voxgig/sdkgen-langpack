
import { cmp, Content, entityIdField, entityListVar, matchExampleItems, requiredItems } from '@voxgig/sdkgen'

import { hsClient, hsLit, hsString, hsVarName } from './utility_haskell'


// An example call's argument: a list's required parameters, else the
// operation's and the entity's id.
function hsOpArg(ent: any, op: string): string {
  const idF = entityIdField(ent)
  const items = 'list' === op ? requiredItems(ent, 'list') : matchExampleItems(ent, op, idF)
  if (0 === items.length) return 'emptyMap'
  return 'jo [' + items.map((it: any) => '(' + hsString(it.name) + ', ' +
    (it.name === idF ? 'VStr "example_id"' : hsLit(it.type)) + ')').join(', ') + ']'
}


// The README's error section: an entity operation raises, and F.direct
// answers with the result Value instead.
const ReadmeErrors = cmp(function ReadmeErrors(props: any) {
  const { entity, op, route, ctx$: { model } } = props
  const { imports, lines } = hsClient(model)

  if (null != entity && null != op) {
    const eFn = hsVarName(entity.name)
    const fn = 'e' + op.charAt(0).toUpperCase() + op.slice(1)
    const done = 'list' === op ?
      `Right ${entityListVar(eFn, 'haskell')} -> mapM_ (\\en -> putStrLn =<< stringify =<< Sdk.eDataGet en) ${entityListVar(eFn, 'haskell')}` :
      'remove' === op ? 'Right _ -> putStrLn "removed"' :
        `Right ${eFn} -> putStrLn =<< stringify =<< Sdk.eDataGet ${eFn}`

    Content(`Entity operations raise on failure (via \`Control.Exception.throwIO\`), so
catch the exception with \`Control.Exception.try\`:

\`\`\`haskell
import Control.Exception (SomeException, try)
${imports}import qualified SdkClient as Sdk
import VoxgigStruct (Value (..), emptyMap, stringify)
import SdkHelpers (jo)

main :: IO ()
main = do
${lines}  ent <- Sdk.${eFn} sdk VNoval
  arg <- ${hsOpArg(entity, op)}
  ctrl <- emptyMap
  got <- try (Sdk.${fn} ent arg ctrl)
  case got of
    Left err -> putStrLn ("${op} failed: " ++ show (err :: SomeException))
    ${done}
\`\`\`

`)
  }

  Content(`\`F.direct\` does **not** raise — it returns the result \`Value\`. Branch on
\`ok\`; on failure \`status\` holds the HTTP status (for error responses) and
\`err\` holds a transport error:

\`\`\`haskell
${imports}import qualified SdkClient as Sdk
import qualified SdkFeatures as F
import VoxgigStruct (Value (..), stringify)
import SdkHelpers (jo, getp)

main :: IO ()
main = do
${lines}  params <- jo [(${hsString(route.param)}, VStr "example_id")]
  args <- jo [("path", VStr ${hsString(route.path)}), ("method", VStr ${hsString(route.method)}), ("params", params)]
  result <- F.direct sdk args
  ok <- getp result "ok"
  case ok of
    VBool True -> pure ()
    _ -> do
      status <- stringify =<< getp result "status"
      err <- stringify =<< getp result "err"
      putStrLn ("request failed: " ++ status ++ " " ++ err)
\`\`\`

`)
})


export {
  ReadmeErrors
}
