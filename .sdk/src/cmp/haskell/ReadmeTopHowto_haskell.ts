
import { cmp, Content, directRoute } from '@voxgig/sdkgen'

import { hsClient, hsString } from './utility_haskell'


const ReadmeTopHowto = cmp(function ReadmeTopHowto(props: any) {
  const { target, ctx$: { model } } = props
  const dx = directRoute(model)
  const client = hsClient(model, target)

  Content(`**Haskell:**
\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
${client.imports}import qualified SdkClient as Sdk
import qualified SdkFeatures as F
import VoxgigStruct (Value (..), pattern Str, stringify)
import SdkHelpers (jo${client.helpers})

main :: IO ()
main = do
${client.lines}  params <- jo [(${hsString(dx.param)}, Str "example")]
  args <- jo [("path", Str ${hsString(dx.path)}), ("method", Str ${hsString(dx.method)}), ("params", params)]
  result <- F.direct sdk args
  putStrLn =<< stringify result
\`\`\`

`)

})


export {
  ReadmeTopHowto
}
