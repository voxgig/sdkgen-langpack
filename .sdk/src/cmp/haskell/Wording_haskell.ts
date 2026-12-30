import type { ErrorsWording, GraphqlWording, StationWording, Wording } from '@voxgig/sdkgen'

import { hsClient, hsString } from './utility_haskell'


const errors: ErrorsWording = {
  error: () => ({
    code: 'errCode failure', status: 'errStatus failure',
    missing: 'errNotFound failure', message: 'errMsg failure',
    reach: `The exception is a \`SdkException failure\`. Read \`failure\` with the functions of
the module \`SdkHelpers\`, each in \`IO\`:`,
  }),
}


const graphql: GraphqlWording = {
  method: 'F.graphql',
  direct: 'direct',
  signature: () => 'graphql :: Client -> String -> Value -> Value -> IO Value',
  types: ['String', 'Value', 'Value'],
  row: () => ['graphql', 'Client -> String -> Value -> Value -> IO Value'],
  err: "a map of the first error's `code`,\n`message` and `status`",
  example: (x) => {
    const client = hsClient(x.model, x.target)
    const vars = Object.entries(x.vars)
      .map(([name, value]) => `(${hsString(name)}, Str ${hsString(value)})`)
    return `\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
${client.imports}import qualified SdkClient as Sdk
import qualified SdkFeatures as F
import VoxgigStruct (Value (..), pattern Str, stringify)
import SdkHelpers (jo${client.helpers}, getp)

main :: IO ()
main = do
${client.lines}  vars <- jo [${vars.join(', ')}]
  result <- F.graphql sdk
    ${hsString(x.text)}
    vars VNoval
  ok <- getp result "ok"
  case ok of
    VBool True -> putStrLn =<< stringify =<< getp result "data"
    _ -> putStrLn =<< stringify =<< getp result "err"
\`\`\`

`
  },
}


const station: StationWording = {
  port: false,
}


const WORDING: Wording = {
  errors,
  graphql,
  station,
}


export {
  WORDING,
}
