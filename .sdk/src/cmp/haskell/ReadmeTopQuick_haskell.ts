
import { cmp, Content, canonKey, entityIdField, entityOps, opRequestShape, entityListVar, entityItemsPhrase } from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
  nom,
} from '@voxgig/apidef'

import { hsClient, hsVarName } from './utility_haskell'

import { LANG } from './Language_haskell'


// A type-correct Haskell `Value` literal for a param.
function hsLit(type: any, placeholder: string = 'example'): string {
  const k = canonKey(type)
  if ('INTEGER' === k || 'NUMBER' === k) return 'VNum 1'
  if ('BOOLEAN' === k) return 'VBool True'
  if ('ARRAY' === k || 'OBJECT' === k) return 'VNoval'
  return `Str "${placeholder}"`
}


const ReadmeTopQuick = cmp(function ReadmeTopQuick(props: any) {
  const { target, ctx$: { model } } = props

  const entity = getModelPath(model, `main.${KIT}.entity`)

  const exampleEntity = Object.values(entity).find((e: any) => e.active !== false) as any

  const client = hsClient(model)

  Content(`\`\`\`haskell
{-# LANGUAGE PatternSynonyms #-}
${client.imports}import qualified SdkClient as Sdk
import VoxgigStruct (Value (..), pattern Str, emptyMap, stringify)
import SdkHelpers (jo)

main :: IO ()
main = do
${client.lines}`)

  if (exampleEntity) {
    const eName = nom(exampleEntity, 'Name')
    const eFn = hsVarName(exampleEntity.name)
    const opnames = entityOps(exampleEntity)
    const idF = entityIdField(exampleEntity)

    if (opnames.includes('list')) {
      Content(`
  -- List all ${entityItemsPhrase(eName.toLowerCase())} (one entity per record, raises on error)
  ent <- Sdk.${eFn} sdk VNoval
  match <- emptyMap
  ctrl <- emptyMap
  ${entityListVar(eFn, LANG)} <- Sdk.eList ent match ctrl
  mapM_ (\\en -> putStrLn =<< stringify =<< Sdk.eDataGet en) ${entityListVar(eFn, LANG)}
`)
    }

    if (opnames.includes('load')) {
      const loadItems = opRequestShape(exampleEntity, 'load').items
        .filter((it: any) => !it.optional || it.name === idF)
        .sort((a: any, b: any) =>
          (a.name === idF ? 0 : 1) - (b.name === idF ? 0 : 1))
      const loadArg = 0 < loadItems.length
        ? `[${loadItems.map((it: any) =>
          `("${it.name}", ${hsLit(it.type,
            it.name === idF ? 'example_id' : 'example_' + it.name)})`).join(', ')}]`
        : '[]'
      Content(`
  -- Load a specific ${eName.toLowerCase()} (returns the entity, raises on error)
  ent2 <- Sdk.${eFn} sdk VNoval
  m <- jo ${loadArg}
  ctrl2 <- emptyMap
  ${eFn} <- Sdk.eLoad ent2 m ctrl2
  putStrLn =<< stringify =<< Sdk.eDataGet ${eFn}
`)
    }
  }

  Content(`\`\`\`
`)

})


export {
  ReadmeTopQuick
}
