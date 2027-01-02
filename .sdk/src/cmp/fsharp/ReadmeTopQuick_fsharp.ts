import {
  cmp, Content, entityIdField, entityItemsPhrase, entityOpPhrase, entityOps, entityPrimaryOp,
  exampleParts, fact, matchExampleItems, requiredItems,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
  nom,
} from '@voxgig/apidef'

import { LANG } from './Language_fsharp'
import {
  clientLet, fenced, fsPairCall, fsPairLet, opHead, opens, printed, shownOptions, typed, varOf,
} from './readme_fsharp'


const ReadmeTopQuick = cmp(function ReadmeTopQuick(props: any) {
  const { target, ctx$: { model } } = props
  const quick = fact(model.main[KIT], 'quick').top
  const entity = getModelPath(model, `main.${KIT}.entity`)[quick.entity]
  const parts = [clientLet(model, shownOptions(model, target, quick))]

  if (entity) {
    const ops = entityOps(entity)
    const primary = entityPrimaryOp(entity)
    const idF = entityIdField(entity)
    const Name = nom(entity, 'Name')
    const own = varOf(entity)

    if (ops.includes('list')) {
      const match = requiredItems(entity, 'list').map((item: any): [string, string] =>
        [item.name, typed(item.type)])
      parts.push(`// List all ${entityItemsPhrase(Name)}: an entity for each record\n` +
        `for ${own} in ${fsPairCall(opHead(entity, 'list'), 0 === match.length ? null : match)} do\n` +
        `    ${printed(own)}`)
    }

    if (ops.includes('load')) {
      const isOwn = (item: any) => Number(item.name === idF)
      const match = [...matchExampleItems(entity, 'load', idF)]
        .sort((a: any, b: any) => isOwn(b) - isOwn(a))
        .map((item: any): [string, string] =>
          [item.name, typed(item.type, item.name === idF ? 'example_id' : 'example_' + item.name)])
      parts.push(`// Load a specific ${Name.toLowerCase()}\n` +
        fsPairLet(own, opHead(entity, 'load'), 0 === match.length ? null : match) + `\n${printed(own)}`)
    }

    if (null != primary && 'list' !== primary && 'load' !== primary) {
      const { arg } = exampleParts(LANG, { model, ent: entity, op: primary, idF })
      parts.push(`// ${entityOpPhrase(primary, Name.toLowerCase())}\n` +
        `let ${own} = ${opHead(entity, primary)}${'' === arg ? '()' : ' ' + arg}\n${printed(own)}`)
    }
  }

  const code = parts.join('\n\n')
  Content(fenced(opens(model, code) + '\n' + code))
})


export {
  ReadmeTopQuick
}
