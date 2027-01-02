import {
  cmp, Content, entityIdField, entityOps, fact, hasParamAncestors, matchExampleItems,
  opRequestShape, requestExampleItems, requiredItems, sendsId, seriesList,
} from '@voxgig/sdkgen'

import {
  KIT,
  getModelPath,
  nom,
} from '@voxgig/apidef'

import {
  clientLet, fenced, fsPairCall, fsPairLet, opHead, opens, printed, shownOptions, typed, varOf,
} from './readme_fsharp'


const article = (name: string) => (/^[aeiou]/i.test(name) ? 'an ' : 'a ') + name

const cap = (text: string) => text.charAt(0).toUpperCase() + text.slice(1)


// The pairs of these items, the entity's own id under its own example value.
function pairsOf(items: any[], idF: string | null): [string, string][] {
  return items.map((item: any) =>
    [item.name, typed(item.type, item.name === idF ? 'example_id' : 'example_' + item.name)])
}


const attempted = (op: string, body: string) =>
  `try\n    ${body}\nwith err ->\n    printfn $"${op} failed: {err.Message}"`


const ReadmeQuick = cmp(function ReadmeQuick(props: any) {
  const { target, ctx$: { model } } = props
  const entities = getModelPath(model, `main.${KIT}.entity`)
  const quick = fact(model.main[KIT], 'quick').readme
  const entity = entities[quick.entity]

  const steps: { title: string, text?: string, code: string }[] = []

  if (entity) {
    const ops = entityOps(entity)
    const name = nom(entity, 'Name').toLowerCase()
    const own = varOf(entity)
    const idF = entityIdField(entity)

    if (ops.includes('list')) {
      const match = pairsOf(requiredItems(entity, 'list'), null)
      steps.push({
        title: `List ${name} records`,
        text: '`List` gives an F# list of entities, one per record, and raises an error where it\n' +
          'fails. An entity\'s `Data()` reads its record.',
        code: attempted('list', `for ${own} in ` +
          fsPairCall(opHead(entity, 'list'), 0 === match.length ? null : match) + ' do\n' +
          `        ${printed(own)}`),
      })
    }

    // One with a parent, which its load names beside its own id.
    const nested: any = Object.values(entities).find((one: any) => false !== one.active &&
      hasParamAncestors(one) && entityOps(one).includes('load') &&
      opRequestShape(one, 'load').items.some((it: any) => !it.optional && it.name !== entityIdField(one)))

    const loaded = nested ?? (ops.includes('load') ? entity : null)
    if (loaded) {
      const loadedId = entityIdField(loaded)
      const items = nested ? requiredItems(nested, 'load') : matchExampleItems(loaded, 'load', loadedId)
      const isOwn = (item: any) => Number(item.name === loadedId)
      const given = [...items].sort((a: any, b: any) =>
        nested ? isOwn(a) - isOwn(b) : isOwn(b) - isOwn(a))
      const parent = nested && given.find((item: any) => item.name !== loadedId).name
      const held = varOf(loaded)
      const match = pairsOf(given, loadedId)
      steps.push({
        title: `Load ${article(nom(loaded, 'Name').toLowerCase())}`,
        text: (nested ? `${nom(loaded, 'Name')} is nested under ${parent.replace(/_id$/, '')}, ` +
          `so its \`${parent}\` goes with the id.\n` : '') +
          '`Load` gives the entity, which holds its record, and raises an error where it fails.',
        code: attempted('load', fsPairLet(held, opHead(loaded, 'load'), 0 === match.length ? null : match) +
          `\n    ${printed(held)}`),
      })
    }

    // The fields that an operation really takes: what it requires, or its first two.
    const writes = (op: string): [string, string][] => {
      const items = requestExampleItems(entity, op).filter((item: any) =>
        (item.name !== idF && (item.name !== 'id' || !item.optional)) ||
        ('create' === op && !item.optional))
      const required = items.filter((item: any) => !item.optional)
      const optional = items.filter((item: any) => item.optional)
      const chosen = 'create' === op ? (0 < required.length ? required : items.slice(0, 2)) :
        required.concat(optional).slice(0, Math.max(2, required.length))
      const id = 'create' !== op && sendsId(entity, op, idF) ?
        opRequestShape(entity, op).items.filter((item: any) => item.name === idF) : []
      return [...pairsOf(id, idF), ...pairsOf(chosen, null)]
    }

    const removes = (): [string, string][] => {
      const isOwn = (item: any) => Number(item.name === idF)
      return pairsOf([...matchExampleItems(entity, 'remove', idF)]
        .sort((a: any, b: any) => isOwn(b) - isOwn(a)), idF)
    }

    const shown: Record<string, () => string> = {
      create: () => '// Create gives the entity of the new record\n' +
        fsPairLet('created', opHead(entity, 'create'), writes('create')),
      update: () => `// Update replaces a record${sendsId(entity, 'update', idF) ? ', which its id names' : ''}\n` +
        fsPairCall(opHead(entity, 'update'), writes('update')) + ' |> ignore',
      patch: () => '// Patch sends only the fields given\n' +
        fsPairCall(opHead(entity, 'patch'), writes('patch')) + ' |> ignore',
      remove: () => {
        const match = removes()
        return '// Remove gives the entity, marked as deleted\n' +
          fsPairCall(opHead(entity, 'remove'), 0 === match.length ? null : match) + ' |> ignore'
      },
    }
    const changes = ['create', 'update', 'patch', 'remove'].filter((op) => ops.includes(op))
    if (0 < changes.length) {
      steps.push({
        title: cap(seriesList(changes)),
        code: changes.map((op) => shown[op]()).join('\n\n'),
      })
    }
  }

  // The guides further down print with StructUtils, whatever a step does.
  const client = clientLet(model, shownOptions(model, target, quick))
  steps.unshift({
    title: 'Create a client',
    code: opens(model, client + '\nStructUtils') + '\n' + client,
  })

  steps.forEach((step, at) => {
    Content(`### ${at + 1}. ${step.title}\n\n` + (null == step.text ? '' : step.text + '\n\n') +
      fenced(step.code))
  })
})


export {
  ReadmeQuick
}
