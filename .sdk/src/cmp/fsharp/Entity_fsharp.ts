
import * as Path from 'node:path'

import {
  cmp, names,
  Content, File, Folder, Fragment,
  entityClassName, entityCollection, entitySlots, entitySession,
} from '@voxgig/sdkgen'

import { OPERATIONS, entityOperation } from './EntityOperation_fsharp'
import { fsString } from './utility_fsharp'


const Entity = cmp(function Entity(props: any) {
  const { model, stdrep } = props.ctx$
  const { target, entity } = props

  const cls = entityClassName(entity, entityCollection(model))
  const entrep: any = { ...stdrep }
  names(entrep, entity.Name, 'EntityName')

  const slots = entitySlots(entity)
  const session = entitySession(entity)
  const members = [
    ...OPERATIONS.filter((opname) => null != entity.op?.[opname]).map((opname) => entityOperation(opname, cls)),
    ...(0 === slots.length ? [] : [binaryMember(model.const.Name, cls, slots)]),
    ...(null == session ? [] : [sessionMembers(entity, session, cls)]),
  ]

  Folder({ name: 'entity' }, () => {
    File({ name: cls + '.' + target.ext }, () => {
      Fragment({
        from: Path.normalize(__dirname + '/../../../src/cmp/fsharp/fragment/Entity.fragment.fs'),

        replace: {
          ...entrep,
          ProjectName: model.const.Name,
          EntityName: entity.Name,
          entityname: entity.name,
          EntyClass: cls,
          '#Slots': ({ indent }: any) => 0 === slots.length ? undefined :
            Content({ indent }, slotModules(model.const.Name, entity, cls, slots)),
          '#Members': ({ indent }: any) => Content({ indent }, members.join('\n')),
        }
      })
    })
  })
})


const named = (slots: any[]): string[] => slots.map((slot) => slot.name).filter((name) => '' !== name)


// The names of the entity's slots as constants, each with its slot: the runs of
// letters and digits in it, capitalised.
function slotNames(slots: any[]): [string, string][] {
  const taken = new Set<string>()
  return named(slots).map((name) => {
    const words = name.split(/[^A-Za-z0-9]+/).filter((word) => '' !== word)
      .map((word) => word.charAt(0).toUpperCase() + word.slice(1)).join('')
    const base = /^[A-Za-z]/.test(words) ? words : 'Slot' + words
    let constant = base
    for (let n = 2; taken.has(constant); n++) constant = base + n
    taken.add(constant)
    return [constant, name]
  })
}


// A class of F# holds no constants and no module, so both stand before it.
function slotModules(Name: string, entity: any, cls: string, slots: any[]): string {
  const op = (name: any) => null == name ? 'None' : `Some ${fsString(String(name))}`
  const constants = slotNames(slots)

  return (0 === constants.length ? '' : `/// The slots of a ${entity.name}, for its Binary.
[<RequireQualifiedAccess>]
module ${cls}Slot =
${constants.map(([constant, name]) => `    [<Literal>]
    let ${constant} = ${fsString(name)}
`).join('\n')}
`) + `module internal ${cls}Slots =
    let table: IReadOnlyDictionary<string, ${Name}BinarySlot> =
        dict
            [ ${slots.map((slot) => `${fsString(slot.name)}, { Action = ${fsString(slot.action)}; ` +
    `Reads = ${op(slot.read)}; Writes = ${op(slot.write)} }`).join('\n              ')} ]
        |> Dictionary
        :> IReadOnlyDictionary<string, ${Name}BinarySlot>

`
}


// The slot is named where the entity has one that is, and may be left out where it
// has one that is not.
function binaryMember(Name: string, cls: string, slots: any[]): string {
  const some = 0 < named(slots).length
  const all = named(slots).length === slots.length
  const handle = `${Name}BinaryHandle<${cls}>`
  return `/// The entity's bytes, which never enter its data: one slot of them.
member this.Binary(${!some ? '' : all ? 'slot: string' : '?slot: string'}) : ${handle} =
    ${handle}(this, ${cls}Slots.table, ${!some ? '""' : all ? 'slot' : 'defaultArg slot ""'})
`
}


// An upload session, which the binary feature runs.
function sessionMembers(entity: any, session: any, cls: string): string {
  const run = (op: string) => `fun args ctrl -> this.Operate(${fsString(op)}, args, ctrl)`
  const inactive = `Entity "${entity.name}" is an upload session: Send(), Token() and Resume() ` +
    'need the binary feature.'
  return `member private this.Driver() : IBinarySessionDriver =
    match this.Client.Binary with
    | null -> raise (this.Ctx.MakeError("binary_feature_inactive", ${fsString(inactive)}))
    | binary ->
        binary.Session
            { Entity = this
              Ctx = this.Ctx
              Dialect = ${fsString(session.dialect)}
              Append = ${run(session.append)}
              Offset = ${run(session.offset)} }

/// Moves a whole source through the entity's own operations, from the offset that
/// the server holds, and gives this entity.
member this.Send(source: obj, ?opts: (string * obj) list, ?ctrl: (string * obj) list) : ${cls} =
    this.Driver().Send(source, mapOf (defaultArg opts []), mapOf (defaultArg ctrl [])) |> ignore
    this

/// What resumes this session in another process: plain data, and a capability.
member this.Token() : Props = this.Driver().Token()

/// Gives an entity of its own for the session that a token names.
member this.Resume(token: obj) : ${cls} = this.Driver().Resume token :?> ${cls}

interface IBinarySession with
    member this.Send(source, ?opts, ?ctrl) = this.Send(source, ?opts = opts, ?ctrl = ctrl)
    member this.Token() = this.Token()
    member this.Resume token = this.Resume token
`
}


export {
  Entity,
  slotNames,
}
