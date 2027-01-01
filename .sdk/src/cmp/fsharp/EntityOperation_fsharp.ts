
// Every operation runs in the entity's base class, as F#'s classes share it: what
// stands here is the operation's own name, its argument and what it gives.
const OPERATION: Record<string, { does: string, takes: string }> = {
  load: { does: 'Loads a record into this entity, which it gives.', takes: 'reqmatch' },
  list: { does: 'Lists records, each as an entity of its own.', takes: 'reqmatch' },
  create: { does: 'Creates a record, and gives this entity, which holds it.', takes: 'reqdata' },
  update: { does: 'Replaces a record, and gives this entity, which holds it.', takes: 'reqdata' },
  patch: { does: 'Changes what is given of a record, and gives this entity, which holds it.', takes: 'reqdata' },
  remove: { does: 'Removes a record. This entity, which it gives, keeps what it held.', takes: 'reqmatch' },
}


function entityOperation(opname: string, cls: string): string {
  const { does, takes } = OPERATION[opname]
  const member = opname.charAt(0).toUpperCase() + opname.slice(1)
  const list = 'list' === opname

  // A call without data is a mistake of the caller's, where one without a match can
  // mean every record, or the one that the entity holds.
  const given = 'reqdata' === takes ? 'reqdata: (string * obj) list' : '?reqmatch: (string * obj) list'
  const run = `this.Operate("${opname}", ${'reqdata' === takes ? 'Some reqdata' : 'reqmatch'}, ctrl)`

  return `/// ${does}
member this.${member}(${given}, ?ctrl: (string * obj) list) : ${cls}${list ? ' list' : ''} =
    ${list ? `${run} |> instancesIn<${cls}>` : `${run} |> ignore
    this`}
`
}


const OPERATIONS = Object.keys(OPERATION)


export {
  OPERATIONS,
  entityOperation,
}
