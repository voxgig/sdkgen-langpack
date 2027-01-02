import type { FileLang, OptionPairs } from '@voxgig/sdkgen'
import {
  entityClassName, entityCollection, entitySession, entitySlots, fact, fileCallItems,
  fileExampleText, fileExampleVarName, fileMethods, optionPath, sessionMatchItems, slotMatchItems,
  slotMedia,
} from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { slotNames } from './Entity_fsharp'
import { LANG, fsharpAccessor } from './Language_fsharp'
import { clientLet, fsPairCall, fsPairLet, opens, pairList, shownOptions, typed } from './readme_fsharp'
import { fsString } from './utility_fsharp'


// The names that the file examples declare beside the entity's own variable.
const LOCALS = ['client', 'content', 'err', 'handle', 'head', 'source', 'token']


// What a file example passes, each with the value that the example writes for it.
function pairsOf(entity: any, items: any[]): OptionPairs {
  return items.map((item: any) => [item.name, typed(item.type, fileExampleText(entity, item))])
}


// An entity's files, as the README and the reference of this target show them.
function fileLang(model: any, entity: any, target: any): FileLang {
  const { feature, plugins } = fileMethods(model, target)
  const slots = entitySlots(entity)
  const cls = entityClassName(entity, entityCollection(model))
  const ErrorName = model.const.Name + 'Error'
  const named = fileExampleVarName(LANG.call!.varName(entity.name), LANG, LOCALS)
  const own = ['err', 'result'].includes(named) ? named + '_' : named

  const constants = Object.fromEntries(slotNames(slots).map(([constant, slot]) => [slot, constant]))
  const handle = (slot: string) =>
    `${own}.Binary(${'' === slot ? '' : `${cls}Slot.${constants[slot]}`})`

  const quick = fact(model.main[KIT], 'quick').readme
  const opened = !feature ? '' : clientLet(model, shownOptions(model, target, quick,
    [['feature.binary.active', 'true']], ['binary'])) + '\n\n'
  const program = (body: string) => {
    const code = opened + body
    return opens(model, code) + '\n' + code
  }
  const matched = (slot: any, way: 'read' | 'write') => {
    const match = pairsOf(entity, slotMatchItems(entity, slot, way))
    return `let ${own} = client.${fsharpAccessor(entity.Name)}()\n` +
      (0 === match.length ? '' : fsPairCall(own + '.Match', match) + ' |> ignore\n') + '\n'
  }

  const buffer = optionPath(model, 'limit.buffer')
  const within = null == buffer ? '' : `, within \`${buffer}\``
  const reader = slots.find((slot: any) => null != slot.read)
  const writer = slots.find((slot: any) => null != slot.write)

  // A part is asked of a version, and no example can name the one that a server holds.
  const isWhole = null != reader && slotMatchItems(entity, reader, 'read')
    .some((item: any) => 'if-range' === item.name.toLowerCase())
  const read = null == reader ? undefined : program(matched(reader, 'read') + (!feature ?
    `let content = ${handle(reader.name)}.Bytes()\nprintfn "%d bytes" content.Length` :
    `let handle = ${handle(reader.name)}
let ${isWhole ? 'content' : 'head'} = handle.Bytes${isWhole ? '()' :
      ' [ ("range", props [ "start", 0; "length", 4 ]) ]'}
printfn "%d bytes of %s" ${isWhole ? 'content' : 'head'}.Length (StructUtils.jsonify (handle.Info()))`))

  const mediatype = null == writer ? undefined : slotMedia(entity, writer).write
  const isTyped = null != mediatype && !mediatype.includes('*')
  const canDigest = feature && plugins.includes('digest')
  const write = null == writer ? undefined : program(matched(writer, 'write') +
    `let source = BinarySource.Bytes(${BYTES}${isTyped ? `, mediatype = ${fsString(mediatype)}` : ''})
${handle(writer.name)}.Put(source${canDigest ? ', [ ("digest", "sha-256") ]' : ''}) |> ignore`)

  const file = fsString(entity.name + '.bin')
  const resume = null == reader || isWhole ? undefined : program(matched(reader, 'read') +
    `let handle = ${handle(reader.name)}

try
    handle.Save(${file}, [ ("keepPartial", true) ]) |> ignore
with :? ${ErrorName} as err when not (isNull err.Resume) ->
    handle.Save(${file}, [ ("resume", err.Resume) ]) |> ignore`)

  return {
    fence: 'fsharp',
    data: '`Data()`',
    handle,
    control: 'Every method is synchronous. `opts` and `ctrl` are lists of pairs, and either may be ' +
      'left out. The control takes the caller\'s `signal`, a `CancellationToken`' + (feature ?
        ', and a `progress` function, a `Props -> unit` called with a record of `slot`, ' +
        '`direction`, `count`, `total`, `attempt` and `restarted` at most every 100 ms and once ' +
        'at the end.' : '.'),
    read,
    write,
    resumeOption: {
      keep: '`"keepPartial", true`',
      resume: '`resume`',
      error: `the \`${ErrorName}\`'s \`Resume\``,
    },
    resume,
    session: {
      send: {
        name: '`Send()`',
        sig: 'Send(source, ?opts, ?ctrl)',
        returns: cls,
        desc: 'Sends a source from the offset the server holds, in appends of at most the ' +
          '`chunk` option\'s bytes, else the feature\'s `session.chunk`, and gives the entity. ' +
          'The control takes the handle\'s `signal` and `progress`.',
      },
      token: {
        name: '`Token()`',
        sig: 'Token()',
        returns: 'Props',
        desc: 'Plain data that resumes this session in another client or process: the entity, ' +
          'its match, the offset, the size, and the session URL where the server gave one. It is ' +
          'a capability, registered as a secret.',
      },
      resume: {
        name: '`Resume()`',
        sig: 'Resume(token)',
        returns: cls,
        desc: 'A new entity, ready to `Send()` from the token\'s offset. The token may come back ' +
          'from JSON. One for another entity or dialect, or a malformed one, fails with ' +
          '`binary_resume_invalid`.',
      },
    },
    sessionExample: sessionExample(entity, own, ErrorName, program),
    methods: {
      bytes: {
        name: '`Bytes()`',
        sig: 'Bytes(?opts, ?ctrl)',
        returns: 'byte[]',
        desc: feature ?
          `The content, whole or one \`range\` (\`start\` and \`length\`, or \`last\`)${within}. ` +
          'Options: `range`, `acceptWhole`, `ifMatch`.' :
          `The whole content${within}.`,
      },
      put: {
        name: '`Put()`',
        sig: 'Put(source, ?opts, ?ctrl)',
        returns: cls,
        desc: 'Sends a source as the content, and gives the entity.' + (!feature ? '' :
          ' Options: `ifMatch`, `ifNoneMatch`' + (canDigest ?
            ', and `digest` (`"sha-256"` or `"sha-512"`).' : '.')),
      },
      info: {
        name: '`Info()`',
        sig: 'Info()',
        returns: 'Props',
        desc: 'What the server said of this slot\'s last completed transfer: `status`, `name`, ' +
          '`size`, `type`, `etag`, `digest` and `range`, each where it said it. It is `null` ' +
          'before one.',
      },
      stream: {
        name: '`Stream()`',
        sig: 'Stream(?opts, ?ctrl)',
        returns: 'BinaryDownload',
        desc: 'The content as it arrives, one chunk in memory: a `System.IO.Stream`, whose `Info` ' +
          'holds what the server said. Disposing it cancels the call. The operation completes at ' +
          'the headers, and the last read verifies the length and the digest. Options as `Bytes()`.',
      },
      open: {
        name: '`Open()`',
        sig: 'Open(?opts, ?ctrl)',
        returns: 'BinaryDownload',
        desc: 'The same reader as `Stream()`.',
      },
      pipe: {
        name: '`Pipe()`',
        sig: 'Pipe(sink, ?opts, ?ctrl)',
        returns: cls,
        desc: 'Copies the content into a writable `Stream`, which stays the caller\'s to close, or ' +
          'to a `byte[] -> unit` given each chunk, and gives the entity.',
      },
      save: {
        name: '`Save()`',
        sig: 'Save(path, ?opts, ?ctrl)',
        returns: cls,
        desc: 'Writes the content to a temporary file beside `path`, moved into place when whole. ' +
          'An existing file is kept unless `overwrite` is `true`.',
      },
      saveInto: {
        name: '`SaveInto()`',
        sig: 'SaveInto(dir, ?opts, ?ctrl)',
        returns: cls,
        desc: 'As `Save()`, into `dir` under the server\'s file name made safe, else the `name` ' +
          'option.',
      },
      token: {
        name: '`Token()`',
        sig: 'Token()',
        returns: 'Props',
        desc: 'The resume token of this slot\'s last download kept partial, as plain data, or ' +
          '`null` where there is none.',
      },
    },
  }
}


const BYTES = '[| 1uy; 2uy; 3uy; 4uy |]'


// A session that its create opens, sent, and where that fails resumed from its token.
function sessionExample(entity: any, own: string, ErrorName: string,
  program: (body: string) => string): string | undefined {
  if (null == entitySession(entity) || null == entity.op?.create) {
    return undefined
  }
  const given = pairsOf(entity, fileCallItems(entity, 'create')).map(([name, value]): [string, string] =>
    [name, 'size' !== name ? value : '1' === value ? '4' : '1.0' === value ? '4.0' : value])
  const held = pairsOf(entity, sessionMatchItems(entity))
  const accessor = `client.${fsharpAccessor(entity.Name)}()`
  return program(`let source = BinarySource.Bytes ${BYTES}
${fsPairLet(own, accessor + '.Create', given)}
${0 === held.length ? '' : `${own}.Match ${pairList(held)} |> ignore\n`}
try
    ${own}.Send source |> ignore
with :? ${ErrorName} ->
    let token = ${own}.Token()
    ${accessor}.Resume(token).Send source |> ignore`)
}


export {
  fileLang,
}
