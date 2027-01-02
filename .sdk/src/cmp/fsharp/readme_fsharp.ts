import type { ExampleInput, OptionPairs } from '@voxgig/sdkgen'
import {
  canonToType, clientPairs, credentialIds, exampleParts, exampleValue, fact, featureDocs, mockExample,
  serverVariableOption,
} from '@voxgig/sdkgen'

import { KIT, nom } from '@voxgig/apidef'

import { LANG, fsharpAccessor, pairs } from './Language_fsharp'
import { fsString, indent } from './utility_fsharp'


// The columns that a line of an example may fill.
const COLUMNS = 92


const isNested = (value: any): value is OptionPairs => Array.isArray(value)


function pairLine(given: OptionPairs): string {
  return pairs(given.map(([name, value]) =>
    [name, isNested(value) ? 'props ' + pairLine(value) : value]))
}


// A call's pairs, this many columns in: on one line where that holds them. A pair may
// have a note beside it.
function pairList(given: OptionPairs, column = 0): string {
  const line = pairLine(given)
  const isNoted = given.some(([, , note]) => null != note)
  if (!isNoted && column + line.length <= COLUMNS) return line

  const lines = given.map(([name, value, note]) => {
    const key = fsString(name) + ', '
    const held = key + (isNested(value) ? 'props ' + pairList(value, column + key.length + 10) : value)
    return (1 === given.length ? `(${held})` : held) + (null == note ? '' : ' // ' + note)
  })
  return `[\n${indent(lines.join('\n'))}\n]`
}


function fsPairCall(head: string, given: OptionPairs | null, column = 0): string {
  return null == given ? head + '()' : `${head} ${pairList(given, column + head.length + 1)}`
}


function fsPairLet(name: string, head: string, given: OptionPairs | null): string {
  const named = `let ${name} = `
  return named + fsPairCall(head, given, named.length)
}


function examplePairs(x: ExampleInput): OptionPairs | null {
  const call = LANG.call!
  const grammar = { ...call.grammar, map: (given: [string, string][]) => JSON.stringify(given) }
  const { arg } = exampleParts({ ...LANG, call: { ...call, grammar } }, x)
  return '' === arg ? null : JSON.parse(arg)
}


function opHead(ent: any, op: string): string {
  return `client.${fsharpAccessor(nom(ent, 'Name'))}().${op.charAt(0).toUpperCase() + op.slice(1)}`
}


function varOf(ent: any): string {
  const name = LANG.call!.varName(ent.name)
  return ['client', 'err', 'item', 'record', 'records', 'result'].includes(name) ? name + '_' : name
}


// A value of this type, which for a text is this one.
function typed(type: any, text = 'example'): string {
  return exampleValue(LANG.call!.grammar, type, text)
}


const printed = (name: string): string => `printfn "%s" (StructUtils.jsonify (${name}.Data()))`


// The head of a loop holds one line, so a longer call has its result named first.
function fsEachListed(own: string, ent: any, given: OptionPairs | null): string {
  const call = fsPairCall(opHead(ent, 'list'), given, `for ${own} in `.length)
  const isLong = call.includes('\n')
  return (isLong ? `let records = ${call}\n\n` : '') +
    `for ${own} in ${isLong ? 'records' : call} do\n    ${printed(own)}`
}


// The modules that this code names. A page opens them before its first use of each.
function opens(model: any, code: string): string {
  const sdk = model.const.Name + 'Sdk'
  const named: [RegExp, string][] = [
    [/\b(Environment|Exception)\b/, 'System'],
    [/\bFile\.|\bFileStream\b/, 'System.IO'],
    [/./, sdk],
    [/\bEntitySlot\b|\w+EntitySlot\b/, sdk + '.Entity'],
    [/\bStructUtils\b/, 'Voxgig.Struct'],
  ]
  return named.filter(([used]) => used.test(code)).map(([, name]) => `open ${name}\n`).join('')
}


function fenced(code: string): string {
  return '```fsharp\n' + code.trim() + '\n```\n\n'
}


const SIGNER = 'feature.hmac.active'


// The feature that signs, where the primary scheme asks for it: whether every client
// starts with it, which then needs the scheme's options for any request.
function signer(model: any, target: any): { on: boolean } | undefined {
  return !fact(model.main[KIT], 'schemes').some((one: any) => one.primary && 'hmac' === one.kind) ? undefined :
    featureDocs(model, target).find((one: any) => 'hmac' === one.name)
}


// Those of the primary scheme's options that are asked for, each read from the
// environment. Where the scheme signs, the feature that does is beside them, unless every
// client starts with it.
function credentialPairs(model: any, target: any, isShown: (id: string, at: number) => boolean):
  [string, any][] {
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const given = credentialIds(model).slice(0, 2)
    .map((id, at): [string, string] =>
      [id, `Environment.GetEnvironmentVariable ${fsString([env.apikey, env.secret][at])}`])
    .filter(([id], at) => isShown(id, at))
  return 0 < given.length && false === signer(model, target)?.on ? [...given, [SIGNER, 'true']] : given
}


// The server variables that have no default, which a live client is refused without.
function variablePairs(model: any): [string, any][] {
  const variables = fact(model.main[KIT], 'server').filter((one: any) => one.required)
  return 0 === variables.length ? [] : [[serverVariableOption(model),
    variables.map((one: any) => [one.name, fsString(`<${one.name}>`)])]]
}


// The options of a client that a page creates, each at its path: the credential where
// shown, each server variable without a default, an example's own, and those that the
// model requires, a feature's where `on` names it.
function quickOptions(model: any, target: any, showKey: boolean, showSecret: boolean,
  own: [string, any][] = [], on: string[] = []): OptionPairs {
  const given = credentialPairs(model, target, (_id, at) => [showKey, showSecret][at])
    .filter(([id]) => !own.some(([other]) => id === other))
  return clientPairs(model, target, LANG, [...given, ...variablePairs(model), ...own], on)
}


function clientLet(model: any, options: OptionPairs): string {
  return fsPairLet('client', model.const.Name + 'SDK', 0 === options.length ? null : options)
}


function shownOptions(model: any, target: any, quick: { key: boolean }, own: [string, any][] = [],
  on: string[] = []): OptionPairs {
  return quickOptions(model, target, quick.key, quick.key && fact(model.main[KIT], 'auth').secret,
    own, on)
}


// A client in test mode, seeded with the record that its call reads, and that call.
function testExample(model: any, ent: any, op: string | null):
  { client: string, call: OptionPairs | null, isSeeded: boolean } {
  const { key, record, call } = mockExample(ent, op, (item) => typed(item.type, item.text))
  const make = model.const.Name + 'SDK.TestSDK'
  const client = null == record ? fsPairLet('client', make, null) :
    fsPairLet('record', 'props', record) + '\n\n' +
    fsPairLet('client', make, [['entity', [[ent.name, [[key, 'record']]]]]])
  return {
    client,
    call: null == call || 0 === call.length ? null : call,
    isSeeded: null != record,
  }
}


const typeCell = (type: any): string => canonToType(type, LANG).replace(/\|/g, '\\|')


export {
  clientLet,
  credentialPairs,
  examplePairs,
  fenced,
  fsEachListed,
  fsPairCall,
  fsPairLet,
  opHead,
  opens,
  pairList,
  printed,
  quickOptions,
  shownOptions,
  signer,
  testExample,
  typeCell,
  typed,
  variablePairs,
  varOf,
}
