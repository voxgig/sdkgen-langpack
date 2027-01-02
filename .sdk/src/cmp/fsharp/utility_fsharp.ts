
import { LANG } from './Language_fsharp'


const fsString = LANG.string!.literal!

// The columns that a line may fill.
const WIDTH = 110

const LONG_MIN = -9223372036854775808n
const LONG_MAX = 9223372036854775807n


// A number of the type that readJson gives it: an int64 where one holds it.
function fsNumber(val: number): string {
  const text = String(val)
  if (!Number.isFinite(val)) return 'null'
  if (!/^-?\d+$/.test(text)) return text
  const whole = BigInt(text)
  return LONG_MIN <= whole && whole <= LONG_MAX ? text + 'L' : text + '.0'
}


function fsScalar(val: any): string {
  return null == val ? 'null' :
    'string' === typeof val ? fsString(val) :
      'number' === typeof val ? fsNumber(val) : String(val)
}


// A JSON value in the SDK's own maps and lists, `indent` levels in.
function fsValue(val: any, indent: number = 0): string {
  if (null == val || 'object' !== typeof val) return fsScalar(val)
  const isList = Array.isArray(val)
  const open = isList ? 'listOf' : 'mapOf'
  const pad = '    '.repeat(indent + 1)

  const entries = isList ? val.map((one: any) => fsValue(one, indent + 2)) :
    Object.entries(val).filter(([, one]) => undefined !== one)
      .map(([key, one]) => `${fsString(key)}, ${fsValue(one, indent + 2)}`)
  if (0 === entries.length) return open + ' []'

  const line = `${open} [ ${entries.join('; ')} ]`
  return fits(line, pad.length) ? line :
    `${open}\n${pad}[ ${entries.join('\n' + pad + '  ')} ]`
}


const fits = (line: string, column = 0) => !line.includes('\n') && column + line.length <= WIDTH


// Lines further in, but for the empty ones.
function indent(text: string, columns = 4): string {
  return text.split('\n').map((line) => '' === line ? '' : ' '.repeat(columns) + line).join('\n')
}


// A list of expressions: on one line where that holds it, else from the column that it
// starts at, or as a block where no column is known.
function fsList(items: string[], column?: number): string {
  if (0 === items.length) return '[]'
  const line = `[ ${items.join('; ')} ]`
  return fits(line, column) ? line :
    undefined === column ? `[\n${indent(items.join('\n'))}\n]` :
      `[ ${indent(items.join('\n'), column + 2).trim()} ]`
}


function fsLet(head: string, items: string[]): string {
  const line = `${head} = ${fsList(items, 0)}`
  return fits(line) ? line : `${head} =\n    ${fsList(items, 4)}`
}


// A call with these arguments, each on a line of its own where one does not hold them.
function fsCall(name: string, args: string[], column = 0): string {
  const line = [name, ...args].join(' ')
  return fits(line, column) ? line : `${name}\n${indent(args.join('\n'))}`
}


// The same of a method.
function fsMethod(name: string, args: string[], column = 0): string {
  const line = `${name}(${args.join(', ')})`
  return fits(line, column) ? line : `${name}(\n${indent(args.join(',\n'))}\n)`
}


function xmlText(text: string): string {
  return String(text).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;')
}


export {
  fits,
  fsCall,
  fsLet,
  fsList,
  fsMethod,
  fsString,
  fsValue,
  indent,
  xmlText,
}
