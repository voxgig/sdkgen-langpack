import type { ErrorsWording, ExplanationWording, GraphqlWording, StationWording, Wording } from '@voxgig/sdkgen'

import {
  errorsDirectLead, exampleParts, explainDirect, explainFeatureClass, explainState,
} from '@voxgig/sdkgen'

import { LANG } from './Language_fsharp'
import { examplePairs, fenced, fsEachListed, fsPairCall, fsPairLet, opHead, printed } from './readme_fsharp'
import { fsString, indent } from './utility_fsharp'


const cap = (text: string) => text.charAt(0).toUpperCase() + text.slice(1)


// What a page does with a raw call's answer, whose `err` is there only where no
// response came.
const failed = `match result.TryGetValue "err" with
    | true, err -> printfn $"request failed: {err}"
    | _ -> printfn $"""request failed: {result["status"]}"""`


const errors: ErrorsWording = {
  feature: true,

  error: (Name) => ({
    code: 'err.Code', status: 'err.Status',
    missing: 'err.NotFound', message: 'err.Message',
    reach: `The error is a \`${Name}Error\`, so \`with :? ${Name}Error as err ->\` gives what failed:`,
  }),

  entity: (x) => {
    const { v } = exampleParts(LANG, x)
    const given = examplePairs(x)
    const body = 'list' === x.op ? fsEachListed(v, x.ent, given) :
      `${fsPairLet(v, opHead(x.ent, x.op), given)}\n${printed(v)}`
    return 'An entity operation raises an error where it fails, which `try` … `with` handles:\n\n' +
      fenced(`try\n${indent(body)}\nwith err ->\n    printfn $"${x.op} failed: {err.Message}"`)
  },

  direct: (route) => errorsDirectLead('Direct()', 'raise', 'the result as a map') +
    fenced(fsPairLet('result', 'client.Direct', [
      ['path', fsString(route.path)],
      ['method', fsString(route.method)],
      ['params', [[route.param, '"example_id"']]],
    ]) + `\n\nif not (unbox result["ok"]) then\n    ${failed}`),
}


const graphql: GraphqlWording = {
  method: 'Graphql()',
  direct: 'Direct()',
  signature: () => 'Graphql(query, ?variables, ?ctrl) : Props',
  types: ['string', '(string * obj) list', '(string * obj) list'],
  row: () => ['Graphql', '(query, ?variables, ?ctrl) : Props'],

  example: (x) => {
    const held = Object.entries(x.vars).map(([name, value]): [string, string] => [name, fsString(value)])
    const args = [fsString(x.text), ...(0 === held.length ? [] : [LANG.call!.grammar.map(held, x as any)])]
    return fenced(`let result = client.Graphql(\n    ${args.join(',\n    ')}\n)\n\n` +
      'if unbox result["ok"] then\n' +
      '    printfn "%s" (StructUtils.jsonify (result["data"]))\n' +
      `else\n    ${failed}`)
  },
}


const explanation: ExplanationWording = {
  featureKind: explainFeatureClass('F#', 'PrePoint', 'PreSpec', ' that inherits `BaseFeature`')
    .replace('a F# class', 'an F# class'),

  entityState: (x) => {
    const { v, factory } = exampleParts(LANG, x)
    const op = cap(x.op)
    return explainState(op, LANG.name, `let ${v} = ${factory}
${fsPairCall(`${v}.${op}`, examplePairs(x))} |> ignore

// ${v}.Data() gives the record that ${op} left in it
// ${v}.Match() gives the last match`, 'Make()')
  },

  direct: explainDirect('Direct()', 'Prepare()'),
}


// The station library has no port for F#.
const station: StationWording = {
  port: false,
}


const WORDING: Wording = {
  errors,
  graphql,
  explanation,
  station,
}


export {
  WORDING,
  failed,
}
