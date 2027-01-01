
import {
  cmp, File, Folder, Content,
  codecsUsed,
} from '@voxgig/sdkgen'


// GENERATED, NOT COPIED: the codec sources are trimmed to what the model's
// points use, so the index naming them is written per model.
const CodecIndex = cmp(function CodecIndex(props: any) {
  const { model } = props.ctx$
  const { target } = props

  Folder({ name: 'utility/codec' }, () => {
    File({ name: 'CodecIndex.' + target.ext }, () => {
      Content(render(model.const.Name, codecsUsed(model)))
    })
  })
})


function render(Name: string, used: { form: boolean, multipart: boolean, raw: boolean }): string {
  const entries: string[] = []

  if (used.form) {
    entries.push('"form", box (encodeForm: BodyEncoder)')
  }

  if (used.multipart) {
    entries.push('"multipart", box (encodeMultipart: BodyEncoder)', '"multipartBoundary", box multipartBoundary')
  }

  if (used.raw) {
    entries.push('"raw", box readRaw')
  }

  const list = 0 === entries.length ? '[]' : '[ ' + entries.join('\n          ') + ' ]'

  return `// ${Name} SDK utility: the body codecs this model's points use; generated per model.

[<AutoOpen>]
module ${Name}Sdk.Util.CodecIndex

open ${Name}Sdk

let internal codecIndex () : Props =
    mapOf
        ${list}
`
}


export {
  CodecIndex
}
