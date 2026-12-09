// The credential mark is the auth step's alone. A feature that wraps the
// transport may run after the auth step, or on a thread the timeout feature
// abandons with the call's context, so a mark written there would be wrong.

const { test, describe } = require('node:test')
const { ok, notDeepStrictEqual, deepStrictEqual } = require('node:assert')

const Fs = require('node:fs')
const Path = require('node:path')

const TM = Path.resolve(__dirname, '..', '.sdk', 'tm')

// Where each target's auth step lives, and where its features do.
const TARGETS = {
  dart: { step: 'lib/utility/PrepareAuthUtility.dart', features: ['lib/feature'] },
  haskell: { step: 'src/SdkRuntime.hs', features: ['src/feature', 'src/SdkFeatures.hs'] },
  lean: {
    step: 'src/SdkUtility.lean',
    features: ['src/feature', 'src/SdkFeature.lean', 'src/SdkFeatures.lean'],
  },
}

const VENDORED = /[\\/](sekreto|plugin|ffi)[\\/]/

// Each target's spelling of the mark on the call's context.
const MARK = new RegExp([
  /\bout\[\s*'credential'\s*\]/,
  /\bsetp\s+\w+\s+"credential"/,
  /"out"\)\s*"credential"/,
].map((re) => re.source).join('|'))


function files(path) {
  if (!Fs.statSync(path).isDirectory()) return [path]
  return Fs.readdirSync(path).flatMap((name) => files(Path.join(path, name)))
}


function marks(file) {
  return Fs.readFileSync(file, 'utf8').split('\n').flatMap((line, n) =>
    MARK.test(line) ? [Path.relative(TM, file) + ':' + (n + 1)] : [])
}


describe('only the auth step marks a credential', () => {
  for (const [target, where] of Object.entries(TARGETS)) {
    test(target + ': the auth step marks, and no feature does', () => {
      const root = Path.join(TM, target)
      notDeepStrictEqual(marks(Path.join(root, where.step)), [],
        target + ': the pattern does not see the auth step mark')

      const sources = where.features.flatMap((rel) => files(Path.join(root, rel)))
        .filter((file) => !VENDORED.test(file) && /\.(dart|hs|lean)$/.test(file))
      ok(sources.some((file) => /secrets/i.test(file)), target + ': no secrets feature source was read')
      deepStrictEqual(sources.flatMap(marks), [])
    })
  }
})
