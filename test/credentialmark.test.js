// The credential mark is the auth step's alone. A feature that wraps the
// transport may run after the auth step, or on a thread the timeout feature
// abandons with the call's context, so a mark written there would be wrong.

const { test, describe } = require('node:test')
const { ok, notDeepStrictEqual, deepStrictEqual, match } = require('node:assert')

const Fs = require('node:fs')
const Path = require('node:path')

const TM = Path.resolve(__dirname, '..', '.sdk', 'tm')

// Where each target's auth step lives, where its features do, and where the
// error a 401 or 403 becomes reads the mark.
const TARGETS = {
  dart: {
    step: 'lib/utility/PrepareAuthUtility.dart', features: ['lib/feature'],
    hint: 'lib/utility/ResultBasicUtility.dart',
  },
  haskell: { step: 'src/SdkRuntime.hs', features: ['src/feature', 'src/SdkFeatures.hs'], hint: 'src/SdkRuntime.hs' },
  lean: {
    step: 'src/SdkUtility.lean',
    features: ['src/feature', 'src/SdkFeature.lean', 'src/SdkFeatures.lean'],
    hint: 'src/SdkUtility.lean',
  },
}

// Each target's spelling of the mark's `feature`: the feature the chosen set
// needed and the client has off.
const FEATURE = {
  dart: /'feature':\s*feature\b/,
  haskell: /\("feature",\s*Str\s+\w+\)/,
  lean: /\("feature",\s*\.str\s+\w+\)/,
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


describe('the mark names the feature the chosen set needed', () => {
  for (const [target, where] of Object.entries(TARGETS)) {
    test(target + ': the auth step names hmac or secrets, and a 401 says the feature is not active', () => {
      const step = Fs.readFileSync(Path.join(TM, target, where.step), 'utf8')
      match(step, FEATURE[target], target + ': the mark carries no feature')
      for (const name of ['hmac', 'secrets']) {
        match(step, new RegExp('["\']' + name + '["\']'), target + ': the auth step never names ' + name)
      }
      const hint = Fs.readFileSync(Path.join(TM, target, where.hint), 'utf8')
      match(hint, /feature is not active/, target + ': the 401 ending does not name the feature')
    })
  }
})
