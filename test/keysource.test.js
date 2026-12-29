// A server answers a second request with a known idempotency key by the first
// one's answer, so a key that another program or run can draw loses a write.

const { test, describe } = require('node:test')
const { ok, deepStrictEqual } = require('node:assert')

const Fs = require('node:fs')
const Path = require('node:path')

const { PKG, TARGETS } = require('./stage')


const TM = Path.join(PKG, '.sdk', 'tm')

// Where each target draws a key and the two ids of clienttrack, and the
// function that draws them, with the source it reads.
const ROWS = {
  dart: {
    draws: [
      ['dart/lib/feature/idempotency/IdempotencyFeature.dart', /return randomHex\(24\);/g, 1],
      ['dart/lib/feature/clienttrack/ClienttrackFeature.dart', /\+ randomHex\(18\);/g, 1],
    ],
    helper: ['dart/lib/utility/RandomUtility.dart', /Random\.secure\(\)/],
  },
  haskell: {
    draws: [['haskell/src/SdkFeatures.hs', /_ -> .*\brandomHex (?:24|18)$/gm, 2]],
    helper: ['haskell/src/SdkRuntime.hs', /^randomBytes = randomBytesFrom "\/dev\/urandom"$/m],
  },
  lean: {
    draws: [['lean/src/SdkFeatures.lean', /← randomHex (?:12|9)\b/g, 3]],
    helper: ['lean/src/SdkFeature.lean', /IO\.getRandomBytes/],
  },
}

// Generators that a constant or a count starts, and dart's own.
const ORDINARY = /\bRandom\(\)|\bnewIORef 123456789\b|\bnextSeq\b|\bgenId : SIO|\bmkStdGen\b/

// Retries and made-up records may repeat.
const MAY_REPEAT = ['dart/lib/Context.dart', 'dart/lib/feature/retry/RetryFeature.dart',
  'dart/lib/feature/test/TestFeature.dart']


function read(file) {
  return Fs.readFileSync(Path.join(TM, file), 'utf8')
}

function sources(dir) {
  return Fs.readdirSync(Path.join(TM, dir), { withFileTypes: true }).flatMap((entry) => {
    const path = dir + '/' + entry.name
    return entry.isDirectory() ? ('secrets' === entry.name ? [] : sources(path)) : [path]
  })
}


describe('keys and ids come from the system\'s random source', () => {

  test('every target has a row', () => {
    deepStrictEqual(Object.keys(ROWS).sort(), [...TARGETS].sort())
  })

  for (const [target, row] of Object.entries(ROWS)) {
    test(target + ': an idempotency key and a client id repeat in no other run', () => {
      for (const [file, draw, count] of row.draws) {
        deepStrictEqual((read(file).match(draw) || []).length, count, file + ' does not draw as ' + draw)
      }
      const [file, source] = row.helper
      ok(source.test(read(file)), file + ' does not read ' + source)

      const root = target + ('dart' === target ? '/lib' : '/src')
      deepStrictEqual(sources(root).filter((path) =>
        !MAY_REPEAT.includes(path) && ORDINARY.test(read(path))), [])
    })
  }
})
