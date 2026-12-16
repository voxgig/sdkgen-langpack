// stream() yields what an operation returns and sends no body of its own:
// nothing reads a body attached under these names, so attaching one claims
// an upload that never happens.

const { test, describe } = require('node:test')
const { deepStrictEqual } = require('node:assert')

const Fs = require('node:fs')
const Path = require('node:path')

const { PKG } = require('./stage')


const SDK = Path.join(PKG, '.sdk')

const VENDORED = /[\\/](struct|voxgigstruct|voxgig_struct|sekreto|plugins|node_modules)[\\/]/

const CLAIM = /body\$|stream[_-]?out/i


function files(dir) {
  return Fs.readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
    const path = Path.join(dir, entry.name)
    return entry.isDirectory() ? files(path) : [path]
  })
}


describe('stream() claims no upload', () => {

  for (const tree of ['src/cmp', 'tm']) {
    test(tree + ': nothing attaches a body to a stream call', () => {
      const found = []
      for (const file of files(Path.join(SDK, tree))) {
        if (VENDORED.test(file)) continue
        const lines = Fs.readFileSync(file, 'utf8').split('\n')
        lines.forEach((line, n) => {
          if (CLAIM.test(line)) {
            found.push(Path.relative(SDK, file) + ':' + (n + 1))
          }
        })
      }
      deepStrictEqual(found, [])
    })
  }
})
