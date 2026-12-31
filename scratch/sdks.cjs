// Scratch only: runs test/sdks.js for the chosen jobs, and leaves the others at once.
const Fs = require('node:fs')
const { spawnSync } = require('node:child_process')

const chosen = 'lean:open,lean:required,lean:public,lean:query,lean:cookie,lean:moved,lean:few,lean:two-required,lean:two-served,lean:signing,lean:signing-required,lean:client,lean:refresh,lean:bound,dart:open,dart:required,dart:public,haskell:open,haskell:required,haskell:public'.split(',').map((job) => job.split(':'))
const [verb, ...args] = process.argv.slice(2)
const out = 'generate' === verb ? args[0] : args[1]
const kept = out + '.model'
if ('generate' === verb) Fs.writeFileSync(kept, args[1] ?? 'open')
const model = Fs.readFileSync(kept, 'utf8')
const mine = chosen.filter(([, name]) => name === model)
if ('generate' === verb ? 0 === mine.length : !mine.some(([target]) => target === args[0])) {
  console.log('scratch: ' + verb + ' ' + args[0] + ' (' + model + ') left out')
  process.exit(0)
}
process.exit(spawnSync(process.execPath, ['test/sdks.js', verb, ...args], { stdio: 'inherit' }).status ?? 1)
