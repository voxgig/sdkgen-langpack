// Measures dart's walk of a call's values against earlier revisions, in place
// of the suites. For one run of the pack's own CI.

const Fs = require('node:fs')
const Os = require('node:os')
const Path = require('node:path')
const { spawnSync } = require('node:child_process')

const ROOT = Path.join(__dirname, '..', '..')

const REVS = {
  '0.19.1': '3e8bce81ae5b386e8516b353bf216f5ef8595e71',
  marked: '9ed4f1311d7dbdf88d1ba27ae36efa39732bf405',
}

// The last one whose walk left a loop in a value.
const UNMARKED = '2ab546946de14368bfa77b4fa1c62a35035164b9'

// What each dart job does.
const JOBS = {
  open: 'jit',
  required: 'aot',
  public: 'before',
  query: 'jit',
}

function sh(cmd, args, cwd, quiet) {
  const res = spawnSync(cmd, args, {
    cwd, encoding: 'utf8', stdio: quiet ? ['ignore', 'pipe', 'inherit'] : 'inherit', timeout: 600000,
  })
  return { code: null == res.status ? 'killed: ' + res.signal : res.status, out: res.stdout }
}

function must(cmd, args, cwd, quiet) {
  const res = sh(cmd, args, cwd, quiet)
  if (0 !== res.code) throw new Error([cmd, ...args].join(' ') + ' ended with ' + res.code)
  return res.out
}

// An SDK of the open model as the pack at a revision generates it, with the
// given files of this revision over its tests.
function sdkAt(name, sha, files) {
  const dir = Fs.mkdtempSync(Path.join(Os.tmpdir(), 'pack-' + name + '-'))
  if (0 !== sh('git', ['cat-file', '-e', sha + '^{commit}'], ROOT).code) {
    must('git', ['fetch', '-q', '--depth=1', 'origin', sha], ROOT)
  }
  must('git', ['worktree', 'add', '-q', '--force', '--detach', Path.join(dir, 'pack'), sha], ROOT)
  Fs.symlinkSync(Path.join(ROOT, 'node_modules'), Path.join(dir, 'pack', 'node_modules'))
  for (const [from, to] of files) {
    Fs.copyFileSync(Path.join(ROOT, from), Path.join(dir, 'pack', '.sdk', 'tm', 'dart', 'test', to))
  }
  must('node', ['test/sdks.js', 'generate', Path.join(dir, 'sdk'), 'open'], Path.join(dir, 'pack'), true)
  return Path.join(dir, 'sdk', 'dart')
}

function bench(model) {
  const job = JOBS[model]
  if (null == job) {
    console.log('dart (' + model + '): nothing to measure')
    return
  }
  const head = must('git', ['rev-parse', 'HEAD'], ROOT, true).trim()

  if ('before' === job) {
    const tm = '.sdk/tm/dart/test/'
    const cwd = sdkAt('before', UNMARKED,
      ['call_test.dart', 'plain_test.dart'].map((name) => [tm + name, name]))
    const main = Path.join(cwd, 'test', 'main.dart')
    Fs.writeFileSync(main, Fs.readFileSync(main, 'utf8').split('\n')
      .filter((line) => !/_test\b/.test(line) || /\b(call|plain)_test\b/.test(line)).join('\n'))
    must('dart', ['pub', 'get'], cwd, true)
    console.log('before: ended with ' + sh('timeout', ['300', 'dart', 'run', 'test/main.dart'], cwd).code)
    return
  }

  for (const [name, sha] of [...Object.entries(REVS), ['now', head]]) {
    const cwd = sdkAt(name, sha, [['test/bench/plain_bench.dart', 'plain_bench.dart']])
    must('dart', ['pub', 'get'], cwd, true)
    const args = 'now' === name ? ['linked'] : []
    console.log('\nbench ' + name + ' (' + job + ', ' + sha.slice(0, 7) + ')')
    if ('aot' === job) {
      must('dart', ['compile', 'exe', 'test/plain_bench.dart', '-o', 'bench.exe'], cwd, true)
      must(Path.join(cwd, 'bench.exe'), args, cwd)
    }
    else {
      must('dart', ['run', 'test/plain_bench.dart', ...args], cwd)
    }
  }
}

module.exports = { bench }

if (require.main === module) bench(process.argv[2])
