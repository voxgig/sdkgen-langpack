// Scratch only: puts the package files of one sdkgen commit in place of the installed ones.
const Fs = require('node:fs')
const Os = require('node:os')
const Path = require('node:path')
const { execFileSync } = require('node:child_process')

const sha = process.argv[2]
const dir = Fs.mkdtempSync(Path.join(Os.tmpdir(), 'sdkgen-'))
const git = (...args) => execFileSync('git', args, { cwd: dir, stdio: 'inherit' })
git('init', '-q')
git('fetch', '-q', '--no-tags', '--depth=1', 'https://github.com/voxgig/sdkgen', sha)
git('checkout', '-q', 'FETCH_HEAD')

const from = Path.join(dir, 'ts')
const to = Path.join(process.cwd(), 'node_modules', '@voxgig', 'sdkgen')
Fs.rmSync(to, { recursive: true, force: true })
const files = JSON.parse(Fs.readFileSync(Path.join(from, 'package.json'), 'utf8')).files
for (const pattern of ['package.json', ...files.filter((file) => !file.startsWith('!'))]) {
  for (const file of Fs.globSync(pattern, { cwd: from })) {
    Fs.cpSync(Path.join(from, file), Path.join(to, file), { recursive: true, verbatimSymlinks: true })
  }
}
console.log('sdkgen ' + sha + ' in place: ' + Fs.readdirSync(to).join(' '))
