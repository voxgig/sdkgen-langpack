// The offline examples of a generated README: each a test client and one call
// of an operation. The suite reads them; `sdks.js` builds and runs them.

const Fs = require('node:fs')
const Path = require('node:path')


function codeBlocks(text, fence) {
  return [...text.matchAll(/^```(\w+)\n([\s\S]*?)^```$/gm)]
    .filter((m) => fence === m[1]).map((m) => m[2])
}


// The pages that show one, how each builds its client and makes its call, and
// the seed of a record of `name` under `key`.
const OFFLINE = {
  dart: {
    pages: ['README.md', 'dart/README.md'],
    client: /SDK\.test\(/,
    call: /\bawait client\.\w+\(\)\.(?:load|list|create|update|patch|remove)\(/,
    seeds: (name, key) => new RegExp("SDK\\.test\\(\\{\\s*'entity': \\{\\s*'" + name +
      "': \\{\\s*'" + key + "': \\{"),
  },
  fsharp: {
    pages: ['README.md', 'fsharp/README.md'],
    client: /SDK\.TestSDK(?: \[|\(\))/,
    call: /\bclient\.\w+\(\)\.(?:Load|List|Create|Update|Patch|Remove)\b/,
    seeds: (name, key) => new RegExp('\\blet record = props \\[[\\s\\S]*SDK\\.TestSDK \\[\\s*' +
      '\\("entity", props \\[\\s*\\("' + name + '", props \\[ \\("' + key + '", record\\) \\]\\)'),
  },
  haskell: {
    pages: ['README.md', 'haskell/README.md'],
    client: /\bSdk\.testSdk/,
    call: /\bSdk\.e(?:Load|List|Create|Update|Patch|Remove)\b/,
    seeds: (name, key) => new RegExp('jo \\[\\("' + key + '", \\w+\\)\\]\\s+' +
      '\\w+ <- jo \\[\\("' + name + '", \\w+\\)\\]\\s+' +
      'seed <- jo \\[\\("entity", \\w+\\)\\]\\s+\\w+ <- Sdk\\.testSdk seed VNoval\\b'),
  },
  lean: {
    pages: ['lean/README.md'],
    client: /\bSdk\.testSdk0\b/,
    call: /\b[A-Z]\w*\.(?:load|list|create|update|patch|remove) sdk\b/,
    seeds: (name, key) => new RegExp('"existing", ← newMap #\\[\\("' + name +
      '", ← newMap #\\[\\("' + key + '", record\\)\\]\\)\\]\\)\\]\\s+let sdk ← Sdk\\.testSdk0 seed\\b'),
  },
}


// The README's example of a document of the caller's own, which only the SDK of
// a GraphQL API shows, as a program: what makes a client no server answers, and
// what the example then prints. Lean has no such request.
const OWN_DOCUMENT = {
  dart: {
    call: /\bawait client\.graphql\(/,
    program: (code) => "final client = DemoSDK({'token': 'k1', 'base': 'http://127.0.0.1:1'});\n" + code,
    prints: /^request failed: /m,
  },
  fsharp: {
    call: /\bclient\.Graphql\(/,
    program: (code) => 'let client = DemoSDK [ "token", "k1"; "base", "http://127.0.0.1:1" ]\n' + code,
    prints: /^request failed: /m,
  },
  haskell: {
    call: /\bF\.graphql\b/,
    program: (code) => code.replace(/^  opts <- jo \[/m, '  opts <- jo [("base", Str "http://127.0.0.1:1"), '),
    prints: /\bmessage:/,
  },
}

function documentExamples(pages, target) {
  const own = OWN_DOCUMENT[target]
  const page = target + '/README.md'
  return null == own ? [] : codeBlocks(String(pages[page] ?? ''), target)
    .filter((code) => own.call.test(code))
    .map((code) => ({ path: page, code: own.program(code), prints: own.prints }))
}


// `pages` maps a page's path to its text.
function offlineExamples(pages, target) {
  const { pages: paths, client, call } = OFFLINE[target]
  return paths.flatMap((path) => codeBlocks(String(pages[path] ?? ''), target)
    .filter((code) => client.test(code) && call.test(code))
    .map((code) => ({ path, code })))
}


// Builds what the Makefile of the SDK would, from a file of its own.
const HASKELL_RULE = `
readme:
	@mkdir -p $(BUILDDIR)
	$(GHC) -O0 $(HSPATH) -outputdir $(BUILDDIR) -o $(BUILDDIR)/$(NAME) $(NAME).hs $(HSLINK)
	$(BUILDDIR)/$(NAME)
`

// Where the executables of the examples start in the lakefile.
const LEAN_MARK = '\n# The offline examples of the README.\n'

// The command that builds and runs each example against the SDK in `dir`, once
// their sources are written there.
const PROGRAMS = {
  dart: (dir, examples) => {
    const pkg = /^name: (\S+)$/m.exec(Fs.readFileSync(Path.join(dir, 'pubspec.yaml'), 'utf8'))[1]
    Fs.mkdirSync(Path.join(dir, 'example'), { recursive: true })
    return examples.map(({ code }, i) => {
      const file = 'example/readme' + i + '.dart'
      Fs.writeFileSync(Path.join(dir, file), /\bmain\(\)/.test(code) ? code :
        "import 'package:" + pkg + "/DemoSDK.dart';\n\nFuture<void> main() async {\n" + code + '}\n')
      return ['dart', 'run', file]
    })
  },
  // A page opens its modules once, above the first block that names them.
  fsharp: (dir, examples) => examples.map(({ code }, i) => {
    const file = 'readme' + i + '.fsx'
    const opens = ['DemoSdk', 'Voxgig.Struct'].map((name) => 'open ' + name + '\n')
    Fs.writeFileSync(Path.join(dir, file), '#r "bin/Debug/net8.0/DemoSDK.dll"\n' +
      opens.filter((line) => !code.includes(line)).join('') + code)
    return ['dotnet', 'fsi', '--exec', '--nologo', file]
  }),
  haskell: (dir, examples) => {
    Fs.writeFileSync(Path.join(dir, 'readme.mk'), HASKELL_RULE)
    return examples.map(({ code }, i) => {
      Fs.writeFileSync(Path.join(dir, 'Readme' + i + '.hs'), code)
      return ['make', '-f', 'Makefile', '-f', 'readme.mk', 'readme', 'NAME=Readme' + i]
    })
  },
  lean: (dir, examples) => {
    const file = Path.join(dir, 'lakefile.toml')
    const own = Fs.readFileSync(file, 'utf8').split(LEAN_MARK)[0]
    Fs.writeFileSync(file, own + LEAN_MARK + examples.map((_, i) => `
[[lean_exe]]
name = "readme${i}"
srcDir = "test"
root = "Readme${i}"
moreLeancArgs = ["-O0"]
`).join(''))
    return examples.map(({ code }, i) => {
      Fs.writeFileSync(Path.join(dir, 'test', 'Readme' + i + '.lean'), code)
      return ['make', 'exe', 'EXE=readme' + i]
    })
  },
}


// A member of a record such as `id: test01`, as a target prints one: `{id:test01}`,
// `id: test01` or `"id": "test01"`.
function printed(member) {
  return new RegExp('\\b' + member.replace(': ', '"?: ?"?') + '\\b')
}


// Runs each example in turn. `exec` runs a command in `dir`, and answers its
// exit code and what it printed.
async function runExamples(target, dir, examples, exec) {
  const results = []
  for (const [i, command] of PROGRAMS[target](dir, examples).entries()) {
    results.push({ ...examples[i], ...await exec(command) })
  }
  return results
}


module.exports = { OFFLINE, OWN_DOCUMENT, codeBlocks, documentExamples, offlineExamples, printed, runExamples }
