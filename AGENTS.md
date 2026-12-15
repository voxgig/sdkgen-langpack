# sdkgen-langpack — agent guide

## More than one machine, with different software installed

This repository is worked on from MORE THAN ONE MACHINE, and from ephemeral
containers whose installed software differs from each other and from any
developer's workstation. A toolchain, a path or a version present in one is
routinely absent in the next.

**Never record an inventory of what is installed as though it were a property
of this repository.** A list of available compilers describes the machine it
was written on, and it is wrong as soon as it is read anywhere else.

**Never conclude that something cannot be built, run or verified without
checking the CURRENT environment first.** `command -v dart lake ghc` settles
it in a second. The reverse holds just as firmly: a note anywhere in this
repository saying a tool "was not available" is a fact about the environment
that note was written in, and never about yours. A target recorded as
unverified because some earlier machine lacked its compiler can usually just
be verified.

This matters here specifically. The suite type-checks every target's
components and generates a staged consumer project, all on Node alone — so it
runs green with no `dart`, no `lake` and no `ghc` anywhere on the machine. A
green build is not a compiled Dart, Haskell or Lean SDK, and whether you can
produce one is a question about your environment that only your environment
answers. The `sdks` workflow is the check that compiles them, and its
commands, in the README's Developing section, run it wherever the toolchain is
present.

The same asymmetry applies to paths. `vendor/routes.json` gives each vendored
library a `local` sibling-checkout path; those are one layout offered as a
convenience, not a claim that the directory exists. `build/vendor.js` clones
into `vendor/.cache` when it does not, so vendoring works on a machine that
has never heard of that layout.

## Temporary local tool development

Prefer local symlinks to sibling tool checkouts when developing or testing
unreleased Voxgig tools together. Link to the actual package root (for example,
`apidef/ts` or `sdkgen/ts`), build that checkout, and verify that the consumer
resolves the linked code. Use existing validator local-path options where
available.

Do not create or copy `.zip`, `.tgz`, or `npm pack` snapshots into SDK projects
or ad hoc `vendor/` folders just to use local changes. Keep temporary links in
ignored dependency directories; keep machine-specific paths and temporary
`file:` dependencies out of committed manifests and lockfiles. Shared builds
and CI should use published versions or explicitly check out and build the
required source revisions.

Archives are appropriate when testing package contents or installation from a
packed release. Put those artifacts in a temporary test directory and clean
up artifacts created by the test afterward; do not scatter them across repos.

`make deps` enforces the committed half of that rule, and `make deps-test` runs
the gate's own suite. A committed dependency must name a published npm package
or a GitHub reference; `file:`, `link:`, `portal:`, `workspace:`, `catalog:`, a
bare filesystem path, a packed archive, a git reference to a host other than
github.com, an off-registry `overrides`/`resolutions`, a lockfile resolving from
a path or a foreign registry, a Go `replace` reaching outside the repository, a
committed `go.work` at all, a Cargo `path` dependency leaving it, a committed symlink escaping
it or pointing into `node_modules`, a committed archive, and a `.npmrc` naming
another registry are all findings. It judges only what git TRACKS, so the local
symlinks above stay legal right up to the moment they are staged. It runs under
`npm test` and in `.githooks/pre-push`, so wiring cannot leave the machine
unnoticed. An exception goes in `tools/dep-gate.json` with a reason; the gate
reports an entry that has stopped matching anything, so the list cannot outlive
what it excused.

`vendor/routes.json` is outside its scope: the `local` sibling paths there are a
fallback the vendoring runner clones past, not a dependency any install reads.

## A target's language is in its own modules

From the pack's floor on, sdkgen answers nothing about dart, haskell or lean
from tables of its own, and nothing here may ask it to. What the generator
needs to know of a language comes from the target:

- `.sdk/src/cmp/<target>/Language_<target>.ts` exports `LANG`: the type
  names, and what the target's SDK lacks that a shared document would
  otherwise describe.
- `.sdk/src/cmp/<target>/Wording_<target>.ts` exports `WORDING`: what the
  target says in a README section every target shares.

A component passes its own `LANG` to a helper that reads a language
(`canonToType(type, LANG)`, `entityListVar(name, LANG)`), never the
language's name. A difference the generator's shared components must show
for one of these languages is a field in that target's module. Where sdkgen
has no field for it, the field is added to sdkgen's `Language` or `Wording`
type first, and never as a branch on a target's name there.


## Source code comments

Follow [COMMENT-POLICY.md](COMMENT-POLICY.md): comments are sparse and terse,
only for intricate or surprising code. Names carry intent; documents carry
requirements. Run `make comments comments-test` after editing source.

Durable implementation rationale is in [COMMENT-NOTES.md](COMMENT-NOTES.md).
