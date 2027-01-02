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
checking the CURRENT environment first.** `command -v dart dotnet lake ghc`
settles it in a second. The reverse holds just as firmly: a note anywhere in this
repository saying a tool "was not available" is a fact about the environment
that note was written in, and never about yours. A target recorded as
unverified because some earlier machine lacked its compiler can usually just
be verified.

This matters here specifically. The suite type-checks every target's
components and generates a staged consumer project, all on Node alone — so it
runs green with no `dart`, `dotnet`, `lake` or `ghc` anywhere on the machine. A
green build is not a compiled Dart, F#, Haskell or Lean SDK, and whether you can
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

From the pack's floor on, sdkgen answers nothing about dart, F#, haskell or lean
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

## Client work

Never mention or identify a private work-tracking repository, even indirectly,
in this repository or in anything the client can see. This includes code,
comments, documentation, configuration, branch names, commits, issues, pull
requests, chat messages, and visible tool calls or output.

Only plain delivery and task identifiers may be shared from internal tracking.
For example, “Delivery `rounds`, task `restart`.” Keep repository names,
URLs, paths, skill names, project and session identifiers, and transcript
references private. Describe the product work and test results normally.

## Set up the client checkout

Create a relative symlink named `CLAUDE.MD` at the repository root pointing to
`AGENTS.md` and commit the symlink. On first setup, run `ln -s AGENTS.md CLAUDE.MD`
from the root. On repeat setup, verify `readlink CLAUDE.MD` prints `AGENTS.md`.
If `CLAUDE.md` already links to `AGENTS.md`, keep it and add nothing: the two
names are the same file on a case-insensitive file system.
If a regular file already exists there, preserve its instructions in `AGENTS.md`
before replacing it. The target belongs to this client checkout.

## Track the current session

When you start a delivery, rename the active chat to its plain delivery ID if
the chat host supports renaming. Update the title when you switch deliveries.
Keep the private session key stable. If renaming is unavailable, continue
recording the worked tasks in the same session. Record the nickname of the
account that holds the chat privately when you know it, and leave it out rather
than guess.

In the deliverable description README, link to the session that worked on it.
Use the host's existing client-accessible conversation URL for a client README.
Keep private tracking links inside the private delivery report. Record the
real chat URL privately when available and link every worked task so the
report can link the session record even when the host supplies no URL.
Keep links to earlier sessions when another session takes over.

Record a timestamped session history entry of `working` when work starts or
resumes. Once the final response has been delivered and work is waiting on the
user, record `awaiting_input`. Keep `working` through progress updates. If
the host exposes delivery only after the turn ends, use its completion hook
or record the observed event on resume. Use `unknown` if activity cannot be
confirmed. Refresh the reports after a transition.

Capture each turn once in the session's private `turns.csv`. Use the capture
helper to maintain `requests.idx`, which lists only the physical CSV line
numbers of user requests. Preserve the exact message, role and turn number.

## Describe the goal

For every private node you create or update, keep both fields short and to the
point: `desc` in at most about 40 words, and `statusDetail` in a short
paragraph of at most about 80 words.

- **`desc`** states the intended outcome. For a project or delivery, name the
  capability it will provide. For a task, name the result that would finish it.
- **`statusDetail`** states where that goal stands. Say what is possible now
  and, if it affects the plan, name the remaining gap, blocker or decision.
- **`summary`**, on a delivery, is one sentence of at most 30 words on what
  the delivery makes possible and where it stands. Reports show it in place of
  longer prose, so a run-on sentence defeats it.

Create a delivery only with the user's explicit approval. Add new work,
follow-ups, rulings and redos as tasks of the delivery whose outcome they
serve, rather than opening a numbered successor for the next round.

Apply the same rule to the overall collection, sessions and messages. A
session summarizes its goal and where the work stood at handoff. A message
annotation captures the request or decision and its disposition. Preserve
the original message verbatim.

For example, a rounds delivery could have `desc` “Let players play a series
of rounds” and `statusDetail` “Players can start another round. The score still
resets between rounds.”

Keep PR and issue details, links, branch names, commit IDs, implementation
steps and test logs out of both fields. Put supporting references and
verification evidence in private history notes. When updating an older
summary that reads like a work log, condense it to the current goal and outcome.
At handoff, keep the task state and its history in sync. Update a parent
summary when the goal it describes has moved forward or its outlook has changed.

## Before and after a product pull request

1. **Before opening the product PR**, set each task whose implementation is
   ready to submit to `awaiting_merge` in its private record. In its history,
   record what was tested, the readiness time, and the branch or commit. Refresh
   the affected delivery and project summaries and reports. Open a private
   tracking PR, merge it, and confirm the update is on the tracking default
   branch. Only then submit the product PR.
2. **During review**, keep those tasks in `awaiting_merge` while the change
   is ready and waiting. If changes are requested that require more work,
   return the affected tasks to `in_progress` and record the reason. If the
   PR closes unmerged, record whether the work has resumed or returned to
   the queue.
3. **After the product PR merges**, verify the merge on the intended target
   branch. Set each task fully delivered by that merge to `done`. Append the
   actual merge time, product PR reference and merge commit to its private
   history. Refresh the summaries and reports, then open and merge a second
   private tracking PR. Confirm the completed tasks are on the tracking
   default branch.

Keep all tracking operations and references private under the sharing rules
above. The product PR describes the product change and its tests.
