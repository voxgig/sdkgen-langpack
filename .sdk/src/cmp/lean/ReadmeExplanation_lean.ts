import { cmp, Content } from '@voxgig/sdkgen'

const ReadmeExplanation = cmp(function ReadmeExplanation(_props: any) {
  Content(`The SDK is **config-driven**: the API model is embedded as JSON in
\`SdkConfig.lean\` and parsed into a \`Value\` when a client is constructed. An
operation looks up its entity and op in that model, selects the matching
endpoint (a point whose \`select.exist\` keys are satisfied), builds the URL from
the point's path parts, applies the request transform, performs the call, then
applies the response transform. Because the pipeline is data-driven rather than
generated per entity, every entity and every API follow exactly the same path.

The HTTP transport shells out to \`curl\` via \`IO.Process\` — Lean 4 has no HTTP
library in its standard distribution, and this keeps the package free of Lake
dependencies. curl reads \`https_proxy\`, \`http_proxy\` and \`NO_PROXY\` itself,
so a client goes through the environment's proxy unless its \`proxy\` feature
has one to use.

No feature calls a function that an option holds. An option listed with the
type \`function\`, such as a clock or a sink, has no effect in this SDK.

A number is a \`Float\`, which rounds a whole number past 9007199254740992, whether
an answer or your program gives it. An id of 9007199254740993 goes out as
9007199254740992, which can name another record. Give such an id as a \`.str\`.

**Memory.** Every \`Value\` map and list is a slot on a heap that the struct
context (\`Ctx\`) owns, and function values, modify functions and injections
are ids into arrays beside it. Each operation runs inside
\`VoxgigStruct.scope\`: when it returns, every slot and id it made is
released, apart from what its result holds and what it wrote into a node that
existed before the call. Those older nodes are the options map passed as
\`ctrl\` (its \`err\`, the \`explain\` record when one is asked for, and
\`paging\`) and the client's \`track\` map, where features keep their
records. A failed operation releases too: its error is Lean data, raised after
its scope has closed, and it leaves only \`ctrl.err\`, the explain record and
the features' records.

A released slot can be handed out again, so a handle to one is checked: using
it raises \`struct: a node handle (<index> generation <n>) was used after the
scope that made it ended\` (\`function\`, \`modify function\` or
\`injection\` in place of \`node\` for those kinds). Three rules follow:

- Build a client outside any scope of your own. A client built inside one
  holds nodes that scope releases, and using it afterwards raises.
- Keep nothing an operation made in Lean state past the operation: an
  \`IO.Ref\`, a closure or a structure field holding a \`Value\` handle goes
  stale when the operation returns. Copy what you need into Lean data (a
  \`String\`, a number), or write it into a node made before the call. The
  same holds for a function you supply: a transport passed to
  \`SdkRuntime.mkClientWith\`, or a feature your project defines, may keep
  strings, numbers and its own Lean data across operations, and may write
  into the client's \`track\` map, but may not keep a node it was handed.
- Use one \`Ctx\` per thread. A scope truncates the context's arrays when it
  closes, so two operations running at once on one context release each
  other's nodes.

A node that outlives a scope is never released afterwards, even once nothing
reaches it: a result you drop, or a feature record that a newer one replaced,
stays on the heap. A long-running program therefore runs each call, or each
unit of work, in a scope of its own that returns a scalar or nothing.

Some features keep records on \`track\` for every operation. Each record
replaces or joins the ones before it, and the node of one replaced, or
dropped past the cap, is not released, so with one of these on the heap
grows by about this much per operation (measured by \`test/TMemory.lean\` on
its own small model):

| Feature | What it keeps | Slots per operation |
| --- | --- | --- |
| \`log\` | the last request spec and context, cleaned | the size of that record, about 35 there |
| \`rbac\` | the last permission decision | 1 |
| \`paging\` | the last paging record, also on the result and \`ctrl.paging\` | 1 per \`list\` |
| \`cost\` | the last priced call | 1 |
| \`debug\` | recent entries, capped in number | 2 |
| \`audit\` | recent entries, capped in number | 1 |
| \`telemetry\` | recent spans, capped in number | 1 |
| \`netsim\` | the conditions of recent calls, capped in number | 1 |
| \`retry\` | recent retries, capped in number | 1 per retry |

The other features keep only counters and strings, and grow nothing.

`)
})

export { ReadmeExplanation }
