// ProjectName SDK utility: makeContext.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeContext

open ProjectNameSdk

let internal makeContext (ctxmap: Props) (basectx: Context) : Context = Context(ctxmap, basectx)
