// ProjectName SDK utility: featureHook - calls a hook of each feature, by its
// name: a feature may have hooks that the base feature does not.

[<AutoOpen>]
module ProjectNameSdk.Util.FeatureHook

open System.Reflection
open ProjectNameSdk

/// What a hook raises leaves as it is.
let private flags = BindingFlags.Public ||| BindingFlags.Instance ||| BindingFlags.DoNotWrapExceptions

let internal featureHook (ctx: Context) (name: string) : unit =
    if not (isNull ctx.Client) then
        // A copy, as a hook may change the list.
        for feature in List.ofSeq ctx.Client.Features do
            match feature.GetType().GetMethod(name, flags, [| typeof<Context> |]) with
            | null -> ()
            | hook -> hook.Invoke(feature, flags, null, [| ctx |], null) |> ignore
