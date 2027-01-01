// ProjectName SDK utility: featureAdd - a feature's place in the client's list.

[<AutoOpen>]
module ProjectNameSdk.Util.FeatureAdd

open ProjectNameSdk

/// At the end, unless the feature names one that is there already, to stand
/// before it, after it or in its place. The first that it names counts.
let internal featureAdd (ctx: Context) (feature: BaseFeature) : unit =
    let features = ctx.Client.Features
    let options = feature.AddOptions()

    let names (key: string) (one: BaseFeature) =
        match held key options with
        | Filled name -> name = one.GetName()
        | _ -> false

    let at =
        features.FindIndex(fun one -> names "__before__" one || names "__after__" one || names "__replace__" one)

    if at < 0 then features.Add feature
    elif names "__before__" features[at] then features.Insert(at, feature)
    elif names "__after__" features[at] then features.Insert(at + 1, feature)
    else features[at] <- feature
