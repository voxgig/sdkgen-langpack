// ProjectName SDK utility: featureInit - starts a feature that is switched on.

[<AutoOpen>]
module ProjectNameSdk.Util.FeatureInit

open ProjectNameSdk

let internal featureInit (ctx: Context) (feature: BaseFeature) : unit =
    let options = SdkOption.featureOptions ctx (feature.GetName())

    if isTrue (held "active" options) then
        feature.Init(ctx, options)
