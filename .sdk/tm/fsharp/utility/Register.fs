// ProjectName SDK utility: registration - a client's own set of the utilities.

[<AutoOpen>]
module ProjectNameSdk.Util.Register

open ProjectNameSdk

let internal makeUtility () : Utility =
    let codec = codecIndex ()

    Utility(
        Clean = clean,
        CleanAdd = cleanAdd,
        CleanAddCall = cleanAddCall,
        CleanSecret = cleanSecret,
        Done = ``done``,
        MakeError = makeError,
        FeatureAdd = featureAdd,
        FeatureHook = featureHook,
        FeatureInit = featureInit,
        Fetcher = fetcher,
        MakeFetchDef = makeFetchDef,
        MakeContext = makeContext,
        MakeOptions = makeOptions,
        MakeRequest = makeRequest,
        MakeResponse = makeResponse,
        MakeResult = makeResult,
        MakePoint = makePoint,
        MakeSpec = makeSpec,
        MakeUrl = makeUrl,
        Param = param,
        PrepareAuth = prepareAuth,
        PrepareBody = prepareBody,
        PrepareHeaders = prepareHeaders,
        PrepareMethod = prepareMethod,
        PrepareParams = prepareParams,
        PreparePath = preparePath,
        PrepareQuery = prepareQuery,
        GraphqlBody = graphqlBody,
        GraphqlErrors = graphqlErrors,
        ResultBasic = resultBasic,
        ResultBody = resultBody,
        ResultHeaders = resultHeaders,
        TransformRequest = transformRequest,
        TransformResponse = transformResponse,
        Codec = codec,
        MultipartBoundary =
            (match held "multipartBoundary" codec with
             | :? (Context -> string) as boundary -> boundary
             | _ -> Unchecked.defaultof<_>)
    )
