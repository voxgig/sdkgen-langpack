
import {
  Content,
  File,
  Folder,
  authorInfo,
  cmp,
  collectDeps,
  each,
  entityClassName,
  entityCollection,
  fact,
  packageName,
  packageVersion,
  pkgDescription,
  repoInfo,
} from '@voxgig/sdkgen'

import {
  KIT,
  Model,
  getModelPath,
} from '@voxgig/apidef'

import { testModules } from './testModules_fsharp'

import { xmlText } from './utility_fsharp'


// F# reads a project's files in the order that it lists them, each against those
// before it. A file that no line names takes the place of its folder, which a line
// that ends in a slash holds: so a file that a project adds is listed too.
const ORDER = [
  'utility/struct/Struct.fs',
  'core/Helpers.fs',
  'core/Types.fs',
  'core/Operation.fs',
  'core/ParamDef.fs',
  'core/Control.fs',
  'core/Result.fs',
  'core/Spec.fs',
  'core/Response.fs',
  'utility/Json.fs',
  'utility/Plain.fs',
  'core/CleanConfig.fs',
  'core/Context.fs',
  'core/BinarySource.fs',
  'core/Schema.fs',
  'utility/Option.fs',
  'utility/Clean.fs',
  'utility/Transfer.fs',
  'utility/ResponseRead.fs',
  'utility/Param.fs',
  'utility/Media.fs',
  'utility/Binary.fs',
  'utility/MakeUrl.fs',
  'utility/PrepareHeaders.fs',
  'utility/Origin.fs',
  'utility/ResultBody.fs',
  'utility/Fetcher.fs',
  'utility/MakeOptions.fs',
  'utility/Done.fs',
  'utility/MakeError.fs',
  'utility/FeatureAdd.fs',
  'utility/FeatureHook.fs',
  'utility/FeatureInit.fs',
  'utility/Graphql.fs',
  'utility/MakeContext.fs',
  'utility/MakeFetchDef.fs',
  'utility/OpKey.fs',
  'utility/MakePoint.fs',
  'utility/MakeRequest.fs',
  'utility/MakeResponse.fs',
  'utility/MakeResult.fs',
  'utility/MakeSpec.fs',
  'utility/PrepareAuth.fs',
  'utility/PrepareBody.fs',
  'utility/PrepareMethod.fs',
  'utility/PrepareParams.fs',
  'utility/PreparePath.fs',
  'utility/PrepareQuery.fs',
  'utility/ResultBasic.fs',
  'utility/ResultHeaders.fs',
  'utility/TransformResponse.fs',
  'utility/TransformRequest.fs',
  'utility/',
  'utility/codec/FormCodec.fs',
  'utility/codec/MultipartCodec.fs',
  'utility/codec/RawCodec.fs',
  'utility/codec/CodecIndex.fs',
  'utility/Register.fs',
  'feature/FeatureOptions.fs',
  'feature/binary/BinaryPlugin.fs',
  'feature/binary/plugin/',
  'feature/binary/',
  'feature/secrets/plugin/Value.fs',
  'feature/secrets/plugin/Json.fs',
  'feature/secrets/plugin/Types.fs',
  'feature/secrets/plugin/Ref.fs',
  'feature/secrets/plugin/Version.fs',
  'feature/secrets/plugin/Capability.fs',
  'feature/secrets/plugin/Order.fs',
  'feature/secrets/plugin/Point.fs',
  'feature/secrets/plugin/Export.fs',
  'feature/secrets/plugin/Config.fs',
  'feature/secrets/plugin/Env.fs',
  'feature/secrets/plugin/Resolve.fs',
  'feature/secrets/plugin/Depend.fs',
  'feature/secrets/plugin/Graph.fs',
  'feature/secrets/plugin/Host.fs',
  'feature/secrets/plugin/Plugin.fs',
  'feature/secrets/sekreto/Support.fs',
  'feature/secrets/sekreto/Names.fs',
  'feature/secrets/sekreto/Dotenv.fs',
  'feature/secrets/sekreto/Addr.fs',
  'feature/secrets/sekreto/Providers.fs',
  'feature/secrets/sekreto/Sekreto.fs',
  'feature/secrets/plugins/Http.fs',
  'feature/secrets/plugins/Child.fs',
  'feature/secrets/plugins/Token.fs',
  'feature/secrets/plugins/Sigv4.fs',
  'feature/secrets/plugins/Skmv.fs',
  'feature/secrets/',
  'feature/',
  'core/Config.fs',
  'core/ClientBase.fs',
  'core/EntityBase.fs',
  'utility/codec/HandleCodec.fs',
  'core/',
  'entity/',
  '',
]


function compileOrder(files: string[], order: string[]): string[] {
  const place = (file: string): number => {
    const own = order.indexOf(file)
    let folder = file
    let at = own
    while (at < 0) {
      folder = folder.replace(/[^/]*\/?$/, '')
      at = order.indexOf(folder)
    }
    return at
  }
  return [...new Set(files)].map((file): [number, string] => [place(file), file])
    .sort(([atA, a], [atB, b]) => atA - atB || (a < b ? -1 : a > b ? 1 : 0))
    .map(([, file]) => file)
}


const compiled = (files: string[]): string =>
  files.map((file) => `    <Compile Include="${xmlText(file)}" />`).join('\n')


const Package = cmp(async function Package(props: any) {
  const ctx$ = props.ctx$
  const { target, copied } = props
  const model: Model = ctx$.model
  const Name = model.const.Name
  const name = target.name

  const source = (copied as string[]).filter((path) => path.endsWith('.' + target.ext))
  const files = compileOrder([
    ...source.filter((path) => !path.startsWith('test/')),
    'core/Config.fs', 'core/Schema.fs', `core/${Name}Types.fs`,
    'utility/PrepareAuth.fs', 'utility/codec/CodecIndex.fs',
    ...(fact(target, 'phase').entity ? each(getModelPath(model, `main.${KIT}.entity`)).map((entity: any) =>
      `entity/${entityClassName(entity, entityCollection(model))}.fs`) : []),
  ], ORDER).concat(`core/${Name}SDK.fs`)

  const deps = collectDeps(model, name, target.deps, ctx$.log).map((dep: any) =>
    `    <PackageReference Include="${dep.name}" Version="${dep.version || '0.0.0'}" />\n`).join('')

  File({ name: Name + 'SDK.fsproj' }, () => {
    Content(`<Project Sdk="Microsoft.NET.Sdk">

  <PropertyGroup>
    <TargetFramework>net8.0</TargetFramework>
    <LangVersion>8.0</LangVersion>
    <AssemblyName>${Name}SDK</AssemblyName>
    <RootNamespace>${Name}Sdk</RootNamespace>
    <SatelliteResourceLanguages>en</SatelliteResourceLanguages>
    <GenerateDocumentationFile>true</GenerateDocumentationFile>
    <Version>${packageVersion(model, name)}</Version>
    <PackageId>${xmlText(packageName(model, name))}</PackageId>
    <Authors>${xmlText(authorInfo(model, name).name)}</Authors>
    <Description>${xmlText(pkgDescription(model, name))}</Description>
    <PackageLicenseExpression>MIT</PackageLicenseExpression>
    <RepositoryUrl>${xmlText(repoInfo(model).repoUrl)}</RepositoryUrl>
  </PropertyGroup>

  <!-- F# reads the files in this order, each against those before it. -->
  <ItemGroup>
${compiled(files)}
  </ItemGroup>

  <ItemGroup>
    <!-- The tests build contexts by hand, which only this SDK can do. -->
    <InternalsVisibleTo Include="${Name}SDKTest" />
  </ItemGroup>
${'' === deps ? '' : `
  <ItemGroup>
${deps}  </ItemGroup>
`}
</Project>
`)
  })

  Folder({ name: 'test' }, () => {
    File({ name: Name + 'SDKTest.fsproj' }, () => {
      Content(`<Project Sdk="Microsoft.NET.Sdk">

  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net8.0</TargetFramework>
    <LangVersion>8.0</LangVersion>
    <SatelliteResourceLanguages>en</SatelliteResourceLanguages>
    <IsPackable>false</IsPackable>
  </PropertyGroup>

  <!-- F# reads the files in this order, each against those before it. -->
  <ItemGroup>
${compiled(testModules(model, target, source, compileOrder))}
  </ItemGroup>

  <ItemGroup>
    <ProjectReference Include="../${Name}SDK.fsproj" />
  </ItemGroup>

</Project>
`)
    })
  })
})


export {
  Package,
}
