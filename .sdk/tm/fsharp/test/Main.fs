// ProjectName SDK test: dotnet run --project test [part of a test's name ...]

module ProjectNameSdk.Test.Main

[<EntryPoint>]
let main parts = Suite.run parts
