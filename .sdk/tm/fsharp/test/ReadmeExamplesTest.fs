// ProjectName SDK test: the F# examples of the documents. One script holds each of
// them as a function of its own, which the SDK's own compiler reads and runs offline.

module ProjectNameSdk.Test.ReadmeExamplesTest

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open ProjectNameSdk
open ProjectNameSdk.Util

/// What became of an example.
type Outcome =
    { Example: int
      /// The clients that it makes, each built as it is written.
      Built: int
      /// Those that the SDK refuses, as they sign and it has no hmac feature.
      Unsigned: int
      /// The requests of its own that it made, which ran it again with each other answer.
      Asked: int
      Failures: string list }

/// How the server of a request of a program's own behaves.
type private Server =
    | Answers
    | Refuses
    | Silent

let private root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, ".."))

/// What the script runs its examples with.
type Examples(results: string) =
    let outcomes = List<Outcome>()
    let failures = List<string>()
    let mutable seed = List.head ExampleFacts.seeds
    let mutable built = 0
    let mutable unsigned = 0
    let mutable asked = 0
    let mutable server = Answers
    let signature: (string * obj) list = [ "options", null ]

    let answered (ctx: Context) : obj =
        asked <- asked + 1
        let record = mapOf [ "id", "example" ]

        match server with
        | Answers -> answer 200 [] (mapOf [ "id", "example"; "data", record ])
        | Refuses -> answer 404 [] (mapOf [ "message", "Not found" ])
        | Silent -> raise (ctx.MakeError("fetch_failed", "Connection refused"))

    /// A client in test mode, seeded with what the examples read. The mock answers an
    /// entity's operation, and this a request of the program's own.
    let seeded (options: (string * obj) list) : ProjectNameSDK =
        let client = ProjectNameSDK.TestSDK(pairs (asProps (readJson seed)), options)
        let utility = client.GetRootCtx().Utility
        let mock = utility.Fetcher

        utility.Fetcher <-
            fun ctx url fetchdef -> if isNull ctx.Point then answered ctx else mock ctx url fetchdef

        client

    /// A client on a transport of the example's own reads by an operation the record
    /// that Direct reads.
    let ownTransport (client: ProjectNameSDK) (options: (string * obj) list) : unit =
        if not ExampleFacts.fetch.IsEmpty && not (isNull (propAt ExampleFacts.fetch (formed options))) then
            let said = client.Direct [ "path", "/"; "method", "GET" ] |> held "data" |> asProps
            let read = ExampleFacts.load client

            if 0 = said.Count || Seq.exists (fun (name, value) -> not (alike value (held name read))) (pairs said) then
                failures.Add $"its transport answers {show said}, and an operation reads {show read}"

    let attempt (run: unit -> unit) : string =
        let folder = Directory.CreateTempSubdirectory "example-"
        let home = Environment.CurrentDirectory
        let out = Console.Out
        let printed = new StringWriter()
        Environment.CurrentDirectory <- folder.FullName
        Console.SetOut printed

        try
            try
                run ()
            with err ->
                failures.Add(string err)
        finally
            Console.SetOut out
            Environment.CurrentDirectory <- home
            folder.Delete true

        printed.ToString()

    /// The failures of an example over these records.
    let over (run: unit -> unit) (given: string) : string list =
        seed <- given
        failures.Clear()
        built <- 0
        unsigned <- 0
        asked <- 0
        server <- Answers

        for line in (attempt run).Split '\n' do
            if line.Contains " failed: " then
                failures.Add line

        List.ofSeq failures

    /// What stands in a document for the options of a client.
    member _.Signature = signature

    /// The client of an example that makes none.
    member _.Client() : ProjectNameSDK =
        seeded (pairs (atPath (mapOf [ "feature", mapOf [ "binary", mapOf [ "active", carries "binary" ] ] ])))

    /// The client that an example makes: built as it is written, and then one in test
    /// mode in its place.
    member _.Written(?options: (string * obj) list) : ProjectNameSDK =
        match defaultArg options [] with
        | options when same options signature -> seeded []
        | options ->
            try
                ownTransport (ProjectNameSDK options) options
                built <- built + 1
            with :? ProjectNameError as err when "hmac_inactive" = err.Code && not (carries "hmac") ->
                unsigned <- unsigned + 1

            seeded options

    member _.Run(example: int, run: unit -> unit) : unit =
        // One seed holds the records that an example names.
        let failed = over run (List.head ExampleFacts.seeds)

        let isMended =
            not failed.IsEmpty && List.exists (over run >> List.isEmpty) (List.tail ExampleFacts.seeds)

        // What an example does without an answer, and with an error for one.
        if 0 < asked then
            for other in [ Refuses; Silent ] do
                server <- other
                attempt run |> ignore

        outcomes.Add
            { Example = example
              Built = built
              Unsigned = unsigned
              Asked = asked
              Failures = if isMended then [] else failed }

    member _.Save() : unit = File.WriteAllText(results, JsonSerializer.Serialize outcomes)

/// A block of F# in a document, and the line that its code begins at.
type private Block = { Path: string; Line: int; Code: string[] }

let private blocksOf (path: string) : Block list =
    let lines = File.ReadAllLines path

    let rec read (at: int) (blocks: Block list) : Block list =
        match Array.IndexOf(lines, "```fsharp", at) with
        | -1 -> List.rev blocks
        | fence ->
            let last = Array.IndexOf(lines, "```", fence)
            read last ({ Path = path; Line = fence + 2; Code = lines[fence + 1 .. last - 1] } :: blocks)

    read 0 []

let private textOfBlock (block: Block) : string = String.Join("\n", block.Code)

/// The mock answers no upload session.
let private isSession (block: Block) : bool =
    not ExampleFacts.sessions.IsEmpty
    && (let names = String.Join("|", ExampleFacts.sessions)
        Regex.IsMatch(textOfBlock block, $@"client\.(?:{names})\(\)[\s\S]*\.(?:Send|Resume)\b"))

/// An example as a module, which opens what its document has opened so far. What the
/// compiler says of it names the document and its line.
let private moduleOf (example: int) (opened: string list) (block: Block) : string =
    let text = textOfBlock block
    let isGiven = Regex.IsMatch(text, @"\bclient\b") && not (Regex.IsMatch(text, @"\blet client\b"))

    let code =
        [ for line in block.Code do
              if line.StartsWith("open ", StringComparison.Ordinal) then
                  ""
              else
                  "        " + Regex.Replace(line, @"\bProjectNameSDK(?=\s*[\[(])", "documented.Written") ]

    String.Join(
        "\n",
        [ $"module Example{example} ="
          for name in opened do
              "    " + name
          "    let run () ="
          if isGiven then
              "        let client = documented.Client()"
          $"#line {block.Line} \"{block.Path.Replace('\\', '/')}\""
          yield! code
          "        ()"
          "" ]
    )

let private scriptOf (blocks: Block list) (results: string) : string =
    let quoted (path: string) = JsonSerializer.Serialize(path.Replace('\\', '/'))
    let opened = Dictionary<string, string list>()
    let script = StringBuilder()

    for name in [ "ProjectNameSDK"; "ProjectNameSDKTest" ] do
        script.AppendLine $"""#r {quoted (Path.Combine(AppContext.BaseDirectory, name + ".dll"))}""" |> ignore

    script
        .AppendLine($"let documented = ProjectNameSdk.Test.ReadmeExamplesTest.Examples({quoted results})")
        .AppendLine("let options = documented.Signature")
        .AppendLine("let testopts, sdkopts: (string * obj) list * (string * obj) list = [], []\n")
    |> ignore

    for example, block in List.indexed blocks do
        let before = if opened.ContainsKey block.Path then opened[block.Path] else []

        let now =
            block.Code
            |> Array.filter _.StartsWith("open ", StringComparison.Ordinal)
            |> List.ofArray
            |> List.append before
            |> List.distinct

        opened[block.Path] <- now
        script.AppendLine(moduleOf example now block) |> ignore

    script.AppendLine "#line 1 \"examples\"" |> ignore

    for example, block in List.indexed blocks do
        if not (isSession block) then
            script.AppendLine $"documented.Run({example}, Example{example}.run)" |> ignore

    script.AppendLine("documented.Save()").ToString()

/// The `dotnet` that runs this program, or the one of its runtime where it runs by itself.
/// A runtime can be a link into another .NET, whose older F# loads no file of a newer one.
let private dotnet =
    let own = Environment.ProcessPath
    let root = Path.GetFullPath(Path.Combine(RuntimeEnvironment.GetRuntimeDirectory(), "..", "..", ".."))

    if "dotnet" = Path.GetFileNameWithoutExtension own then
        Path.GetDirectoryName own, own
    else
        root, Path.Combine(root, (if OperatingSystem.IsWindows() then "dotnet.exe" else "dotnet"))

let private outcomesOf (blocks: Block list) : Outcome list =
    let folder = Directory.CreateTempSubdirectory "examples-"
    let script = Path.Combine(folder.FullName, "examples.fsx")
    let results = Path.Combine(folder.FullName, "results.json")

    try
        File.WriteAllText(script, scriptOf blocks results)

        let start =
            ProcessStartInfo(
                snd dotnet,
                [ "fsi"; "--exec"; "--nologo"; "--warnaserror+"; script ],
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true
            )

        // A reader has the values that an example reads from the environment.
        for block in blocks do
            for found in Regex.Matches(textOfBlock block, "GetEnvironmentVariable \"([^\"]+)\"") do
                let name = found.Groups[1].Value

                if String.IsNullOrEmpty(Environment.GetEnvironmentVariable name) then
                    start.Environment[name] <- "example"

        use fsi = new Process(StartInfo = start)
        let said = StringBuilder()

        let hear (line: DataReceivedEventArgs) =
            if not (String.IsNullOrWhiteSpace line.Data) then
                lock said (fun () -> said.AppendLine line.Data |> ignore)

        fsi.OutputDataReceived.Add hear
        fsi.ErrorDataReceived.Add hear
        fsi.Start() |> ignore
        fsi.StandardInput.Close()
        fsi.BeginOutputReadLine()
        fsi.BeginErrorReadLine()

        if not (fsi.WaitForExit 170_000) then
            fsi.Kill true

        fsi.WaitForExit()

        if 0 <> fsi.ExitCode || not (File.Exists results) then
            failwith $"The examples do not compile, or ended their script (exit {fsi.ExitCode}):\n{said}"

        JsonSerializer.Deserialize<List<Outcome>>(File.ReadAllText results) |> List.ofSeq
    finally
        folder.Delete true

let private documents =
    lazy
        (let blocks =
            [ for _, path in ExampleFacts.documents do
                  blocksOf (Path.GetFullPath(Path.Combine(root, path))) ]

         let outcomes =
             if Directory.Exists(Path.Combine(fst dotnet, "sdk")) then
                 outcomesOf (List.concat blocks)
             else
                 skip "no .NET SDK stands beside this runtime"

         let firsts = List.scan (fun at held -> at + List.length held) 0 blocks

         List.map2
             (fun (first: int) (held: Block list) ->
                 let isOf (one: Outcome) = first <= one.Example && one.Example < first + held.Length
                 held, List.filter isOf outcomes, first)
             (List.take blocks.Length firsts)
             blocks)

let examples =
    suite
        "readme examples"
        [ for at, (label, _) in List.indexed ExampleFacts.documents do
              test $"every F# example of {label} runs" (fun () ->
                  let blocks, outcomes, first = documents.Value[at]
                  let sessions = blocks |> List.filter isSession |> List.length

                  let failed =
                      [ for one in outcomes do
                            for failure in one.Failures do
                                let block = blocks[one.Example - first]
                                $"{label}:{block.Line}: {failure}\n{textOfBlock block}" ]

                  check (String.Join("\n\n", failed)) failed.IsEmpty
                  check $"{label} has no example" (not blocks.IsEmpty)
                  equal blocks.Length (outcomes.Length + sessions)

                  let asked = outcomes |> List.filter (fun one -> 0 < one.Asked) |> List.length
                  let unsigned = List.sumBy _.Unsigned outcomes

                  printfn
                      "%s"
                      (String.Join(
                          ", ",
                          [ $"examples: {label}: ran {outcomes.Length} of {blocks.Length}"
                            $"{asked} of them with a request of its own"
                            $"and built {List.sumBy _.Built outcomes} client(s)"
                            if 0 < unsigned then
                                $"while this SDK, which has no hmac feature, refused {unsigned} that sign"
                            if 0 < sessions then
                                $"and compiled {sessions} of an upload session" ]
                      ))) ]
