namespace Voxgig.Sekreto.Plugins

open System
open System.Diagnostics
open System.IO
open System.Text
open System.Threading
open System.Threading.Tasks
open Voxgig.Sekreto

/// How a plugin asks a store that is a program.
module internal Child =

    let private MAXTEXT = 1024 * 1024

    let private runs (file: string) : bool =
        let execute =
            UnixFileMode.UserExecute ||| UnixFileMode.GroupExecute ||| UnixFileMode.OtherExecute

        File.Exists file && UnixFileMode.None <> (File.GetUnixFileMode file &&& execute)

    // .NET looks for a bare name in the current folder before PATH, where
    // anyone may have put a program of that name.
    let private locate (command: string) : string =
        if OperatingSystem.IsWindows() then
            command
        elif command.Contains '/' then
            Path.GetFullPath command
        else
            (string (Environment.GetEnvironmentVariable "PATH")).Split ':'
            |> Seq.filter (fun dir -> "" <> dir)
            |> Seq.map (fun dir -> Path.GetFullPath(Path.Join(dir, command)))
            |> Seq.tryFind runs
            |> Option.defaultWith (fun () -> raise (FileNotFoundException "not found on PATH"))

    let private run (command: string) (args: string list) (env: (string * string) list) : int * string * string =
        let start =
            ProcessStartInfo(
                locate command,
                args,
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true
            )

        for name, value in env do
            start.Environment[name] <- value

        use child = Process.Start start
        child.StandardInput.Close()

        let read (stream: Stream) () : byte[] option =
            let text = Bytes.readall MAXTEXT stream

            if text.IsNone then
                child.Kill true

            text

        // Both at once, or a child that fills the one not read never ends. The
        // other has a thread of its own, for a lookup's callers can hold every
        // one of the pool.
        let why =
            Task.Factory.StartNew(
                read child.StandardError.BaseStream,
                CancellationToken.None,
                TaskCreationOptions.LongRunning,
                TaskScheduler.Default
            )

        let out = read child.StandardOutput.BaseStream ()
        let why = why.GetAwaiter().GetResult()
        child.WaitForExit()

        match out, why with
        | Some out, Some why -> child.ExitCode, Encoding.UTF8.GetString out, trim (Encoding.UTF8.GetString why)
        | _ -> raise (InvalidDataException "it wrote more than 1 MiB")

    /// The secret that a program prints, or none where what it says of its
    /// failure is a miss.
    let ask
        (store: string)
        (command: string)
        (args: string list)
        (env: (string * string) list)
        (miss: string -> bool)
        : string option =
        let exit, out, why =
            try
                run command args env
            with err ->
                fail ("cannot run " + command + ": " + err.Message)

        if 0 = exit then
            Some(if out.EndsWith '\n' then out.Substring(0, out.Length - 1) else out)
        elif miss why then
            None
        else
            fail (store + " error: " + (if "" = why then "exit " + string exit else why))
