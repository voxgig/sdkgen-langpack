// ProjectName SDK feature: binary, plugin fs - path sources, and the files of Save() and
// SaveInto(), written whole or not at all. No other code of the SDK opens a file.

namespace ProjectNameSdk.Feature

open System
open System.IO
open System.Runtime.InteropServices
open System.Security.Cryptography
open System.Text
open System.Text.Json.Serialization
open System.Text.RegularExpressions
open Microsoft.Win32.SafeHandles
open ProjectNameSdk
open ProjectNameSdk.Util

type internal FileKind =
    | Regular
    | Folder
    | Link
    | Special

[<Struct>]
type internal FileStatus =
    { Kind: FileKind
      Size: int64
      Device: int64
      Inode: int64 }

/// What the platform says of a file. `Unread` is where the runtime's own reading of it
/// is missing or not to be trusted, as on Windows: there .NET's managed checks stand.
type internal Stat =
    | Unread
    | Missed of errno: int
    | Found of FileStatus

module private Native =
    [<DllImport("libSystem.Native", EntryPoint = "SystemNative_LStat", SetLastError = true)>]
    extern int lstat([<MarshalAs(UnmanagedType.LPUTF8Str)>] string path, byte[] status)

    [<DllImport("libSystem.Native", EntryPoint = "SystemNative_Stat", SetLastError = true)>]
    extern int stat([<MarshalAs(UnmanagedType.LPUTF8Str)>] string path, byte[] status)

    [<DllImport("libSystem.Native", EntryPoint = "SystemNative_FStat", SetLastError = true)>]
    extern int fstat(SafeFileHandle file, byte[] status)

    [<DllImport("libSystem.Native", EntryPoint = "SystemNative_Link", SetLastError = true)>]
    extern int link(
        [<MarshalAs(UnmanagedType.LPUTF8Str)>] string path,
        [<MarshalAs(UnmanagedType.LPUTF8Str)>] string name
    )

    [<DllImport("libc", EntryPoint = "statx", SetLastError = true)>]
    extern int statx(
        int folder,
        [<MarshalAs(UnmanagedType.LPUTF8Str)>] string path,
        int flags,
        uint32 mask,
        byte[] status
    )

    [<DllImport("libc", EntryPoint = "geteuid")>]
    extern uint32 geteuid()

[<RequireQualifiedAccess>]
module internal FileStat =
    /// None where the runtime has no such function.
    let private called (call: byte[] -> int) : struct (int * byte[]) option =
        let buffer = Array.zeroCreate<byte> 256

        try
            match call buffer with
            | 0 -> Some(struct (0, buffer))
            | _ -> Some(struct (max 1 (Marshal.GetLastPInvokeError()), buffer))
        with
        | :? DllNotFoundException
        | :? EntryPointNotFoundException -> None

    /// The runtime's own layout of a status.
    let private raw (call: byte[] -> int) : Stat =
        match called call with
        | None -> Unread
        | Some(struct (0, buffer)) ->
            Found
                { Kind =
                    match BitConverter.ToInt32(buffer, 4) &&& 0xf000 with
                    | 0x8000 -> Regular
                    | 0x4000 -> Folder
                    | 0xa000 -> Link
                    | _ -> Special
                  Size = BitConverter.ToInt64(buffer, 16)
                  Device = BitConverter.ToInt64(buffer, 88)
                  Inode = BitConverter.ToInt64(buffer, 104) }
        | Some(struct (errno, _)) -> Missed errno

    /// The link count, the owner and the inode of an open file, in the kernel's layout.
    let private rawOwner (file: SafeFileHandle) : struct (uint32 * uint32 * int64) option =
        let mask = 0x4u ||| 0x8u ||| 0x100u
        let mutable isHeld = false

        try
            file.DangerousAddRef &isHeld

            match called (fun buffer -> Native.statx (int (file.DangerousGetHandle()), "", 0x1000, mask, buffer)) with
            | Some(struct (0, buffer)) when mask = (BitConverter.ToUInt32(buffer, 0) &&& mask) ->
                Some(
                    struct (BitConverter.ToUInt32(buffer, 16),
                            BitConverter.ToUInt32(buffer, 20),
                            BitConverter.ToInt64(buffer, 32))
                )
            | _ -> None
        finally
            if isHeld then
                file.DangerousRelease()

    /// Whether a type and an identity are read here, and a link count and an owner. The
    /// runtime's layout is no contract: one that moved a field would give a wrong type,
    /// or an inode of 0, which passes for any file. So it is tried on files whose
    /// answers are known.
    let private trusted: Lazy<struct (bool * bool)> =
        lazy
            (if OperatingSystem.IsWindows() then
                 struct (false, false)
             else
                 try
                     let folder = Path.GetTempPath()

                     let made (size: int) : FileStream =
                         let name = ".filestat." + Convert.ToHexString(RandomNumberGenerator.GetBytes 8)

                         let file =
                             new FileStream(
                                 Path.Combine(folder, name),
                                 FileMode.CreateNew,
                                 FileAccess.ReadWrite,
                                 FileShare.None,
                                 1,
                                 FileOptions.DeleteOnClose
                             )

                         file.Write(Array.zeroCreate size, 0, size)
                         file.Flush()
                         file

                     use one = made 4099
                     use other = made 1

                     match
                         raw (fun buffer -> Native.stat (folder, buffer)),
                         raw (fun buffer -> Native.lstat (one.Name, buffer)),
                         raw (fun buffer -> Native.fstat (one.SafeFileHandle, buffer)),
                         raw (fun buffer -> Native.fstat (other.SafeFileHandle, buffer))
                     with
                     | Found folder, Found named, Found opened, Found second when
                         Folder = folder.Kind
                         && Regular = named.Kind
                         && 4099L = named.Size
                         && 0L <> named.Inode
                         && named = opened
                         && Regular = second.Kind
                         && named.Inode <> second.Inode
                         ->
                         let isOwned =
                             match rawOwner one.SafeFileHandle with
                             | Some(struct (1u, owner, inode)) -> inode = named.Inode && owner = Native.geteuid ()
                             | _ -> false

                         struct (true, isOwned)
                     | _ -> struct (false, false)
                 with _ ->
                     struct (false, false))

    let hasIdentity () : bool =
        let struct (isRead, _) = trusted.Value
        isRead

    let hasLinks () : bool =
        let struct (_, isCounted) = trusted.Value
        isCounted

    let private read (call: byte[] -> int) : Stat =
        if hasIdentity () then raw call else Unread

    /// What a path names, its last link followed or not.
    let named (path: string) (isFollowed: bool) : Stat =
        read (fun buffer ->
            if isFollowed then
                Native.stat (path, buffer)
            else
                Native.lstat (path, buffer))

    let opened (file: FileStream) : Stat =
        read (fun buffer -> Native.fstat (file.SafeFileHandle, buffer))

    /// Whether an open file has one name and this process's user for its owner. True
    /// where neither is read.
    let isAlone (file: FileStream) : bool =
        match (if hasLinks () then rawOwner file.SafeFileHandle else None) with
        | Some(struct (links, owner, _)) -> 1u = links && Native.geteuid () = owner
        | None -> true

    let private managed (path: string) (isFollowed: bool) : Result<FileKind, string> =
        let info = FileInfo path

        if not isFollowed && not (isNull info.LinkTarget) then
            Ok Link
        elif Directory.Exists path then
            Ok Folder
        elif not info.Exists then
            Error "ENOENT"
        elif
            info.Attributes.HasFlag FileAttributes.Device
            || (not isFollowed && info.Attributes.HasFlag FileAttributes.ReparsePoint)
        then
            Ok Special
        else
            Ok Regular

    /// The kind of file that a path names, else why it names none, as an errno's name.
    let kindAt (path: string) (isFollowed: bool) : Result<FileKind, string> =
        match named path isFollowed with
        | Found status -> Ok status.Kind
        | Missed errno -> Error(errnoName errno)
        | Unread -> managed path isFollowed

    /// A platform without inodes reports 0 for each.
    let isSame (one: FileStatus) (other: FileStatus) : bool =
        0L = one.Inode
        || 0L = other.Inode
        || (one.Device = other.Device && one.Inode = other.Inode)

    /// Whether a name stands for this open file, and is no link to it.
    let isStill (path: string) (opened: Stat) : bool =
        match named path false, opened with
        | Found now, Found opened -> Regular = now.Kind && isSame now opened
        | Unread, _ -> Ok Regular = managed path false
        | _ -> false

    /// Gives a file a second name, which never replaces one that is there. The errno of
    /// a failure, and none where the runtime cannot do it.
    let link (path: string) (name: string) : int option =
        called (fun _ -> Native.link (path, name))
        |> Option.map (fun (struct (errno, _)) -> errno)

    /// A failure of the file system by its errno alone, as the platform's text holds the
    /// path. The cause is kept, and never serialised.
    let failed (ctx: Context) (code: string) (what: string) (err: exn) : ProjectNameError =
        let failed = ctx.MakeError(code, $"{what} ({errorName err}).")
        failed.Cause <- err
        failed

/// A file that the caller named in their own code. A string anywhere else is content.
[<Sealed; JsonConverter(typeof<ContentJson<PathSource>>)>]
type internal PathSource(ctx: Context, path: string, name: string, mediatype: string) =
    inherit
        BinarySourceBase(
            "path",
            (if isNull name && not (isNull path) then
                 Path.GetFileName path
             else
                 name),
            mediatype
        )

    static let chunkSize = 65536

    let refused (ctx: Context) (why: string) : exn =
        ctx.MakeError("binary_source_refused", why)

    let failed (ctx: Context) (what: string) (err: exn) : exn =
        FileStat.failed ctx "binary_source_refused" ("The file given to BinarySource.Path() cannot be " + what) err

    do
        if String.IsNullOrEmpty path then
            raise (refused ctx "BinarySource.Path() takes the path of a file.")

        match FileStat.kindAt path true with
        | Ok Regular -> ()
        | Ok _ -> raise (refused ctx "The path given to BinarySource.Path() is not a file.")
        | Error _ -> raise (refused ctx "The file given to BinarySource.Path() cannot be read.")

    let named = FileStat.named path true

    let size =
        match named with
        | Found status -> status.Size
        | _ -> FileInfo(path).Length

    let moved (ctx: Context) : exn =
        refused ctx "The path given to BinarySource.Path() is no longer the file it named."

    let changed (ctx: Context) : exn =
        refused ctx "The file given to BinarySource.Path() changed size since it was named."

    /// The file, if it is still the one that was named. .NET opens no file without
    /// waiting for it, so a pipe under that name is seen before the open.
    let openFile (ctx: Context) : FileStream =
        match FileStat.named path true with
        | Found now when Regular <> now.Kind -> raise (moved ctx)
        | _ -> ()

        let file =
            try
                new FileStream(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
            with err ->
                raise (failed ctx "opened" err)

        try
            match FileStat.opened file, named with
            | Found opened, Found named when Regular <> opened.Kind || not (FileStat.isSame opened named) ->
                raise (moved ctx)
            | _ -> ()

            if size <> file.Length then
                raise (changed ctx)

            file
        with _ ->
            file.Dispose()
            reraise ()

    override _.Size = Some size
    override _.Replayable = true
    override this.Open ctx = this.OpenAt(ctx, 0L)

    override _.OpenAt(ctx, offset) =
        let read (file: FileStream) (left: int64) : byte[] =
            let buffer = Array.zeroCreate<byte> (int (min (int64 chunkSize) left))

            let count =
                try
                    file.Read(buffer, 0, buffer.Length)
                with err ->
                    raise (failed ctx "read" err)

            if 0 = count then
                raise (changed ctx)

            if count = buffer.Length then buffer else Array.sub buffer 0 count

        seq {
            use file = openFile ctx
            file.Position <- offset
            let mutable left = size - offset

            while 0L < left do
                let chunk = read file left
                left <- left - chunk.LongLength
                chunk
        }

/// The calls on a partial file.
type internal DiskCalls =
    { Read: FileStream -> byte[] -> int64 -> int
      Write: FileStream -> byte[] -> int64 -> unit
      Cut: FileStream -> int64 -> unit
      Sync: FileStream -> unit }

[<RequireQualifiedAccess>]
module internal Disk =
    /// A test replaces some of them to make a disk fail.
    let mutable calls =
        { Read = fun file buffer at -> RandomAccess.Read(file.SafeFileHandle, buffer.AsSpan(), at)
          Write = fun file data at -> RandomAccess.Write(file.SafeFileHandle, ReadOnlySpan data, at)
          Cut = fun file size -> file.SetLength size
          Sync = fun file -> file.Flush true }

/// A partial file: its open handle, what it is, and a running SHA-256 of what it holds.
[<NoEquality; NoComparison>]
type private PartFile =
    { Path: string
      File: FileStream
      Status: Stat
      Hash: IncrementalHash
      Size: int64 }

    interface IDisposable with
        member this.Dispose() =
            try
                this.File.Dispose()
            with _ ->
                ()

[<RequireQualifiedAccess>]
module internal BinaryFs =
    let private chunkSize = 65536
    let private tail = Regex(@"^[0-9a-f]{16}\.part\z", RegexOptions.CultureInvariant)

    let private refused (ctx: Context) (why: string) : exn =
        ctx.MakeError("binary_path_refused", why)

    let private exists (ctx: Context) : exn =
        ctx.MakeError("binary_exists", "The destination exists; pass overwrite: true to replace it.")

    let private folderOf (file: string) : string =
        Path.GetDirectoryName file |> Option.ofObj |> Option.defaultValue file

    /// How each partial of a destination begins, so a token's belongs to that one alone.
    let private prefixOf (file: string) : string =
        "." + cutUtf8 (Path.GetFileName file) 232 + "."

    let private hashing () : IncrementalHash =
        IncrementalHash.CreateHash HashAlgorithmName.SHA256

    let private shaOf (hash: IncrementalHash) : string =
        Convert.ToBase64String(hash.GetCurrentHash())

    /// The bytes that an open file holds up to a size.
    let private contents (file: FileStream) (size: int64) : seq<byte[]> =
        seq {
            let mutable at = 0L
            let mutable isMore = true

            while isMore && at < size do
                let buffer = Array.zeroCreate<byte> (int (min (int64 chunkSize) (size - at)))
                let count = Disk.calls.Read file buffer at
                isMore <- 0 < count
                at <- at + int64 count

                if isMore then
                    if count = buffer.Length then buffer else Array.sub buffer 0 count
        }

    /// The caller's destination, checked before any request. Nothing but a regular file
    /// may stand there, and that only where it may be replaced.
    let private target (ctx: Context) (path: string) (overwrite: bool) : string =
        if String.IsNullOrEmpty path || path.Contains '\000' then
            raise (refused ctx "Save() takes the path of the file to write.")

        let file = Path.GetFullPath path

        match FileStat.kindAt (folderOf file) true with
        | Ok Folder -> ()
        | Ok _ -> raise (refused ctx "The destination's directory is not a directory.")
        | Error errno -> raise (refused ctx $"The destination's directory cannot be used ({errno}).")

        let name = Path.GetFileName file

        // Windows counts a name's letters, and says of one that it cannot hold that no
        // such file is there.
        if
            255 < (if OperatingSystem.IsWindows() then
                       name.Length
                   else
                       Encoding.UTF8.GetByteCount name)
        then
            raise (refused ctx "The destination cannot be inspected (ENAMETOOLONG).")

        match FileStat.kindAt file false with
        | Error "ENOENT" -> ()
        | Error errno -> raise (refused ctx $"The destination cannot be inspected ({errno}).")
        | Ok Regular when overwrite -> ()
        | Ok Regular -> raise (exists ctx)
        | Ok kind ->
            let what =
                match kind with
                | Link -> "link"
                | Folder -> "directory"
                | _ -> "special file"

            raise (refused ctx $"The destination is a {what}, which a download never writes through.")

        file

    let private folder (ctx: Context) (path: string) : string =
        try
            if String.IsNullOrEmpty path || not (Directory.Exists path) then
                raise (DirectoryNotFoundException())

            let folder = DirectoryInfo(Path.GetFullPath path)

            match folder.ResolveLinkTarget true with
            | null -> folder.FullName
            | real -> real.FullName
            |> Path.TrimEndingDirectorySeparator
        with :? IOException ->
            raise (refused ctx "SaveInto() takes an existing directory.")

    let private inside (ctx: Context) (folder: string) (name: string) : string =
        let file = Path.GetFullPath(Path.Combine(folder, name))

        if folder <> Path.GetDirectoryName file then
            raise (refused ctx "The file name does not stay inside the directory.")

        file

    /// A new partial beside the destination, which its owner alone may read.
    let private create (ctx: Context) (file: string) : PartFile =
        let name = lower (Convert.ToHexString(RandomNumberGenerator.GetBytes 8))
        let path = Path.Combine(folderOf file, prefixOf file + name + ".part")

        let options =
            FileStreamOptions(
                Mode = FileMode.CreateNew,
                Access = FileAccess.ReadWrite,
                Share = FileShare.None,
                BufferSize = 0
            )

        if not (OperatingSystem.IsWindows()) then
            options.UnixCreateMode <- UnixFileMode.UserRead ||| UnixFileMode.UserWrite

        let opened =
            try
                new FileStream(path, options)
            with err ->
                raise (FileStat.failed ctx "binary_path_refused" "The partial file cannot be created" err)

        { Path = path
          File = opened
          Status = FileStat.opened opened
          Hash = hashing ()
          Size = 0L }

    /// The partial that a resume token names, opened before any request and checked on
    /// the open handle: this destination's own, a regular file of one name and of the
    /// process's user, never through a link, that holds exactly the bytes which the
    /// token binds. All that follows uses the handle.
    let private resumePart (ctx: Context) (file: string) (token: Props) : IDisposable =
        let refuse (why: string) : 'a =
            raise (ctx.MakeError("binary_resume_invalid", $"The resume token does not fit this download: {why}."))

        let alone = "its partial file is not a file of this download alone"
        let name = textOr "" (held "part" token)
        let prefix = prefixOf file

        if
            not (name.StartsWith(prefix, StringComparison.Ordinal))
            || not (tail.IsMatch(name.Substring prefix.Length))
        then
            refuse "it names no partial file of this destination"

        let path = Path.Combine(folderOf file, name)

        match FileStat.kindAt path false with
        | Ok Regular -> ()
        | Ok Link -> refuse "its partial file cannot be opened (ELOOP)"
        | Ok _ -> refuse alone
        | Error errno -> refuse $"its partial file cannot be opened ({errno})"

        let opened =
            try
                new FileStream(
                    path,
                    FileStreamOptions(
                        Mode = FileMode.Open,
                        Access = FileAccess.ReadWrite,
                        Share = FileShare.None,
                        BufferSize = 0
                    )
                )
            with err ->
                refuse $"its partial file cannot be opened ({errorName err})"

        try
            let status = FileStat.opened opened

            // .NET cannot refuse a link as it opens a file, so the name is held to the
            // file that was opened.
            if not (FileStat.isStill path status && FileStat.isAlone opened) then
                refuse alone

            let offset = toLong (held "offset" token)
            let size = opened.Length

            if offset <> size then
                refuse $"its partial file holds {size} bytes, not {offset}"

            let hash = hashing ()

            for chunk in contents opened size do
                hash.AppendData chunk

            if not (isText (shaOf hash) (held "sha256" token)) then
                refuse "its partial file does not hold the bytes it was kept with"

            { Path = path
              File = opened
              Status = status
              Hash = hash
              Size = size }
        with _ ->
            opened.Dispose()
            reraise ()

    /// A partial, moved into place whole, or removed, or kept for a later resume.
    type private FileSink(ctx: Context, file: string, overwrite: bool, isResumed: bool, part: PartFile) =
        let opened = part.File
        let mutable hash = part.Hash
        let mutable size = part.Size
        let mutable isOpen = true

        let failed (what: string) (err: exn) : exn =
            FileStat.failed ctx "binary_path_refused" ("The download cannot be " + what) err

        let replaced () : exn =
            ctx.MakeError(
                (if isResumed then "binary_resume_invalid" else "binary_path_refused"),
                "The partial file was replaced while it was written."
            )

        let close () : unit =
            if isOpen then
                isOpen <- false
                opened.Dispose()

        let isThere () : bool = Error "ENOENT" <> FileStat.kindAt file false

        let move () : unit =
            if overwrite then
                match FileStat.kindAt file false with
                | Ok kind when Regular <> kind ->
                    raise (refused ctx "The destination became a link or a directory.")
                | _ -> File.Move(part.Path, file, true)
            else
                // .NET moves a file by a check and a rename, and a file could come there
                // in between. A second name never replaces one.
                match FileStat.link part.Path file with
                | Some 0 ->
                    try
                        File.Delete part.Path
                    with _ ->
                        ()
                | _ when isThere () -> raise (exists ctx)
                | _ -> File.Move(part.Path, file, false)

        /// Only the file that this sink wrote is ever moved into place.
        let place () : unit =
            if not (FileStat.isStill part.Path part.Status) then
                raise (replaced ())

            try
                move ()
            with
            | :? ProjectNameError -> reraise ()
            | :? IOException when not overwrite && isThere () -> raise (exists ctx)
            | err -> raise (failed "moved into place" err)

            if not (FileStat.isStill file part.Status) then
                try
                    File.Delete file
                with _ ->
                    ()

                raise (replaced ())

        /// What the partial holds after a write that failed, which does not say how much
        /// it wrote.
        let holds (most: int64) : int64 =
            try
                RandomAccess.GetLength opened.SafeFileHandle
            with _ ->
                most

        interface IPartSink with
            member _.Part = Path.GetFileName part.Path
            member _.Size = size

            member _.Write chunk =
                try
                    Disk.calls.Write opened chunk size
                with err ->
                    // A chunk is kept whole or not at all. A partial that cannot be cut
                    // back has the size of what it holds.
                    let now = holds (size + chunk.LongLength)

                    if size < now then
                        try
                            Disk.calls.Cut opened size
                        with _ ->
                            size <- now

                    raise (failed "written" err)

                size <- size + chunk.LongLength
                hash.AppendData chunk

            member _.Truncate() =
                Disk.calls.Cut opened 0L
                size <- 0L
                hash.Dispose()
                hash <- hashing ()

            member _.Read() = contents opened size
            member _.Sha256() = shaOf hash

            member _.Keep() =
                try
                    Disk.calls.Sync opened
                with _ ->
                    ()

                try
                    close ()
                with _ ->
                    ()

            member _.Commit() =
                try
                    Disk.calls.Sync opened
                    close ()
                with err ->
                    raise (failed "written" err)

                place ()

            member _.Abort() =
                try
                    close ()
                with _ ->
                    ()

                if FileStat.isStill part.Path part.Status then
                    try
                        File.Delete part.Path
                    with _ ->
                        ()

    let private sink (ctx: Context) (file: string) (overwrite: bool) (kept: IDisposable option) : ISink =
        match kept with
        | Some(:? PartFile as part) -> FileSink(ctx, file, overwrite, true, part)
        | _ -> FileSink(ctx, file, overwrite, false, create ctx file)

    let plugin =
        Files
            { Source = fun ctx path name mediatype -> PathSource(ctx, path, name, mediatype)
              Target = target
              Folder = folder
              Inside = inside
              ResumePart = resumePart
              Sink = sink
              HasIdentity = FileStat.hasIdentity
              HasLinks = FileStat.hasLinks }
