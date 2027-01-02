// ProjectName SDK test: an HTTP server on a loopback port of its own, for what
// only a real connection shows.

[<AutoOpen>]
module ProjectNameSdk.Test.Server

open System
open System.Collections.Concurrent
open System.Globalization
open System.IO
open System.Net
open System.Net.Security
open System.Net.Sockets
open System.Security.Authentication
open System.Security.Cryptography
open System.Security.Cryptography.X509Certificates
open System.Text
open System.Threading

/// A request as it arrived: each header under its lower-case name, a repeated one
/// joined by a comma.
type Asked =
    { Method: string
      Target: string
      Headers: Map<string, string>
      Body: byte[] }

    member this.Text = Encoding.UTF8.GetString this.Body
    member this.Path = this.Target.Split('?')[0]
    member this.Header(name: string) : string = this.Headers.TryFind name |> Option.toObj

/// Writes the answer to the connection, which ends with it.
type Answer = Stream -> unit

let send (stream: Stream) (text: string) : unit =
    stream.Write(Encoding.Latin1.GetBytes text)
    stream.Flush()

/// The head of an answer. Nothing is added to the headers but the end of the
/// connection.
let head (status: int) (headers: (string * string) list) : string =
    let lines = headers |> List.map (fun (name, value) -> name + ": " + value + "\r\n")
    $"HTTP/1.1 {status} X\r\n" + String.Concat lines + "Connection: close\r\n\r\n"

let bytes (status: int) (headers: (string * string) list) (body: byte[]) : Answer =
    fun stream ->
        send stream (head status (headers @ [ "Content-Length", string body.Length ]))
        stream.Write body

let json (status: int) (text: string) : Answer =
    bytes status [ "Content-Type", "application/json" ] (Encoding.UTF8.GetBytes text)

let moved (status: int) (location: string) : Answer =
    bytes status [ "Location", location ] [||]

let private line (stream: Stream) : string =
    let text = StringBuilder()
    let mutable next = stream.ReadByte()

    while 0 <= next && int '\n' <> next do
        text.Append(char next) |> ignore
        next <- stream.ReadByte()

    text.ToString().TrimEnd '\r'

let private exactly (stream: Stream) (size: int) : byte[] =
    let held: byte[] = Array.zeroCreate size
    stream.ReadExactly(held, 0, size)
    held

let private chunks (stream: Stream) : byte[] =
    use held = new MemoryStream()

    let size () : int =
        match line stream with
        // The client left in the middle of its body.
        | "" -> raise (EndOfStreamException())
        | text -> Int32.Parse(text.Split(';')[0], NumberStyles.HexNumber, CultureInfo.InvariantCulture)

    let mutable left = size ()

    while 0 < left do
        held.Write(exactly stream left)
        line stream |> ignore
        left <- size ()

    while "" <> line stream do
        ()

    held.ToArray()

/// The next request of a connection, or None where it ended.
let nextAsked (stream: Stream) : Asked option =
    match (line stream).Split ' ' with
    | [| method; target; _ |] ->
        let headers =
            Seq.initInfinite (fun _ -> line stream)
            |> Seq.takeWhile ((<>) "")
            |> Seq.map (fun text ->
                let colon = text.IndexOf ':'
                text.Substring(0, colon).ToLowerInvariant(), text.Substring(colon + 1).Trim())
            |> Seq.fold
                (fun (held: Map<string, string>) (name, value) ->
                    match held.TryFind name with
                    | Some first -> held.Add(name, first + ", " + value)
                    | None -> held.Add(name, value))
                Map.empty

        let body =
            match headers.TryFind "content-length", headers.TryFind "transfer-encoding" with
            | Some size, _ -> exactly stream (Int32.Parse(size, CultureInfo.InvariantCulture))
            | None, Some "chunked" -> chunks stream
            | _ -> [||]

        Some
            { Method = method
              Target = target
              Headers = headers
              Body = body }
    | _ -> None

/// A certificate for a name or an address, which signs itself.
let selfSigned (name: string) : X509Certificate2 =
    use key = ECDsa.Create ECCurve.NamedCurves.nistP256
    let request = CertificateRequest("CN=" + name, key, HashAlgorithmName.SHA256)
    let names = SubjectAlternativeNameBuilder()

    match IPAddress.TryParse name with
    | true, address -> names.AddIpAddress address
    | _ -> names.AddDnsName name

    request.CertificateExtensions.Add(names.Build())
    let now = DateTimeOffset.UtcNow
    use made = request.CreateSelfSigned(now.AddDays -1.0, now.AddDays 30.0)
    // A server on Windows takes no key that exists in memory alone.
    new X509Certificate2(made.Export X509ContentType.Pfx)

/// A server that answers each request as the function says, and keeps what it was
/// asked; one of https where it is given a certificate. A GET-only run refuses the
/// writes that its tests send.
type Origin(answer: Asked -> Answer, ?certificate: X509Certificate2) =
    do
        if isGetOnly () then
            skip "GET-only live run: this test's requests go to a server of its own"

    let listener = new TcpListener(IPAddress.Loopback, 0)
    let arrived = ConcurrentQueue<Asked>()

    let serve (connection: TcpClient) : unit =
        use connection = connection

        try
            use stream: Stream =
                match certificate with
                | None -> connection.GetStream()
                | Some certificate ->
                    let stream = new SslStream(connection.GetStream())
                    stream.AuthenticateAsServer certificate
                    stream

            match nextAsked stream with
            | Some asked ->
                arrived.Enqueue asked
                answer asked stream
            | None -> ()
        with
        // A client that leaves first, or refuses the certificate, is what some tests
        // are about. A stream that is closed during a read raises the last, of which
        // ObjectDisposedException is a kind.
        | :? IOException
        | :? AuthenticationException
        | :? SocketException
        | :? InvalidOperationException -> ()

    // Not on the pool: an answer that waits would hold a thread that the client and its
    // timers need.
    let apart (work: unit -> unit) : unit =
        Thread((fun () -> work ()), IsBackground = true).Start()

    let accept () : unit =
        try
            while true do
                let connection = listener.AcceptTcpClient()
                apart (fun () -> serve connection)
        with
        | :? SocketException
        | :? InvalidOperationException -> ()

    do
        listener.Start()
        apart accept

    member _.Base =
        (if certificate.IsSome then "https" else "http")
        + "://127.0.0.1:"
        + string (listener.LocalEndpoint :?> IPEndPoint).Port

    /// What arrived so far, in order.
    member _.Asked = List.ofSeq arrived

    interface IDisposable with
        member _.Dispose() = listener.Stop()
