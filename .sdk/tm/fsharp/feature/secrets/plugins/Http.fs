namespace Voxgig.Sekreto.Plugins

open System
open System.IO
open System.Net.Http
open System.Text
open System.Threading
open Voxgig.Plugin
open Voxgig.Sekreto

/// What a server answered. `Body` is null where it was not JSON.
type Answer = { Status: int; Body: obj }

module internal Bytes =

    /// What a stream gives to its end, or none once it gives more than the limit.
    let readall (limit: int) (stream: Stream) : byte[] option =
        use out = new MemoryStream()
        let chunk = Array.zeroCreate<byte> 65536

        let rec read () =
            let size = stream.Read(chunk, 0, chunk.Length)
            out.Write(chunk, 0, size)

            if 0 < size && out.Length <= int64 limit then
                read ()

        read ()
        if out.Length <= int64 limit then Some(out.ToArray()) else None

/// How a plugin asks a store over HTTP.
module Http =

    let private MAXBODY = 8 * 1024 * 1024
    let private REDIRECTS = [ 301; 302; 303; 307; 308 ]

    // A credential goes to the configured address alone, so no proxy that the
    // environment names, no redirect, and no cookie.
    let private client =
        new HttpClient(
            new SocketsHttpHandler(
                UseProxy = false,
                AllowAutoRedirect = false,
                UseCookies = false,
                // An answer that is let go closes its connection at once.
                MaxResponseDrainSize = 0,
                PooledConnectionLifetime = TimeSpan.FromMinutes 2.0,
                RequestHeaderEncodingSelector =
                    HeaderEncodingSelector<HttpRequestMessage>(fun _ _ -> Encoding.Latin1)
            ),
            Timeout = Timeout.InfiniteTimeSpan
        )

    /// JavaScript's `encodeURIComponent`.
    let encode (text: string) : string =
        [ "!"; "'"; "("; ")"; "*" ]
        |> List.fold
            (fun (out: string) plain -> out.Replace("%" + Convert.ToHexString(Encoding.ASCII.GetBytes plain), plain))
            (Uri.EscapeDataString text)

    // .NET sends what it is given, a line break included.
    let private headervalue (name: string) (value: string) : string =
        let sent = value.Trim('\t', '\n', '\r', ' ')
        let carried ch = '\t' = ch || (' ' <= ch && ch <= '~') || ('\128' <= ch && ch <= '\255')

        if Seq.forall carried sent then
            sent
        else
            // The value is a credential, so it is not shown.
            raise (FormatException("the header " + name + " has a character that no header can hold"))

    let private request
        (verb: string)
        (url: string)
        (headers: (string * string) list)
        (body: string option)
        : HttpRequestMessage =
        let message = new HttpRequestMessage(HttpMethod verb, url)
        body |> Option.iter (fun text -> message.Content <- new StringContent(text))

        for name, value in headers do
            let sent = headervalue name value

            // .NET keeps what describes a body with the body.
            if not (message.Headers.TryAddWithoutValidation(name, sent)) then
                if isNull message.Content then
                    message.Content <- new ByteArrayContent [||]

                message.Content.Headers.Remove name |> ignore
                message.Content.Headers.TryAddWithoutValidation(name, sent) |> ignore

        message

    let internal fetchwithin
        (seconds: double)
        (verb: string)
        (url: string)
        (headers: (string * string) list)
        (body: string option)
        (refuse: Refuse option)
        : Answer =
        // What this raises is the caller's own error, as it is.
        refuse |> Option.bind (fun refuse -> refuse verb url) |> Option.iter raise

        let where = (url.Split '?')[0]
        let unreachable (why: string) : 'never = fail ("cannot reach " + where + ": " + why)

        // On the caller's thread: a lookup's callers can hold every one of the pool.
        let exchange (stop: CancellationToken) : int * byte[] option =
            use message = request verb url headers body
            use response = client.Send(message, HttpCompletionOption.ResponseHeadersRead, stop)
            let status = int response.StatusCode

            if List.contains status REDIRECTS then
                unreachable "unexpected redirect"

            use _ = stop.Register(fun () -> response.Dispose())
            use stream = response.Content.ReadAsStream stop
            let read = Bytes.readall MAXBODY stream
            // One that is let go reads as if it were at its end.
            stop.ThrowIfCancellationRequested()
            status, read

        let status, read =
            use limit = new CancellationTokenSource(TimeSpan.FromSeconds seconds)

            try
                exchange limit.Token
            with
            | :? SekretoError -> reraise ()
            | _ when limit.IsCancellationRequested -> unreachable ("no answer in " + string seconds + " seconds")
            | err -> unreachable (err.GetBaseException().Message)

        match read with
        | None -> fail ("oversized response from " + where)
        | Some bytes ->
            let text = Encoding.UTF8.GetString bytes

            let body =
                try
                    Json.parse (if text.StartsWith '\ufeff' then text.Substring 1 else text)
                with _ ->
                    if 200 = status then
                        fail ("malformed response from " + where)

                    null

            { Status = status; Body = body }

    /// One request, and the JSON that it is answered with. A store that gives
    /// no answer in ten seconds, or none that can be read, is an error.
    let fetchjson
        (verb: string)
        (url: string)
        (headers: (string * string) list)
        (body: string option)
        (refuse: Refuse option)
        : Answer =
        fetchwithin 10.0 verb url headers body refuse
