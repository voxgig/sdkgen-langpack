// ProjectName SDK test: the proxy feature.

module ProjectNameSdk.Test.ProxyFeatureTest

open System
open ProjectNameSdk
open ProjectNameSdk.Feature

/// The proxy that one request goes to, with these options, and null for none.
let private routed (options: (string * obj) list) : obj =
    let harness = Harness([ "proxy", options ], fine)
    check "the call failed" (harness.Run "load").Ok
    let proxy = held "proxy" (snd harness.Sent.Head)
    equal (if isNull proxy then 0 else 1) (harness.Feature<ProxyFeature>()).Routed
    proxy

/// Runs with these variables of the environment, and sets what was there again.
let private among (variables: (string * string) list) (call: unit -> unit) : unit =
    let names =
        [ "HTTPS_PROXY"; "https_proxy"; "HTTP_PROXY"; "http_proxy"; "NO_PROXY"; "no_proxy" ]

    let was = [ for name in names -> name, Environment.GetEnvironmentVariable name ]

    try
        for name in names do
            Environment.SetEnvironmentVariable(name, null)

        for name, value in variables do
            Environment.SetEnvironmentVariable(name, value)

        call ()
    finally
        for name, value in was do
            Environment.SetEnvironmentVariable(name, value)

let routes =
    let url = "url", box "http://proxy:8080"

    suite
        "feature: proxy"
        [ test "a request names the proxy that it goes to" (fun () -> equal "http://proxy:8080" (routed [ url ]))

          test "a host that the options pass by goes straight" (fun () ->
              for name in [ "api.test"; "test"; ".test"; " api.test "; "*" ] do
                  equal (name, null) (name, routed [ url; "noProxy", items [ name ] ])

              for name in [ "other.test"; "pi.test"; "api"; "" ] do
                  equal (name, box "http://proxy:8080") (name, routed [ url; "noProxy", items [ name ] ]))

          test "no URL, or an empty one, is no proxy" (fun () ->
              among [ "HTTPS_PROXY", "http://env-proxy:8080" ] (fun () ->
                  equal null (routed [])
                  equal null (routed [ "url", ""; "noProxy", Items() ])))

          test "the environment gives one where the options ask for it" (fun () ->
              let env = [ "fromEnv", box true ]

              for name in [ "HTTPS_PROXY"; "https_proxy"; "HTTP_PROXY"; "http_proxy" ] do
                  among [ name, "http://env-proxy:8080" ] (fun () -> equal "http://env-proxy:8080" (routed env))

              among [ "HTTPS_PROXY", "http://env-proxy:8080" ] (fun () ->
                  equal "http://proxy:8080" (routed (url :: env)))

              among [] (fun () -> equal null (routed env)))

          test "the environment fills the options that are empty" (fun () ->
              let env = [ "fromEnv", box true; "url", "" ]

              among [ "HTTPS_PROXY", "http://env-proxy:8080"; "NO_PROXY", "other.test, api.test" ] (fun () ->
                  equal null (routed env)
                  equal null (routed (("noProxy", Items()) :: env))
                  equal "http://env-proxy:8080" (routed (("noProxy", items [ "other.test" ]) :: env))))

          test "the URL that it shows has no credentials, and no text of this client" (fun () ->
              let shown (url: string) (text: string) : string * obj =
                  let harness = Harness([ "proxy", [ "url", url ] ], fine)
                  equal url (held "proxy" (snd (harness.Run "load" |> ignore; harness.Sent.Head)))
                  (harness.Feature<ProxyFeature>()).Url, harness.Root.Utility.Clean harness.Root text

              equal
                  ("http://[redacted]:[redacted]@proxy:8080", box "pw [redacted]")
                  (shown "http://pxuser:pxs3cret@proxy:8080" "pw pxs3cret")

              equal "pw [redacted]" (snd (shown "http://pxuser:abc1:def2@proxy:8080" "pw abc1:def2"))
              equal "pw [redacted]" (snd (shown "http://pxuser:p%C3%A4ssw0rd@proxy:8080" "pw p\u00e4ssw0rd")))

          test "calls at once are each counted" (fun () ->
              let harness = Harness([ "proxy", [ url ] ], fine)
              equal 200 (harness.Crowd "load")
              equal 200 (harness.Feature<ProxyFeature>()).Routed) ]
