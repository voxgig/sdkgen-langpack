// ProjectName SDK test: the content rule that a file flow's steps share with the
// model, and what a .env.local file sets.

module ProjectNameSdk.Test.FileContentTest

open System

let private hex (data: byte[]) : string = (Convert.ToHexString data).ToLowerInvariant()

let tests =
    suite
        "file content"
        [ test "bytes follow the rule" (fun () ->
              for size, seed, expected in [ 8, 0, "000007070e0e1515"; 6, 250, "fafa01010808"; 1, 9, "09"; 0, 3, "" ] do
                  equal expected (hex (fileBytes size seed)))

          test "text follows the rule" (fun () ->
              for size, seed, expected in [ 6, 0, "  ''.."; 4, 94, "~~%%"; 3, 95, "\n\n&" ] do
                  equal expected (fileText size seed))

          test "a long write holds each pair that the rule promises" (fun () ->
              let pairs = fileBytes 512 1 |> Array.pairwise |> Set.ofArray

              for unit in [ 0x00uy; 0xffuy; 0x0duy; 0x0auy; 0x22uy; 0x2duy ] do
                  check $"no pair of {unit}" (pairs.Contains(unit, unit))

              for part in [ "\n\n"; "\"\""; "--" ] do
                  contains part (fileText 192 1))

          test "a .env.local file is read as dotenv reads it" (fun () ->
              let text =
                  "# note\r\n\nA=1\n export B = two # note\nC=a#b\nD=\"x # y\" # note\n"
                  + "E='q\"r'\nF=\nno line\n=7\nG=\"open"

              equal
                  [ "A", "1"; "B", "two"; "C", "a"; "D", "x # y"; "E", "q\"r"; "F", ""; "G", "open" ]
                  (settingsOf text)) ]
