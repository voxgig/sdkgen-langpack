namespace Voxgig.Sekreto

open System
open System.Text.RegularExpressions

/// The `.env` format.
module Dotenv =

    let private unescape (text: string) : string =
        Regex.Replace(
            text,
            @"\\([\s\S])",
            fun (found: Match) ->
                match found.Value[1] with
                | 'n' -> "\n"
                | 'r' -> "\r"
                | 't' -> "\t"
                | '\\' -> "\\"
                | '"' -> "\""
                | _ -> found.Value
        )

    let private within (mark: char) (text: string) : bool =
        2 <= text.Length && text.StartsWith mark && text.EndsWith mark

    /// What a `.env` text states, by key. The last line for a key counts.
    let parsedotenv (text: string) : Map<string, string> =
        let lines = if isNull text then [||] else text.Split '\n'

        Map
            [ for line in Array.map trim lines do
                  let body =
                      if line.StartsWith("export ", StringComparison.Ordinal) then
                          trim (line.Substring 7)
                      else
                          line

                  let cut = body.IndexOf '='

                  if 0 < cut && not (line.StartsWith '#') then
                      let value = trim (body.Substring(cut + 1))
                      let inner = lazy value.Substring(1, value.Length - 2)

                      trim (body.Substring(0, cut)),
                      (if within '"' value then unescape inner.Value
                       elif within '\'' value then inner.Value
                       else value) ]
