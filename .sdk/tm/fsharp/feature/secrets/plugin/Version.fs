namespace Voxgig.Plugin

open System
open System.Globalization
open System.Text.RegularExpressions

/// The versions from `Lo` up to, but not at, `Hi`.
type Range =
    { Lo: int64 * int64 * int64
      Hi: int64 * int64 * int64 }

module internal Version =

    [<Literal>]
    let private COMPONENT_MAX = 2147483647.0

    let private form = Regex(@"\A([0-9]+)(?:\.([0-9]+))?(?:\.([0-9]+))?\z", RegexOptions.CultureInvariant)

    /// The three parts of `body`, which `whole` states as a `field`.
    let private parts (field: string) (whole: obj) (body: string) : int64 * int64 * int64 =
        let found = form.Match body

        if not found.Success then
            fail "plugin_bad_range" ("invalid " + field + ": " + show whole) [ field, whole ]

        let part (index: int) : int64 =
            let digits = found.Groups[index].Value
            let number = if "" = digits then 0.0 else Double.Parse(digits, CultureInfo.InvariantCulture)

            if COMPONENT_MAX < number then
                fail
                    "plugin_bad_range"
                    ("version component out of range in " + show whole + ": " + digits)
                    [ field, whole ]

            int64 number

        part 1, part 2, part 3

    let parseversion (version: obj) : int64 * int64 * int64 =
        match version with
        | :? string as text -> parts "version" version text
        | _ -> parts "version" version ""

    let parserange (range: obj) : Range =
        let tilde, body =
            match range with
            | :? string as text when text.StartsWith '~' -> true, text.Substring 1
            | :? string as text -> false, text
            | _ -> false, ""

        let major, minor, patch = parts "range" range body

        { Lo = major, minor, patch
          Hi = if tilde then major, minor + 1L, 0L else major + 1L, 0L, 0L }

    let satisfies (version: obj) (range: obj) : bool =
        let version = parseversion version
        let range = parserange range
        range.Lo <= version && version < range.Hi
