namespace Voxgig.Plugin

/// One value an instance exports.
type Exported = { Ref: string; Key: string; Value: obj }

module internal Export =

    /// `<ref or name>/<key>`: the instance of that ref, else the untagged
    /// instance of that name, else its only instance.
    let resolveexport (spec: string) (exported: Exported list) : obj =
        let cut = spec.LastIndexOf '/'

        if cut < 0 then
            fail "plugin_export_ambiguous" ("export spec needs a key: " + spec) [ "spec", spec ]

        let head, key = spec.Substring(0, cut), spec.Substring(cut + 1)
        let exact = exported |> List.filter (fun one -> one.Ref = Refs.canonref head && one.Key = key)
        let named = exported |> List.filter (fun one -> (Refs.parseref one.Ref).Name = head && one.Key = key)
        let untagged = named |> List.filter (fun one -> "" = (Refs.parseref one.Ref).Tag)

        match exact @ untagged, named with
        | one :: _, _
        | [], [ one ] -> one.Value
        | [], [] -> null
        | [], _ ->
            let refs = named |> List.map _.Ref |> List.sort

            fail
                "plugin_export_ambiguous"
                ("alias " + spec + " matches " + string refs.Length + " instances: " + String.concat ", " refs)
                [ "spec", spec; "refs", strings refs ]
