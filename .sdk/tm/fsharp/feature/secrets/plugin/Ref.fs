namespace Voxgig.Plugin

open System.Text.RegularExpressions

module internal Refs =

    [<Literal>]
    let private MAX = 1024

    let private nameform = Regex(@"\A[a-zA-Z@][a-zA-Z0-9.~_\-/]*\z", RegexOptions.CultureInvariant)
    let private tagform = Regex(@"\A[a-zA-Z0-9.~_-]+\z", RegexOptions.CultureInvariant)

    let checkname (name: string) : bool =
        not (isNull name) && name.Length <= MAX && nameform.IsMatch name

    let checktag (tag: string) : bool =
        not (isNull tag) && ("" = tag || (tag.Length <= MAX && tagform.IsMatch tag))

    let private split (ref: string) : Ref =
        match ref.IndexOf '$' with
        | -1 -> { Name = ref; Tag = "" }
        | cut ->
            { Name = ref.Substring(0, cut)
              Tag = ref.Substring(cut + 1) }

    let private join (ref: Ref) : string =
        if "" = ref.Tag then ref.Name else ref.Name + "$" + ref.Tag

    let private check (ref: Ref) : Ref =
        if not (checkname ref.Name) then
            fail "plugin_bad_name" ("invalid plugin name: " + ref.Name) [ "name", ref.Name ]

        if not (checktag ref.Tag) then
            fail "plugin_bad_tag" ("invalid plugin tag: " + ref.Tag) [ "name", ref.Name; "tag", ref.Tag ]

        ref

    let parseref (ref: string) : Ref =
        if isNull ref then
            fail "plugin_bad_name" "ref must be a string" []

        check (split ref)

    let formatref (name: string) (tag: string) : string =
        join (check { Name = name; Tag = if isNull tag then "" else tag })

    let canonref (ref: string) : string = join (parseref ref)

    let tryref (ref: string) : string option =
        if isNull ref then
            None
        else
            let parts = split ref

            if checkname parts.Name && checktag parts.Tag then
                Some(join parts)
            else
                None

    /// The canonical ref a list item states under `ref`.
    let refof (item: obj) : string =
        match prop item "ref" with
        | :? string as ref -> canonref ref
        | _ -> canonref null

    /// A reserved name takes every tag of it along.
    let checkreserved (reserved: string list) (ref: string) : unit =
        if not reserved.IsEmpty && List.contains (parseref ref).Name reserved then
            fail "plugin_ref_reserved" ("ref is reserved by the host: " + ref) [ "ref", ref ]
