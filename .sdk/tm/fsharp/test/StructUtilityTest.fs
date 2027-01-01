// ProjectName SDK test: the vendored struct library, against the corpus that its
// own ports share.

module ProjectNameSdk.Test.StructUtilityTest

open System
open System.Collections.Generic
open System.IO
open Voxgig.Omni
open Voxgig.Omni.Util
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

let private pack = lazy (corpus testJson "struct")

let private at (name: string) (entry: obj) : obj =
    match entry with
    | :? Props as map when map.ContainsKey name -> map[name]
    | _ -> StructUtils.NONE

let private optional (read: obj -> 'T) (name: string) (entry: obj) : 'T option =
    match at name entry with
    | value when same value StructUtils.NONE -> None
    | value -> Some(read value)

let private isNullMark (value: obj) : bool = isText NULLMARK value

/// A mark of a null is the null again, and the word inside a text.
let private nulls: Modify =
    fun value key parent _ _ ->
        match value with
        | _ when isNullMark value -> StructUtils.setprop (parent, key, null) |> ignore
        | :? string as text -> StructUtils.setprop (parent, key, text.Replace(NULLMARK, "null")) |> ignore
        | _ -> ()

/// Part of a group that holds no cases, such as `walk.log.in`.
let private part (path: string) : obj =
    match propAt (List.ofArray (path.Split '.')) pack.Value.Spec with
    | null -> failwith $"the corpus has no struct.{path}"
    | found -> found

// A project's corpus that is older than these groups lacks them.
let private newer =
    [ "nullsem" ]
    @ [ for name in [ "keys"; "match"; "contains"; "unique"; "if"; "defs" ] -> "validate." + name ]

let private group (flags: Flags) (name: string) (call: obj -> obj) : Test =
    test name (fun () ->
        let found = propAt (List.ofArray (name.Split '.')) pack.Value.Spec

        if isNull found && newer |> List.exists (fun part -> (name + ".").StartsWith(part + ".")) then
            skip $"the corpus predates struct.{name}: refresh .sdk/test/struct from create-sdkgen"

        check $"the corpus has no case of struct.{name}" (0 < (itemsIn (prop "set" found)).Length)
        pack.Value.RunSetFlags(found, flags, subject (List.head >> call)))

/// A group whose nulls arrive as marks.
let private marked = group Flags.Default

/// A group whose nulls stay nulls.
let private plain = group Flags.NoNull

let private whole: obj -> int = toInt

let minor =
    suite
        "struct"
        [ marked "minor.isnode" (StructUtils.isnode >> box)
          marked "minor.ismap" (StructUtils.ismap >> box)
          marked "minor.islist" (StructUtils.islist >> box)
          plain "minor.iskey" (StructUtils.iskey >> box)
          plain "minor.strkey" (StructUtils.strkey >> box)
          plain "minor.isempty" (StructUtils.isempty >> box)
          marked "minor.isfunc" (StructUtils.isfunc >> box)
          plain "minor.clone" StructUtils.clone
          marked "minor.filter" (fun entry ->
              let least = isText "gt3" (at "check" entry)

              let keep (_: string, value: obj) =
                  match value with
                  | JNum n -> if least then 3.0 < n else n < 3.0
                  | _ -> false

              StructUtils.filter (at "val" entry, keep))
          marked "minor.flatten" (fun entry ->
              StructUtils.flatten (at "val" entry, ?depth = optional whole "depth" entry))
          marked "minor.escre" (textOf >> StructUtils.escre >> box)
          marked "minor.escurl" (textOf >> StructUtils.escurl >> box)
          marked "minor.stringify" (fun entry ->
              let value = at "val" entry
              let value = if isNullMark value then box "null" else value
              StructUtils.stringify (value, ?maxlen = optional whole "max" entry))
          plain "minor.jsonify" (fun entry ->
              let flags = at "flags" entry
              let indent, offset = optional whole "indent" flags, optional whole "offset" flags
              StructUtils.jsonify (at "val" entry, ?indent = indent, ?offset = offset))
          marked "minor.pathify" (fun entry ->
              let path = at "path" entry
              let absent = isNullMark path
              let from = optional whole "from" entry
              let text = StructUtils.pathify ((if absent then StructUtils.NONE else path), ?startin = from)
              let text = text.Replace(NULLMARK + ".", "")
              if absent then text.Replace(">", ":null>") else text)
          marked "minor.items" (fun value ->
              StructUtils.items (value, (fun (key, item) -> listOf [ key; item ])))
          plain "minor.getelem" (fun entry ->
              let alt = at "alt" entry |> orElse (fun () -> StructUtils.NONE)
              StructUtils.getelem (at "val" entry, at "key" entry, alt))
          plain "minor.getprop" (fun entry ->
              StructUtils.getprop (at "val" entry, at "key" entry, at "alt" entry))
          marked "minor.setprop" (fun entry ->
              StructUtils.setprop (at "parent" entry, at "key" entry, at "val" entry))
          marked "minor.delprop" (fun entry -> StructUtils.delprop (at "parent" entry, at "key" entry))
          plain "minor.haskey" (fun entry -> StructUtils.haskey (at "src" entry, at "key" entry))
          marked "minor.keysof" (StructUtils.keysof >> box)
          plain "minor.join" (fun entry ->
              let sep, url = optional textOf "sep" entry, optional isTrue "url" entry
              StructUtils.join (at "val" entry, ?sep = sep, ?url = url))
          marked "minor.typename" (whole >> StructUtils.typename >> box)
          plain "minor.typify" (StructUtils.typify >> box)
          plain "minor.size" (StructUtils.size >> box)
          plain "minor.slice" (fun entry ->
              let start, stop = optional whole "start" entry, optional whole "end" entry
              StructUtils.slice (at "val" entry, ?start = start, ?stop = stop))
          plain "minor.pad" (fun entry ->
              let padding, padchar = optional whole "pad" entry, optional textOf "char" entry
              StructUtils.pad (at "val" entry, ?padding = padding, ?padchar = padchar))
          plain "minor.setpath" (fun entry ->
              StructUtils.setpath (at "store" entry, at "path" entry, at "val" entry))
          // A present null against an absent value. getpath gives null for both.
          plain "nullsem.getprop" (fun entry ->
              StructUtils.getprop (at "val" entry, at "key" entry, at "alt" entry))
          plain "nullsem.getelem" (fun entry ->
              StructUtils.getelem (at "val" entry, at "key" entry, at "alt" entry))
          plain "nullsem.getpath" (fun entry ->
              StructUtils.getpath (at "store" entry, at "path" entry)
              |> orElse (fun () -> StructUtils.NONE))
          plain "nullsem.haskey" (fun entry -> StructUtils.haskey (at "src" entry, at "key" entry))
          plain "nullsem.keysof" (StructUtils.keysof >> box) ]

let private walked =
    [ test "walk.log" (fun () ->
          let seen = Items()

          let log: WalkApply =
              fun key value parent path ->
                  let text (value: obj) =
                      if isNull value || isNullMark value then "" else StructUtils.stringify value

                  seen.Add($"k={text key}, v={text value}, p={text parent}, t={StructUtils.pathify path}")
                  value

          for name, before, after in
              [ "after", None, Some log; "before", Some log, None; "both", Some log, Some log ] do
              seen.Clear()
              StructUtils.walk (part "walk.log.in", ?before = before, ?after = after) |> ignore
              equal (part ("walk.log.out." + name)) seen)
      marked "walk.basic" (fun value ->
          let tagged: WalkApply =
              fun _ value _ path ->
                  match value with
                  | :? string as text -> box (text + "~" + String.Join(".", path))
                  | _ -> value

          StructUtils.walk (value, before = tagged))
      plain "walk.depth" (fun entry ->
          let mutable top: obj = StructUtils.NONE
          let mutable current: obj = null

          let copy: WalkApply =
              fun key value _ _ ->
                  if isNull key || StructUtils.isnode value then
                      let child: obj = if StructUtils.islist value then Items() else Props()

                      if isNull key then
                          top <- child
                      else
                          StructUtils.setprop (current, key, child) |> ignore

                      current <- child
                  else
                      StructUtils.setprop (current, key, value) |> ignore

                  value

          let maxdepth = optional whole "maxdepth" entry
          StructUtils.walk (at "src" entry, before = copy, ?maxdepth = maxdepth) |> ignore
          top)
      marked "walk.copy" (fun value ->
          let current = Dictionary<int, obj>()

          let copy: WalkApply =
              fun key value _ path ->
                  let found: obj =
                      if StructUtils.ismap value then Props()
                      elif StructUtils.islist value then Items()
                      else value

                  current[path.Length] <- found

                  if not (isNull key) then
                      StructUtils.setprop (current[path.Length - 1], key, found) |> ignore

                  value

          StructUtils.walk (value, before = copy) |> ignore
          current[0]) ]

let private merged =
    [ test "merge.basic" (fun () -> equal (part "merge.basic.out") (StructUtils.merge (part "merge.basic.in")))
      marked "merge.cases" StructUtils.merge
      marked "merge.array" StructUtils.merge
      marked "merge.integrity" StructUtils.merge
      marked "merge.depth" (fun entry ->
          StructUtils.merge (at "val" entry, ?maxdepth = optional whole "depth" entry)) ]

/// The options that a case writes as a map.
let private options (written: obj) : Injection =
    let injdef = Injection()

    for name, value in pairs (asProps written) do
        match name, value with
        | "key", _ -> injdef.Key <- textOf value
        | "meta", (:? Props as meta) -> injdef.Meta <- meta
        | "dparent", _ -> injdef.DParent <- value
        | _ -> failwith $"this test does not know the option {name}"

    injdef

let private found =
    [ marked "getpath.basic" (fun entry -> StructUtils.getpath (at "store" entry, at "path" entry))
      marked "getpath.relative" (fun entry ->
          let injdef = Injection(DParent = at "dparent" entry)

          match at "dpath" entry with
          | :? string as path -> injdef.DPath <- path.Split '.'
          | _ -> ()

          StructUtils.getpath (at "store" entry, at "path" entry, injdef))
      marked "getpath.special" (fun entry ->
          match at "inj" entry with
          | :? Props as given -> StructUtils.getpath (at "store" entry, at "path" entry, options given)
          | _ -> StructUtils.getpath (at "store" entry, at "path" entry))
      marked "getpath.handler" (fun entry ->
          let store = mapOf [ "$TOP", at "store" entry; "$FOO", box (fun () -> box "foo") ]
          let handler: Injector = fun _ value _ _ -> (value :?> (unit -> obj)) ()
          StructUtils.getpath (store, at "path" entry, Injection(Handler = handler))) ]

let private injected =
    [ test "inject.basic" (fun () ->
          let given = part "inject.basic.in"
          equal (part "inject.basic.out") (StructUtils.inject (prop "val" given, prop "store" given)))
      marked "inject.string" (fun entry ->
          StructUtils.inject (at "val" entry, at "store" entry, Injection(Modify = nulls)))
      marked "inject.deep" (fun entry -> StructUtils.inject (at "val" entry, at "store" entry)) ]

let private shaped (entry: obj) : obj = StructUtils.transform (at "data" entry, at "spec" entry)

let private transformed =
    [ test "transform.basic" (fun () -> equal (part "transform.basic.out") (shaped (part "transform.basic.in"))) ]
    @ [ for name in [ "paths"; "cmds"; "each"; "pack"; "ref"; "apply" ] -> marked ("transform." + name) shaped ]
    @ [ plain "transform.format" shaped
        marked "transform.modify" (fun entry ->
            let modify: Modify =
                fun value key parent _ _ ->
                    match value with
                    | :? string as text when not (isNull key || isNull parent) ->
                        StructUtils.setprop (parent, key, "@" + text) |> ignore
                    | _ -> ()

            StructUtils.transform (at "data" entry, at "spec" entry, Injection(Modify = modify))) ]

let private valid (entry: obj) : obj =
    match at "inj" entry with
    | :? Props as given -> StructUtils.validate (at "data" entry, at "spec" entry, options given)
    | _ -> StructUtils.validate (at "data" entry, at "spec" entry)

// The groups of validate, each with how its nulls arrive.
let private marks = [ "child"; "exact"; "special" ]

let private kept =
    [ "basic"; "invalid"; "directive"; "nof"; "all"; "len"; "range"; "like"; "rest"; "keys"; "match" ]
    @ [ "contains"; "unique"; "if"; "defs"; "unknown" ]

let private validated =
    [ for name in marks -> marked ("validate." + name) valid ]
    @ [ for name in kept -> plain ("validate." + name) valid ]
    @ [ test "every group of validate that the corpus has is run" (fun () ->
            let groups = [ for name, value in pairs (asProps (part "validate")) do if (value :? Props) then name ]
            check "the corpus has no group of validate" (0 < groups.Length)
            equal (Items()) (List.except (marks @ kept) groups)) ]

let private selected =
    [ for name in [ "basic"; "operators"; "edge"; "alts" ] ->
          marked ("select." + name) (fun entry -> StructUtils.select (at "obj" entry, at "query" entry)) ]

let nodes =
    suite "struct" (walked @ merged @ found @ injected @ transformed @ validated @ selected)

/// What the SDK itself relies on, and no case of the corpus can hold.
let own =
    suite
        "struct"
        [ test "a function is known, an unread answer's text among them" (fun () ->
              let add (a: int) (b: int) = a + b

              for call in [ box add; box (add 1); box (Func<int>(fun () -> 1)); box (TextJson("{}", null)) ] do
                  check $"{call.GetType()} is no function" (StructUtils.isfunc call)

              for value in [ null; StructUtils.NONE; box "f"; Props(); once [] ] do
                  check "a value is a function" (not (StructUtils.isfunc value)))
          test "a copy keeps a function and an instance" (fun () ->
              let call, held = box (fun () -> (null: obj)), box (new MemoryStream())
              let given = mapOf [ "call", call; "list", listOf [ held ] ]
              let copy = StructUtils.clone given
              check "the map is the same one" (not (same given copy))
              check "the function is another one" (same call (prop "call" copy))
              check "the instance is another one" (same held (itemsIn (prop "list" copy)).Head)) ]
