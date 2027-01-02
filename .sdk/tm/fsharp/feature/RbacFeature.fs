// ProjectName SDK feature: rbac - the permission that each operation asks for, checked
// before its request is made. A rule stands under the operation's most exact key.

namespace ProjectNameSdk.Feature

open System
open ProjectNameSdk
open ProjectNameSdk.Util

type RbacFeature() =
    inherit BaseFeature(Name = "rbac")

    let gate = obj ()
    let mutable rules = Props()
    let mutable granted: Set<string> = Set.empty
    let mutable denies = false
    let mutable allowed = 0
    let mutable denied = 0
    let mutable last: Props = null

    let track (ctx: Context) (required: string) (isAllowed: bool) : unit =
        let _, op = fcalled ctx

        let record =
            fclean
                ctx
                (mapOf
                    [ "required", required
                      "allowed", isAllowed
                      "op", op
                      match opAction ctx with
                      | Some action -> "action", action
                      | None -> () ])

        lock gate (fun () ->
            if isAllowed then
                allowed <- allowed + 1
            else
                denied <- denied + 1

            last <- record)

    let refuse (ctx: Context) (required: string) : unit =
        track ctx required false

        let name =
            [ snd (fcalled ctx); yield! Option.toList (opAction ctx) ] |> String.concat ":"

        // The pipeline raises it in place of the operation's endpoint.
        ctx.Out["point"] <-
            ctx.MakeError("rbac_denied", $"Permission \"{required}\" required for operation \"{name}\"")

    /// How many operations were allowed and how many refused, and the last of both.
    member _.Allowed = allowed
    member _.Denied = denied
    member _.Last = last

    override _.Init(_, given) =
        rules <- asProps (held "rules" given) |> orElse Props
        granted <- foptStrList given "permissions" |> Option.defaultValue [] |> set
        denies <- foptBool given "deny" false

    override _.PrePoint(ctx) =
        let required =
            opKeys ctx |> List.tryPick (fun key -> held key rules |> textOr null |> Option.ofObj)

        match required with
        | None when denies -> refuse ctx "<default-deny>"
        | None -> ()
        | Some required when granted.Contains "*" || granted.Contains required -> track ctx required true
        | Some required -> refuse ctx required
