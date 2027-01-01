// ProjectName SDK utility: makeResult - the data that an operation gives: a list
// gives an entity for each record.

[<AutoOpen>]
module ProjectNameSdk.Util.MakeResult

open ProjectNameSdk

let internal makeResult (ctx: Context) : Result =
    match held "result" ctx.Out with
    | :? Result as result -> result
    | _ ->
        let expect (name: string) (value: obj) =
            if isNull value then
                raise (ctx.MakeError("result_no_" + name, $"Expected context {name} property to be defined."))

        expect "spec" ctx.Spec
        expect "result" ctx.Result

        let result = ctx.Result
        ctx.Spec.Step <- "result"
        ctx.Utility.TransformResponse ctx |> ignore

        if "list" = ctx.Op.Name then
            let records = if isNull ctx.Entity then [] else itemsIn result.Resdata

            result.Resdata <-
                listOf
                    [ for record in records do
                          let entity = ctx.Entity.Make()

                          match entity with
                          | :? IHeld as holder -> holder.Absorb record
                          | _ -> entity.Data record |> ignore

                          entity ]

        if not (isNull ctx.Ctrl.Explain) then
            ctx.Ctrl.Explain["result"] <- result

        result
