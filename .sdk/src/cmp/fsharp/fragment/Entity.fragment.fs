// EntityName entity client for the ProjectName SDK.

namespace ProjectNameSdk.Entity

open System.Collections.Generic
open ProjectNameSdk

// #Slots
[<AllowNullLiteral>]
type EntyClass(client: SdkClient, ?entopts: (string * obj) list) =
    inherit ProjectNameEntityBase(client, defaultArg entopts [], "entityname")
    do base.Begin()

    /// Another entity of the same client, which holds nothing yet.
    override this.Make() : IEntity = EntyClass(this.Client, this.Options)

    // #Members
