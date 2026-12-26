/- ProjectName SDK types: an option's entry in the generated option table. -/

namespace SdkTypes

/-- The form an option took before: a value of `kind` at `path` is refused
    with `code`, the refusal ending with `text`. -/
structure OptionEarlier where
  path : String
  kind : String
  code : String
  text : String
  deriving Inhabited

/-- One client option: where a caller sets it, the earlier paths a caller is
    refused at, and its flags. `dflt` is the JSON of the option's default,
    and of the value an option that is off reads as, `sample` that of what a
    test gives an option the model requires; `slot` is -1 for an id the table
    has no record of. -/
structure OptionEntry where
  id : String := ""
  slot : Int := -1
  path : String := ""
  keys : Array String := #[]
  home : Option String := none
  was : Array String := #[]
  active : Bool := false
  required : Bool := false
  secret : Bool := false
  retired : Option String := none
  earlier : Option OptionEarlier := none
  unused : Option String := none
  dflt : Option String := none
  sample : Option String := none
  feature : Option String := none
  key : Option String := none
  deriving Inhabited

end SdkTypes
