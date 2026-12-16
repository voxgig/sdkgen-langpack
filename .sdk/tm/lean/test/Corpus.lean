/- The suites that run on the vendored omni engine, in one executable:
   `lake exe corpus omnismoke`, `structcorpus` or `primary`. An executable
   that imports Omni links Lean's own compiler library, so it is linked once
   for all three. -/

import OmniSmoke
import StructCorpus
import TPrimaryUtility

def main (args : List String) : IO UInt32 :=
  match args with
  | ["omnismoke"] => OmniSmoke.main
  | "structcorpus" :: rest => StructCorpus.main rest
  | "primary" :: rest => TPrimaryUtility.main rest
  | _ => do
    IO.eprintln "usage: lake exe corpus omnismoke | structcorpus | primary"
    return 2
