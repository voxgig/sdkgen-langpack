/- JSON reader: String -> struct `Value`.
   The runtime parses HTTP response bodies into the vendored voxgig-struct
   `Value` model (VoxgigStruct.lean), so specs/options/payloads/results are all
   the same reference-stable node type — exactly as the Python/Go SDKs pass
   `map[string]any` around. Serialisation back to a String is `stringify`
   (VoxgigStruct). -/

import VoxgigStruct

open VoxgigStruct

namespace SdkJson

/-- The reader walks the text in place, by byte position: a copy of the
    text as characters would cost several times its size. -/
structure JState where
  src : String
  pos : String.Pos.Raw

def jPeek (s : JState) : Option Char := s.pos.get? s.src

/-- `n` characters on, as the reader steps over a literal it takes on trust. -/
def jAdvance (src : String) (p : String.Pos.Raw) : Nat → String.Pos.Raw
  | 0 => p
  | n + 1 => jAdvance src (p.next src) n

def jSkip (s : JState) (n : Nat := 1) : JState := { s with pos := jAdvance s.src s.pos n }

def isWs (c : Char) : Bool := c == ' ' || c == '\t' || c == '\n' || c == '\r'

partial def jSkipWs (s : JState) : JState := Id.run do
  let mut p := s.pos
  while !(p.atEnd s.src) && isWs (p.get s.src) do
    p := p.next s.src
  return { s with pos := p }

/-- The four hex digits at `p0` as one UTF-16 code unit, and the position
    after them. -/
def jHex4 (src : String) (p0 : String.Pos.Raw) : Nat × String.Pos.Raw := Id.run do
  let mut p := p0
  let mut code := 0
  for _ in [0:4] do
    let h := p.get src
    p := p.next src
    let d :=
      if h >= '0' && h <= '9' then h.toNat - '0'.toNat
      else if h >= 'a' && h <= 'f' then 10 + h.toNat - 'a'.toNat
      else if h >= 'A' && h <= 'F' then 10 + h.toNat - 'A'.toNat
      else 0
    code := code * 16 + d
  return (code, p)

/-- The character a `\u` escape names, its digits at `p0`: a high surrogate
    joins the low one escaped after it, and any other surrogate stands alone
    and reads as U+FFFD. -/
def jUnicode (src : String) (p0 : String.Pos.Raw) : Char × String.Pos.Raw :=
  let (hi, p) := jHex4 src p0
  if hi < 0xD800 || hi > 0xDFFF then (Char.ofNat hi, p)
  else if hi < 0xDC00 && p.get src == '\\' && (p.next src).get src == 'u' then
    let (lo, q) := jHex4 src ((p.next src).next src)
    if lo >= 0xDC00 && lo <= 0xDFFF then
      (Char.ofNat (0x10000 + (hi - 0xD800) * 0x400 + (lo - 0xDC00)), q)
    else ('\uFFFD', p)
  else ('\uFFFD', p)

partial def jStr (s0 : JState) : SIO (String × JState) := do
  let src := s0.src
  let mut p := s0.pos.next src
  let mut b := ""
  repeat do
    let run := p
    while !(p.atEnd src) && (let c := p.get src; c != '"' && c != '\\') do
      p := p.next src
    let seg := String.Pos.Raw.extract src run p
    b := if b.isEmpty then seg else b ++ seg
    if p.atEnd src then break
    let c := p.get src
    p := p.next src
    if c == '"' then break
    let e := p.get src
    p := p.next src
    match e with
    | '"' => b := b.push '"'
    | '\\' => b := b.push '\\'
    | '/' => b := b.push '/'
    | 'n' => b := b.push '\n'
    | 't' => b := b.push '\t'
    | 'r' => b := b.push '\r'
    | 'b' => b := b.push '\x08'
    | 'f' => b := b.push '\x0c'
    | 'u' =>
      let (c, after) := jUnicode src p
      b := b.push c
      p := after
    | c => b := b.push c
  return (b, { s0 with pos := p })

mutual

partial def jVal (s0 : JState) : SIO (Value × JState) := do
  let s := jSkipWs s0
  match jPeek s with
  | some '{' => jObj s
  | some '[' => jArr s
  | some '"' => do
    let (str, s') ← jStr s
    pure (.str str, s')
  | some 't' => pure (.bool true, jSkip s 4)
  | some 'f' => pure (.bool false, jSkip s 5)
  | some 'n' => pure (.null, jSkip s 4)
  | _ => jNum s

partial def jObj (s0 : JState) : SIO (Value × JState) := do
  let s := jSkipWs (jSkip s0)
  if jPeek s == some '}' then
    pure (← emptyMap, jSkip s)
  else do
    let m ← emptyMap
    let sRef ← IO.mkRef s
    repeat do
      let s1 := jSkipWs (← sRef.get)
      let (k, s2) ← jStr s1
      let s3 := jSkipWs s2
      let s4 := jSkip s3  -- ':'
      let (v, s5) ← jVal s4
      let _ ← setprop m (.str k) v
      let s6 := jSkipWs s5
      let c := (jPeek s6).getD '}'
      sRef.set (jSkip s6)
      if c != ',' then break
    pure (m, ← sRef.get)

partial def jArr (s0 : JState) : SIO (Value × JState) := do
  let s := jSkipWs (jSkip s0)
  if jPeek s == some ']' then
    pure (← emptyList, jSkip s)
  else do
    let sRef ← IO.mkRef s
    let accRef ← IO.mkRef (#[] : Array Value)
    repeat do
      let (v, s1) ← jVal (← sRef.get)
      accRef.modify (·.push v)
      let s2 := jSkipWs s1
      let c := (jPeek s2).getD ']'
      sRef.set (jSkip s2)
      if c != ',' then break
    pure (← newList (← accRef.get), ← sRef.get)

partial def jNum (s0 : JState) : SIO (Value × JState) := do
  let src := s0.src
  let mut p := s0.pos
  let start := p
  while !(p.atEnd src) &&
      (let c := p.get src
       (c >= '0' && c <= '9') || c == '-' || c == '+' || c == '.' || c == 'e' || c == 'E') do
    p := p.next src
  let tok := String.Pos.Raw.extract src start p
  pure (.num ((parseFloatJS tok).getD 0.0), { s0 with pos := p })

end

-- A strict check, apart from the reader above, which accepts what it can:
-- each returns the byte position after what it read, or none. Every byte a
-- rule names is ASCII, which no byte of a longer UTF-8 character matches.

def byteAt (a : String) (p : Nat) : UInt8 :=
  if h : (⟨p⟩ : String.Pos.Raw) < a.rawEndPos then a.getUTF8Byte ⟨p⟩ h else 0

def isByte (a : String) (p : Nat) (c : Char) : Bool :=
  p < a.utf8ByteSize && byteAt a p == c.toUInt8

def isDigitAt (a : String) (p : Nat) : Bool :=
  p < a.utf8ByteSize && (let b := byteAt a p; '0'.toUInt8 <= b && b <= '9'.toUInt8)

partial def vWs (a : String) (p : Nat) : Nat :=
  if isByte a p ' ' || isByte a p '\t' || isByte a p '\n' || isByte a p '\r'
  then vWs a (p + 1) else p

partial def vDigits (a : String) (p : Nat) : Nat :=
  if isDigitAt a p then vDigits a (p + 1) else p

def vLit (a : String) (p : Nat) (w : String) : Option Nat :=
  let cs := w.toList
  if p + cs.length <= a.utf8ByteSize &&
      (List.range cs.length).all (fun i => byteAt a (p + i) == cs[i]!.toUInt8)
  then some (p + cs.length) else none

def isHexAt (a : String) (p : Nat) : Bool :=
  let b := byteAt a p
  isDigitAt a p || ('a'.toUInt8 <= b && b <= 'f'.toUInt8) || ('A'.toUInt8 <= b && b <= 'F'.toUInt8)

partial def vStrFrom (a : String) (q : Nat) : Option Nat :=
  if q >= a.utf8ByteSize then none
  else
    let c := byteAt a q
    if c == '"'.toUInt8 then some (q + 1)
    else if c == '\\'.toUInt8 then
      if q + 1 >= a.utf8ByteSize then none
      else
        let e := byteAt a (q + 1)
        if e == 'u'.toUInt8 then
          if q + 6 <= a.utf8ByteSize && ((List.range 4).all fun i => isHexAt a (q + 2 + i))
          then vStrFrom a (q + 6) else none
        else if "\"\\/bfnrt".toList.any (·.toUInt8 == e) then vStrFrom a (q + 2)
        else none
    else if c < 0x20 then none
    else vStrFrom a (q + 1)

def vNum (a : String) (p : Nat) : Option Nat := Id.run do
  let mut q := p
  if isByte a q '-' then q := q + 1
  let d := vDigits a q
  if d == q then return none
  q := d
  if isByte a q '.' then
    let f := vDigits a (q + 1)
    if f == q + 1 then return none
    q := f
  if isByte a q 'e' || isByte a q 'E' then
    q := q + 1
    if isByte a q '+' || isByte a q '-' then q := q + 1
    let e := vDigits a q
    if e == q then return none
    q := e
  return some q

mutual

partial def vVal (a : String) (p0 : Nat) : Option Nat :=
  let p := vWs a p0
  if p >= a.utf8ByteSize then none
  else
    let c := byteAt a p
    if c == '{'.toUInt8 then
      let q := vWs a (p + 1)
      if isByte a q '}' then some (q + 1) else vMembers a q
    else if c == '['.toUInt8 then
      let q := vWs a (p + 1)
      if isByte a q ']' then some (q + 1) else vItems a q
    else if c == '"'.toUInt8 then vStrFrom a (p + 1)
    else if c == 't'.toUInt8 then vLit a p "true"
    else if c == 'f'.toUInt8 then vLit a p "false"
    else if c == 'n'.toUInt8 then vLit a p "null"
    else vNum a p

partial def vMembers (a : String) (p0 : Nat) : Option Nat := do
  let p := vWs a p0
  guard (isByte a p '"')
  let k ← vStrFrom a (p + 1)
  let c := vWs a k
  guard (isByte a c ':')
  let v ← vVal a (c + 1)
  let s := vWs a v
  if isByte a s ',' then vMembers a (s + 1)
  else if isByte a s '}' then some (s + 1)
  else none

partial def vItems (a : String) (p0 : Nat) : Option Nat := do
  let v ← vVal a p0
  let s := vWs a v
  if isByte a s ',' then vItems a (s + 1)
  else if isByte a s ']' then some (s + 1)
  else none

end

/-- Where a text's value may start: one byte-order mark is no part of it. -/
def valueStart (s : String) : Nat := if s.startsWith "\uFEFF" then 3 else 0

/-- A text's first character, past a byte-order mark and white space. -/
def firstChar (s : String) : Option Char := jPeek (jSkipWs { src := s, pos := ⟨valueStart s⟩ })

/-- Whether `s` holds exactly one JSON value, whitespace aside. -/
def jsonValid (s : String) : Bool :=
  match vVal s (valueStart s) with
  | some p => vWs s p == s.utf8ByteSize
  | none => false

/-- Parse a JSON string into a struct `Value` (empty/blank input -> noval). -/
def jsonRead (s : String) : SIO Value := do
  if s.all isWs then pure .noval
  else pure (← jVal { src := s, pos := ⟨valueStart s⟩ }).1

end SdkJson
