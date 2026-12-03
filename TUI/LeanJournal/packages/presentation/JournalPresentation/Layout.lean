namespace JournalPresentation

/-- Repeat a string `n` times. -/
def repeatStr (s : String) (n : Nat) : String :=
  Id.run do
    let mut acc := ""
    for _ in [0:n] do
      acc := acc ++ s
    return acc

/-- Number of terminal cells a character occupies: `2` for East Asian wide characters
(Hangul, CJK, full-width forms, emoji), `0` for combining marks, `1` otherwise. -/
def charWidth (c : Char) : Nat :=
  let n := c.toNat
  let within (lo hi : Nat) : Bool := lo ≤ n && n ≤ hi
  if within 0x300 0x36F || within 0x200B 0x200D || within 0xFE00 0xFE0F then 0
  else
    if
        within 0x1100 0x115F || within 0x2E80 0xA4CF || within 0xAC00 0xD7A3 ||
          within 0xF900 0xFAFF ||
          within 0xFE30 0xFE4F ||
          within 0xFF00 0xFF60 ||
          within 0xFFE0 0xFFE6 ||
          within 0x1F300 0x1FAFF ||
          within 0x20000 0x3FFFD then
      2
    else 1

/-- Number of terminal cells a string occupies. -/
def displayWidth (s : String) : Nat :=
  s.toList.foldl (fun acc c => acc + charWidth c) 0

/-- The longest prefix of `chars` that fits into `width` cells. -/
def takeWidth : List Char → Nat → List Char
  | [], _ => []
  | c :: rest, width =>
    if charWidth c ≤ width then c :: takeWidth rest (width - charWidth c) else []

/-- The longest suffix of `chars` that fits into `width` cells. -/
def takeWidthEnd (chars : List Char) (width : Nat) : List Char :=
  (takeWidth chars.reverse width).reverse

/-- Replace control characters (tabs and the like) so they cannot disturb the layout. -/
def sanitize (s : String) : String :=
  String.ofList (s.toList.map fun c => if c.toNat < 32 || c.toNat == 127 then ' ' else c)

/-- Truncate a plain string to at most `maxWidth` cells, appending `…` when clipped. -/
def truncate (s : String) (maxWidth : Nat) : String :=
  if maxWidth == 0 then ""
  else
    if displayWidth s ≤ maxWidth then s
    else if maxWidth == 1 then "…" else String.ofList (takeWidth s.toList (maxWidth - 1)) ++ "…"

/-- Pad a plain string on the right with spaces to exactly `width` cells (truncating if longer). -/
def fitWidth (s : String) (width : Nat) : String :=
  let clipped := truncate s width
  let pad := width - displayWidth clipped
  clipped ++ repeatStr " " pad

end JournalPresentation
