namespace JournalPresentation

/-- Repeat a string `n` times. Uses `String.pushn` for single-character strings (such as
spaces and box-drawing rules) to avoid repeated concatenation overhead. -/
def repeatStr (s : String) (n : Nat) : String :=
  if n == 0 || s.isEmpty then ""
  else
    let pos0 : String.Pos.Raw := ⟨0⟩
    let nextPos := pos0.next s
    if nextPos.byteIdx == s.utf8ByteSize then "".pushn (pos0.get s) n
    else
      Id.run do
        let mut acc := ""
        for _ in [0:n] do
          acc := acc ++ s
        return acc

/-- Number of terminal cells a character occupies: `2` for East Asian wide characters
(Hangul, CJK, full-width forms, emoji), `0` for combining marks, `1` otherwise. -/
@[inline]
def charWidth (c : Char) : Nat :=
  let n := c.val
  if n < 0x300 then 1
  else
    if (0x300 ≤ n && n ≤ 0x36F) || (0x200B ≤ n && n ≤ 0x200D) || (0xFE00 ≤ n && n ≤ 0xFE0F) then 0
    else
      if
          (0x1100 ≤ n && n ≤ 0x115F) || (0x2E80 ≤ n && n ≤ 0xA4CF) || (0xAC00 ≤ n && n ≤ 0xD7A3) ||
            (0xF900 ≤ n && n ≤ 0xFAFF) ||
            (0xFE30 ≤ n && n ≤ 0xFE4F) ||
            (0xFF00 ≤ n && n ≤ 0xFF60) ||
            (0xFFE0 ≤ n && n ≤ 0xFFE6) ||
            (0x1F300 ≤ n && n ≤ 0x1FAFF) ||
            (0x20000 ≤ n && n ≤ 0x3FFFD) then
        2
      else 1

/-- Number of terminal cells a string occupies, scanning UTF-8 bytes directly with an
ASCII fast path (zero `List Char` allocation). -/
def displayWidth (s : String) : Nat :=
  let len := s.utf8ByteSize
  Id.run do
    let mut i := 0
    let mut width := 0
    while i < len do
      if h : i < len then
        let b := s.getUTF8Byte ⟨i⟩ (by simpa [String.Pos.Raw.lt_iff] using h)
        if b < 128 then
          width := width + 1
          i := i + 1
        else
          let pos : String.Pos.Raw := ⟨i⟩
          width := width + charWidth (pos.get s)
          i := (pos.next s).byteIdx
      else
        break
    return width

/-- The longest prefix of `chars` that fits into `width` cells. -/
def takeWidth : List Char → Nat → List Char
  | [], _ => []
  | c :: rest, width =>
    let w := charWidth c
    if w ≤ width then c :: takeWidth rest (width - w) else []

/-- The longest suffix of `chars` that fits into `width` cells. -/
def takeWidthEnd (chars : List Char) (width : Nat) : List Char :=
  (takeWidth chars.reverse width).reverse

/-- Whether a terminal may act on `c` instead of drawing it, or visually spoof surrounding
text: the C0 controls (ESC, tab, newline, ...), DEL, the C1 controls (`U+0080`-`U+009F`,
among them the one-character CSI `U+009B`), Unicode line/paragraph separators
(`U+2028`-`U+2029`), and Unicode bidirectional formatting controls (`U+061C`,
`U+200E`-`U+200F`, `U+202A`-`U+202E`, `U+2066`-`U+2069`). -/
@[inline]
def isControl (c : Char) : Bool :=
  let n := c.val
  n < 32 || (127 ≤ n && n < 160) || n == 0x061C || n == 0x200E || n == 0x200F ||
    (0x2028 ≤ n && n ≤ 0x202E) ||
    (0x2066 ≤ n && n ≤ 0x2069)

/-- Replace control and bidirectional formatting characters with spaces, so that text read
from a file can neither disturb the layout, visually spoof text, nor smuggle an escape
sequence to the terminal. Every such character is one cell wide, as is the space that
replaces it. Returns `s` untouched without allocating when it contains no such character. -/
def sanitize (s : String) : String :=
  let len := s.utf8ByteSize
  Id.run do
    let mut hasCtrl := false
    let mut prev2 : UInt8 := 0
    let mut prev : UInt8 := 0
    for i in [0:len] do
      if h : i < len then
        let b := s.getUTF8Byte ⟨i⟩ (by simpa [String.Pos.Raw.lt_iff] using h)
        -- Fast UTF-8 byte-pattern check matching `isControl`:
        -- C0/DEL, C1 (`C2 80..9F`), ALM (`D8 9C`), LRM/RLM/LS/PS/BiDi (`E2 80 8E..8F|A8..AE`),
        -- and BiDi isolates (`E2 81 A6..A9`).
        if
            b < 32 || b == 127 || (prev == 0xC2 && 0x80 ≤ b && b < 0xA0) ||
              (prev == 0xD8 && b == 0x9C) ||
              (prev2 == 0xE2 && prev == 0x80 &&
                (b == 0x8E || b == 0x8F || (0xA8 ≤ b && b ≤ 0xAE))) ||
              (prev2 == 0xE2 && prev == 0x81 && 0xA6 ≤ b && b ≤ 0xA9) then
          hasCtrl := true
          break
        prev2 := prev
        prev := b
    if !hasCtrl then
      return s
    let mut out := ""
    let mut pos : String.Pos.Raw := ⟨0⟩
    while !pos.atEnd s do
      let c := pos.get s
      out := out.push (if isControl c then ' ' else c)
      pos := pos.next s
    return out

/-- Single-pass width scan: returns `(totalWidth, cutPos, cutWidth)` where `cutPos` is the
largest character boundary whose prefix has display width `≤ cutLimit`. -/
private def scanWidth (s : String) (cutLimit : Nat) : Nat × Nat × Nat :=
  let len := s.utf8ByteSize
  Id.run do
    let mut i := 0
    let mut width := 0
    let mut cutPos := 0
    let mut cutWidth := 0
    let mut cutting := true
    while i < len do
      if h : i < len then
        let b := s.getUTF8Byte ⟨i⟩ (by simpa [String.Pos.Raw.lt_iff] using h)
        let (cw, nextI) :=
          if b < 128 then (1, i + 1)
          else
            let pos : String.Pos.Raw := ⟨i⟩
            (charWidth (pos.get s), (pos.next s).byteIdx)
        let nextWidth := width + cw
        if cutting then
          if nextWidth ≤ cutLimit then
            cutPos := nextI
            cutWidth := nextWidth
          else
            cutting := false
        width := nextWidth
        i := nextI
      else
        break
    return (width, cutPos, cutWidth)

/-- Truncate a plain string to at most `maxWidth` cells, appending `…` when clipped. -/
def truncate (s : String) (maxWidth : Nat) : String :=
  if maxWidth == 0 then ""
  else
    let (total, cutPos, _) := scanWidth s (maxWidth - 1)
    if total ≤ maxWidth then s
    else if maxWidth == 1 then "…" else String.Pos.Raw.extract s ⟨0⟩ ⟨cutPos⟩ ++ "…"

/-- Pad a plain string on the right with spaces to exactly `width` cells (truncating if longer). -/
def fitWidth (s : String) (width : Nat) : String :=
  if width == 0 then ""
  else
    let (total, cutPos, cutWidth) := scanWidth s (width - 1)
    if total ≤ width then if total == width then s else s.pushn ' ' (width - total)
    else
      if width == 1 then "…"
      else
        let clipped := String.Pos.Raw.extract s ⟨0⟩ ⟨cutPos⟩ ++ "…"
        let pad := width - (cutWidth + 1)
        if pad == 0 then clipped else clipped.pushn ' ' pad

end JournalPresentation
