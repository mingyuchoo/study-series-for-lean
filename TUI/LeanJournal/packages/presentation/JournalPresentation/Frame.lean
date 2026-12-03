import JournalPresentation.Layout

namespace JournalPresentation

/-- Basic terminal colors, named independently of any escape-code scheme. -/
inductive Color where
  | black
  | red
  | green
  | yellow
  | blue
  | magenta
  | cyan
  | white
  | brightBlack
  | brightBlue
  | brightWhite
  deriving Repr, BEq, DecidableEq

/-- Visual attributes of a run of text. The default is unstyled. -/
structure Style where
  fg : Option Color := none
  bg : Option Color := none
  bold : Bool := false
  dim : Bool := false
  italic : Bool := false
  underline : Bool := false
  strike : Bool := false
  reverse : Bool := false
  deriving Repr, BEq, DecidableEq

/-- A run of text drawn in one style. -/
structure Span where
  text : String
  style : Style := {}
  deriving Repr, BEq, DecidableEq

/-- One screen row. -/
abbrev Line :=
  List Span

/-- Number of character cells the line occupies. -/
def Line.width (line : Line) : Nat :=
  line.foldl (fun acc span => acc + displayWidth span.text) 0

/-- The line's text with all styling dropped. -/
def Line.text (line : Line) : String :=
  String.join (line.map Span.text)

/-- Fit styled spans into exactly `width` cells: clip what does not fit (marking the cut
with `…`) and fill the remainder with spaces drawn in `pad` style. -/
def fitSpans (spans : List Span) (width : Nat) (pad : Style := {}) : List Span :=
  match spans with
  | [] => if width == 0 then [] else [{ text := repeatStr " " width, style := pad }]
  | span :: rest =>
    let used := displayWidth span.text
    if used ≤ width then span :: fitSpans rest (width - used) pad
    else if width == 0 then [] else [{ span with text := fitWidth span.text width }]

/-- A device-independent picture of the whole screen: what to draw, not how to draw it. -/
structure Frame where
  lines : Array Line
  /-- Height of the screen the frame was laid out for. -/
  rows : Nat
  deriving Repr, BEq

end JournalPresentation
