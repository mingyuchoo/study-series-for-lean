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
  | brightWhite
  deriving Repr, BEq, DecidableEq

/-- Visual attributes of a run of text. The default is unstyled. -/
structure Style where
  fg : Option Color := none
  bg : Option Color := none
  bold : Bool := false
  dim : Bool := false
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
  line.foldl (fun acc span => acc + span.text.length) 0

/-- The line's text with all styling dropped. -/
def Line.text (line : Line) : String :=
  String.join (line.map Span.text)

/-- A device-independent picture of the whole screen: what to draw, not how to draw it. -/
structure Frame where
  lines : Array Line
  /-- Height of the screen the frame was laid out for. -/
  rows : Nat
  deriving Repr, BEq

end JournalPresentation
