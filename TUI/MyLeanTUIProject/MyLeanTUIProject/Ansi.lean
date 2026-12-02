namespace MyLeanTUIProject.Ansi

/-- ASCII ESC character (`0x1b`). -/
def esc : String :=
  String.singleton (Char.ofNat 27)

/-- Construct a CSI (Control Sequence Introducer) escape sequence. -/
def csi (seq : String) : String :=
  s!"{esc}[{seq}"

def enterAltScreen : String :=
  csi "?1049h"

def leaveAltScreen : String :=
  csi "?1049l"

def hideCursor : String :=
  csi "?25l"

def showCursor : String :=
  csi "?25h"

def clearScreen : String :=
  csi "2J" ++ csi "H"

def clearToEndOfLine : String :=
  csi "K"

/-- Move cursor to 1-based `(row, col)`. -/
def moveTo (row col : Nat) : String :=
  csi s!"{row};{col}H"

/-- Basic ANSI terminal colors. -/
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

def Color.fgCode : Color → String
  | .black => "30"
  | .red => "31"
  | .green => "32"
  | .yellow => "33"
  | .blue => "34"
  | .magenta => "35"
  | .cyan => "36"
  | .white => "37"
  | .brightBlack => "90"
  | .brightWhite => "97"

def Color.bgCode : Color → String
  | .black => "40"
  | .red => "41"
  | .green => "42"
  | .yellow => "43"
  | .blue => "44"
  | .magenta => "45"
  | .cyan => "46"
  | .white => "47"
  | .brightBlack => "100"
  | .brightWhite => "107"

def reset : String :=
  csi "0m"

def bold : String :=
  csi "1m"

def dim : String :=
  csi "2m"

def reverse : String :=
  csi "7m"

def fg (c : Color) : String :=
  csi s!"{c.fgCode}m"

def bg (c : Color) : String :=
  csi s!"{c.bgCode}m"

def styled (codes : String) (text : String) : String :=
  codes ++ text ++ reset

/-- Repeat a string `n` times. -/
def repeatStr (s : String) (n : Nat) : String :=
  Id.run do
    let mut acc := ""
    for _ in [0:n] do
      acc := acc ++ s
    return acc

/-- Truncate a plain string to at most `maxWidth` characters, appending `…` when clipped. -/
def truncate (s : String) (maxWidth : Nat) : String :=
  if maxWidth == 0 then ""
  else
    if s.length ≤ maxWidth then s
    else if maxWidth == 1 then "…" else String.ofList (s.toList.take (maxWidth - 1)) ++ "…"

/-- Pad a plain string on the right with spaces to exact width `width` (truncating if longer). -/
def fitWidth (s : String) (width : Nat) : String :=
  let clipped := truncate s width
  let pad := width - clipped.length
  clipped ++ repeatStr " " pad

end MyLeanTUIProject.Ansi
