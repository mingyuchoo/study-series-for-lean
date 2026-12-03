import JournalPresentation.Frame

/-! Pure encoder from device-independent `Frame`s to ANSI escape sequences. -/

namespace JournalInfrastructure.Ansi

open JournalPresentation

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

def reset : String :=
  csi "0m"

def fgCode : Color → String
  | .black => "30"
  | .red => "31"
  | .green => "32"
  | .yellow => "33"
  | .blue => "34"
  | .magenta => "35"
  | .cyan => "36"
  | .white => "37"
  | .brightBlack => "90"
  | .brightBlue => "94"
  | .brightWhite => "97"

def bgCode : Color → String
  | .black => "40"
  | .red => "41"
  | .green => "42"
  | .yellow => "43"
  | .blue => "44"
  | .magenta => "45"
  | .cyan => "46"
  | .white => "47"
  | .brightBlack => "100"
  | .brightBlue => "104"
  | .brightWhite => "107"

/-- SGR sequences that switch a style on (empty for the default style). -/
def styleCodes (style : Style) : String :=
  (if style.reverse then csi "7m" else "") ++ (if style.bold then csi "1m" else "") ++
    (if style.dim then csi "2m" else "") ++
    (if style.italic then csi "3m" else "") ++
    (if style.underline then csi "4m" else "") ++
    (if style.strike then csi "9m" else "") ++
    (style.fg.map (fun c => csi s!"{fgCode c}m")).getD "" ++
    (style.bg.map (fun c => csi s!"{bgCode c}m")).getD ""

def encodeSpan (span : Span) : String :=
  let codes := styleCodes span.style
  if codes.isEmpty then span.text else codes ++ span.text ++ reset

def encodeLine (line : Line) : String :=
  String.join (line.map encodeSpan)

/-- A flicker-free full-screen frame for raw terminal mode: each line is drawn in place,
and rows the frame does not cover are erased. -/
def interactive (frame : Frame) : String :=
  Id.run do
    let mut out := ""
    for h : i in [0:frame.lines.size] do
      out := out ++ moveTo (i + 1) 1 ++ encodeLine frame.lines[i]
    for r in [frame.lines.size:frame.rows] do
      out := out ++ moveTo (r + 1) 1 ++ clearToEndOfLine
    return out ++ moveTo 1 1

/-- A static newline-separated snapshot (for non-TTY output and `--snapshot`). -/
def plain (frame : Frame) : String :=
  String.intercalate "\n" (frame.lines.toList.map encodeLine)

end JournalInfrastructure.Ansi
