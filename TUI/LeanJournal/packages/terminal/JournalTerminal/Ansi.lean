import JournalPresentation.Frame

/-! Pure encoder from device-independent `Frame`s to ANSI escape sequences. -/

namespace JournalTerminal.Ansi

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

private def fgSeq : Color → String
  | .black => "\x1b[30m"
  | .red => "\x1b[31m"
  | .green => "\x1b[32m"
  | .yellow => "\x1b[33m"
  | .blue => "\x1b[34m"
  | .magenta => "\x1b[35m"
  | .cyan => "\x1b[36m"
  | .white => "\x1b[37m"
  | .brightBlack => "\x1b[90m"
  | .brightBlue => "\x1b[94m"
  | .brightWhite => "\x1b[97m"

private def bgSeq : Color → String
  | .black => "\x1b[40m"
  | .red => "\x1b[41m"
  | .green => "\x1b[42m"
  | .yellow => "\x1b[43m"
  | .blue => "\x1b[44m"
  | .magenta => "\x1b[45m"
  | .cyan => "\x1b[46m"
  | .white => "\x1b[47m"
  | .brightBlack => "\x1b[100m"
  | .brightBlue => "\x1b[104m"
  | .brightWhite => "\x1b[107m"

@[inline]
private def hasStyle (style : Style) : Bool :=
  style.reverse || style.bold || style.dim || style.italic || style.underline || style.strike ||
    style.fg.isSome ||
    style.bg.isSome

private def appendStyleCodes (out : String) (style : Style) : String :=
  let out := if style.reverse then out ++ "\x1b[7m" else out
  let out := if style.bold then out ++ "\x1b[1m" else out
  let out := if style.dim then out ++ "\x1b[2m" else out
  let out := if style.italic then out ++ "\x1b[3m" else out
  let out := if style.underline then out ++ "\x1b[4m" else out
  let out := if style.strike then out ++ "\x1b[9m" else out
  let out :=
    match style.fg with
    | some c => out ++ fgSeq c
    | none => out
  match style.bg with
  | some c => out ++ bgSeq c
  | none => out

/-- SGR sequences that switch a style on (empty for the default style). -/
def styleCodes (style : Style) : String :=
  if !hasStyle style then "" else appendStyleCodes "" style

/-- Span text is data, never markup: it is stripped of control characters here, at the
last stop before the terminal, so that no escape sequence found in a file, a file name or
an error message can reach it, whichever part of the view the text came through. -/
private def appendSpan (out : String) (span : Span) : String :=
  let text := sanitize span.text
  if !hasStyle span.style then out ++ text
  else
    let out := appendStyleCodes out span.style
    let out := out ++ text
    out ++ "\x1b[0m"

private def appendLine (out : String) (line : Line) : String :=
  line.foldl appendSpan out

def encodeSpan (span : Span) : String :=
  appendSpan "" span

def encodeLine (line : Line) : String :=
  appendLine "" line

/-- A flicker-free full-screen frame for raw terminal mode: each line is drawn in place,
and rows the frame does not cover are erased. -/
def interactive (frame : Frame) : String :=
  Id.run do
    let mut out := ""
    for h : i in [0:frame.lines.size] do
      out := out ++ "\x1b["
      out := out ++ toString (i + 1)
      out := out ++ ";1H"
      out := appendLine out frame.lines[i]
    for r in [frame.lines.size:frame.rows] do
      out := out ++ "\x1b["
      out := out ++ toString (r + 1)
      out := out ++ ";1H\x1b[K"
    out := out ++ "\x1b[1;1H"
    return out

/-- Each row of the frame as the text that draws it. -/
def encodeLines (frame : Frame) : Array String :=
  frame.lines.map encodeLine

/-- What to send to a terminal showing the rows `shown` (as drawn before, by `encodeLines`;
none after the screen was cleared) so that it shows `lines`: the rows that differ, each
drawn in place, and nothing at all when the screen is already right. Rows that are shown
but no longer part of the frame are erased. -/
def refresh (shown lines : Array String) : String :=
  Id.run do
    let mut out := ""
    for h : i in [0:lines.size] do
      if shown[i]? != some lines[i] then
        out := out ++ "\x1b["
        out := out ++ toString (i + 1)
        out := out ++ ";1H"
        out := out ++ lines[i]
    for r in [lines.size:shown.size] do
      out := out ++ "\x1b["
      out := out ++ toString (r + 1)
      out := out ++ ";1H\x1b[K"
    if !out.isEmpty then
      out := out ++ "\x1b[1;1H"
    return out

/-- A static newline-separated snapshot (for non-TTY output and `--snapshot`). -/
def plain (frame : Frame) : String :=
  if frame.lines.isEmpty then ""
  else
    Id.run do
      let mut out := ""
      for h : i in [0:frame.lines.size] do
        if i > 0 then
          out := out.push '\n'
        out := appendLine out frame.lines[i]
      return out

end JournalTerminal.Ansi
