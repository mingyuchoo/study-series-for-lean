import JournalPresentation
import Tests.Harness

/-! Presentation layer: layout helpers and the pure `Session → Frame` view. -/

namespace Tests.PresentationSpec

open JournalApplication JournalPresentation

private def allLinesHaveWidth (lines : Array Line) (expectedWidth : Nat) : Bool :=
  lines.all fun line => line.width == expectedWidth

private def linesOf (state : AppState) : Array Line :=
  View.lines (sess state)

private def showsText (lines : Array Line) (needle : String) : Bool :=
  lines.any fun line => (line.text.splitOn needle).length > 1

def suite : List (IO Bool) :=
  let hx0 := start .helix
  let em0 := start .emacs
  let large := start .helix 40 120
  let emptyTiny : Session := { Session.initial { rows := 7, cols := 40 } .emacs with board := {} }
  let lines80x24 := linesOf hx0
  let linesEm80x24 := linesOf em0
  let lines120x40 := linesOf large
  let linesInput := linesOf (press large [.char 'o'])
  let linesCmd := linesOf (press large [.char ':'])
  let linesHelp := linesOf (press hx0 [.char '?'])
  let linesResized := linesOf (step hx0 (.resized { rows := 35, cols := 110 }))
  let linesSmall := linesOf (start .emacs 5 20)
  let linesEmptyTiny := View.lines emptyTiny
  [assertEq "fitWidth exact length" (fitWidth "abc" 6).length 6,
    assertEq "truncate adds ellipsis" (truncate "abcdef" 4) "abc…",
    assertTrue "view Helix shows HELIX" (showsText lines80x24 "Keymap: HELIX"),
    assertTrue "view Emacs shows EMACS" (showsText linesEm80x24 "Keymap: EMACS"),
    assertTrue "view shows the mode badge" (showsText linesInput "Mode: INS"),
    assertTrue "view shows the prompt cursor" (showsText linesInput " New task: _"),
    assertEq "view Helix fills 24 rows" lines80x24.size 24,
    assertTrue "view Helix fills 80 cols" (allLinesHaveWidth lines80x24 80),
    assertEq "view Emacs fills 24 rows" linesEm80x24.size 24,
    assertTrue "view Emacs fills 80 cols" (allLinesHaveWidth linesEm80x24 80),
    assertEq "view fills 40 rows on large terminal" lines120x40.size 40,
    assertTrue "view fills 120 cols on large terminal" (allLinesHaveWidth lines120x40 120),
    assertEq "view fills 40 rows in input mode" linesInput.size 40,
    assertTrue "view fills 120 cols in input mode" (allLinesHaveWidth linesInput 120),
    assertEq "view fills 40 rows in command mode" linesCmd.size 40,
    assertTrue "view fills 120 cols in command mode" (allLinesHaveWidth linesCmd 120),
    assertEq "view fills 24 rows in help mode" linesHelp.size 24,
    assertTrue "view fills 80 cols in help mode" (allLinesHaveWidth linesHelp 80),
    assertEq "resize updates rendered row count" linesResized.size 35,
    assertTrue "resize updates rendered col width" (allLinesHaveWidth linesResized 110),
    assertEq "view fits small 5x20 height" linesSmall.size 5,
    assertTrue "view fits small 5x20 width" (allLinesHaveWidth linesSmall 20),
    assertEq "view fits empty 7x40 height" linesEmptyTiny.size 7,
    assertTrue "view fits empty 7x40 width" (allLinesHaveWidth linesEmptyTiny 40)]

end Tests.PresentationSpec
