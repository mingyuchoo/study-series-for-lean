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

/-- The style of the first span whose text is exactly `text`. -/
private def styleOf (lines : Array Line) (text : String) : Option Style :=
  (lines.toList.flatten.find? (·.text == text)).map (·.style)

private def markupFiles : List (String × String) :=
  [("journals/2026_12_03.org",
      "* [#A] *bold* and ~code~ [[Page][label]] :home:\nSCHEDULED: <2026-12-05 Sat>\n- [X] item\n#+BEGIN_SRC lean\n  def f := 1\n#+END_SRC\n#+BEGIN_QUOTE\nquoted\n#+END_QUOTE\n| a | b |\n|---+---|\n** two\n*** three\n**** four\n***** five\n")]

private def koreanFiles : List (String × String) :=
  [("journals/2026_12_03.org",
      "* 한글 블록 [[페이지]] 그리고 아주 긴 제목이 화면 너비를 넘어가도록 계속 이어서 적어 본다\n** 자식 블록\n본문 줄\n")]

def suite : List (IO Bool) :=
  let hx0 := start .helix
  let em0 := start .emacs
  let large := start .helix 40 120
  let korean : AppState :=
    .running (Session.initial { rows := 12, cols := 40 } .helix today koreanFiles)
  let emptyTiny : AppState := .running (Session.initial { rows := 7, cols := 40 } .emacs today [])
  let lines80x24 := linesOf hx0
  let linesEm80x24 := linesOf em0
  let lines120x40 := linesOf large
  let linesInput := linesOf (typeText (press large [.char 'o']) "draft text")
  let linesCmd := linesOf (press large [.char ':'])
  let linesHelp := linesOf (press hx0 [.char '?'])
  let linesResults := linesOf (press hx0 [.char ' ', .char 'a'])
  let linesFolded := linesOf (press hx0 [.char 'j', .char 'z'])
  let linesResized := linesOf (step hx0 (.resized { rows := 35, cols := 110 }))
  let linesSmall := linesOf (start .emacs 5 20)
  let linesKorean := linesOf korean
  let linesKoreanEdit := linesOf (typeText (press korean [.char 'a']) "가나다라마바사아자차카타파하")
  let linesEmptyTiny := linesOf emptyTiny
  let markup : AppState :=
    .running (Session.initial { rows := 24, cols := 60 } .helix today markupFiles)
  let linesMarkup := linesOf (press markup [.char 'j'])
  let linesMarkupEdit := linesOf (press markup [.char 'a'])
  [assertEq "fitWidth exact length" (fitWidth "abc" 6).length 6,
    assertEq "truncate adds ellipsis" (truncate "abcdef" 4) "abc…",
    assertEq "displayWidth counts Hangul as two cells" (displayWidth "한글 ab") 7,
    assertEq "truncate never splits a wide character" (truncate "한글한글" 4) "한…",
    assertEq "fitWidth pads wide text to the exact width" (displayWidth (fitWidth "한글한글" 4)) 4,
    assertTrue "view shows the journal title" (showsText lines80x24 "Journal: Dec 3rd, 2026 (Thu)"),
    assertTrue "view Helix shows HELIX" (showsText lines80x24 "HELIX · NOR"),
    assertTrue "view Emacs shows EMACS" (showsText linesEm80x24 "EMACS · OUTLINE"),
    assertTrue "view shows blocks with bullets" (showsText lines80x24 "◉ TODO buy milk Groceries"),
    assertTrue "view indents children under an open parent"
      (showsText lines80x24 "◉ Study Lean #lean" && showsText lines80x24 "  ○ DONE first proof"),
    assertTrue "view shows body lines" (showsText lines80x24 "body line"),
    assertTrue "view marks a folded block" (showsText linesFolded "▸ Study Lean #lean"),
    assertTrue "view hides folded children" !(showsText linesFolded "first proof"),
    assertTrue "view hides the fold property drawer" !(showsText linesFolded ":collapsed:"),
    assertTrue "view shows the unsaved marker" (showsText linesFolded "[+]"),
    assertTrue "view shows the insert mode badge" (showsText linesInput "HELIX · INS"),
    assertTrue "view shows the draft in place" (showsText linesInput "◉ draft text"),
    assertTrue "view shows the command prompt" (showsText linesCmd "│ :"),
    assertTrue "view shows a result list" (showsText linesResults "Agenda (2)"),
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
    assertTrue "view fills 80 cols with a result list" (allLinesHaveWidth linesResults 80),
    assertEq "resize updates rendered row count" linesResized.size 35,
    assertTrue "resize updates rendered col width" (allLinesHaveWidth linesResized 110),
    assertEq "view fits small 5x20 height" linesSmall.size 5,
    assertTrue "view fits small 5x20 width" (allLinesHaveWidth linesSmall 20),
    assertTrue "view keeps its width with Hangul text" (allLinesHaveWidth linesKorean 40),
    assertTrue "view keeps its width while editing long Hangul text"
      (allLinesHaveWidth linesKoreanEdit 40),
    assertTrue "editing keeps the end of a long draft in view" (showsText linesKoreanEdit "카타파하"),
    assertEq "view fits empty 7x40 height" linesEmptyTiny.size 7,
    assertTrue "view fits empty 7x40 width" (allLinesHaveWidth linesEmptyTiny 40),
    assertTrue "view hides inline markers and link brackets"
      (showsText linesMarkup "◉ [#A] bold and code label :home:"),
    assertEq "view draws bold text bold" ((styleOf linesMarkup "bold").map (·.bold)) (some true),
    assertEq "view colours code" ((styleOf linesMarkup "code").bind (·.fg)) (some .green),
    assertEq "view underlines page references" ((styleOf linesMarkup "label").map (·.underline))
      (some true),
    assertTrue "view cycles bullets by level"
      (showsText linesMarkup "  ○ two" && showsText linesMarkup "    ✸ three" &&
        showsText linesMarkup "      ✿ four" &&
        showsText linesMarkup "        ◉ five"),
    assertTrue "view draws list bullets and checkboxes" (showsText linesMarkup "   • [X] item"),
    assertTrue "view keeps the indentation of code" (showsText linesMarkup "     def f := 1"),
    assertTrue "view marks quoted lines" (showsText linesMarkup "┃ quoted"),
    assertTrue "view draws table borders"
      (showsText linesMarkup "│ a │ b │" && showsText linesMarkup "├───┼───┤"),
    assertTrue "view keeps its width with markup" (allLinesHaveWidth linesMarkup 60),
    assertTrue "editing shows the raw markup"
      (showsText linesMarkupEdit "[#A] *bold* and ~code~ [[Page][label]] :home:"),
    assertTrue "view hints at how to start an empty page"
      (showsText (linesOf (start .helix |> fun s => press s [.char ']'])) "Empty page")]

end Tests.PresentationSpec
