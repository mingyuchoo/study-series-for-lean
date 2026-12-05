import Tests.Harness

/-! Presentation layer: layout helpers and the pure `Session → Frame` view. -/

namespace Tests.PresentationSpec

open JournalApplication JournalDomain JournalPresentation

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

/-- Whether every span of the screen is drawn in one of `colours` on `canvas`. -/
private def drawnWith (lines : Array Line) (canvas : Option Color) (colours : List (Option Color)) :
    Bool :=
  lines.all fun line =>
    line.all fun span => span.style.bg == canvas && colours.contains span.style.fg

private def localeSuite : List (IO Bool) :=
  let hx0 := start .helix
  let ko := cmd hx0 "lang ko"
  let linesKo := linesOf ko
  let linesKoHelp := linesOf (press ko [.char '?'])
  let linesKoAgenda := linesOf (press ko [.char ' ', .char 'a'])
  let linesKoNoFeed := linesOf (press ko [.char ' ', .char 'j'])
  let linesKoEmpty := linesOf (press ko [.char ']'])
  let linesSystem := linesOf hx0
  let linesLight := linesOf (cmd hx0 "theme light")
  let linesDark := linesOf (cmd hx0 "theme dark")
  let linesDarkHelp := linesOf (press (cmd hx0 "theme dark") [.char '?'])
  let linesLightHelp := linesOf (press (cmd hx0 "theme light") [.char '?'])
  [assertTrue "Korean names the day on the board and the days of the feed"
      (showsText linesKo "저널 피드: 2026년 12월 3일 (목)" && showsText linesKo "│ 2026년 12월 2일 (수)"),
    assertTrue "Korean counts the blocks in the summary"
      (showsText linesKo "블록 5개, 열린 작업 1개" && showsText linesKoNoFeed "저널: 2026년 12월 3일"),
    assertTrue "Korean heads the calendar, keeping its columns"
      (showsText linesKo "2026년 12월" && showsText linesKo "│ 일 월 화 수 목 금 토 │" &&
        showsText linesKo "│        1  2  3  4  5 │"),
    assertTrue "Korean words the status line and the key bar"
      (showsText linesKo "상태: 언어: 한국어" && showsText linesKo "o:추가" && showsText linesKo "?:도움말│" &&
        !(showsText linesKo "Status:")),
    assertTrue "Korean leaves the text of the graph, its keywords and the mode badge alone"
      (showsText linesKo "◉ TODO buy milk Groceries" && showsText linesKo "HELIX · NOR"),
    assertTrue "Korean words the key reference"
      (showsText linesKoHelp "HELIX 키맵" && showsText linesKoHelp "다음 블록" &&
        showsText linesKoHelp "j / ↓" &&
        !(showsText linesKoHelp "Next block")),
    assertTrue "Korean words a result list"
      (showsText linesKoAgenda "할 일 (2)" && showsText linesKoAgenda "상태: 할 일: 결과 2개"),
    assertTrue "Korean hints at how to start an empty page" (showsText linesKoEmpty "빈 페이지"),
    assertTrue "Korean keeps the width of every screen"
      (allLinesHaveWidth linesKo 80 && allLinesHaveWidth linesKoHelp 80 &&
        allLinesHaveWidth linesKoAgenda 80 &&
        linesKo.size == 24 &&
        linesKoHelp.size == 24),
    assertEq "wording follows the language"
      (Wording.notice .korean .helix (.saveFailed (.journal today) "disk full"),
        Wording.report .korean (.deleted "milk" 2 .keep), Wording.report .korean (.added ""))
      ("저장 실패 (journals/2026_12_03.org): disk full", "블록 2개 삭제(복사됨): milk", "추가: (빈 블록)"),
    assertEq "wording of skipped-file and save-blocked notices in English and Korean"
      (Wording.notice .english .helix (.loadedWithSkipped 2),
        Wording.notice .korean .helix (.loadedWithSkipped 2),
        Wording.notice .english .helix (.saveBlocked (.named "Broken")),
        Wording.notice .korean .helix (.saveBlocked (.named "Broken")))
      ("Skipped 2 unreadable file(s) — protected from overwrite",
        "읽지 못한 파일 2개를 건너뛰었습니다 — 덮어쓰기에서 보호됩니다",
        "Cannot save Broken: existing file on disk could not be read",
        "Broken 저장 거부: 디스크의 기존 파일을 읽지 못했습니다"),
    assertEq "wording of a page index entry follows the language"
      (Wording.hit .english { page := .journal today, label := .entry true },
        Wording.hit .korean { page := .journal today, label := .entry true })
      ("Journal  2026-12-03 Thu [+]", "저널    2026-12-03 목 [+]"),
    assertTrue "every notice about the settings is worded in both languages"
      ([Language.english, .korean].all fun language =>
        [Notice.languageSwitched language, .themeSwitched .dark, .unknownLanguage "xx",
              .unknownTheme "xx", .settingsNotSaved "e"].all
          fun notice => !(Wording.notice language .helix notice).isEmpty),
    assertTrue "the system theme paints no background and never forces a white"
      (drawnWith linesSystem none
        [none, some .cyan, some .brightBlack, some .green, some .yellow, some .magenta,
          some .brightBlue, some .blue, some .red]),
    assertTrue "the light theme draws dark colours on a white background"
      (drawnWith linesLight (some .brightWhite)
          [some .black, some .blue, some .brightBlack, some .green, some .red, some .magenta] &&
        drawnWith linesLightHelp (some .brightWhite)
          [some .black, some .blue, some .brightBlack, some .green, some .red]),
    assertTrue "the dark theme draws the view's own colours on a black background"
      (drawnWith linesDark (some .black)
          [some .white, some .brightWhite, some .cyan, some .brightBlack, some .green, some .yellow,
            some .magenta, some .brightBlue, some .blue, some .red] &&
        (styleOf linesDark " 2").map (fun style => (style.fg, style.bold)) ==
          some (some .brightWhite, true)),
    assertEq "the dark theme keeps the bright keys of the reference"
      ((styleOf linesDarkHelp ("    " ++ fitWidth "j / ↓" 18)).bind (·.fg)) (some .brightWhite),
    -- The status line, three rows from the bottom, names the theme just chosen.
    assertTrue "a theme changes colours only: the text and the size of the screen stay"
      ((linesLight.map Line.text).extract 0 21 == (linesDark.map Line.text).extract 0 21 &&
        allLinesHaveWidth linesLight 80 &&
        linesDark.size == 24),
    assertEq "a theme keeps what a style says besides its colours"
      (Theming.paintStyle .light { fg := some .yellow, bold := true, reverse := true })
      { fg := some .red, bg := some .brightWhite, bold := true, reverse := true }]

private def viewSuite : List (IO Bool) :=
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
  let linesHelpEnd := linesOf (press hx0 [.char '?', .char 'G'])
  let linesEmHelpEnd := linesOf (press em0 [.ctrl 'h', .char 'G'])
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
  let linesRefs := linesOf (press (startRefs .helix) [.char 'j'])
  let linesRefsEdit := linesOf (press (startRefs .helix) [.char 'a'])
  let feed := hx0
  let linesFeed := linesOf feed
  let linesNoFeed := linesOf (press hx0 [.char ' ', .char 'j'])
  let linesFeedOlder := linesOf (press feed [.char 'g', .char 'e', .char 'j'])
  let linesFeedEmpty := linesOf (press feed [.char ']'])
  let linesFeedEdited :=
    linesOf (press feed [.char 'x', .char 'g', .char 'e', .char 'j', .char 'k'])
  let linesNoCalendar := linesOf (press hx0 [.char ' ', .char 'c'])
  let linesCalendarPage := linesOf (cmd hx0 "page Lean")
  let linesCalendarEdited := linesOf (press hx0 [.char 'x'])
  let linesCalendarNext := linesOf (cmd hx0 "page 2027-01-01")
  [assertTrue "calendar shows the month of the day on the board"
      (showsText lines80x24 "Dec 2026" && showsText lines80x24 "│ Su Mo Tu We Th Fr Sa │"),
    assertTrue "calendar lays the days out in weeks from Sunday"
      (showsText lines80x24 "│        1  2  3  4  5 │" &&
        showsText lines80x24 "│ 27 28 29 30 31       │"),
    assertEq "calendar draws a day with a journal bold, in the terminal's own text colour"
      ((styleOf lines80x24 " 2").map fun style => (style.fg, style.bold)) (some (none, true)),
    assertEq "calendar dims a day without a journal"
      ((styleOf lines80x24 " 4").map fun style => (style.fg, style.bold))
      (some (some .brightBlack, false)),
    assertEq "calendar underlines today and reverses the day on the board"
      ((styleOf lines80x24 " 3").map fun style => (style.underline, style.reverse))
      (some (true, true)),
    assertEq "calendar marks a day with unsaved changes"
      ((styleOf linesCalendarEdited " 3").bind (·.fg)) (some .yellow),
    assertEq "calendar on a named page shows today's month with no day on the board"
      ((styleOf linesCalendarPage " 3").map fun style => (style.underline, style.reverse))
      (some (true, false)),
    assertTrue "calendar follows the board to another month"
      (showsText linesCalendarNext "Jan 2027" &&
        showsText linesCalendarNext "│                 1  2 │"),
    assertTrue "calendar joins the separators around it"
      (showsText lines80x24 "─┬─" && showsText lines80x24 "─┴─"),
    assertTrue "SPC c hides the calendar"
      (!(showsText linesNoCalendar "Su Mo Tu") && !(showsText linesNoCalendar "┬")),
    assertTrue "calendar is hidden on a narrow terminal and under the help overlay"
      (!(showsText linesMarkup "Su Mo Tu") && !(showsText linesHelp "Su Mo Tu")),
    assertTrue "calendar stays beside a result list and the command prompt"
      (showsText linesResults "Su Mo Tu" && showsText linesCmd "Su Mo Tu"),
    assertTrue "view keeps its width without the calendar" (allLinesHaveWidth linesNoCalendar 80),
    assertTrue "feed shows the day on the board under its date"
      (showsText linesFeed "│ Dec 3rd, 2026 (Thu)" &&
        showsText linesFeed "◉ TODO buy milk Groceries"),
    assertTrue "feed shows the older day below"
      (showsText linesFeed "│ Dec 2nd, 2026 (Wed)" &&
        showsText linesFeed "◉ WAITING reply about Groceries"),
    assertTrue "feed names itself in the summary"
      (showsText linesFeed "Journal feed: Dec 3rd, 2026"),
    assertTrue "without the feed, other days are not shown"
      !(showsText linesNoFeed "Dec 2nd, 2026"),
    assertTrue "feed starts at the day on the board"
      (showsText linesFeedOlder "│ Dec 2nd, 2026 (Wed)" && !(showsText linesFeedOlder "buy milk")),
    assertTrue "feed shows an empty day with its hint and the days below"
      (showsText linesFeedEmpty "│ Dec 4th, 2026 (Fri)" && showsText linesFeedEmpty "Empty page" &&
        showsText linesFeedEmpty "│ Dec 3rd, 2026 (Thu)"),
    assertTrue "feed marks a day with unsaved changes"
      (showsText linesFeedEdited "│ Dec 3rd, 2026 (Thu) [+]"),
    assertEq "feed fills 24 rows" linesFeed.size 24,
    assertTrue "feed fills 80 cols" (allLinesHaveWidth linesFeed 80),
    assertTrue "view shows a block reference as the text of its block"
      (showsText linesRefs "◉ see TODO target idea today"),
    assertEq "view underlines a resolved block reference"
      ((styleOf linesRefs "TODO target idea").map (·.underline)) (some true),
    assertTrue "view shows an unresolved block reference as written"
      (showsText linesRefs "◉ lost ((00000000-0000-4000-8000-000000000000))"),
    assertTrue "editing shows the raw block reference"
      (showsText linesRefsEdit s!"see (({targetId})) today"),
    assertTrue "view keeps its width with block references" (allLinesHaveWidth linesRefs 80),
    assertEq "fitWidth exact length" (fitWidth "abc" 6).length 6,
    assertEq "truncate adds ellipsis" (truncate "abcdef" 4) "abc…",
    assertEq "displayWidth counts Hangul as two cells" (displayWidth "한글 ab") 7,
    assertEq "truncate never splits a wide character" (truncate "한글한글" 4) "한…",
    assertEq "fitWidth pads wide text to the exact width" (displayWidth (fitWidth "한글한글" 4)) 4,
    assertTrue "view shows the journal title"
      (showsText linesNoFeed "Journal: Dec 3rd, 2026 (Thu)"),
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
    assertEq "the Helix reference is as long in every language"
      (View.helpRowCount .english .helix, View.helpRowCount .korean .helix)
      (View.helpExtent.helix, View.helpExtent.helix),
    assertEq "the Emacs reference is as long in every language"
      (View.helpRowCount .english .emacs, View.helpRowCount .korean .emacs)
      (View.helpExtent.emacs, View.helpExtent.emacs),
    assertTrue "the references have rows to scroll"
      (View.helpExtent.helix > 24 && View.helpExtent.emacs > 24),
    assertTrue "help opens at its first section, one binding per row"
      (showsText linesHelp "HELIX keymap" && showsText linesHelp "Move" &&
        showsText linesHelp "Next block" &&
        !(showsText linesHelp "Command line")),
    assertTrue "help scrolled to the end shows the last binding and the position"
      (showsText linesHelpEnd "Command line" && showsText linesHelpEnd "(68-84/84)" &&
        !(showsText linesHelpEnd "HELIX keymap")),
    assertTrue "Emacs help scrolls to its own end"
      (showsText linesEmHelpEnd "Switch the language" && showsText linesEmHelpEnd "(60-76/76)"),
    assertEq "view fills 24 rows in scrolled help" linesHelpEnd.size 24,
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
    assertEq "wording names the keys of the keymap in use"
      (Wording.notice .english .helix (.refCopied "x"),
        Wording.notice .english .emacs (.refCopied "x"))
      ("Copied ((x)) — C-r pastes it while editing a block",
        "Copied ((x)) — C-y pastes it while editing a block"),
    assertEq "wording spells out a curation report"
      (Wording.notice .english .helix (.report (.deleted "milk" 2 .keep)))
      "Deleted 2 block(s) (yanked): milk",
    assertEq "wording shortens a long heading and names an empty one"
      (Wording.report .english (.added (String.ofList (List.replicate 50 'x'))),
        Wording.report .english (.added ""))
      ("Added: " ++ String.ofList (List.replicate 39 'x') ++ "…", "Added: (empty block)"),
    assertEq "wording of a failed save names the file"
      (Wording.notice .english .helix (.saveFailed (.journal today) "disk full"))
      "Save failed (journals/2026_12_03.org): disk full",
    assertTrue "view shows the session's notice on the status line"
      (showsText lines80x24 "Status: Journal 2026-12-03 Thu — o: new block" &&
        showsText (linesOf (press hx0 [.char 'x'])) "Status: DOING: DOING buy milk [[Groceries]]" &&
        showsText (linesOf (press em0 [.ctrl 'x'])) "Status: C-x-  [C-s:save"),
    assertTrue "view hints at how to start an empty page"
      (showsText (linesOf (start .helix |> fun s => press s [.char ']'])) "Empty page")]

private def layoutSuite : List (IO Bool) :=
  let pad : Style := { bg := some .blue }
  let wide : Line := [{ text := "한글abc" }, { text := "def" }]
  [assertEq "repeatStr repeats a character" (repeatStr "─" 3) "───",
    assertEq "repeatStr repeats a longer string" (repeatStr "ab" 2) "abab",
    assertEq "repeatStr of nothing, or no times" (repeatStr "" 3, repeatStr "x" 0) ("", ""),
    assertEq "charWidth: one cell for Latin text" ("aé~ ".toList.map charWidth) [1, 1, 1, 1],
    assertEq "charWidth: two cells for wide characters" ("한漢Ａ😀".toList.map charWidth) [2, 2, 2, 2],
    assertEq "charWidth: no cell for combining marks and joiners"
      (['\u0301', '\u200B', '\u200D', '\uFE0F'].map charWidth) [0, 0, 0, 0],
    assertEq "takeWidth stops before a character that does not fit" (takeWidth "한글ab".toList 3)
      ['한'],
    assertEq "takeWidth takes everything that fits" (takeWidth "ab".toList 5) ['a', 'b'],
    assertEq "takeWidth of no room" (takeWidth "ab".toList 0) [],
    assertEq "takeWidth keeps a combining mark with its letter" (takeWidth "e\u0301x".toList 1)
      ['e', '\u0301'],
    assertEq "takeWidthEnd takes from the end" (takeWidthEnd "abc".toList 2) ['b', 'c'],
    assertEq "takeWidthEnd stops before a character that does not fit"
      (takeWidthEnd "ab한글".toList 3) ['글'],
    assertEq "isControl: what a terminal may act on"
      (['\x1b', '\n', '\t', '\x7f', '\u009b', '\u061c', '\u200e', '\u2028', '\u202e', '\u2066'].map
        isControl)
      (List.replicate 10 true),
    assertEq "isControl: what is simply drawn" ("a 한~\u00a0\u200d".toList.map isControl)
      (List.replicate 6 false),
    assertEq "fitSpans fills the remainder in the pad style" (fitSpans [{ text := "a" }] 3 pad)
      [{ text := "a" }, { text := "  ", style := pad }],
    assertEq "fitSpans of nothing is all padding" (fitSpans [] 3) [{ text := "   " }],
    assertEq "fitSpans of nothing into no room" (fitSpans [] 0) [],
    assertEq "fitSpans clips the span that does not fit and drops the rest" (fitSpans wide 6)
      [{ text := "한글a…" }],
    assertEq "fitSpans keeps the style of the span it clips"
      (fitSpans [{ text := "abcdef", style := pad }] 3) [{ text := "ab…", style := pad }],
    assertEq "fitSpans drops what follows an exact fit"
      (fitSpans [{ text := "ab" }, { text := "cd" }] 2) [{ text := "ab" }],
    assertTrue "fitSpans always fills the width exactly"
      ((List.range 12).all fun width => Line.width (fitSpans wide width) == width),
    assertEq "Wording.shorten leaves a short heading" (Wording.shorten "short") "short",
    assertEq "Wording.shorten leaves forty characters" (Wording.shorten (repeatStr "a" 40))
      (repeatStr "a" 40),
    assertEq "Wording.shorten cuts a longer heading to forty" (Wording.shorten (repeatStr "a" 41))
      (repeatStr "a" 39 ++ "…"),
    assertEq "Wording.shorten counts characters, not bytes" (Wording.shorten (repeatStr "한" 40))
      (repeatStr "한" 40)]

private def themeSuite : List (IO Bool) :=
  let themes : List Theme := [.system, .light, .dark]
  let line : Line :=
    [{ text := "a", style := { fg := some .yellow, bold := true } }, { text := "b" },
      { text := "c", style := { fg := some .white, bg := some .blue } }]
  [assertEq "Theming.canvas: the background of each theme" (themes.map Theming.canvas)
      [none, some .brightWhite, some .black],
    assertEq "Theming.ink: the text colour of each theme" (themes.map Theming.ink)
      [none, some .black, some .white],
    assertEq "Theming.recolour: the system theme gives up the whites"
      ([Color.white, .brightWhite, .yellow, .cyan].map (Theming.recolour .system))
      [none, none, some .yellow, some .cyan],
    assertEq "Theming.recolour: the light theme darkens the pale colours"
      ([Color.white, .brightWhite, .yellow, .cyan, .brightBlue, .green, .red].map
        (Theming.recolour .light))
      [none, none, some .red, some .blue, some .blue, some .green, some .red],
    assertEq "Theming.recolour: the dark theme keeps every colour"
      ([Color.white, .brightWhite, .yellow, .cyan].map (Theming.recolour .dark))
      [some .white, some .brightWhite, some .yellow, some .cyan],
    assertEq "Theming.paintLine recolours and fills in ink and canvas"
      (Theming.paintLine .light line)
      [{ text := "a", style := { fg := some .red, bg := some .brightWhite, bold := true } },
        { text := "b", style := { fg := some .black, bg := some .brightWhite } },
        { text := "c", style := { fg := some .black, bg := some .blue } }],
    assertEq "Theming.paintLine: the system theme leaves unstyled text alone"
      (Theming.paintLine .system [{ text := "b" }]) [{ text := "b" }],
    assertEq "Theming.paintLine: the dark theme draws the view as laid out, on black"
      (Theming.paintLine .dark [{ text := "c", style := { fg := some .cyan } }])
      [{ text := "c", style := { fg := some .cyan, bg := some .black } }],
    assertEq "Theming.paint paints every line" (Theming.paint .light #[line, []])
      #[Theming.paintLine .light line, []],
    assertEq "Theming.paint of an empty screen" (Theming.paint .dark #[]) #[]]

private def wordingSuite : List (IO Bool) :=
  let languages : List Language := [.english, .korean]
  let each {α : Type} (f : Language → α) : List α := languages.map f
  [assertEq "Wording.emptyBlock" (each Wording.emptyBlock) ["(empty block)", "(빈 블록)"],
    assertEq "Wording.refText shows the text referred to" (each (Wording.refText · "milk"))
      ["milk", "milk"],
    assertEq "Wording.refText stands in for a blank block" (each (Wording.refText · "  "))
      ["(empty block)", "(빈 블록)"],
    assertEq "Wording.listing" (each (Wording.listing · (.search "x"))) ["Search: x", "검색: x"],
    assertEq "Wording.helpSections has the same topics in each language"
      (each fun language => (Wording.helpSections language .helix).map (·.title))
      [["Move", "Write", "While editing", "Structure", "Cut, copy, undo", "Links",
          "Pages and journal", "Search and tasks", "Files", "Help and settings"],
        ["이동", "쓰기", "편집 중", "구조", "잘라내기, 복사, 실행 취소", "링크", "페이지와 저널", "검색과 할 일", "파일", "도움말과 설정"]],
    assertTrue "Wording.helpSections has the same rows in each language, per keymap"
      ([Keymap.helix, .emacs].all fun keymap =>
        (Wording.helpSections .english keymap).map (·.bindings.length) ==
          (Wording.helpSections .korean keymap).map (·.bindings.length)),
    assertEq "Wording.helpTitle names the keymap and the other one"
      (each (Wording.helpTitle · .emacs))
      ["EMACS keymap (Tab: show the HELIX keymap)", "EMACS 키맵 (Tab: HELIX 키맵 보기)"],
    assertEq "Wording.emptyHint names the keymap's own key"
      (each fun language => [Wording.emptyHint language .helix, Wording.emptyHint language .emacs])
      [["(Empty page — press 'o' to write the first block)",
          "(Empty page — press 'C-o' to write the first block)"],
        ["(빈 페이지 — 'o'를 눌러 첫 블록을 쓰세요)", "(빈 페이지 — 'C-o'를 눌러 첫 블록을 쓰세요)"]],
    assertEq "Wording.noBlocks" (each Wording.noBlocks) ["(No blocks)", "(블록 없음)"],
    assertEq "Wording.bar lists the keys of a result list" (each (Wording.bar · .results))
      ["↑/↓ j/k C-n/C-p: Move   Enter: Open   q/Esc/C-g: Close",
        "↑/↓ j/k C-n/C-p: 이동   Enter: 열기   q/Esc/C-g: 닫기"],
    assertTrue "Wording.bar tells how far help is scrolled"
      (languages.all fun language =>
        (Wording.bar language (.help " (1-17/40)")).contains "(1-17/40)"),
    assertEq "Wording.day" (each (Wording.day · today)) ["Dec 3rd, 2026 (Thu)", "2026년 12월 3일 (목)"],
    assertEq "Wording.month" (each (Wording.month · today)) ["Dec 2026", "2026년 12월"],
    assertEq "Wording.weekdays start on Sunday, three cells a day" (each Wording.weekdays)
      [" Su Mo Tu We Th Fr Sa", " 일 월 화 수 목 금 토"],
    assertEq "Wording.weekdays are as wide in each language"
      (each fun language => displayWidth (Wording.weekdays language)) [21, 21],
    assertEq "Wording.heading tells feed, single journal and page apart"
      (each fun language =>
        [Wording.heading language .feed (.journal today),
          Wording.heading language .single (.journal today),
          Wording.heading language .feed (.named "Lean")])
      [["Journal feed: Dec 3rd, 2026 (Thu)", "Journal: Dec 3rd, 2026 (Thu)", "Page: Lean"],
        ["저널 피드: 2026년 12월 3일 (목)", "저널: 2026년 12월 3일 (목)", "페이지: Lean"]],
    assertEq "Wording.counts mentions unsaved pages" (each (Wording.counts · 5 2 1))
      ["5 blocks, 2 open, 1 unsaved", "블록 5개, 열린 작업 2개, 미저장 1"],
    assertEq "Wording.counts says nothing of unsaved pages when there are none"
      (each (Wording.counts · 5 2 0)) ["5 blocks, 2 open", "블록 5개, 열린 작업 2개"],
    assertEq "Wording.statusLabel" (each Wording.statusLabel) ["Status: ", "상태: "]]

def suite : List (IO Bool) :=
  viewSuite ++ localeSuite ++ layoutSuite ++ themeSuite ++ wordingSuite

end Tests.PresentationSpec
