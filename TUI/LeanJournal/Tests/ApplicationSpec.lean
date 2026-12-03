import Tests.Harness

/-! Application layer: the pure state machine under both keymaps, plus the port-driven loop. -/

namespace Tests.ApplicationSpec

open JournalApplication JournalDomain

/-- Compile-time proof: the initial session satisfies the cursor invariant for any graph. -/
example (files : List (String × String)) :
    (Session.initial { rows := 24, cols := 80 } .helix today files "g").Valid :=
  Session.initial_valid _ _ _ _ _ _

/-- Compile-time proof: every event preserves the cursor invariant. -/
example (state : AppState) (event : Event) : (step state event).Valid :=
  step_valid state event

/-- Compile-time proof: an empty page always clamps the selection to `0`. -/
example (idx : Nat) : clampIndex idx 0 = 0 :=
  clampIndex_zero idx

/-- Compile-time proof: the prompt cursor can never leave the text. -/
example (b : LineBuffer) : b.cursor ≤ b.length :=
  b.cursor_le_length

/-- Compile-time proof: once halted, the machine stays halted. -/
example (event : Event) : step .halted event = .halted :=
  step_halted event

private def hx0 : AppState :=
  start .helix

private def em0 : AppState :=
  start .emacs

private def milk : String :=
  "TODO buy milk [[Groceries]]"

private def journalPath : String :=
  "journals/2026_12_03.org"

private def outlineSuite : List (IO Bool) :=
  let moved := press hx0 [.char 'j', .char 'j', .char 'k']
  let clampedTop := press hx0 [.char 'k', .char 'k']
  let gotoEnd := press hx0 [.char 'g', .char 'e']
  let gotoStart := press gotoEnd [.char 'g', .char 'g']
  let cycled := press hx0 [.char 'x']
  let cycledOut := press hx0 [.char 'x', .char 'x', .char 'x']
  let openTwo := press (typeText (press (typeText (press hx0 [.char 'o']) "A") [.enter]) "B") [.esc]
  let openAbove := press (typeText (press hx0 [.char 'O']) "Top") [.esc]
  let insertStart := press (typeText (press hx0 [.char 'i']) "PRE: ") [.esc]
  let changed := press (typeText (press hx0 [.char 'c']) "Replaced") [.esc]
  let cancelled := press hx0 [.char 'o', .char 'X', .ctrl 'c']
  let blank := press hx0 [.char 'o', .char ' ', .esc]
  let typedKeyword := press (typeText (press hx0 [.char 'o']) "TODO call home") [.esc]
  let editIndent := press (typeText (press hx0 [.char 'o']) "child") [.tab, .esc]
  let delPaste := press hx0 [.char 'd', .char 'p']
  let delSubtree := press hx0 [.char 'j', .char 'd']
  let undoRedo := press hx0 [.char 'd', .char 'u', .char 'U']
  let noYank := press hx0 [.char 'y', .char 'j', .alt 'd']
  let reorder := press hx0 [.alt 'j']
  let indented := press hx0 [.char 'j', .tab]
  let outdented := press indented [.backTab]
  let indentRefused := press hx0 [.tab]
  let folded := press hx0 [.char 'j', .char 'z']
  let foldedDown := press folded [.char 'j']
  let scheduled := cmd hx0 "schedule +2"
  let unscheduled := cmd scheduled "schedule none"
  let longText := String.ofList (List.replicate 300 'x')
  let longBlock := press (typeText (press hx0 [.char 'o']) longText) [.esc]
  [assertEq "today's journal is on the board" (pageTitle hx0) "Dec 3rd, 2026",
    assertEq "initial block count" (blockCount hx0) 5,
    assertTrue "a freshly loaded page is clean" !(isDirty hx0),
    assertEq "j/j/k navigation" (selected moved) 1,
    assertEq "selection is clamped at the top" (selected clampedTop) 0,
    assertEq "ge jumps to the last block" (selected gotoEnd) 4,
    assertEq "gg jumps to the first block" (selected gotoStart) 0,
    assertEq "x cycles TODO to DOING" (headAt cycled 0) "DOING buy milk [[Groceries]]",
    assertEq "x three times clears the keyword" (headAt cycledOut 0) "buy milk [[Groceries]]",
    assertEq "o + Enter keeps writing blocks below" (blockCount openTwo) 7,
    assertEq "first block typed with o" (headAt openTwo 1) "A",
    assertEq "second block typed after Enter" (headAt openTwo 2) "B",
    assertEq "O inserts above" (headAt openAbove 0) "Top",
    assertTrue "i edits from the start" ((headAt insertStart 0).startsWith "PRE: "),
    assertEq "c replaces the heading" (headAt changed 0) "Replaced",
    assertEq "C-c cancels an edit" (blockCount cancelled) 5,
    assertTrue "a cancelled edit leaves the page clean" !(isDirty cancelled),
    assertEq "a blank new block is discarded" (blockCount blank) 5,
    assertEq "typing a keyword sets the marker"
      (((sess typedKeyword).board.page.get? 1).bind (·.marker)) (some Marker.todo),
    assertEq "Tab indents the block being edited" (levels editIndent) [1, 2, 1, 2, 2, 1],
    assertEq "blocks are not limited to 60 characters" (headAt longBlock 1).length 300,
    assertEq "d + p keeps the block count" (blockCount delPaste) 5,
    assertEq "d + p moves the block below the next subtree" (headAt delPaste 3) milk,
    assertEq "d deletes the whole subtree" (blockCount delSubtree) 2,
    assertEq "u + U undo then redo" (blockCount undoRedo) 4,
    assertEq "Alt+d does not overwrite the yank register"
      ((sess noYank).register.map fun blocks => blocks.toList.map Block.headText) (some [milk]),
    assertEq "Alt+j moves the block below its sibling's subtree" (headAt reorder 3) milk,
    assertEq "Alt+j follows the block with the cursor" (selected reorder) 3,
    assertEq "Tab indents the subtree" (levels indented) [1, 2, 3, 3, 1],
    assertEq "S-Tab outdents it again" (levels outdented) [1, 1, 2, 2, 1],
    assertEq "Tab without a previous sibling is refused" (levels indentRefused) [1, 1, 2, 2, 1],
    assertEq "z folds: j skips the hidden children" (selected foldedDown) 4,
    assertTrue "folding is a change to the file" (isDirty folded),
    assertEq ":schedule adds a planning line" (bodyAt scheduled 0) ["SCHEDULED: <2026-12-05 Sat>"],
    assertEq ":schedule none removes it" (bodyAt unscheduled 0) [],
    assertTrue "undoing every change makes the page clean again"
      !(isDirty (press hx0 [.char 'x', .char 'u']))]

private def graphSuite : List (IO Bool) :=
  let followed := press hx0 [.enter]
  let wentBack := press followed [.ctrl 'o']
  let tagFollowed := press hx0 [.char 'j', .enter]
  let nextDay := press hx0 [.char ']']
  let prevDay := press hx0 [.char '[']
  let backToday := press prevDay [.char 'g', .char 't']
  let searched := press (typeText (press hx0 [.char '/']) "MILK") [.enter]
  let openedHit := press searched [.char 'j', .enter]
  let closedHits := press searched [.char 'q']
  let backlinks := press (cmd hx0 "page Groceries") [.char 'g', .char 'r']
  let agenda := press hx0 [.char ' ', .char 'a']
  let agendaAfter := press (cmd hx0 "schedule +2") [.char ' ', .char 'a']
  let pages := press hx0 [.char ' ', .char 'p']
  let nothing := cmd hx0 "search zebra"
  let newPage := press (typeText (press (cmd hx0 "page New Page") [.char 'o']) "hello") [.esc]
  let newPageSaving := cmd newPage "w"
  let leftUnsaved := cmd newPage "today"
  [assertEq "Enter follows the [[link]] in the block" (pageTitle followed) "Groceries",
    assertEq "the preamble of a page is kept" (sess followed).board.page.preamble
      ["#+TITLE: Groceries"],
    assertEq "C-o goes back" (pageTitle wentBack) "Dec 3rd, 2026",
    assertEq "a #tag opens the page of that name, ignoring case" (pageTitle tagFollowed) "Lean",
    assertEq "] opens the next day" (pageTitle nextDay) "Dec 4th, 2026",
    assertEq "a journal without a file starts empty" (blockCount nextDay) 0,
    assertTrue "an untouched new journal is not dirty" !(isDirty nextDay),
    assertEq "[ opens the previous day" (pageTitle prevDay) "Dec 2nd, 2026",
    assertEq "gt returns to today" (pageTitle backToday) "Dec 3rd, 2026",
    assertEq "search finds blocks across the graph, ignoring case" (hitTexts searched)
      ["Dec 3rd, 2026 › TODO buy milk [[Groceries]]", "Groceries › milk"],
    assertEq "Enter on a hit opens its page" (pageTitle openedHit) "Groceries",
    assertEq "Enter on a hit selects its block" (selected openedHit) 1,
    assertEq "q closes the result list" (hitTexts closedHits) [],
    assertEq "backlinks list the blocks linking here" (hitTexts backlinks)
      ["Dec 3rd, 2026 › TODO buy milk [[Groceries]]",
        "Dec 2nd, 2026 › WAITING reply about [[Groceries]]"],
    assertEq "agenda puts dated tasks first and flags overdue ones" (hitTexts agenda)
      ["2026-12-01 D! WAITING reply about [[Groceries]]  · Dec 2nd, 2026",
        "              TODO buy milk [[Groceries]]  · Dec 3rd, 2026"],
    assertEq "agenda sees unsaved scheduling" ((hitTexts agendaAfter).getD 1 "")
      "2026-12-05 S  TODO buy milk [[Groceries]]  · Dec 3rd, 2026",
    assertEq "page index lists journals newest first, then pages" (hitTexts pages)
      ["Journal  2026-12-03 Thu", "Journal  2026-12-02 Wed", "Page     Groceries", "Page     Lean"],
    assertEq "an empty search result keeps the outline" (hitTexts nothing) [],
    assertEq ":page creates a page in memory" (pageTitle newPage) "New Page",
    assertEq ":w writes a new page under pages/" (writes newPageSaving) ["pages/New Page.org"],
    assertEq "unsaved pages survive navigation" (sess leftUnsaved).dirtyDocs.size 1,
    assertTrue "quitting is refused while another page is unsaved"
      !(press leftUnsaved [.ctrl 'c']).isHalted]

private def savingSuite : List (IO Bool) :=
  let edited := press hx0 [.char 'x']
  let saving := cmd edited "w"
  let saved := settle saving
  let failed :=
    match (sess saving).outbox with
    | .write id page :: _ =>
      step (.running { sess saving with outbox := [] }) (.written id page (some "disk full"))
    | _ => saving
  let closing := cmd edited "wq"
  let closingFailed :=
    match closing.dequeue? with
    | some (.write id page, rest) => step rest (.written id page (some "disk full"))
    | _ => closing
  let reloadedDirty :=
    step edited (.scanned [(journalPath, "* from disk\n"), ("pages/Lean.org", "* changed\n")])
  let reloadedClean := step hx0 (.scanned [(journalPath, "* from disk\n")])
  [assertTrue "an edit makes the page dirty" (isDirty edited),
    assertEq "nothing is written before :w" (writes edited) [],
    assertEq ":w asks for the journal file to be written" (writes saving) [journalPath],
    assertEq "the write carries the Org text"
      ((sess saving).outbox.map fun effect =>
        match effect with
        | .write _ page => Org.render page
        | .rescan | .persist _ => "")
      [journalText.replace "TODO buy" "DOING buy"],
    assertTrue "a successful write makes the page clean" !(isDirty saved),
    assertTrue "a failed write keeps the page dirty" (isDirty failed),
    assertTrue "a failed write is reported"
      (match (sess failed).notice with
      | .saveFailed _ _ => true
      | _ => false),
    assertEq ":w on a clean page writes nothing" (writes (cmd hx0 "w")) [],
    assertTrue "C-c quits a clean session" (press hx0 [.ctrl 'c']).isHalted,
    assertTrue "C-c refuses to lose changes" !(press edited [.ctrl 'c']).isHalted,
    assertTrue ":q refuses to lose changes" !(cmd edited "q").isHalted,
    assertTrue ":q! discards changes" (cmd edited "q!").isHalted,
    assertTrue ":wq waits for the write" !(cmd edited "wq").isHalted,
    assertTrue ":wq quits once the write succeeded" (settle (cmd edited "wq")).isHalted,
    assertTrue ":wq enters the closing state"
      (match closing with
      | .closing _ => true
      | _ => false),
    assertEq "keys are ignored while closing" (press closing [.char 'x', .char 'j']) closing,
    assertTrue "a failed write calls the quit off"
      (match closingFailed with
      | .running { notice := .saveFailed _ _, .. } => true
      | _ => false),
    assertTrue "the input ending while closing still halts" (step closing .inputClosed).isHalted,
    assertTrue "Space+q quits a clean session" (press hx0 [.char ' ', .char 'q']).isHalted,
    assertEq ":reload asks for a rescan" (sess (cmd hx0 "reload")).outbox [Effect.rescan],
    assertEq "reload adopts files changed on disk" (headAt reloadedClean 0) "from disk",
    assertEq "reload keeps unsaved changes" (headAt reloadedDirty 0) "DOING buy milk [[Groceries]]",
    assertEq "reload updates other pages"
      (((sess reloadedDirty).library.get (.named "Lean")).page.blocks.toList.map Block.headText)
      ["changed"]]

private def emacsSuite : List (IO Bool) :=
  let moved := press em0 [.ctrl 'n', .ctrl 'n', .ctrl 'p']
  let toEnd := press em0 [.alt '>']
  let toStartEsc := press toEnd [.esc, .char '<']
  let cycled := press em0 [.ctrl 'c', .ctrl 't']
  let added := press (typeText (press em0 [.ctrl 'o']) "Emacs block") [.enter, .enter]
  let kept := press (typeText (press em0 [.ctrl 'o']) "kept") [.esc, .esc]
  let cancelled := press (typeText (press em0 [.ctrl 'o']) "discard") [.ctrl 'g']
  let killYank := press em0 [.ctrl 'k', .ctrl 'y']
  let copyYank := press em0 [.alt 'w', .ctrl 'y']
  let undoSlash := press em0 [.ctrl 'k', .ctrl '/']
  let undoCxU := press em0 [.ctrl 'k', .ctrl 'x', .char 'u']
  let reorder := press em0 [.alt 'n']
  let folded := press em0 [.ctrl 'n', .tab, .ctrl 'n']
  let indented := press em0 [.ctrl 'n', .alt 'f']
  let searched := press (typeText (press em0 [.ctrl 's']) "milk") [.enter]
  let agenda := press em0 [.ctrl 'c', .char 'a']
  let saving := press em0 [.char ' ', .ctrl 'x', .ctrl 's']
  let pending := press em0 [.ctrl 'x']
  -- Move back one word (before 'beta'), kill to end ('beta'), move to start, yank ('beta'), space
  let minibufEdit :=
    press (typeText (press em0 [.ctrl 'o']) "alpha beta")
      [.alt 'b', .ctrl 'k', .ctrl 'a', .ctrl 'y', .char ' ', .enter, .enter]
  [assertEq "Emacs C-n/C-n/C-p navigation" (selected moved) 1,
    assertEq "Emacs M-> jumps to the end" (selected toEnd) 4,
    assertEq "Emacs ESC < jumps to the start" (selected toStartEsc) 0,
    assertEq "Emacs C-c C-t cycles the keyword" (headAt cycled 0) "DOING buy milk [[Groceries]]",
    assertEq "Emacs C-o opens a block above" (headAt added 0) "Emacs block",
    assertEq "Emacs Enter on an empty block ends the edit" (blockCount added) 6,
    assertEq "Emacs ESC ESC keeps the text" (headAt kept 0) "kept",
    assertEq "Emacs C-g cancels the edit" (blockCount cancelled) 5,
    assertEq "Emacs C-k then C-y restores the count" (blockCount killYank) 5,
    assertEq "Emacs M-w then C-y duplicates the block" (blockCount copyYank) 6,
    assertEq "Emacs C-/ undoes the kill" (blockCount undoSlash) 5,
    assertEq "Emacs C-x u undoes the kill" (blockCount undoCxU) 5,
    assertEq "Emacs M-n moves the block down" (headAt reorder 3) milk,
    assertEq "Emacs Tab folds (org-cycle)" (selected folded) 4,
    assertEq "Emacs M-→ indents the subtree" (levels indented) [1, 2, 3, 3, 1],
    assertEq "Emacs C-s searches the graph" (hitTexts searched).length 2,
    assertEq "Emacs C-c a shows the agenda" (hitTexts agenda).length 2,
    assertEq "Emacs C-g closes the result list" (hitTexts (press agenda [.ctrl 'g'])) [],
    assertEq "Emacs C-x C-s saves" (writes saving) [journalPath],
    assertTrue "Emacs C-x C-c quits a clean session" (press em0 [.ctrl 'x', .ctrl 'c']).isHalted,
    assertTrue "Emacs C-x C-c refuses to lose changes"
      !(press em0 [.char ' ', .ctrl 'x', .ctrl 'c']).isHalted,
    assertTrue "Emacs M-x quit! discards changes" (mx (press em0 [.char ' ']) "quit!").isHalted,
    assertEq "Emacs C-c m switches to Helix" (keymapLabel (press em0 [.ctrl 'c', .char 'm']))
      "HELIX",
    assertTrue "Emacs C-x leaves a prefix pending" (sess pending).dialogue.isChordPending,
    assertTrue "Emacs C-g clears the pending prefix"
      !(sess (press pending [.ctrl 'g'])).dialogue.isChordPending,
    assertEq "Emacs M-x helix-mode switches keymap" (keymapLabel (mx em0 "helix-mode")) "HELIX",
    assertEq "Emacs ESC x page opens a page"
      (pageTitle (press (typeText (press em0 [.esc, .char 'x']) "page Lean") [.enter])) "Lean",
    assertEq "Emacs minibuffer M-b/C-k/C-a/C-y reorders words" (headAt minibufEdit 0) "beta alpha"]

private def blockRefSuite : List (IO Bool) :=
  let hx := startRefs .helix
  let followed := press hx [.enter]
  let wentBack := press followed [.ctrl 'o']
  let lost := press hx [.char 'j', .char 'j', .enter]
  let references := press followed [.char 'g', .char 'R']
  let noId := press hx [.char 'j', .char 'g', .char 'R']
  let copied := press hx [.char 'j', .char 'Y']
  let newId := (((sess copied).board.page.get? 1).bind Block.id?).getD ""
  let copiedAgain := press copied [.char 'Y']
  let pasted := press copied [.char 'o', .ctrl 'r', .esc]
  let pastedFollowed := press pasted [.enter]
  let pastedRefs := press pasted [.char 'k', .char 'g', .char 'R']
  let undone := press copied [.char 'u']
  let existing := press followed [.char 'Y']
  let em := startRefs .emacs
  let emPasted :=
    press em [.ctrl 'n', .ctrl 'c', .char 'l', .ctrl 'c', .ctrl 'a', .ctrl 'y', .esc, .esc]
  let emRefs := press emPasted [.ctrl 'p', .ctrl 'c', .char 'r']
  let mixed := press (typeText (press hx [.char 'a']) " [[Ideas]]") [.esc, .enter]
  [assertEq "Enter follows a ((block ref)) to its page" (pageTitle followed) "Ideas",
    assertEq "following a block ref selects the block" (selected followed) 1,
    assertEq "C-o returns from a followed block ref" (pageTitle wentBack) "Dec 3rd, 2026",
    assertEq "a reference to a missing block is reported" (sess lost).notice .refMissing,
    assertEq "a missing block does not leave the page" (pageTitle lost) "Dec 3rd, 2026",
    assertEq "gR lists the blocks referring to the selected block" (hitTexts references)
      [s!"Dec 3rd, 2026 › see (({targetId})) today"],
    assertEq "gR on a block without an id finds nothing" (hitTexts noId) [],
    assertTrue "Y gives the block a UUID" (Uuid.isUuid newId.toList),
    assertEq "Y writes the id as a Logseq property" (bodyAt copied 1)
      [":PROPERTIES:", s!":id: {newId}", ":END:"],
    assertEq "Y puts the reference into the kill ring" (sess copied).killRing.text s!"(({newId}))",
    assertTrue "assigning an id is a change to the file" (isDirty copied),
    assertEq "Y on a block with an id keeps that id" (bodyAt copiedAgain 1) (bodyAt copied 1),
    assertEq "C-r pastes the reference into a new block" (headAt pasted 2) s!"(({newId}))",
    assertEq "the pasted reference leads back to the block" (selected pastedFollowed) 1,
    assertEq "the block now lists its reference" (hitTexts pastedRefs)
      [s!"Dec 3rd, 2026 › (({newId}))"],
    assertEq "u removes the assigned id again" (bodyAt undone 1) [],
    assertEq "Y reuses an id read from the file" (sess existing).killRing.text s!"(({targetId}))",
    assertTrue "copying an existing id changes nothing" !(isDirty existing),
    assertEq "Emacs C-c l then C-y pastes the reference" (headAt emPasted 2)
      ("((" ++ ((((sess emPasted).board.page.get? 1).bind Block.id?).getD "") ++ "))"),
    assertEq "Emacs C-c r lists the references" (hitTexts emRefs).length 1,
    assertEq "a block with a link and a block ref offers both" (hitTexts mixed)
      ["Ideas", "Ideas › TODO target *idea*"],
    assertEq "Command.parse ref" (Command.parse "ref") Command.copyRef,
    assertEq "Command.parse block-refs" (Command.parse "block-refs") Command.blockRefs]

private def feedSuite : List (IO Bool) :=
  let feed := hx0
  let off := press hx0 [.char ' ', .char 'j']
  let atEnd := press feed [.char 'g', .char 'e']
  let crossed := press atEnd [.char 'j']
  let crossedBack := press crossed [.char 'k']
  let pastOldest := press crossed [.char 'j']
  let noFeedEnd := press off [.char 'g', .char 'e', .char 'j']
  let edited := press (press feed [.char 'x', .char 'g', .char 'e']) [.char 'j']
  let folded :=
    press (press feed [.char 'j', .char 'z']) [.char 'g', .char 'e', .char 'j', .char 'k']
  let emptyDay := press feed [.char ']']
  let fromPage := press (cmd off "page Lean") [.char ' ', .char 'j']
  let onPage := cmd feed "page Lean"
  let emCrossed := press em0 [.alt '>', .ctrl 'n']
  let emOff := press em0 [.ctrl 'c', .char 'f']
  [assertTrue "the journal feed is on from the start" (sess feed).feed,
    assertTrue "SPC j turns the feed off" !(sess off).feed,
    assertTrue "SPC j again turns it back on" (sess (press off [.char ' ', .char 'j'])).feed,
    assertEq "the feed lists journals newest first" (sess feed).feedDays
      [⟨2026, 12, 3⟩, ⟨2026, 12, 2⟩],
    assertEq "the feed includes an empty day while it is on the board" (sess emptyDay).feedDays
      [⟨2026, 12, 4⟩, ⟨2026, 12, 3⟩, ⟨2026, 12, 2⟩],
    assertEq "j past the last block enters the older day" (pageTitle crossed) "Dec 2nd, 2026",
    assertEq "entering an older day selects its first block" (selected crossed) 0,
    assertEq "crossing days leaves no trail" (sess crossed).trail [],
    assertEq "k past the first block returns to the newer day" (pageTitle crossedBack)
      "Dec 3rd, 2026",
    assertEq "entering a newer day selects its last block" (selected crossedBack) 4,
    assertEq "j on the oldest day stays there" (pageTitle pastOldest) "Dec 2nd, 2026",
    assertEq "k on today stays there" (pageTitle (press feed [.char 'k'])) "Dec 3rd, 2026",
    assertEq "without the feed, j stays on the day" (pageTitle noFeedEnd) "Dec 3rd, 2026",
    assertEq "unsaved changes survive crossing days" (sess edited).dirtyDocs.size 1,
    assertEq "entering a newer day lands on a visible block" (selected folded) 4,
    assertEq "j on an empty day enters the day below" (pageTitle (press emptyDay [.char 'j']))
      "Dec 3rd, 2026",
    assertEq "turning the feed on from a page goes to today" (pageTitle fromPage) "Dec 3rd, 2026",
    assertTrue "a named page is not part of the feed" (sess onPage).feedDate?.isNone,
    assertEq "Emacs C-n crosses days" (pageTitle emCrossed) "Dec 2nd, 2026",
    assertTrue "Emacs C-c f turns the feed off" !(sess emOff).feed,
    assertEq "Command.parse feed" (Command.parse "feed") Command.feed,
    assertTrue "the calendar is on from the start" (sess hx0).calendar,
    assertTrue "SPC c hides the calendar" !(sess (press hx0 [.char ' ', .char 'c'])).calendar,
    assertTrue "SPC c again shows it"
      (sess (press hx0 [.char ' ', .char 'c', .char ' ', .char 'c'])).calendar,
    assertTrue "Emacs C-c c hides the calendar" !(sess (press em0 [.ctrl 'c', .char 'c'])).calendar,
    assertTrue ":calendar hides the calendar" !(sess (cmd hx0 "calendar")).calendar,
    assertEq "the calendar shows the month of the journal on the board"
      (sess (press hx0 [.char '['])).calendarDay ⟨2026, 12, 2⟩,
    assertEq "the calendar shows today's month on a named page"
      (sess (cmd hx0 "page Lean")).calendarDay today,
    assertEq "a day counts as a journal once something is written on it"
      (sess
          (typeText (press hx0 [.char ']', .char 'o']) "x" |> fun s => press s [.esc])).journalDays
      [⟨2026, 12, 4⟩, ⟨2026, 12, 3⟩, ⟨2026, 12, 2⟩]]

private def machineSuite : List (IO Bool) :=
  let hxHelp := press hx0 [.char '?']
  let hxHelpSwitched := press hxHelp [.tab]
  let hxHelpClosed := press hxHelpSwitched [.esc]
  let emHelp := press em0 [.ctrl 'h']
  let resized := step hx0 (.resized { rows := 35, cols := 110 })
  [assertEq "Keymap.parse? helix" (Keymap.parse? "Helix") (some Keymap.helix),
    assertEq "Keymap.parse? invalid" (Keymap.parse? "vim") none,
    assertTrue "Helix ? opens help" (sess hxHelp).dialogue.isHelp,
    assertTrue "Tab inside help keeps help open" (sess hxHelpSwitched).dialogue.isHelp,
    assertEq "Tab inside help switches keymap" (keymapLabel hxHelpSwitched) "EMACS",
    assertTrue "Esc closes help" (sess hxHelpClosed).dialogue.isBrowsing,
    assertEq "help opens at the top" (sess hxHelp).helpScroll? (some 0),
    assertEq "j scrolls help down a row" (sess (press hxHelp [.char 'j', .down])).helpScroll?
      (some 2),
    assertEq "k does not scroll help above the top" (sess (press hxHelp [.char 'k'])).helpScroll?
      (some 0),
    assertEq "G scrolls help to its last row and no further"
      (sess (press hxHelp [.char 'G', .char 'j'])).helpScroll? (some (Keymap.helix.helpRows - 17)),
    assertEq "g scrolls help back to the top"
      (sess (press hxHelp [.char 'G', .char 'g'])).helpScroll? (some 0),
    assertEq "Tab inside help starts the other reference at the top"
      (sess (press hxHelp [.char 'G', .tab])).helpScroll? (some 0),
    assertEq "help is not scrolled while closed" (sess hx0).helpScroll? none,
    assertTrue "Emacs C-h opens help" (sess emHelp).dialogue.isHelp,
    assertTrue "C-c only closes help" (sess (press emHelp [.ctrl 'c'])).dialogue.isBrowsing,
    assertEq "Space+k switches to Emacs" (keymapLabel (press hx0 [.char ' ', .char 'k'])) "EMACS",
    assertEq ":keymap emacs switches keymap" (keymapLabel (cmd hx0 "keymap emacs")) "EMACS",
    assertEq "resized event updates the viewport" (sess resized).viewport
      { rows := 35, cols := 110 },
    assertTrue "inputClosed halts" (step hx0 .inputClosed).isHalted,
    assertTrue "halted ignores further keys" (press (step hx0 .inputClosed) [.char 'j']).isHalted,
    assertEq "Command.parse :wq" (Command.parse " WQ ") Command.writeQuit,
    assertEq "Command.parse keymap hx" (Command.parse "keymap hx") (Command.useKeymap .helix),
    assertEq "Command.parse keeps argument casing" (Command.parse "PAGE Ship It")
      (Command.page (some "Ship It")),
    assertEq "Command.parse deadline" (Command.parse "deadline 2026-12-24")
      (Command.plan .deadline "2026-12-24"),
    assertEq "Command.parse unknown" (Command.parse "frobnicate") (Command.unknown "frobnicate"),
    assertEq ":add appends a block" (headAt (cmd hx0 "add Ship TUI") 1) "Ship TUI",
    assertEq "insert C-w + C-r re-inserts the word"
      (headAt (press (typeText (press hx0 [.char 'o']) "hello world") [.ctrl 'w', .ctrl 'r', .esc])
        1)
      "hello world",
    assertEq "LineBuffer word kill returns the killed text"
      ((fun (b, killed) => (b.toString, killed)) (LineBuffer.ofString "foo bar").killWordBackward)
      ("foo ", "bar"),
    assertEq "LineBuffer word forward kill and cursor movement"
      ((fun (b, killed) => (b.toString, b.cursor, killed))
        ((LineBuffer.atStart "alpha  beta gamma").moveWordForward.killWordForward))
      ("alpha gamma", 5, "  beta"),
    assertEq "LineBuffer moveHome and moveEnd preserve text"
      (let b := (LineBuffer.ofString "hello world").moveHome.moveRight.insertChar 'X'
       (b.moveEnd.insertChar '!').toString)
      "hXello world!",
    assertEq "LineBuffer insertText respects the limit"
      ((LineBuffer.ofString "abcd").insertText "xyz" 5).toString "abcdx"]

/-- The contexts on their own, with no session, keymap or state machine around them. -/
private def contextSuite : List (IO Bool) :=
  let library := Library.ofFiles sampleFiles
  let groceries := PageId.ofTitle "Groceries"
  let atJournal : PageNavigation := { archive := library, trail := [], here := .journal today }
  let (visited, opened) := Navigation.visit groceries .remembered atJournal
  let (unseen, created) := Navigation.visit (PageId.ofTitle "Nowhere") .unremembered atJournal
  let (same, stayed) := Navigation.visit (.journal today) .remembered atJournal
  let returned := Navigation.back visited
  let edited := library.setPage groceries {}
  let publication : GraphPublication := { archive := edited }
  let saved := publication.acknowledge groceries {}
  [assertEq "Navigation.visit moves to the page" visited.here groceries,
    assertEq "Navigation.visit remembers the page left" visited.trail [.journal today],
    assertEq "Navigation.visit reports an existing page as opened" opened
      (.opened (library.get groceries)),
    assertEq "Navigation.visit reports a missing page as created" created
      (.created { id := PageId.ofTitle "Nowhere" }),
    assertEq "Navigation.visit without remember leaves the trail alone" unseen.trail [],
    assertEq "Navigation.visit to the page shown stays" (same.trail, stayed)
      ([], .stayed (library.get (.journal today))),
    assertEq "Navigation.back returns along the trail"
      (returned.map fun (after, _) => (after.here, after.trail)) (some (.journal today, [])),
    assertTrue "Navigation.back refuses on an empty trail" (Navigation.back atJournal).isNone,
    assertTrue "Publication has no draft for a clean page"
      (Publication.draft? groceries ({ archive := library } : GraphPublication)).isNone,
    assertEq "Publication drafts are the changed pages" (publication.drafts.map (·.id))
      #[groceries],
    assertEq "Publication.draft? is the changed page" ((publication.draft? groceries).map (·.id))
      (some groceries),
    assertTrue "Publication.acknowledge settles the page" saved.drafts.isEmpty,
    assertEq "Inquiry.neighbourDay? finds the older and the newer day"
      (Inquiry.neighbourDay? [today, today.prev.prev] today.prev .earlier,
        Inquiry.neighbourDay? [today, today.prev.prev] today.prev .later)
      (some today.prev.prev, some today),
    assertEq "Library block id index stays consistent across updates and duplicate fallback"
      (let dupFiles :=
        [("pages/First.org", s!"* first\n:PROPERTIES:\n:id: {targetId}\n:END:\n"),
          ("pages/Second.org", s!"* second\n:PROPERTIES:\n:id: {targetId}\n:END:\n")]
       let l0 := Library.ofFiles dupFiles
       let before := (l0.findBlock? targetId).map fun (d, _, b) => (d.id.title, b.headText)
       let l1 := l0.setPage (.named "First") (Org.parse "* first without id\n")
       let afterRemove := (l1.findBlock? targetId).map fun (d, _, b) => (d.id.title, b.headText)
       let l2 :=
        l1.setPage (.named "First")
          (Org.parse s!"* restored\n:PROPERTIES:\n:id: {targetId}\n:END:\n")
       let afterRestore := (l2.findBlock? targetId).map fun (d, _, b) => (d.id.title, b.headText)
       (before, afterRemove, afterRestore))
      (some ("First", "first"), some ("Second", "second"), some ("First", "restored")),
    assertEq "Library dirtyCount tracks edits and saves"
      (let l0 := library
       let l1 := l0.setPage groceries (Org.parse "* changed\n")
       let l2 := l1.markSaved groceries (Org.parse "* changed\n")
       (l0.dirtyCount, l1.dirtyCount, l2.dirtyCount))
      (0, 1, 0)]

/-- State of a scripted, effect-free stand-in for the terminal and the file system. -/
private structure Script where
  signals : List Signal
  presented : Nat := 0
  cleared : Nat := 0
  last : Option Session := none
  written : List (String × String) := []
  stored : List Preferences := []

/-- `Ports` implemented in the `StateM` monad: no IO involved. -/
private def scriptedPorts (viewport : Viewport) : Ports (StateM Script) where
  console :=
    { nextSignal :=
        modifyGet fun script =>
          match script.signals with
          | [] => (.closed, script)
          | signal :: rest => (signal, { script with signals := rest })
      viewport := pure viewport
      present := fun session =>
        modify fun script =>
          { script with
            presented := script.presented + 1, last := some session }
      clear := modify fun script => { script with cleared := script.cleared + 1 } }
  oracle := { today := pure today, entropy := pure 7 }
  vault :=
    { readGraph := pure sampleFiles
      writeFile := fun path text =>
        modifyGet fun script =>
          (none, { script with written := script.written ++ [(path, text)] }) }
  settings :=
    {
      save := fun preferences =>
        modifyGet fun script => (none, { script with stored := script.stored ++ [preferences] }) }

private def runScript (signals : List Signal) : Script :=
  ((Program.run (scriptedPorts { rows := 24, cols := 80 }) .helix).run { signals := signals }).2

private def keys (text : String) : List Signal :=
  text.toList.map fun c => .key (.char c)

private def programSuite : List (IO Bool) :=
  let navigated := runScript [.key (.char 'j'), .idle, .key (.char 'j'), .idle]
  let quit := runScript [.key (.char 'j'), .key (.ctrl 'c'), .key (.char 'j')]
  let resized := runScript [.resized]
  let wrote :=
    runScript (keys "ohi" ++ [.key .esc] ++ keys ":wq" ++ [.key .enter, .key (.char 'j')])
  let themed := runScript (keys ":theme dark" ++ [.key .enter] ++ keys " l")
  [assertEq "Program performs the persist effect each time a setting changes" themed.stored
      [{ theme := .dark }, { language := .korean, theme := .dark }],
    assertEq "Program re-renders only when the state changed" navigated.presented 3,
    assertEq "Program loads the graph and presents the latest session"
      (navigated.last.map fun session => session.board.selected) (some 2),
    assertEq "Program stops reading input after quit" quit.signals.length 1,
    assertEq "Program does not render the halted state" quit.presented 2,
    assertEq "Program clears the screen on resize" resized.cleared 1,
    assertEq "Program performs the write effect with rendered Org text" wrote.written
      [(journalPath,
          "* TODO buy milk [[Groceries]]\n* hi\n" ++ (journalText.splitOn "]]\n").getD 1 "")],
    assertEq "Program halts after :wq succeeded" wrote.signals.length 1]

private def preferencesSuite : List (IO Bool) :=
  let korean := cmd hx0 "lang ko"
  let dark := cmd hx0 "theme dark"
  let failed := step korean (.persisted (some "disk full"))
  [assertEq "the application starts in English with the system theme" (preferences hx0) {},
    assertEq ":lang ko selects Korean and asks for it to be kept"
      (preferences korean, persists korean, (sess korean).notice)
      ({ language := .korean }, [{ language := .korean }], .languageSwitched .korean),
    assertEq ":lang alone switches to the other language and back"
      ((preferences (cmd hx0 "lang")).language, (preferences (cmd korean "lang")).language)
      (.korean, .english),
    assertEq "SPC l switches the language" (preferences (press hx0 [.char ' ', .char 'l'])).language
      .korean,
    assertEq "C-c L switches the language under Emacs"
      (preferences (press em0 [.ctrl 'c', .char 'L'])).language .korean,
    assertEq "M-x language korean spells the language out"
      (preferences (mx em0 "language korean")).language .korean,
    assertEq "an unknown language changes nothing and is reported"
      (preferences (cmd hx0 "lang xx"), persists (cmd hx0 "lang xx"),
        (sess (cmd hx0 "lang xx")).notice)
      ({}, [], .unknownLanguage "xx"),
    assertEq ":theme dark selects the dark theme and asks for it to be kept"
      (preferences dark, persists dark, (sess dark).notice)
      ({ theme := .dark }, [{ theme := .dark }], .themeSwitched .dark),
    assertEq "SPC t goes through the themes: system, light, dark, system"
      ((preferences (press hx0 [.char ' ', .char 't'])).theme,
        (preferences (press hx0 [.char ' ', .char 't', .char ' ', .char 't'])).theme,
        (preferences
            (press hx0 [.char ' ', .char 't', .char ' ', .char 't', .char ' ', .char 't'])).theme)
      (.light, .dark, .system),
    assertEq "C-c T picks the next theme under Emacs"
      (preferences (press em0 [.ctrl 'c', .char 'T'])).theme .light,
    assertEq "an unknown theme changes nothing and is reported"
      (preferences (cmd hx0 "theme neon"), (sess (cmd hx0 "theme neon")).notice)
      ({}, .unknownTheme "neon"),
    assertEq "selecting the setting already in use writes nothing"
      (persists (cmd hx0 "theme system")) [],
    assertEq "both settings are kept together" (persists (cmd korean "theme light")).getLast?
      (some { language := .korean, theme := .light }),
    assertEq "a failure to keep the settings is reported and leaves them in use"
      ((sess failed).notice, preferences failed)
      (.settingsNotSaved "disk full", { language := .korean }),
    assertEq "keeping the settings successfully leaves the notice alone"
      (sess (step korean (.persisted none))).notice (.languageSwitched .korean),
    assertEq "the settings file round-trips every combination"
      ([Language.english, .korean].flatMap fun language =>
        [Theme.system, .light, .dark].map fun theme =>
          let prefs : Preferences := { language, theme }
          Preferences.ofToml prefs.toToml == prefs)
      (List.replicate 6 true),
    assertEq "the settings file is read leniently"
      (Preferences.ofToml
        "# mine\r\n  theme='dark'   # at night\r\nlanguage = ko\nfont = \"big\"\n[other]\ntheme = \"light\"\n")
      { language := .korean, theme := .dark },
    assertEq "values that are not understood leave the defaults"
      (Preferences.ofToml "language = \"tlh\"\ntheme = 7\nnonsense\n") {},
    assertEq "an empty settings file means the defaults" (Preferences.ofToml "") {}]

def suite : List (IO Bool) :=
  preferencesSuite ++ outlineSuite ++ graphSuite ++ savingSuite ++ emacsSuite ++ blockRefSuite ++
    feedSuite ++
    machineSuite ++
    contextSuite ++
    programSuite

end Tests.ApplicationSpec
