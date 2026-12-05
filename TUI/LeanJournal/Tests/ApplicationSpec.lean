import Tests.Harness

/-! Application layer: the pure state machine under both keymaps, plus the port-driven loop. -/

namespace Tests.ApplicationSpec

open JournalApplication JournalDomain

/-- Compile-time proof: the initial session satisfies the cursor invariant for any graph. -/
example (files : List (String × String)) :
    (Session.initial { rows := 24, cols := 80 } .helix today files "g").Valid :=
  Session.initial_valid _ _ _ _ _ _ _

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
    step edited
      (.scanned { files := [(journalPath, "* from disk\n"), ("pages/Lean.org", "* changed\n")] })
  let reloadedClean := step hx0 (.scanned { files := [(journalPath, "* from disk\n")] })
  let reloadedSkipped :=
    step hx0
      (.scanned { files := [(journalPath, "* from disk\n")], skipped := ["pages/Secret.org"] })
  let initialSkipped : AppState :=
    .running
      (Session.initial { rows := 24, cols := 80 } .helix today sampleFiles "test" {}
        JournalPresentation.View.helpExtent ["pages/Broken.org"])
  let editedSkipped :=
    press (typeText (press (cmd initialSkipped "page Broken") [.char 'o']) "draft") [.esc]
  let saveSkipped := cmd editedSkipped "w"
  let saveAllOnlySkipped := cmd editedSkipped "wa"
  let saveAndQuitSkipped := cmd editedSkipped "wq"
  let editedBoth := press (cmd editedSkipped "today") [.char 'x']
  let saveAllMixed := cmd editedBoth "wa"
  let saveAndQuitMixed := cmd editedBoth "wq"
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
      ["changed"],
    assertEq "initial load with skipped files reports the skipped count"
      (sess initialSkipped).notice (.loadedWithSkipped 1),
    assertEq "reload with skipped files reports the skipped count and records them"
      ((sess reloadedSkipped).notice, (sess reloadedSkipped).library.isSkipped (.named "Secret"))
      (.loadedWithSkipped 1, true),
    assertEq ":w refuses to overwrite a skipped page"
      (writes saveSkipped, (sess saveSkipped).notice) ([], .saveBlocked (.named "Broken")),
    assertEq ":wa refuses when only skipped pages are dirty"
      (writes saveAllOnlySkipped, (sess saveAllOnlySkipped).notice)
      ([], .saveBlocked (.named "Broken")),
    assertTrue ":wq refuses to close or halt when a skipped page is dirty"
      (!saveAndQuitSkipped.isHalted &&
        (match saveAndQuitSkipped with
        | .running { notice := .saveBlocked (.named "Broken"), .. } => true
        | _ => false)),
    assertEq ":wa queues only writable pages and warns about skipped ones"
      (writes saveAllMixed, (sess saveAllMixed).notice)
      ([journalPath], .saveBlocked (.named "Broken")),
    assertTrue ":wq refuses to close when both writable and skipped pages are dirty"
      (!saveAndQuitMixed.isHalted &&
        (match saveAndQuitMixed with
        | .running { notice := .saveBlocked (.named "Broken"), outbox := [], .. } => true
        | _ => false))]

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
  [assertTrue "the journal feed is on from the start" ((sess feed).journals == .feed),
    assertTrue "SPC j turns the feed off" ((sess off).journals == .single),
    assertTrue "SPC j again turns it back on"
      ((sess (press off [.char ' ', .char 'j'])).journals == .feed),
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
    assertTrue "Emacs C-c f turns the feed off" ((sess emOff).journals == .single),
    assertEq "Command.parse feed" (Command.parse "feed") Command.feed,
    assertTrue "the calendar is on from the start" ((sess hx0).calendar == .shown),
    assertTrue "SPC c hides the calendar"
      ((sess (press hx0 [.char ' ', .char 'c'])).calendar == .hidden),
    assertTrue "SPC c again shows it"
      ((sess (press hx0 [.char ' ', .char 'c', .char ' ', .char 'c'])).calendar == .shown),
    assertTrue "Emacs C-c c hides the calendar"
      ((sess (press em0 [.ctrl 'c', .char 'c'])).calendar == .hidden),
    assertTrue ":calendar hides the calendar" ((sess (cmd hx0 "calendar")).calendar == .hidden),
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
      (sess (press hxHelp [.char 'G', .char 'j'])).helpScroll?
      (some (JournalPresentation.View.helpExtent.rows .helix - 17)),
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
    { readGraph := pure { files := sampleFiles }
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
  let ports := scriptedPorts { rows := 30, cols := 100 }
  let page := Org.parse journalText
  let started := ((Program.start ports .emacs "notes" { theme := .dark }).run { signals := [] }).1
  let looped (display : Program.Display) : Script :=
    ((Program.loop ports (.running started) display).run { signals := [] }).2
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
    assertEq "Program halts after :wq succeeded" wrote.signals.length 1,
    assertEq "Program.perform writes the page as Org text"
      (let (event, script) :=
        (Program.perform ports (.write (.journal today) page)).run { signals := [] }
       (event, script.written))
      (.written (.journal today) page none, [(journalPath, journalText)]),
    assertEq "Program.perform reads the graph again"
      ((Program.perform ports .rescan).run { signals := [] }).1 (.scanned { files := sampleFiles }),
    assertEq "Program.perform stores the settings"
      (let (event, script) :=
        (Program.perform ports (.persist { theme := .dark })).run { signals := [] }
       (event, script.stored))
      (.persisted none, [{ theme := .dark }]),
    assertEq "Program.start asks the ports for viewport, day, graph and entropy"
      (started.viewport, started.today, started.seed, blockCount (.running started))
      ({ rows := 30, cols := 100 }, today, 7, 5),
    assertEq "Program.start takes keymap, graph name and settings as given"
      (started.keymap, started.graph, started.preferences) (.emacs, "notes", { theme := .dark }),
    assertEq "Program.loop presents a stale display before reading" (looped .stale).presented 1,
    assertEq "Program.loop does not present a current display" (looped .current).presented 0,
    assertEq "Program.loop on the halted state reads nothing"
      (((Program.loop ports .halted).run { signals := [.idle] }).2.signals.length) 1]

/-- `ab|cd`: a draft with the cursor in the middle. -/
private def midDraft : LineBuffer :=
  (LineBuffer.ofString "abcd").moveLeft.moveLeft

private def lineBufferSuite : List (IO Bool) :=
  let words := LineBuffer.ofString "foo bar_1  "
  [assertEq "LineBuffer.before is the text left of the cursor"
      (midDraft.before, (LineBuffer.atStart "ab").before) (['a', 'b'], []),
    assertEq "LineBuffer.moveLeft steps over one character" (midDraft.cursor, midDraft.toString)
      (2, "abcd"),
    assertEq "LineBuffer.moveLeft stops at the start" (LineBuffer.atStart "ab").moveLeft
      (LineBuffer.atStart "ab"),
    assertEq "LineBuffer.deleteBackward removes the character before the cursor"
      (midDraft.deleteBackward.toString, midDraft.deleteBackward.cursor) ("acd", 1),
    assertEq "LineBuffer.deleteBackward at the start does nothing"
      (LineBuffer.atStart "ab").deleteBackward (LineBuffer.atStart "ab"),
    assertEq "LineBuffer.deleteForward removes the character under the cursor"
      (midDraft.deleteForward.toString, midDraft.deleteForward.cursor) ("abd", 2),
    assertEq "LineBuffer.deleteForward at the end does nothing"
      (LineBuffer.ofString "ab").deleteForward (LineBuffer.ofString "ab"),
    assertEq "LineBuffer.moveWordBackward skips separators, then one word"
      (words.moveWordBackward.cursor, words.moveWordBackward.toString) (4, "foo bar_1  "),
    assertEq "LineBuffer.moveWordBackward twice reaches the first word"
      words.moveWordBackward.moveWordBackward.cursor 0,
    assertEq "LineBuffer.moveWordBackward at the start does nothing"
      (LineBuffer.atStart "ab").moveWordBackward (LineBuffer.atStart "ab"),
    assertEq "LineBuffer.killToEnd cuts what follows the cursor" midDraft.killToEnd
      (LineBuffer.ofString "ab", "cd"),
    assertEq "LineBuffer.killToStart cuts what precedes the cursor" midDraft.killToStart
      (LineBuffer.atStart "cd", "ab")]

private def journalPage : Page :=
  Org.parse journalText

private def boardAt (selected : Nat) : Board :=
  { page := journalPage, selected := selected }

private def boardHeads (board : Board) : List String :=
  board.page.blocks.toList.map Block.headText

private def boardLevels (board : Board) : List Nat :=
  board.page.blocks.toList.map (·.level)

private def boardSuite : List (IO Bool) :=
  let foldedPage := (journalPage.toggleFold 1).getD journalPage
  let folded (selected : Nat) : Board := { page := foldedPage, selected := selected }
  let nested : Page := (Org.parse "* a\n** b\n")
  [assertEq "Board.focused? is the block under the cursor" ((boardAt 1).focused?.map Block.headText)
      (some "Study Lean #lean"),
    assertEq "Board.focused? past the end" (boardAt 9).focused? none,
    assertEq "Board.moveBy steps down and up"
      (((boardAt 1).moveBy .down 2).selected, ((boardAt 3).moveBy .up 2).selected) (3, 1),
    assertEq "Board.moveBy stops at the ends"
      (((boardAt 1).moveBy .down 10).selected, ((boardAt 3).moveBy .up 10).selected) (4, 0),
    assertEq "Board.moveBy by nothing stays"
      (((boardAt 2).moveBy .down 0).selected, ((boardAt 2).moveBy .up 0).selected) (2, 2),
    assertEq "Board.moveBy passes over folded blocks"
      (((folded 1).moveBy .down 1).selected, ((folded 4).moveBy .up 1).selected) (4, 1),
    assertEq "Board.moveBy from a hidden block counts from the top"
      (((folded 2).moveBy .down 1).selected, ((folded 2).moveBy .down 9).selected,
        ((folded 2).moveBy .up 1).selected)
      (1, 4, 0),
    assertEq "Board.moveBy on an empty page" (({ selected := 3 } : Board).moveBy .down 1)
      { selected := 3 },
    assertEq "Board.selectFirst" (boardAt 3).selectFirst.selected 0,
    assertEq "Board.selectLast" (boardAt 0).selectLast.selected 4,
    assertEq "Board.selectLast stops on the block the last one is folded into"
      ({ page := (nested.toggleFold 0).getD nested } : Board).selectLast.selected 0,
    assertEq "Board.selectLast on an empty page" ({} : Board).selectLast.selected 0]

private def historySuite : List (IO Bool) :=
  let history : History Nat := { undo := [1], redo := [9] }
  let full := (List.range 60).foldl History.record ({} : History Nat)
  [assertEq "History.record pushes and drops the redo branch" (history.record 2)
      { undo := [2, 1], redo := [] },
    assertEq "History.record keeps the newest snapshots only" (full.undo.length, full.undo.head?)
      (History.capacity, some 59),
    assertEq "History.back restores the last snapshot" (history.back 2)
      (some (1, { undo := [], redo := [2, 9] })),
    assertEq "History.back with nothing to undo" (({} : History Nat).back 2) none,
    assertEq "History.forward restores what was undone" (history.forward 2)
      (some (9, { undo := [2, 1], redo := [] })),
    assertEq "History.forward with nothing to redo" (({} : History Nat).forward 2) none,
    assertEq "History.forward undoes History.back"
      ((history.back 2).bind fun (restored, after) => after.forward restored) (some (2, history))]

private def librarySuite : List (IO Bool) :=
  let library := Library.ofFiles sampleFiles ["pages/Unreadable.org", "journals/bad.org"]
  let groceries := PageId.ofTitle "Groceries"
  let lean := PageId.ofTitle "Lean"
  let changed := Org.parse "* changed\n"
  let edited := library.setPage groceries changed
  let refreshed :=
    edited.refresh [("pages/Groceries.org", "* on disk\n"), ("pages/New.org", "* new\n")]
      ["pages/StillBad.org"]
  let orphaned := edited.refresh []
  let refs := Library.ofFiles refFiles
  [assertEq "Library.find? finds a page" ((library.find? groceries).map (·.id)) (some groceries),
    assertEq "Library.find? ignores the case of the name"
      ((library.find? (.named "groceries")).map (·.id)) (some groceries),
    assertEq "Library.find? of a missing page" (library.find? (.named "Nowhere")) none,
    assertEq "Library.find? of a file outside the layout" (library.find? (.named "ignored")) none,
    assertEq "Library.refText? is the heading without markup" (refs.refText? targetId)
      (some "TODO target idea"),
    assertEq "Library.refText? ignores the case of the id" (refs.refText? targetId.toUpper)
      (some "TODO target idea"),
    assertEq "Library.refText? of an unknown id"
      (refs.refText? "00000000-0000-4000-8000-000000000000") none,
    assertEq "Library.dirtyDocs of a graph as read" library.dirtyDocs #[],
    assertEq "Library.dirtyDocs are the edited pages" (edited.dirtyDocs.map (·.id)) #[groceries],
    assertEq "Library.refresh keeps unsaved content next to the new file content"
      ((refreshed.get groceries).page, (refreshed.get groceries).disk)
      (changed, Org.parse "* on disk\n"),
    assertEq "Library.refresh reads new files and forgets removed ones"
      ((refreshed.find? (.named "New")).map (·.page), refreshed.find? lean)
      (some (Org.parse "* new\n"), none),
    assertEq "Library.refresh still counts the unsaved page" refreshed.dirtyCount 1,
    assertEq "Library.refresh keeps an unsaved page whose file is gone"
      ((orphaned.get groceries).page, orphaned.dirtyCount, orphaned.docs.size) (changed, 1, 1),
    assertEq "Library.isSkipped tracks skipped pages case-insensitively and survives setPage"
      (library.isSkipped (.named "unreadable"), library.isSkipped groceries,
        (library.setPage (.named "unreadable") changed).isSkipped (.named "Unreadable"),
        refreshed.isSkipped (.named "StillBad"))
      (true, false, true, true),
    assertTrue "Page.identical: equal pages" (Page.identical journalPage (Org.parse journalText)),
    assertTrue "Page.identical: a block differs"
      !(Page.identical journalPage (journalPage.modify 4 (·.cycleMarker))),
    assertTrue "Page.identical: the preamble differs"
      !(Page.identical journalPage { journalPage with preamble := ["#+TITLE: x"] }),
    assertTrue "Page.identical: a block more" !(Page.identical {} changed),
    assertEq "Document.isPresent: in memory, on disk, or neither"
      ([({ id := lean, page := changed } : Document), { id := lean, disk := changed },
            { id := lean }].map
        (·.isPresent))
      [true, true, false]]

private def resultsSuite : List (IO Bool) :=
  let hit (name : String) : Hit := { page := .named name, label := .page }
  let two : Results := { listing := .pages, hits := #[hit "a", hit "b"] }
  let none' : Results := { listing := .pages }
  [assertEq "Results.normalize clamps the cursor"
      (({ two with selected := 9 } : Results).normalize.selected) 1,
    assertEq "Results.normalize on an empty list"
      (({ none' with selected := 9 } : Results).normalize.selected) 0,
    assertEq "Results.move moves the cursor" ((two.move (· + 1)).selected) 1,
    assertEq "Results.move stops at the last hit" (((two.move (· + 1)).move (· + 1)).selected) 1,
    assertEq "Results.move stops at the first hit" ((two.move (· - 1)).selected) 0,
    assertEq "Results.focused? is the hit under the cursor"
      (({ two with selected := 1 } : Results).focused?.map (·.page)) (some (.named "b")),
    assertEq "Results.focused? on an empty list" none'.focused? none,
    assertEq "Lens.normalize clamps a result list"
      (Lens.normalize (.results { two with selected := 9 })) (.results { two with selected := 1 }),
    assertEq "Lens.normalize leaves the outline" (Lens.normalize .outline) .outline,
    assertEq "Footer.chromeRows: a prompt takes two more rows"
      (Footer.prompt.chromeRows - Footer.bar.chromeRows) 2,
    assertEq "Viewport.bodySlots is what the chrome leaves"
      (({ rows := 24 } : Viewport).bodySlots .bar, ({ rows := 24 } : Viewport).bodySlots .prompt)
      (17, 15),
    assertEq "Viewport.bodySlots of a terminal smaller than the chrome"
      (({ rows := 5 } : Viewport).bodySlots .bar) 0]

private def settingsSuite : List (IO Bool) :=
  let languages : List Language := [.english, .korean]
  let themes : List Theme := [.system, .light, .dark]
  [assertEq "CalendarPane.toggle" ([CalendarPane.shown, .hidden].map CalendarPane.toggle)
      [.hidden, .shown],
    assertEq "Keymap.toggle" ([Keymap.helix, .emacs].map Keymap.toggle) [.emacs, .helix],
    assertEq "Language.toggle" (languages.map Language.toggle) [.korean, .english],
    assertEq "Language.code" (languages.map Language.code) ["en", "ko"],
    assertEq "Language.label is in the language itself" (languages.map Language.label)
      ["English", "한국어"],
    assertEq "Language.parse? reads every code back" (languages.map fun l => Language.parse? l.code)
      (languages.map some),
    assertEq "Language.parse? reads names, trimmed and in any case"
      ([" KO ", "English", "한글", "kr", "영어"].map Language.parse?)
      [some .korean, some .english, some .korean, some .korean, some .english],
    assertEq "Language.parse? of something else" (["", "fr"].map Language.parse?) [none, none],
    assertEq "Theme.name" (themes.map Theme.name) ["system", "light", "dark"],
    assertEq "Theme.next goes round" (themes.map Theme.next) [.light, .dark, .system],
    assertEq "Theme.parse? reads every name back" (themes.map fun t => Theme.parse? t.name)
      (themes.map some),
    assertEq "Theme.parse? reads other spellings"
      ([" Dark ", "auto", "default", "라이트", "다크", "시스템"].map Theme.parse?)
      [some .dark, some .system, some .system, some .light, some .dark, some .system],
    assertEq "Theme.parse? of something else" (["", "blue"].map Theme.parse?) [none, none]]

private def dialogueSuite : List (IO Bool) :=
  let command : Prompt := { purpose := .command }
  let inline : Prompt := { purpose := .block {} .fresh }
  let hxPrompt := Dialogue.prompting .helix command
  let emPrompt := Dialogue.prompting .emacs command
  [assertEq "Prompt.isInline: a block is edited in place" (inline.isInline, command.isInline)
      (true, false),
    assertEq "Dialogue.keymap"
      ((Dialogue.browsing .helix).keymap, (Dialogue.browsing .emacs).keymap) (.helix, .emacs),
    assertEq "Dialogue.prompting opens the keymap's own prompt state" (hxPrompt, emPrompt)
      (.helix (.prompt command), .emacs (.minibuffer command .idle)),
    assertEq "Dialogue.prompt? is the open prompt" (hxPrompt.prompt?, emPrompt.prompt?)
      (some command, some command),
    assertEq "Dialogue.prompt? while browsing" (Dialogue.browsing .helix).prompt? none,
    assertEq "Dialogue.helping opens the keymap's help state"
      (Dialogue.helping .helix, Dialogue.helping .emacs 3) (.helix (.help 0), .emacs (.help 3)),
    assertEq "Dialogue.helpScroll? is how far help is scrolled"
      ((Dialogue.helping .helix 2).helpScroll?, (Dialogue.helping .emacs 3).helpScroll?)
      (some 2, some 3),
    assertEq "Dialogue.helpScroll? outside help" (hxPrompt.helpScroll?) none,
    assertEq "Dialogue.withKeymap keeps help open, back at its top"
      ((Dialogue.helping .helix 5).withKeymap .emacs) (Dialogue.helping .emacs 0),
    assertEq "Dialogue.withKeymap leaves a prompt for browsing" (hxPrompt.withKeymap .emacs)
      (Dialogue.browsing .emacs),
    assertEq "Dialogue.withKeymap drops a pending key"
      ((Dialogue.helix (.normal .goto)).withKeymap .helix) (Dialogue.browsing .helix)]

private def outlinerSuite : List (IO Bool) :=
  let empty : Board := {}
  let extra : Array Block := #[{ title := "x" }]
  let folded := Outliner.foldFocused (boardAt 1)
  [assertEq "Outliner.focused? is the block under the cursor"
      ((Outliner.focused? (boardAt 1)).map Block.headText) (some "Study Lean #lean"),
    assertEq "Outliner.focused? of an empty outline" (Outliner.focused? empty) none,
    assertEq "Outliner.amend rewrites the focused block and returns it"
      ((Outliner.amend Block.cycleMarker (boardAt 1)).map fun (block, board) =>
        (block.marker, boardHeads board, board.selected))
      (some (some .todo, [milk, "TODO Study Lean #lean", "DONE first proof", "notes", "last"], 1)),
    assertTrue "Outliner.amend of an empty outline" (Outliner.amend Block.cycleMarker empty).isNone,
    assertEq "Outliner.copyFocused takes the block with its descendants"
      ((Outliner.copyFocused (boardAt 1)).map fun blocks => blocks.toList.map Block.headText)
      (some ["Study Lean #lean", "DONE first proof", "notes"]),
    assertEq "Outliner.copyFocused of an empty outline" (Outliner.copyFocused empty) none,
    assertEq "Outliner.removeFocused takes the subtree out"
      ((Outliner.removeFocused (boardAt 1)).map fun (blocks, board) =>
        (blocks.size, boardHeads board, board.selected))
      (some (3, [milk, "last"], 1)),
    assertTrue "Outliner.removeFocused of an empty outline" (Outliner.removeFocused empty).isNone,
    assertEq "Outliner.insertNear before the focus"
      (let board := Outliner.insertNear .before extra (boardAt 1)
       (boardHeads board, board.selected))
      ([milk, "x", "Study Lean #lean", "DONE first proof", "notes", "last"], 1),
    assertEq "Outliner.insertNear after the focused subtree"
      (let board := Outliner.insertNear .after extra (boardAt 1)
       (boardHeads board, board.selected))
      ([milk, "Study Lean #lean", "DONE first proof", "notes", "x", "last"], 4),
    assertEq "Outliner.raiseFocused swaps with the sibling above"
      ((Outliner.raiseFocused (boardAt 1)).map fun board => (boardHeads board, board.selected))
      (some (["Study Lean #lean", "DONE first proof", "notes", milk, "last"], 0)),
    assertEq "Outliner.raiseFocused at the top" (Outliner.raiseFocused (boardAt 0)) none,
    assertEq "Outliner.lowerFocused swaps with the sibling's subtree below"
      ((Outliner.lowerFocused (boardAt 0)).map fun board => (boardHeads board, board.selected))
      (some (["Study Lean #lean", "DONE first proof", "notes", milk, "last"], 3)),
    assertEq "Outliner.lowerFocused at the bottom" (Outliner.lowerFocused (boardAt 4)) none,
    assertEq "Outliner.indentFocused takes the subtree one level down"
      ((Outliner.indentFocused (boardAt 1)).map boardLevels) (some [1, 2, 3, 3, 1]),
    assertEq "Outliner.indentFocused without a sibling above" (Outliner.indentFocused (boardAt 0))
      none,
    assertEq "Outliner.outdentFocused takes the block one level up"
      ((Outliner.outdentFocused (boardAt 2)).map boardLevels) (some [1, 1, 1, 2, 1]),
    assertEq "Outliner.outdentFocused on the first level" (Outliner.outdentFocused (boardAt 0))
      none,
    assertEq "Outliner.foldFocused folds" (folded.map (·.1)) (some true),
    assertEq "Outliner.foldFocused unfolds again"
      (folded.bind fun (_, board) => Outliner.foldFocused board) (some (false, boardAt 1)),
    assertTrue "Outliner.foldFocused without children" (Outliner.foldFocused (boardAt 0)).isNone]

private def curationAt (selected : Nat) : BlockCuration :=
  { outline := boardAt selected, timeline := {}, register := none }

private def curationSuite : List (IO Bool) :=
  let study := "Study Lean #lean"
  let at1 := curationAt 1
  let nowhere : BlockCuration := { outline := {}, timeline := {}, register := none }
  let (cycled, cycleReport) := at1.cycle
  let (kept, keepReport) := at1.delete .keep
  let (dropped, dropReport) := at1.delete .discard
  let (yanked, yankReport) := at1.yank
  let (pasted, pasteReport) := yanked.paste .after
  let (pastedBefore, _) := yanked.paste .before
  let (appended, appendReport) := at1.append "TODO x"
  let (raised, raiseReport) := at1.moveUp
  let (lowered, lowerReport) := (curationAt 0).moveDown
  let (indented, indentReport) := at1.indent
  let (outdented, outdentReport) := (curationAt 2).outdent
  let (folded, foldReport) := at1.fold
  let (unfolded, unfoldReport) := folded.fold
  let (planned, planReport) := at1.plan .scheduled (some today)
  let (identified, identifyReport) := at1.identify targetId
  let (adopted, adoptReport) := at1.adopt (boardAt 3) (boardAt 4) (.updated "last")
  let (undone, undoReport) := cycled.undo
  let (redone, redoReport) := undone.redo
  let untouched (result : BlockCuration × Report) (before : BlockCuration) : Bool :=
    result.1 == before
  [assertEq "Curation.cycle reports the new keyword" cycleReport
      (.marked s!"TODO {study}" (some .todo)),
    assertEq "Curation.cycle checkpoints the outline it changed" cycled.timeline.undo [boardAt 1],
    assertEq "Curation.cycle with nothing selected" nowhere.cycle (nowhere, .nothingSelected),
    assertEq "Curation.delete reports the subtree" keepReport (.deleted study 3 .keep),
    assertEq "Curation.delete keeps the subtree in the register"
      (boardHeads kept.outline, kept.register.map (·.size), kept.timeline.undo.length)
      ([milk, "last"], some 3, 1),
    assertEq "Curation.delete can discard instead" (dropReport, dropped.register, dropped.outline)
      (.deleted study 3 .discard, none, kept.outline),
    assertEq "Curation.delete with nothing selected" (nowhere.delete .keep)
      (nowhere, .nothingSelected),
    assertEq "Curation.yank fills the register and leaves the outline"
      (yankReport, yanked.register.map (·.size), yanked.outline, yanked.timeline.undo)
      (.yanked study 3, some 3, boardAt 1, []),
    assertEq "Curation.yank with nothing selected" nowhere.yank (nowhere, .nothingSelected),
    assertEq "Curation.paste puts the register after the focused subtree"
      (pasteReport, boardHeads pasted.outline, pasted.outline.selected)
      (.pasted 3,
        [milk, study, "DONE first proof", "notes", study, "DONE first proof", "notes", "last"], 4),
    assertEq "Curation.paste before the focus" pastedBefore.outline.selected 1,
    assertEq "Curation.paste with an empty register" (at1.paste .after) (at1, .registerEmpty),
    assertEq "Curation.append adds a block after the subtree and focuses it"
      (appendReport, boardHeads appended.outline, appended.outline.selected,
        appended.outline.focused?.bind (·.marker))
      (.added "TODO x", [milk, study, "DONE first proof", "notes", "TODO x", "last"], 4,
        some .todo),
    assertEq "Curation.append to an empty outline" (boardHeads (nowhere.append "first").1.outline)
      ["first"],
    assertEq "Curation.moveUp" (raiseReport, raised.outline.selected, raised.timeline.undo.length)
      (.movedUp study, 0, 1),
    assertEq "Curation.moveUp at the top" (curationAt 0).moveUp (curationAt 0, .alreadyAtTop),
    assertEq "Curation.moveUp with nothing selected" nowhere.moveUp (nowhere, .nothingSelected),
    assertEq "Curation.moveDown" (lowerReport, lowered.outline.selected) (.movedDown milk, 3),
    assertEq "Curation.moveDown at the bottom" (curationAt 4).moveDown
      (curationAt 4, .alreadyAtBottom),
    assertEq "Curation.indent" (indentReport, boardLevels indented.outline)
      (.indented study, [1, 2, 3, 3, 1]),
    assertEq "Curation.indent refused" (curationAt 0).indent (curationAt 0, .cannotIndent),
    assertEq "Curation.outdent" (outdentReport, boardLevels outdented.outline)
      (.outdented "DONE first proof", [1, 1, 1, 2, 1]),
    assertEq "Curation.outdent refused" (curationAt 0).outdent (curationAt 0, .cannotOutdent),
    assertEq "Curation.fold folds, then unfolds" (foldReport, unfoldReport, unfolded.outline)
      (.folded study, .unfolded study, boardAt 1),
    assertEq "Curation.fold without children" (curationAt 0).fold (curationAt 0, .nothingToFold),
    assertEq "Curation.fold with nothing selected" nowhere.fold (nowhere, .nothingSelected),
    assertEq "Curation.plan stamps the block"
      (planReport, planned.outline.focused?.bind (·.planned? .scheduled))
      (.planned .scheduled (some today), some today),
    assertTrue "Curation.plan with nothing selected"
      (untouched (nowhere.plan .deadline none) nowhere),
    assertEq "Curation.identify gives the block an id"
      (identifyReport, identified.outline.focused?.bind Block.id?)
      (.identified study, some targetId),
    assertEq "Curation.identify with nothing selected" (nowhere.identify targetId)
      (nowhere, .nothingSelected),
    assertEq "Curation.adopt takes the outline and checkpoints the origin"
      (adoptReport, adopted.outline, adopted.timeline.undo)
      (.updated "last", boardAt 4, [boardAt 3]),
    assertEq "Curation.undo goes back" (undoReport, undone.outline) (.undone, boardAt 1),
    assertEq "Curation.undo with no history" at1.undo (at1, .nothingToUndo),
    assertEq "Curation.redo goes forward again" (redoReport, redone.outline)
      (.redone, cycled.outline),
    assertEq "Curation.redo with nothing undone" cycled.redo (cycled, .nothingToRedo)]

private def compositionSuite : List (IO Bool) :=
  let fresh : TextComposition := { draft := midDraft, killRing := {} }
  let killed := fresh.kill LineBuffer.killToEnd
  let killedAgain := killed.kill LineBuffer.killToEnd
  [assertEq "Composition.edit applies a cursor movement" (fresh.edit LineBuffer.moveHome)
      { draft := LineBuffer.atStart "abcd", killRing := {} },
    assertEq "Composition.kill moves the cut text to the kill ring" killed
      { draft := LineBuffer.ofString "ab", killRing := { text := "cd" } },
    assertEq "Composition.kill of nothing keeps the kill ring" killedAgain killed,
    assertEq "Composition.yank inserts the killed text" ((killed.yank 10).draft.toString) "abcd",
    assertEq "Composition.yank stops at the limit" ((killed.yank 3).draft.toString) "abc",
    assertEq "Composition.yank with an empty kill ring" (fresh.yank 10) fresh,
    assertEq "Composition.type inserts at the cursor" ((fresh.type 5 'x').map (·.draft.toString))
      (some "abxcd"),
    assertTrue "Composition.type refuses a full draft" (fresh.type 4 'x').isNone]

private def inquirySuite : List (IO Bool) :=
  let library := Library.ofFiles sampleFiles
  let refs := Library.ofFiles refFiles
  let groceries := PageId.ofTitle "Groceries"
  let yesterday : PageId := .journal today.prev
  let places (results : Results) : List (PageId × Option Nat) :=
    results.hits.toList.map fun hit => (hit.page, hit.block)
  let labels (results : Results) : List HitLabel := results.hits.toList.map (·.label)
  let linking : Block :=
    { title := s!"[[Groceries]] and (({targetId}))",
      body := ["#lean ((00000000-0000-4000-8000-000000000000))"] }
  [assertEq "Inquiry.journalDays lists the journals, newest first" (Inquiry.journalDays library [])
      [today, today.prev],
    assertEq "Inquiry.journalDays merges further days in, once each"
      (Inquiry.journalDays library [today.prev.prev, today.next, today, today.next])
      [today.next, today, today.prev, today.prev.prev],
    assertEq "Inquiry.journalDays handles 30,000 extra dates without stack overflow"
      (let manyDates : List Date :=
        (List.range 30000).map fun i => ⟨2000 + i / 336, (i % 336) / 28 + 1, (i % 28) + 1⟩
       let days := Inquiry.journalDays library (today :: manyDates)
       (days.length, days.head?, days.getLast?))
      (30000, some ⟨2089, 4, 12⟩, some ⟨2000, 1, 1⟩),
    assertEq "Inquiry.pages lists journals, then pages by name"
      ((Inquiry.pages library).listing, places (Inquiry.pages library))
      (.pages,
        [(.journal today, none), (yesterday, none), (groceries, none), (.named "Lean", none)]),
    assertEq "Inquiry.pages marks unsaved pages"
      (labels (Inquiry.pages (library.setPage groceries {})))
      [.entry false, .entry false, .entry true, .entry false],
    assertEq "Inquiry.search finds page titles first, then blocks, ignoring case"
      (places (Inquiry.search library "LEAN")) [(.named "Lean", none), (.journal today, some 1)],
    assertEq "Inquiry.search labels a block by its heading"
      (labels (Inquiry.search library "first p")) [.block "DONE first proof"],
    assertEq "Inquiry.search reads the workflow keyword and body lines"
      (places (Inquiry.search library "todo buy"), places (Inquiry.search library "body line"))
      ([(.journal today, some 0)], [(.journal today, some 3)]),
    assertEq "Inquiry.search across lines" (places (Inquiry.search library "notes\nbody"))
      [(.journal today, some 3)],
    assertEq "Inquiry.search finds nothing"
      ((Inquiry.search library "zebra").listing, (Inquiry.search library "zebra").hits)
      (.search "zebra", #[]),
    assertEq "Inquiry.backlinks finds the blocks that link to a page"
      ((Inquiry.backlinks library groceries).listing, places (Inquiry.backlinks library groceries))
      (.backlinks groceries, [(.journal today, some 0), (yesterday, some 0)]),
    assertEq "Inquiry.backlinks follows tags, ignoring case"
      (places (Inquiry.backlinks library (.named "LEAN"))) [(.journal today, some 1)],
    assertEq "Inquiry.backlinks to a journal go by its title"
      (places
        (Inquiry.backlinks (library.setPage groceries (Org.parse "* see [[Dec 3rd, 2026]]\n"))
          (.journal today)))
      [(groceries, some 0)],
    assertEq "Inquiry.backlinks: a mention is not a link"
      (places (Inquiry.backlinks library (.named "milk"))) [],
    assertEq "Inquiry.agenda lists open tasks, dated ones first"
      ((Inquiry.agenda library today).listing, places (Inquiry.agenda library today))
      (.agenda, [(yesterday, some 0), (.journal today, some 0)]),
    assertEq "Inquiry.agenda marks what is overdue" (labels (Inquiry.agenda library today))
      [.task (some (.deadline, ⟨2026, 12, 1⟩)) true "WAITING reply about [[Groceries]]",
        .task none false milk],
    assertEq "Inquiry.agenda: due today is not overdue"
      (labels (Inquiry.agenda library ⟨2026, 12, 1⟩)).head?
      (some (.task (some (.deadline, ⟨2026, 12, 1⟩)) false "WAITING reply about [[Groceries]]")),
    assertEq "Inquiry.blockRefs finds the blocks that refer to a block"
      ((Inquiry.blockRefs refs targetId.toUpper).listing,
        places (Inquiry.blockRefs refs targetId.toUpper))
      (.blockRefs, [(.journal today, some 0)]),
    assertEq "Inquiry.blockRefs of something that is no id" (Inquiry.blockRefs refs "word").hits
      #[],
    assertEq "Inquiry.links lists linked pages, then the referred blocks that exist"
      ((Inquiry.links refs linking).listing, (Inquiry.links refs linking).hits.toList)
      (.links,
        [{ page := groceries, label := .link "Groceries" },
          { page := .named "lean", label := .link "lean" },
          { page := .named "Ideas", block := some 1, label := .block "TODO target *idea*" }]),
    assertEq "Inquiry.links of a block without links" (Inquiry.links refs { title := "plain" }).hits
      #[]]

private def sessionSuite : List (IO Bool) :=
  let session := sess hx0
  let emacs := sess em0
  let command : Prompt := { purpose := .command, draft := midDraft }
  let inline : Prompt := { purpose := .block {} .existing }
  let results : Results := { listing := .pages }
  let single := { session with journals := .single }
  let cleared := { session with board := {} }
  let tall := { session with helpExtent := { helix := 40, emacs := 10 } }
  let small := { session with viewport := { rows := 3, cols := 80 } }
  let composed := session.compose command (Composition.kill LineBuffer.killToEnd)
  let curated := session.curate Curation.cycle
  [assertEq "Session.say sets the notice" (session.say .helpShown).notice .helpShown,
    assertEq "Session.enter moves the dialogue" (session.enter (.helping .helix 3)).dialogue
      (.helping .helix 3),
    assertEq "Session.browse returns to the keymap's resting state"
      ((session.enter (.helping .helix 3)).browse.dialogue,
        (emacs.enter (.prompting .emacs command)).browse.dialogue)
      (.browsing .helix, .browsing .emacs),
    assertEq "Session.closeLens shows the outline again"
      ({ session with lens := .results results }.closeLens.lens) .outline,
    assertEq "Session.request queues effects in order"
      ((session.request .rescan).request (.persist {})).outbox [.rescan, .persist {}],
    assertEq "Session.moveSelection changes the board"
      (session.moveSelection (·.moveBy .down 2)).board (boardAt 2),
    assertEq "Session.selectAt puts the cursor on a block" (session.selectAt 3).board.selected 3,
    assertEq "Session.inputLimit depends on what is typed"
      (Session.inputLimit inline, Session.inputLimit command)
      (Session.blockLimit, Session.commandLimit),
    assertEq "Session.browseSlots is the outline's share of the terminal"
      (session.browseSlots, small.browseSlots) (17, 0),
    assertEq "Session.pageStep is a screenful, at least one row" (session.pageStep, small.pageStep)
      (17, 1),
    assertEq "Session.halfPageStep is half of it, at least one row"
      (session.halfPageStep, small.halfPageStep) (8, 1),
    assertEq "Session.helpScrollLimit is what does not fit, per keymap"
      (tall.helpScrollLimit, (tall.enter (.browsing .emacs)).helpScrollLimit) (23, 0),
    assertEq "Session.sync copies the board into the library"
      (session.library.dirtyCount, cleared.library.dirtyCount, cleared.sync.library.dirtyCount,
        (cleared.sync.library.get cleared.current).page)
      (0, 0, 1, {}),
    assertEq "Session.feedNeighbour? leads down to the earlier day"
      (session.feedNeighbour? .down, session.feedNeighbour? .up) (some today.prev, none),
    assertEq "Session.feedNeighbour? outside the feed" (single.feedNeighbour? .down) none,
    assertEq "Session.curate binds board, history and register and reports"
      (curated.notice, curated.board.focused?.bind (·.marker), curated.history.undo)
      (.report (.marked ("DOING" ++ milk.drop 4) (some .doing)), some .doing, [boardAt 0]),
    assertEq "Session.compose keeps the prompt open on the new draft" composed.dialogue
      (.prompting .helix { command with draft := LineBuffer.ofString "ab" }),
    assertEq "Session.compose hands the kill ring back" composed.killRing { text := "cd" },
    assertEq "Session.compose? applies an interaction that goes through"
      ((session.compose? command (Composition.type 9 'x')).bind fun after =>
        after.dialogue.prompt?.map (·.draft.toString))
      (some "abxcd"),
    assertTrue "Session.compose? leaves the session when it is refused"
      (session.compose? command (Composition.type 4 'x')).isNone,
    assertEq "Session.navigation starts from the page on the board"
      (session.navigation.here, session.navigation.trail) (.journal today, []),
    assertEq "Session.navigation sees unsaved changes of the board"
      ((Archive.fetch cleared.current cleared.navigation.archive).dirty) true,
    assertEq "Session.publication has no drafts for a graph as read" session.publication.drafts #[],
    assertEq "Session.publication drafts the board's unsaved changes"
      (cleared.publication.drafts.map (·.id)) #[.journal today],
    assertEq "AppState.mapSession changes a live session and keeps the state"
      (AppState.mapSession (·.say .helpShown) (.running session),
        AppState.mapSession (·.say .helpShown) (.closing session))
      (.running (session.say .helpShown), .closing (session.say .helpShown)),
    assertEq "AppState.mapSession of the halted state"
      (AppState.mapSession (·.say .helpShown) .halted) .halted]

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
      (sess (step korean (.persisted none))).notice (.languageSwitched .korean)]

def suite : List (IO Bool) :=
  preferencesSuite ++ outlineSuite ++ graphSuite ++ savingSuite ++ emacsSuite ++ blockRefSuite ++
    feedSuite ++
    machineSuite ++
    contextSuite ++
    programSuite ++
    lineBufferSuite ++
    boardSuite ++
    historySuite ++
    librarySuite ++
    resultsSuite ++
    settingsSuite ++
    dialogueSuite ++
    outlinerSuite ++
    curationSuite ++
    compositionSuite ++
    inquirySuite ++
    sessionSuite

end Tests.ApplicationSpec
