import LeanTodoList

open LeanTodoList.Ansi
open LeanTodoList.Terminal
open LeanTodoList.App

/-- Compile-time proof: initial TUI state satisfies cursor & input invariants for both keymaps. -/
example : (AppState.initial 24 80 .helix).Valid :=
  AppState.initial_valid 24 80 .helix

example : (AppState.initial 24 80 .emacs).Valid :=
  AppState.initial_valid 24 80 .emacs

/-- Compile-time proof: any single key event preserves list & input cursor bounds invariants. -/
example (s : AppState) (k : Key) : (update s k).Valid :=
  update_valid s k

/-- Compile-time proof: empty list always clamps selection to `0`. -/
example (idx : Nat) : clampIndex idx 0 = 0 :=
  clampIndex_zero idx

/-- Compile-time proofs: ANSI CSI, Meta/Alt, and Emacs Ctrl key decoding. -/
example : decodeBytes [27, 91, 65] = .up :=
  rfl

example : decodeBytes [27, 91, 66] = .down :=
  rfl

example : decodeBytes [27, 91, 51, 126] = .delete :=
  rfl

example : decodeBytes [27, 91, 53, 126] = .pageUp :=
  rfl

example : decodeBytes [27, 91, 54, 126] = .pageDown :=
  rfl

example : decodeBytes [27, 120] = .alt 'x' :=
  rfl

example : decodeBytes [27, 60] = .alt '<' :=
  rfl

example : decodeBytes [27, 127] = .altBackspace :=
  rfl

example : decodeBytes [31] = .ctrl '/' :=
  rfl

private def assertEq [BEq α] [ToString α] (name : String) (actual expected : α) : IO Bool := do
  if actual == expected then
    IO.println s!"[PASS] {name}"
    return true
  else
    IO.eprintln s!"[FAIL] {name}: expected '{expected}', got '{actual}'"
    return false

private def assertTrue (name : String) (cond : Bool) : IO Bool :=
  assertEq name cond true

private def applyKeys (s : AppState) (keys : List Key) : AppState :=
  keys.foldl update s

private def typeText (s : AppState) (text : String) : AppState :=
  applyKeys s (text.toList.map Key.char)

private def stripAnsi (s : String) : String :=
  Id.run do
    let mut out : List Char := []
    let mut inEsc := false
    let mut inCsi := false
    for c in s.toList do
      if inCsi then
        if c.toNat >= 0x40 && c.toNat <= 0x7E then
          inCsi := false
      else if inEsc then
        if c == '[' then
          inCsi := true
        inEsc := false
      else if c.toNat == 27 then
        inEsc := true
      else
        out := c :: out
    return String.ofList out.reverse

private def allLinesHaveWidth (lines : Array String) (expectedWidth : Nat) : Bool :=
  lines.all fun line => (stripAnsi line).length == expectedWidth

def main : IO UInt32 := do
  -- Base states for Helix and Emacs keymaps
  let hx0 := AppState.initial 24 80 .helix
  let em0 := AppState.initial 24 80 .emacs
  -- Helix navigation & Goto mode (j/k, gg/ge)
  let hxMoved := applyKeys hx0 [.char 'j', .char 'j', .char 'k']
  let hxClampedTop := applyKeys hx0 [.char 'k', .char 'k']
  let hxGotoEnd := applyKeys hx0 [.char 'g', .char 'e']
  let hxGotoStart := applyKeys hxGotoEnd [.char 'g', .char 'g']
  -- Helix toggle, open below/above (o/O), edit (a/i/c)
  let hxToggled := update hx0 (.char 'x')
  let hxOpenBelow := applyKeys (typeText (update hx0 (.char 'o')) "New!") [.backspace, .enter]
  let hxOpenAbove := applyKeys (typeText (update hx0 (.char 'O')) "Top") [.enter]
  let hxEditInsertStart := applyKeys (typeText (update hx0 (.char 'i')) "PRE: ") [.enter]
  let hxEditChange := applyKeys (typeText (update hx0 (.char 'c')) "Replaced") [.enter]
  let hxCancelled := applyKeys hx0 [.char 'o', .char 'X', .esc]
  -- Helix delete/yank/paste/noyank & undo/redo (d, Alt+d, y, p, P, u, U)
  let hxDelAndPaste := applyKeys hx0 [.char 'd', .char 'p']
  let hxUndoRedo := applyKeys hx0 [.char 'd', .char 'u', .char 'U']
  let hxNoYank := applyKeys hx0 [.char 'y', .char 'j', .alt 'd']
  let hxReorder := applyKeys hx0 [.alt 'j']
  -- Helix Space mode & Command mode (:)
  let hxSpaceToggle := applyKeys hx0 [.char ' ', .char ' ']
  let hxSpaceKeymap := applyKeys hx0 [.char ' ', .char 'k']
  let hxSpaceQuit := applyKeys hx0 [.char ' ', .char 'q']
  let hxCmdQuit := applyKeys (typeText (update hx0 (.char ':')) "q") [.enter]
  let hxCmdEmacs := applyKeys (typeText (update hx0 (.char ':')) "keymap emacs") [.enter]
  let hxCmdAdd := applyKeys (typeText (update hx0 (.char ':')) "add Ship TUI") [.enter]
  let hxCmdClearDone := applyKeys (typeText (update hx0 (.char ':')) "clear-done") [.enter]
  -- Helix Insert mode cursor/kill editing (C-w, C-u, C-r)
  let hxInsertEdit :=
    let s1 := typeText (update hx0 (.char 'o')) "hello world"
    let s2 := applyKeys s1 [.ctrl 'w', .ctrl 'r', .enter]
    s2
  -- Emacs navigation (C-n/C-p, M-</M->, sequential ESC </>)
  let emMoved := applyKeys em0 [.ctrl 'n', .ctrl 'n', .ctrl 'p']
  let emEnd := update em0 (.alt '>')
  let emStartEsc := applyKeys emEnd [.esc, .char '<']
  -- Emacs toggle (C-c C-t), add (C-o), edit (C-c C-e), kill/copy/yank (C-k, M-w, C-y), undo (C-/, C-x u)
  let emToggled := applyKeys em0 [.ctrl 'c', .ctrl 't']
  let emAdded := applyKeys (typeText (update em0 (.ctrl 'o')) "Emacs task") [.enter]
  let emKillYank := applyKeys em0 [.ctrl 'k', .ctrl 'y']
  let emCopyYank := applyKeys em0 [.alt 'w', .ctrl 'y']
  let emUndoSlash := applyKeys em0 [.ctrl 'k', .ctrl '/']
  let emUndoCxU := applyKeys em0 [.ctrl 'k', .ctrl 'x', .char 'u']
  let emReorder := applyKeys em0 [.alt 'n']
  -- Emacs prefixes: C-x C-c (quit), C-c m (keymap), C-g (cancel prefix), M-x (minibuffer)
  let emQuit := applyKeys em0 [.ctrl 'x', .ctrl 'c']
  let emSwitchTab := update em0 .tab
  let emSwitchCcM := applyKeys em0 [.ctrl 'c', .char 'm']
  let emCancelPrefix := applyKeys em0 [.ctrl 'x', .ctrl 'g']
  let emMxHelix := applyKeys (typeText (update em0 (.alt 'x')) "helix-mode") [.enter]
  let emEscXQuit := applyKeys (typeText (applyKeys em0 [.esc, .char 'x']) "quit") [.enter]
  -- Emacs Minibuffer editing (C-a, C-e, C-b, C-f, M-b, C-k, C-y, C-d, C-g)
  let emMinibufEdit :=
    let s1 := typeText (update em0 (.ctrl 'o')) "alpha beta"
    -- Move back one word (before 'beta'), kill to end ('beta'), move to start, yank ('beta'), space
    let s2 := applyKeys s1 [.alt 'b', .ctrl 'k', .ctrl 'a', .ctrl 'y', .char ' ', .enter]
    s2
  let emMinibufCancel := applyKeys (typeText (update em0 (.ctrl 'o')) "discard") [.ctrl 'g']
  -- Help overlay & Tab switching inside Help
  let hxHelp := update hx0 (.char '?')
  let hxHelpSwitched := update hxHelp .tab
  let hxHelpClosed := update hxHelpSwitched .esc
  let emHelp := update em0 (.ctrl 'h')
  -- Rendering checks across modes & sizes
  let sLarge := AppState.initial 40 120 .helix
  let sLargeInput := update sLarge (.char 'o')
  let sLargeCmd := update sLarge (.char ':')
  let sResized := resize hx0 35 110
  let sSmall := AppState.initial 5 20 .emacs
  let sEmptyTiny := { AppState.initial 7 40 .emacs with items := #[] }
  let renderedHx := renderPlain hx0
  let renderedEm := renderPlain em0
  let lines80x24 := renderLines hx0
  let linesEm80x24 := renderLines em0
  let lines120x40 := renderLines sLarge
  let linesInput := renderLines sLargeInput
  let linesCmd := renderLines sLargeCmd
  let linesHelp := renderLines hxHelp
  let linesResized := renderLines sResized
  let linesSmall := renderLines sSmall
  let linesEmptyTiny := renderLines sEmptyTiny
  let interactiveFrame := renderInteractive sLarge
  let results ←
    [assertEq "initial task count" hx0.items.size 4, assertEq "initial done count" hx0.doneCount 1,
            assertEq "Keymap.parse? helix" (reprStr (Keymap.parse? "Helix"))
              (reprStr (some Keymap.helix)),
            assertEq "Keymap.parse? emacs" (reprStr (Keymap.parse? "EMACS"))
              (reprStr (some Keymap.emacs)),
            assertEq "Keymap.parse? invalid" (reprStr (Keymap.parse? "vim"))
              (reprStr (none : Option Keymap)),
            -- Helix tests
            assertEq "Helix j/j/k navigation" hxMoved.selected 1,
            assertEq "Helix clamp selection at top" hxClampedTop.selected 0,
            assertEq "Helix ge jumps to last task" hxGotoEnd.selected 3,
            assertEq "Helix gg jumps to first task" hxGotoStart.selected 0,
            assertEq "Helix x toggles first task off" hxToggled.doneCount 0,
            assertEq "Helix o inserts below selected" hxOpenBelow.items.size 5,
            assertEq "Helix o places new task at idx 1" (hxOpenBelow.items[1]!.title) "New",
            assertEq "Helix O inserts above selected" (hxOpenAbove.items[0]!.title) "Top",
            assertEq "Helix i edits from start"
              (hxEditInsertStart.items[0]!.title.startsWith "PRE: ") true,
            assertEq "Helix c replaces title" (hxEditChange.items[0]!.title) "Replaced",
            assertEq "Helix Esc cancels input" hxCancelled.items.size 4,
            assertEq "Helix d+p preserves item count" hxDelAndPaste.items.size 4,
            assertEq "Helix d+p moves deleted item below" (hxDelAndPaste.items[1]!.title)
              (hx0.items[0]!.title),
            assertEq "Helix u+U undo then redo" hxUndoRedo.items.size 3,
            assertEq "Helix Alt+d does not overwrite yank register"
              (hxNoYank.yankRegister.map TaskItem.title) (some (hx0.items[0]!.title)),
            assertEq "Helix Alt+j moves task down" (hxReorder.items[1]!.title)
              (hx0.items[0]!.title),
            assertEq "Helix Space+Space toggles task" hxSpaceToggle.doneCount 0,
            assertEq "Helix Space+k switches to Emacs" hxSpaceKeymap.keymap.label "EMACS",
            assertTrue "Helix Space+q quits" hxSpaceQuit.shouldQuit,
            assertTrue "Helix :q quits" hxCmdQuit.shouldQuit,
            assertEq "Helix :keymap emacs switches keymap" hxCmdEmacs.keymap.label "EMACS",
            assertEq "Helix :add creates task" (hxCmdAdd.items[4]!.title) "Ship TUI",
            assertEq "Helix :clear-done removes done tasks" hxCmdClearDone.items.size 3,
            assertEq "Helix insert C-w + C-r re-inserts word" (hxInsertEdit.items[1]!.title)
              "hello world",
            -- Emacs tests
            assertEq "Emacs C-n/C-n/C-p navigation" emMoved.selected 1,
            assertEq "Emacs M-> jumps to end" emEnd.selected 3,
            assertEq "Emacs ESC < jumps to start" emStartEsc.selected 0,
            assertEq "Emacs C-c C-t toggles task" emToggled.doneCount 0,
            assertEq "Emacs C-o adds task at top" (emAdded.items[0]!.title) "Emacs task",
            assertEq "Emacs C-k then C-y restores count" emKillYank.items.size 4,
            assertEq "Emacs M-w then C-y duplicates task" emCopyYank.items.size 5,
            assertEq "Emacs C-/ undoes kill" emUndoSlash.items.size 4,
            assertEq "Emacs C-x u undoes kill" emUndoCxU.items.size 4,
            assertEq "Emacs M-n moves task down" (emReorder.items[1]!.title) (em0.items[0]!.title),
            assertTrue "Emacs C-x C-c quits" emQuit.shouldQuit,
            assertEq "Emacs Tab switches to Helix" emSwitchTab.keymap.label "HELIX",
            assertEq "Emacs C-c m switches to Helix" emSwitchCcM.keymap.label "HELIX",
            assertEq "Emacs C-g clears pending prefix" (reprStr emCancelPrefix.pending)
              (reprStr PendingKey.none),
            assertEq "Emacs M-x helix-mode switches keymap" emMxHelix.keymap.label "HELIX",
            assertTrue "Emacs ESC x quit quits" emEscXQuit.shouldQuit,
            assertEq "Emacs minibuffer M-b/C-k/C-a/C-y reorders words"
              (emMinibufEdit.items[0]!.title) "beta alpha",
            assertEq "Emacs minibuffer C-g cancels" emMinibufCancel.items.size 4,
            -- Help overlay tests
            assertEq "Helix ? opens help" (reprStr hxHelp.mode) (reprStr Mode.help),
            assertEq "Tab inside help switches keymap" hxHelpSwitched.keymap.label "EMACS",
            assertEq "Esc closes help" (reprStr hxHelpClosed.mode) (reprStr Mode.normal),
            assertEq "Emacs C-h opens help" (reprStr emHelp.mode) (reprStr Mode.help),
            -- Decoder & rendering tests
            assertEq "decode Ctrl+C" (reprStr (decodeBytes [3])) (reprStr (Key.ctrl 'c')),
            assertEq "decode Ctrl+H" (reprStr (decodeBytes [8])) (reprStr (Key.ctrl 'h')),
            assertEq "decode Backspace (127)" (reprStr (decodeBytes [127])) (reprStr Key.backspace),
            assertEq "decode Enter" (reprStr (decodeBytes [13])) (reprStr Key.enter),
            assertEq "decode Alt+Up" (reprStr (decodeBytes [27, 91, 49, 59, 51, 65]))
              (reprStr Key.altUp),
            assertEq "fitWidth exact length" (fitWidth "abc" 6).length 6,
            assertEq "truncate adds ellipsis" (truncate "abcdef" 4) "abc…",
            assertTrue "renderPlain Helix shows HELIX"
              ((renderedHx.splitOn "Keymap: HELIX").length > 1),
            assertTrue "renderPlain Emacs shows EMACS"
              ((renderedEm.splitOn "Keymap: EMACS").length > 1),
            assertEq "renderLines Helix fills 24 rows" lines80x24.size 24,
            assertTrue "renderLines Helix fills 80 cols" (allLinesHaveWidth lines80x24 80),
            assertEq "renderLines Emacs fills 24 rows" linesEm80x24.size 24,
            assertTrue "renderLines Emacs fills 80 cols" (allLinesHaveWidth linesEm80x24 80),
            assertEq "renderLines fills 40 rows on large terminal" lines120x40.size 40,
            assertTrue "renderLines fills 120 cols on large terminal"
              (allLinesHaveWidth lines120x40 120),
            assertEq "renderLines fills 40 rows in input mode" linesInput.size 40,
            assertTrue "renderLines fills 120 cols in input mode"
              (allLinesHaveWidth linesInput 120),
            assertEq "renderLines fills 40 rows in command mode" linesCmd.size 40,
            assertTrue "renderLines fills 120 cols in command mode"
              (allLinesHaveWidth linesCmd 120),
            assertEq "renderLines fills 24 rows in help mode" linesHelp.size 24,
            assertTrue "renderLines fills 80 cols in help mode" (allLinesHaveWidth linesHelp 80),
            assertEq "resize updates rendered row count" linesResized.size 35,
            assertTrue "resize updates rendered col width" (allLinesHaveWidth linesResized 110),
            assertEq "renderLines fits small 5x20 height" linesSmall.size 5,
            assertTrue "renderLines fits small 5x20 width" (allLinesHaveWidth linesSmall 20),
            assertEq "renderLines fits empty 7x40 height" linesEmptyTiny.size 7,
            assertTrue "renderLines fits empty 7x40 width" (allLinesHaveWidth linesEmptyTiny 40),
            assertTrue "renderInteractive omits clearToEndOfLine on full frame"
              ((interactiveFrame.splitOn clearToEndOfLine).length == 1)].mapM
        id
  if results.all id then
    IO.println s!"All {results.length} tests passed."
    return 0
  else
    IO.eprintln "Some tests failed."
    return 1
