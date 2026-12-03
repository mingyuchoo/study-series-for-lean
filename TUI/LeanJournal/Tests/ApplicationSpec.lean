import Tests.Harness

/-! Application layer: the pure state machine under both keymaps, plus the port-driven loop. -/

namespace Tests.ApplicationSpec

open JournalApplication JournalDomain

/-- Compile-time proof: the initial session satisfies the cursor invariant for both keymaps. -/
example : (Session.initial { rows := 24, cols := 80 } .helix).Valid :=
  Session.initial_valid _ _

example : (Session.initial { rows := 24, cols := 80 } .emacs).Valid :=
  Session.initial_valid _ _

/-- Compile-time proof: every event preserves the cursor invariant. -/
example (state : AppState) (event : Event) : (step state event).Valid :=
  step_valid state event

/-- Compile-time proof: an empty list always clamps the selection to `0`. -/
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

private def helixSuite : List (IO Bool) :=
  let hxMoved := press hx0 [.char 'j', .char 'j', .char 'k']
  let hxClampedTop := press hx0 [.char 'k', .char 'k']
  let hxGotoEnd := press hx0 [.char 'g', .char 'e']
  let hxGotoStart := press hxGotoEnd [.char 'g', .char 'g']
  let hxToggled := press hx0 [.char 'x']
  let hxOpenBelow := press (typeText (press hx0 [.char 'o']) "New!") [.backspace, .enter]
  let hxOpenAbove := press (typeText (press hx0 [.char 'O']) "Top") [.enter]
  let hxEditInsertStart := press (typeText (press hx0 [.char 'i']) "PRE: ") [.enter]
  let hxEditChange := press (typeText (press hx0 [.char 'c']) "Replaced") [.enter]
  let hxCancelled := press hx0 [.char 'o', .char 'X', .esc]
  let hxBlank := press hx0 [.char 'o', .char ' ', .enter]
  let hxDelAndPaste := press hx0 [.char 'd', .char 'p']
  let hxUndoRedo := press hx0 [.char 'd', .char 'u', .char 'U']
  let hxNoYank := press hx0 [.char 'y', .char 'j', .alt 'd']
  let hxReorder := press hx0 [.alt 'j']
  let hxSpaceToggle := press hx0 [.char ' ', .char ' ']
  let hxSpaceKeymap := press hx0 [.char ' ', .char 'k']
  let hxSpaceQuit := press hx0 [.char ' ', .char 'q']
  let hxCmdQuit := press (typeText (press hx0 [.char ':']) "q") [.enter]
  let hxCmdEmacs := press (typeText (press hx0 [.char ':']) "keymap emacs") [.enter]
  let hxCmdAdd := press (typeText (press hx0 [.char ':']) "add Ship TUI") [.enter]
  let hxCmdClearDone := press (typeText (press hx0 [.char ':']) "clear-done") [.enter]
  let hxInsertEdit :=
    press (typeText (press hx0 [.char 'o']) "hello world") [.ctrl 'w', .ctrl 'r', .enter]
  [assertEq "initial task count" (taskCount hx0) 4, assertEq "initial done count" (doneCount hx0) 1,
    assertEq "Helix j/j/k navigation" (selected hxMoved) 1,
    assertEq "Helix clamp selection at top" (selected hxClampedTop) 0,
    assertEq "Helix ge jumps to last task" (selected hxGotoEnd) 3,
    assertEq "Helix gg jumps to first task" (selected hxGotoStart) 0,
    assertEq "Helix x toggles first task off" (doneCount hxToggled) 0,
    assertEq "Helix o inserts below selected" (taskCount hxOpenBelow) 5,
    assertEq "Helix o places new task at idx 1" (titleAt hxOpenBelow 1) "New",
    assertEq "Helix O inserts above selected" (titleAt hxOpenAbove 0) "Top",
    assertTrue "Helix i edits from start" ((titleAt hxEditInsertStart 0).startsWith "PRE: "),
    assertEq "Helix c replaces title" (titleAt hxEditChange 0) "Replaced",
    assertEq "Helix Esc cancels input" (taskCount hxCancelled) 4,
    assertEq "Helix blank title is ignored" (taskCount hxBlank) 4,
    assertEq "Helix d+p preserves item count" (taskCount hxDelAndPaste) 4,
    assertEq "Helix d+p moves deleted item below" (titleAt hxDelAndPaste 1) (titleAt hx0 0),
    assertEq "Helix u+U undo then redo" (taskCount hxUndoRedo) 3,
    assertEq "Helix Alt+d does not overwrite yank register"
      ((sess hxNoYank).register.map fun item => item.title.text) (some (titleAt hx0 0)),
    assertEq "Helix Alt+j moves task down" (titleAt hxReorder 1) (titleAt hx0 0),
    assertEq "Helix Space+Space toggles task" (doneCount hxSpaceToggle) 0,
    assertEq "Helix Space+k switches to Emacs" (keymapLabel hxSpaceKeymap) "EMACS",
    assertTrue "Helix Space+q quits" hxSpaceQuit.isHalted,
    assertTrue "Helix :q quits" hxCmdQuit.isHalted,
    assertEq "Helix :keymap emacs switches keymap" (keymapLabel hxCmdEmacs) "EMACS",
    assertEq "Helix :add creates task" (titleAt hxCmdAdd 4) "Ship TUI",
    assertEq "Helix :clear-done removes done tasks" (taskCount hxCmdClearDone) 3,
    assertEq "Helix insert C-w + C-r re-inserts word" (titleAt hxInsertEdit 1) "hello world"]

private def emacsSuite : List (IO Bool) :=
  let emMoved := press em0 [.ctrl 'n', .ctrl 'n', .ctrl 'p']
  let emEnd := press em0 [.alt '>']
  let emStartEsc := press emEnd [.esc, .char '<']
  let emToggled := press em0 [.ctrl 'c', .ctrl 't']
  let emAdded := press (typeText (press em0 [.ctrl 'o']) "Emacs task") [.enter]
  let emKillYank := press em0 [.ctrl 'k', .ctrl 'y']
  let emCopyYank := press em0 [.alt 'w', .ctrl 'y']
  let emUndoSlash := press em0 [.ctrl 'k', .ctrl '/']
  let emUndoCxU := press em0 [.ctrl 'k', .ctrl 'x', .char 'u']
  let emReorder := press em0 [.alt 'n']
  let emQuit := press em0 [.ctrl 'x', .ctrl 'c']
  let emSwitchTab := press em0 [.tab]
  let emSwitchCcM := press em0 [.ctrl 'c', .char 'm']
  let emPrefix := press em0 [.ctrl 'x']
  let emCancelPrefix := press emPrefix [.ctrl 'g']
  let emMxHelix := press (typeText (press em0 [.alt 'x']) "helix-mode") [.enter]
  let emEscXQuit := press (typeText (press em0 [.esc, .char 'x']) "quit") [.enter]
  -- Move back one word (before 'beta'), kill to end ('beta'), move to start, yank ('beta'), space
  let emMinibufEdit :=
    press (typeText (press em0 [.ctrl 'o']) "alpha beta")
      [.alt 'b', .ctrl 'k', .ctrl 'a', .ctrl 'y', .char ' ', .enter]
  let emMinibufCancel := press (typeText (press em0 [.ctrl 'o']) "discard") [.ctrl 'g']
  [assertEq "Emacs C-n/C-n/C-p navigation" (selected emMoved) 1,
    assertEq "Emacs M-> jumps to end" (selected emEnd) 3,
    assertEq "Emacs ESC < jumps to start" (selected emStartEsc) 0,
    assertEq "Emacs C-c C-t toggles task" (doneCount emToggled) 0,
    assertEq "Emacs C-o adds task at top" (titleAt emAdded 0) "Emacs task",
    assertEq "Emacs C-k then C-y restores count" (taskCount emKillYank) 4,
    assertEq "Emacs M-w then C-y duplicates task" (taskCount emCopyYank) 5,
    assertEq "Emacs C-/ undoes kill" (taskCount emUndoSlash) 4,
    assertEq "Emacs C-x u undoes kill" (taskCount emUndoCxU) 4,
    assertEq "Emacs M-n moves task down" (titleAt emReorder 1) (titleAt em0 0),
    assertTrue "Emacs C-x C-c quits" emQuit.isHalted,
    assertEq "Emacs Tab switches to Helix" (keymapLabel emSwitchTab) "HELIX",
    assertEq "Emacs C-c m switches to Helix" (keymapLabel emSwitchCcM) "HELIX",
    assertTrue "Emacs C-x leaves a prefix pending" (sess emPrefix).dialogue.isChordPending,
    assertTrue "Emacs C-g clears pending prefix" !(sess emCancelPrefix).dialogue.isChordPending,
    assertEq "Emacs M-x helix-mode switches keymap" (keymapLabel emMxHelix) "HELIX",
    assertTrue "Emacs ESC x quit quits" emEscXQuit.isHalted,
    assertEq "Emacs minibuffer M-b/C-k/C-a/C-y reorders words" (titleAt emMinibufEdit 0)
      "beta alpha",
    assertEq "Emacs minibuffer C-g cancels" (taskCount emMinibufCancel) 4]

private def machineSuite : List (IO Bool) :=
  let hxHelp := press hx0 [.char '?']
  let hxHelpSwitched := press hxHelp [.tab]
  let hxHelpClosed := press hxHelpSwitched [.esc]
  let emHelp := press em0 [.ctrl 'h']
  let emHelpCtrlC := press emHelp [.ctrl 'c']
  let hxHelpCtrlC := press hxHelp [.ctrl 'c']
  let resized := step hx0 (.resized { rows := 35, cols := 110 })
  [assertEq "Keymap.parse? helix" (Keymap.parse? "Helix") (some Keymap.helix),
    assertEq "Keymap.parse? emacs" (Keymap.parse? "EMACS") (some Keymap.emacs),
    assertEq "Keymap.parse? invalid" (Keymap.parse? "vim") none,
    assertTrue "Helix ? opens help" (sess hxHelp).dialogue.isHelp,
    assertTrue "Tab inside help keeps help open" (sess hxHelpSwitched).dialogue.isHelp,
    assertEq "Tab inside help switches keymap" (keymapLabel hxHelpSwitched) "EMACS",
    assertTrue "Esc closes help" (sess hxHelpClosed).dialogue.isBrowsing,
    assertTrue "Emacs C-h opens help" (sess emHelp).dialogue.isHelp,
    assertTrue "Emacs C-c only closes help" (sess emHelpCtrlC).dialogue.isBrowsing,
    assertTrue "Helix C-c quits from help" hxHelpCtrlC.isHalted,
    assertEq "resized event updates the viewport" (sess resized).viewport
      { rows := 35, cols := 110 },
    assertTrue "inputClosed halts" (step hx0 .inputClosed).isHalted,
    assertTrue "halted ignores further keys" (press (step hx0 .inputClosed) [.char 'j']).isHalted,
    assertEq "Command.parse :wq" (Command.parse " WQ ") Command.quit,
    assertEq "Command.parse keymap hx" (Command.parse "keymap hx") (Command.useKeymap .helix),
    assertEq "Command.parse add keeps title casing" (Command.parse "ADD Ship It")
      (Command.add (TaskTitle.parse? "Ship It")),
    assertEq "Command.parse unknown" (Command.parse "frobnicate") (Command.unknown "frobnicate"),
    assertEq "LineBuffer word kill returns the killed text"
      ((fun (b, killed) => (b.toString, killed)) (LineBuffer.ofString "foo bar").killWordBackward)
      ("foo ", "bar"),
    assertEq "LineBuffer insertText respects the limit"
      ((LineBuffer.ofString "abcd").insertText "xyz" 5).toString "abcdx"]

/-- State of a scripted, effect-free stand-in for the terminal. -/
private structure Script where
  signals : List Signal
  presented : Nat := 0
  cleared : Nat := 0
  last : Option Session := none

/-- `Ports` implemented in the `StateM` monad: no IO involved. -/
private def scriptedPorts (viewport : Viewport) : Ports (StateM Script) where
  nextSignal :=
    modifyGet fun script =>
      match script.signals with
      | [] => (.closed, script)
      | signal :: rest => (signal, { script with signals := rest })
  viewport := pure viewport
  present session :=
    modify fun script =>
      { script with
        presented := script.presented + 1, last := some session }
  clear := modify fun script => { script with cleared := script.cleared + 1 }

private def runScript (signals : List Signal) : Script :=
  ((Program.run (scriptedPorts { rows := 24, cols := 80 }) .helix).run { signals := signals }).2

private def programSuite : List (IO Bool) :=
  let navigated := runScript [.key (.char 'j'), .idle, .key (.char 'j'), .idle]
  let quit := runScript [.key (.char 'j'), .key (.ctrl 'c'), .key (.char 'j')]
  let resized := runScript [.resized]
  [assertEq "Program re-renders only when the state changed" navigated.presented 3,
    assertEq "Program presents the latest session"
      (navigated.last.map fun session => session.board.selected) (some 2),
    assertEq "Program stops reading input after quit" quit.signals.length 1,
    assertEq "Program does not render the halted state" quit.presented 2,
    assertEq "Program clears the screen on resize" resized.cleared 1]

def suite : List (IO Bool) :=
  helixSuite ++ emacsSuite ++ machineSuite ++ programSuite

end Tests.ApplicationSpec
