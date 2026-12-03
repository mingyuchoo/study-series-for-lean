import JournalApplication.Transitions.Actions

/-! Pure transition functions of the Helix keymap: one function per `HelixMode` state. -/

namespace JournalApplication.Helix

/-- `g` was pressed: waiting for the goto target. -/
private def onGoto (s : Session) : Key → AppState
  | .char 'g' => (s.selectAt 0).say "Goto first task (gg)"
  | .char 'e' => (s.selectAt s.lastIndex).say "Goto last task (ge)"
  | .char 't' => (s.selectAt s.windowTop).say "Goto top of view (gt)"
  | .char 'b' => (s.selectAt s.windowBottom).say "Goto bottom of view (gb)"
  | .esc | .ctrl 'c' => s.say "Goto cancelled"
  | _ => s.say "Unknown goto target"

/-- `Space` was pressed: waiting for the leader command. -/
private def onSpace (s : Session) : Key → AppState
  | .char ' ' | .char 'c' => s.curate Curation.toggle
  | .char 'a' => s.startAdd .appendEnd "New task title (append), Enter to save"
  | .char 'k' => s.switchKeymap s.keymap.toggle
  | .char '?' | .char 'h' => s.openHelp "Showing keybinding help"
  | .char 'q' => .halted
  | .esc | .ctrl 'c' => s.say "Space mode cancelled"
  | _ => s.say "Unknown Space command"

/-- Normal mode with no leader key pending. -/
private def onNormal (s : Session) : Key → AppState
  | .up | .char 'k' => (s.moveSelection (· - 1)).say "Moved up"
  | .down | .char 'j' => (s.moveSelection (· + 1)).say "Moved down"
  | .ctrl 'd' | .pageDown => (s.moveSelection (· + s.halfPageStep)).say "Half page down (C-d)"
  | .ctrl 'u' | .pageUp => (s.moveSelection (· - s.halfPageStep)).say "Half page up (C-u)"
  | .ctrl 'f' => (s.moveSelection (· + s.pageStep)).say "Page down (C-f)"
  | .ctrl 'b' => (s.moveSelection (· - s.pageStep)).say "Page up (C-b)"
  | .home => (s.selectAt 0).say "First task"
  | .endKey => (s.selectAt s.lastIndex).say "Last task"
  | .char 'g' =>
    (s.enter (.helix (.normal .goto))).say "g-  [g:first  e:last  t:top  b:bottom  Esc:cancel]"
  | .char ' ' =>
    (s.enter (.helix (.normal .space))).say
      "SPC-  [SPC/c:toggle  a:add  k:keymap  ?:help  q:quit  Esc:cancel]"
  | .enter | .char 'x' | .char 't' => s.curate Curation.toggle
  | .char 'o' => s.startAdd (.insertBelow s.board.selected) "Open task below (o), Enter to save"
  | .char 'O' => s.startAdd (.insertAbove s.board.selected) "Open task above (O), Enter to save"
  | .char 'a' => s.startEdit true
  | .char 'i' => s.startEdit false
  | .char 'c' => s.startEdit true true
  | .char 'd' => s.curate (Curation.delete true)
  | .alt 'd' => s.curate (Curation.delete false)
  | .char 'y' => s.curate Curation.yank
  | .char 'p' => s.curate (Curation.paste true)
  | .char 'P' => s.curate (Curation.paste false)
  | .char 'u' => s.curate Curation.undo
  | .char 'U' => s.curate Curation.redo
  | .alt 'k' | .altUp => s.curate Curation.moveUp
  | .alt 'j' | .altDown => s.curate Curation.moveDown
  | .char ':' => s.startCommand
  | .char '?' => s.openHelp "Showing Helix keybinding reference"
  | .tab => s.switchKeymap .emacs
  | .esc => s.say "Normal mode"
  | .ctrl 'c' => .halted
  | _ => s

/-- Insert mode (task title) and command mode (`:`). -/
private def onPrompt (s : Session) (prompt : Prompt) : Key → AppState
  | .ctrl 'c' => .halted
  | .esc => s.cancelPrompt "Returned to Normal mode"
  | .ctrl 'h' => s.compose prompt (·.edit LineBuffer.deleteBackward)
  | .ctrl 'r' => s.compose prompt (·.yank Session.maxInputLen)
  | key => s.promptCommon prompt key

private def onHelp (s : Session) : Key → AppState
  | .ctrl 'c' => .halted
  | key => s.helpCommon key

/-- Helix transition function: dispatch on the current `HelixMode` state. -/
def step (s : Session) (mode : HelixMode) (key : Key) : AppState :=
  match mode with
  | .normal .idle => onNormal s key
  | .normal .goto => onGoto s.browse key
  | .normal .space => onSpace s.browse key
  | .prompt prompt => onPrompt s prompt key
  | .help => onHelp s key

end JournalApplication.Helix
