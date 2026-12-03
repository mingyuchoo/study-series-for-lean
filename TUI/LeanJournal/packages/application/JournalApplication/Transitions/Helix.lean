import JournalApplication.Transitions.Actions

/-! Pure transition functions of the Helix keymap: one function per `HelixMode` state. -/

namespace JournalApplication.Helix

private def newBlockHint : String :=
  "New block — Enter: save and continue, Esc: done"

/-- `g` was pressed: waiting for the goto target. -/
private def onGoto (s : Session) : Key → AppState
  | .char 'g' => s.selectFirst
  | .char 'e' => s.selectLast
  | .char 't' => s.goToday
  | .char 'p' => s.openCommand "page "
  | .char 'd' => s.follow
  | .char 'r' => s.showBacklinks
  | .char 'R' => s.showBlockRefs
  | .esc | .ctrl 'c' => s.say "Goto cancelled"
  | _ => s.say "Unknown goto target"

/-- `Space` was pressed: waiting for the leader command. -/
private def onSpace (s : Session) : Key → AppState
  | .char 'w' => s.save
  | .char 'W' => s.saveAll
  | .char 'f' | .char '/' => s.openCommand "search "
  | .char 'b' => s.showBacklinks
  | .char 'a' => s.showAgenda
  | .char 'p' => s.showPages
  | .char 'j' => s.toggleFeed
  | .char 's' => s.openCommand "schedule "
  | .char 'd' => s.openCommand "deadline "
  | .char 'k' => s.switchKeymap s.keymap.toggle
  | .char '?' | .char 'h' => s.openHelp "Showing keybinding help"
  | .char 'q' => s.requestQuit
  | .esc | .ctrl 'c' => s.say "Space mode cancelled"
  | _ => s.say "Unknown Space command"

/-- Normal mode with no leader key pending. -/
private def onNormal (s : Session) : Key → AppState
  | .up | .char 'k' => s.move false 1
  | .down | .char 'j' => s.move true 1
  | .ctrl 'd' | .pageDown => s.move true s.halfPageStep
  | .ctrl 'u' | .pageUp => s.move false s.halfPageStep
  | .ctrl 'f' => s.move true s.pageStep
  | .ctrl 'b' => s.move false s.pageStep
  | .home => s.selectFirst
  | .endKey => s.selectLast
  | .char 'g' =>
    (s.enter (.helix (.normal .goto))).say
      "g-  [g:first  e:last  t:today  p:page  d:follow  r:backlinks  R:block refs  Esc:cancel]"
  | .char ' ' =>
    (s.enter (.helix (.normal .space))).say
      "SPC-  [w:save W:all f:search b:backlinks a:agenda p:pages j:feed s:sched d:deadline k:keymap q:quit]"
  | .enter => s.follow
  | .char 'x' | .char 't' => s.curate Curation.cycle
  | .char 'o' => s.startInsert true newBlockHint
  | .char 'O' => s.startInsert false newBlockHint
  | .char 'a' => s.startEdit true
  | .char 'i' => s.startEdit false
  | .char 'c' => s.startEdit true true
  | .tab | .char '>' => s.curate Curation.indent
  | .backTab | .char '<' => s.curate Curation.outdent
  | .char 'z' => s.curate Curation.fold
  | .char 'd' => s.curate (Curation.delete true)
  | .alt 'd' => s.curate (Curation.delete false)
  | .char 'y' => s.curate Curation.yank
  | .char 'Y' => s.copyRef
  | .char 'p' => s.curate (Curation.paste true)
  | .char 'P' => s.curate (Curation.paste false)
  | .char 'u' => s.curate Curation.undo
  | .char 'U' => s.curate Curation.redo
  | .alt 'k' | .altUp => s.curate Curation.moveUp
  | .alt 'j' | .altDown => s.curate Curation.moveDown
  | .char '/' => s.openCommand "search "
  | .char '[' => s.journalStep false
  | .char ']' => s.journalStep true
  | .ctrl 'o' => s.goBack
  | .char ':' => s.openCommand
  | .char '?' => s.openHelp "Showing Helix keybinding reference"
  | .esc => s.say "Normal mode"
  | .ctrl 'c' => s.requestQuit
  | _ => s

/-- Insert mode (editing a block in place) and command mode (`:`). -/
private def onPrompt (s : Session) (prompt : Prompt) : Key → AppState
  | .esc => s.leavePrompt prompt "Returned to Normal mode"
  | .ctrl 'c' => s.cancelPrompt prompt "Cancelled"
  | .ctrl 'h' => s.compose prompt (·.edit LineBuffer.deleteBackward)
  | .ctrl 'r' => s.compose prompt (·.yank (Session.inputLimit prompt))
  | key => s.promptCommon prompt key

private def onHelp (s : Session) : Key → AppState
  | .ctrl 'c' => s.closeHelp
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
