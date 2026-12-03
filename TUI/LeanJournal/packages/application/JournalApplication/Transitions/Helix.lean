import JournalApplication.Transitions.Commands

/-! Pure transition functions of the Helix keymap: one function per `HelixMode` state. -/

namespace JournalApplication.Helix

/-- `g` was pressed: waiting for the goto target. -/
private def onGoto (s : Session) : Key → AppState
  | .char 'g' => s.selectFirst
  | .char 'e' => s.selectLast
  | .char 't' => s.goToday
  | .char 'p' => s.openCommand "page "
  | .char 'd' => s.follow
  | .char 'r' => s.showBacklinks
  | .char 'R' => s.showBlockRefs
  | .esc | .ctrl 'c' => s.say (.helixCancelled .goto)
  | _ => s.say (.helixUnbound .goto)

/-- `Space` was pressed: waiting for the leader command. -/
private def onSpace (s : Session) : Key → AppState
  | .char 'w' => s.save
  | .char 'W' => s.saveAll
  | .char 'f' | .char '/' => s.openCommand "search "
  | .char 'b' => s.showBacklinks
  | .char 'a' => s.showAgenda
  | .char 'p' => s.showPages
  | .char 'j' => s.toggleFeed
  | .char 'c' => s.toggleCalendar
  | .char 's' => s.openCommand "schedule "
  | .char 'd' => s.openCommand "deadline "
  | .char 'k' => s.switchKeymap s.keymap.toggle
  | .char 'l' => s.chooseLanguage ""
  | .char 't' => s.chooseTheme ""
  | .char '?' | .char 'h' => s.openHelp
  | .char 'q' => s.requestQuit
  | .esc | .ctrl 'c' => s.say (.helixCancelled .space)
  | _ => s.say (.helixUnbound .space)

/-- Normal mode with no leader key pending. -/
private def onNormal (s : Session) : Key → AppState
  | .up | .char 'k' => s.move .up 1
  | .down | .char 'j' => s.move .down 1
  | .ctrl 'd' | .pageDown => s.move .down s.halfPageStep
  | .ctrl 'u' | .pageUp => s.move .up s.halfPageStep
  | .ctrl 'f' => s.move .down s.pageStep
  | .ctrl 'b' => s.move .up s.pageStep
  | .home => s.selectFirst
  | .endKey => s.selectLast
  | .char 'g' => (s.enter (.helix (.normal .goto))).say (.helixPending .goto)
  | .char ' ' => (s.enter (.helix (.normal .space))).say (.helixPending .space)
  | .enter => s.follow
  | .char 'x' | .char 't' => s.curate Curation.cycle
  | .char 'o' => s.startInsert .after .newBlock
  | .char 'O' => s.startInsert .before .newBlock
  | .char 'a' => s.startEdit .append
  | .char 'i' => s.startEdit .insert
  | .char 'c' => s.startEdit .change
  | .tab | .char '>' => s.curate Curation.indent
  | .backTab | .char '<' => s.curate Curation.outdent
  | .char 'z' => s.curate Curation.fold
  | .char 'd' => s.curate (Curation.delete .keep)
  | .alt 'd' => s.curate (Curation.delete .discard)
  | .char 'y' => s.curate Curation.yank
  | .char 'Y' => s.copyRef
  | .char 'p' => s.curate (Curation.paste .after)
  | .char 'P' => s.curate (Curation.paste .before)
  | .char 'u' => s.curate Curation.undo
  | .char 'U' => s.curate Curation.redo
  | .alt 'k' | .altUp => s.curate Curation.moveUp
  | .alt 'j' | .altDown => s.curate Curation.moveDown
  | .char '/' => s.openCommand "search "
  | .char '[' => s.journalStep .earlier
  | .char ']' => s.journalStep .later
  | .ctrl 'o' => s.goBack
  | .char ':' => s.openCommand
  | .char '?' => s.openHelp
  | .esc => s.say .normalMode
  | .ctrl 'c' => s.requestQuit
  | _ => s

/-- Insert mode (editing a block in place) and command mode (`:`). -/
private def onPrompt (s : Session) (prompt : Prompt) : Key → AppState
  | .esc => s.leavePrompt prompt .normalMode
  | .ctrl 'c' => s.cancelPrompt prompt .cancelled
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
  | .help _ => onHelp s key

end JournalApplication.Helix
