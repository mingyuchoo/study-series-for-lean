import JournalApplication.Transitions.Commands

/-! Pure transition functions of the Emacs keymap: one function per `EmacsMode` state. -/

namespace JournalApplication.Emacs

/-- `M-<c>`, reached either as `Alt+<c>` or as `ESC` followed by `<c>`. -/
private def onMeta (s : Session) (c : Char) : AppState :=
  match c with
  | 'x' => s.openCommand
  | '<' => s.selectFirst
  | '>' => s.selectLast
  | 'v' => s.move .up s.pageStep
  | 'w' => s.curate Curation.yank
  | 'e' => s.startEdit .append
  | 'p' => s.curate Curation.moveUp
  | 'n' => s.curate Curation.moveDown
  | 'f' => s.curate Curation.indent
  | 'b' => s.curate Curation.outdent
  | ',' => s.goBack
  | _ => s.say (.metaUndefined c)

/-- `C-x` was pressed: waiting for the rest of the chord. -/
private def onCtrlX (s : Session) : Key → AppState
  | .ctrl 'c' => s.requestQuit
  | .ctrl 's' => s.save
  | .char 's' => s.saveAll
  | .ctrl 'f' => s.openCommand "page "
  | .char 'b' | .ctrl 'b' => s.showPages
  | .char 'u' => s.curate Curation.undo
  | .char 'k' => s.curate (Curation.delete .keep)
  | .char 'a' => s.startInsert .after .newBlock
  | .char 'e' => s.startEdit .append
  | .char 'h' => s.openHelp
  | .ctrl 'g' | .esc => s.say .keyboardQuit
  | _ => s.say (.emacsUnbound .ctrlX)

/-- `C-c` was pressed: waiting for the rest of the chord. -/
private def onCtrlC (s : Session) : Key → AppState
  | .ctrl 't' | .char 't' => s.curate Curation.cycle
  | .ctrl 'a' => s.startInsert .after .newBlock
  | .char 'a' => s.showAgenda
  | .ctrl 'e' | .char 'e' => s.startEdit .append
  | .ctrl 'k' => s.curate (Curation.delete .keep)
  | .ctrl 's' => s.openCommand "schedule "
  | .ctrl 'd' => s.openCommand "deadline "
  | .ctrl 'o' => s.follow
  | .ctrl 'b' | .char 'b' => s.showBacklinks
  | .char 'l' => s.copyRef
  | .char 'r' => s.showBlockRefs
  | .ctrl 'p' => s.journalStep .earlier
  | .ctrl 'n' => s.journalStep .later
  | .char 'j' => s.goToday
  | .char 'f' => s.toggleFeed
  | .char 'c' => s.toggleCalendar
  | .char 'm' => s.switchKeymap .helix
  | .char 'L' => s.chooseLanguage ""
  | .char 'T' => s.chooseTheme ""
  | .char '?' | .char 'h' => s.openHelp
  | .ctrl 'g' | .esc => s.say .keyboardQuit
  | _ => s.say (.emacsUnbound .ctrlC)

/-- `ESC` was pressed in the outline: the next key is read as a Meta chord. -/
private def onEsc (s : Session) : Key → AppState
  | .char c => onMeta s c
  | .up => s.curate Curation.moveUp
  | .down => s.curate Curation.moveDown
  | .right => s.curate Curation.indent
  | .left => s.curate Curation.outdent
  | .ctrl 'g' | .esc => s.say .prefixQuit
  | _ => s.say (.emacsUnbound .esc)

/-- The outline with no prefix key pending. -/
private def onList (s : Session) : Key → AppState
  | .ctrl 'n' | .down => s.move .down 1
  | .ctrl 'p' | .up => s.move .up 1
  | .ctrl 'v' | .pageDown => s.move .down s.pageStep
  | .pageUp => s.move .up s.pageStep
  | .home => s.selectFirst
  | .endKey => s.selectLast
  | .ctrl 'l' => s.say .recentered
  | .enter => s.follow
  | .char ' ' => s.curate Curation.cycle
  | .tab => s.curate Curation.fold
  | .backTab => s.curate Curation.outdent
  | .ctrl 'o' => s.startInsert .before .newBlock
  | .ctrl 'k' => s.curate (Curation.delete .keep)
  | .ctrl 'y' => s.curate (Curation.paste .after)
  | .ctrl '/' => s.curate Curation.undo
  | .ctrl 's' => s.openCommand "search "
  | .ctrl 'g' => s.say .keyboardQuit
  | .ctrl 'h' => s.openHelp
  | .ctrl 'x' => (s.enter (.emacs (.list .ctrlX))).say (.emacsPending .ctrlX)
  | .ctrl 'c' => (s.enter (.emacs (.list .ctrlC))).say (.emacsPending .ctrlC)
  | .esc => (s.enter (.emacs (.list .esc))).say (.emacsPending .esc)
  | .alt c => onMeta s c
  | .altUp => s.curate Curation.moveUp
  | .altDown => s.curate Curation.moveDown
  | _ => s

/-- Minibuffer after `ESC`: the next key is a Meta editing command, then the prefix is spent. -/
private def onMinibufferMeta (s : Session) (prompt : Prompt) : Key → AppState
  | .char 'b' => s.compose prompt (·.edit LineBuffer.moveWordBackward)
  | .char 'f' => s.compose prompt (·.edit LineBuffer.moveWordForward)
  | .char 'd' => s.compose prompt (·.kill LineBuffer.killWordForward)
  | .backspace | .ctrl 'h' => s.compose prompt (·.kill LineBuffer.killWordBackward)
  | .esc => s.leavePrompt prompt .escapeQuit
  | .ctrl 'g' => s.cancelPrompt prompt .keyboardQuit
  | _ => s.enter (.prompting .emacs prompt)

/-- Minibuffer (block text or `M-x` command) with no prefix pending. -/
private def onMinibuffer (s : Session) (prompt : Prompt) : Key → AppState
  | .ctrl 'g' => s.cancelPrompt prompt .keyboardQuit
  | .esc => (s.enter (.emacs (.minibuffer prompt .esc))).say .minibufferPending
  | .ctrl 'b' => s.compose prompt (·.edit LineBuffer.moveLeft)
  | .ctrl 'f' => s.compose prompt (·.edit LineBuffer.moveRight)
  | .ctrl 'y' => s.compose prompt (·.yank (Session.inputLimit prompt))
  | .ctrl 'h' => s.compose prompt (·.edit LineBuffer.deleteBackward)
  | key => s.promptCommon prompt key

/-- Help overlay: `C-c` only closes it (quitting is `C-x C-c`). -/
private def onHelp (s : Session) : Key → AppState
  | .ctrl 'c' => s.closeHelp
  | key => s.helpCommon key

/-- Emacs transition function: dispatch on the current `EmacsMode` state. -/
def step (s : Session) (mode : EmacsMode) (key : Key) : AppState :=
  match mode with
  | .list .idle => onList s key
  | .list .ctrlX => onCtrlX s.browse key
  | .list .ctrlC => onCtrlC s.browse key
  | .list .esc => onEsc s.browse key
  | .minibuffer prompt .idle => onMinibuffer s prompt key
  | .minibuffer prompt .esc => onMinibufferMeta s prompt key
  | .help _ => onHelp s key

end JournalApplication.Emacs
