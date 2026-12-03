import JournalApplication.Transitions.Actions

/-! Pure transition functions of the Emacs keymap: one function per `EmacsMode` state. -/

namespace JournalApplication.Emacs

private def newBlockHint : String :=
  "New block — Enter: save and continue, C-g: cancel"

/-- `M-<c>`, reached either as `Alt+<c>` or as `ESC` followed by `<c>`. -/
private def onMeta (s : Session) (c : Char) : AppState :=
  match c with
  | 'x' => s.openCommand
  | '<' => s.selectFirst
  | '>' => s.selectLast
  | 'v' => s.move false s.pageStep
  | 'w' => s.curate Curation.yank
  | 'e' => s.startEdit true
  | 'p' => s.curate Curation.moveUp
  | 'n' => s.curate Curation.moveDown
  | 'f' => s.curate Curation.indent
  | 'b' => s.curate Curation.outdent
  | ',' => s.goBack
  | _ => s.say s!"M-{c} is undefined"

/-- `C-x` was pressed: waiting for the rest of the chord. -/
private def onCtrlX (s : Session) : Key → AppState
  | .ctrl 'c' => s.requestQuit
  | .ctrl 's' => s.save
  | .char 's' => s.saveAll
  | .ctrl 'f' => s.openCommand "page "
  | .char 'b' | .ctrl 'b' => s.showPages
  | .char 'u' => s.curate Curation.undo
  | .char 'k' => s.curate (Curation.delete true)
  | .char 'a' => s.startInsert true newBlockHint
  | .char 'e' => s.startEdit true
  | .char 'h' => s.openHelp "Showing Emacs keybinding reference"
  | .ctrl 'g' | .esc => s.say "Quit (C-g)"
  | _ => s.say "C-x sequence undefined"

/-- `C-c` was pressed: waiting for the rest of the chord. -/
private def onCtrlC (s : Session) : Key → AppState
  | .ctrl 't' | .char 't' => s.curate Curation.cycle
  | .ctrl 'a' => s.startInsert true newBlockHint
  | .char 'a' => s.showAgenda
  | .ctrl 'e' | .char 'e' => s.startEdit true
  | .ctrl 'k' => s.curate (Curation.delete true)
  | .ctrl 's' => s.openCommand "schedule "
  | .ctrl 'd' => s.openCommand "deadline "
  | .ctrl 'o' => s.follow
  | .ctrl 'b' | .char 'b' => s.showBacklinks
  | .char 'l' => s.copyRef
  | .char 'r' => s.showBlockRefs
  | .ctrl 'p' => s.journalStep false
  | .ctrl 'n' => s.journalStep true
  | .char 'j' => s.goToday
  | .char 'f' => s.toggleFeed
  | .char 'm' => s.switchKeymap .helix
  | .char '?' | .char 'h' => s.openHelp "Showing Emacs keybinding help"
  | .ctrl 'g' | .esc => s.say "Quit (C-g)"
  | _ => s.say "C-c sequence undefined"

/-- `ESC` was pressed in the outline: the next key is read as a Meta chord. -/
private def onEsc (s : Session) : Key → AppState
  | .char c => onMeta s c
  | .up => s.curate Curation.moveUp
  | .down => s.curate Curation.moveDown
  | .right => s.curate Curation.indent
  | .left => s.curate Curation.outdent
  | .ctrl 'g' | .esc => s.say "Quit"
  | _ => s.say "ESC sequence undefined"

/-- The outline with no prefix key pending. -/
private def onList (s : Session) : Key → AppState
  | .ctrl 'n' | .down => s.move true 1
  | .ctrl 'p' | .up => s.move false 1
  | .ctrl 'v' | .pageDown => s.move true s.pageStep
  | .pageUp => s.move false s.pageStep
  | .home => s.selectFirst
  | .endKey => s.selectLast
  | .ctrl 'l' => s.say "Recentered (C-l)"
  | .enter => s.follow
  | .char ' ' => s.curate Curation.cycle
  | .tab => s.curate Curation.fold
  | .backTab => s.curate Curation.outdent
  | .ctrl 'o' => s.startInsert false newBlockHint
  | .ctrl 'k' => s.curate (Curation.delete true)
  | .ctrl 'y' => s.curate (Curation.paste true)
  | .ctrl '/' => s.curate Curation.undo
  | .ctrl 's' => s.openCommand "search "
  | .ctrl 'g' => s.say "Quit (C-g)"
  | .ctrl 'h' => s.openHelp "Showing Emacs keybinding reference"
  | .ctrl 'x' =>
    (s.enter (.emacs (.list .ctrlX))).say
      "C-x-  [C-s:save  s:save all  C-f:find page  b:pages  u:undo  a:add  e:edit  C-c:quit]"
  | .ctrl 'c' =>
    (s.enter (.emacs (.list .ctrlC))).say
      "C-c-  [C-t:todo C-a:add C-e:edit C-s:sched C-o:follow b:backlinks a:agenda l:copy ref r:refs]"
  | .esc =>
    (s.enter (.emacs (.list .esc))).say
      "ESC-  [x:M-x  <:first  >:last  v:pgup  w:copy  e:edit  p/n:move  f/b:indent  ,:back]"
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
  | .esc => s.leavePrompt prompt "Quit (ESC ESC)"
  | .ctrl 'g' => s.cancelPrompt prompt "Quit (C-g)"
  | _ => s.enter (.prompting .emacs prompt)

/-- Minibuffer (block text or `M-x` command) with no prefix pending. -/
private def onMinibuffer (s : Session) (prompt : Prompt) : Key → AppState
  | .ctrl 'g' => s.cancelPrompt prompt "Quit (C-g)"
  | .esc =>
    (s.enter (.emacs (.minibuffer prompt true))).say
      "ESC-  [b:word-back  f:word-fwd  d:kill-word  Bksp:back-kill  ESC:done  C-g:cancel]"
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
  | .minibuffer prompt false => onMinibuffer s prompt key
  | .minibuffer prompt true => onMinibufferMeta s prompt key
  | .help => onHelp s key

end JournalApplication.Emacs
