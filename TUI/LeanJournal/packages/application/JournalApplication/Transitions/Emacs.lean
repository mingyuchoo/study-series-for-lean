import JournalApplication.Transitions.Actions

/-! Pure transition functions of the Emacs keymap: one function per `EmacsMode` state. -/

namespace JournalApplication.Emacs

/-- `M-<c>`, reached either as `Alt+<c>` or as `ESC` followed by `<c>`. -/
private def onMeta (s : Session) (c : Char) : AppState :=
  match c with
  | 'x' => s.startCommand
  | '<' => (s.selectAt 0).say "Beginning of buffer (M-<)"
  | '>' => (s.selectAt s.lastIndex).say "End of buffer (M->)"
  | 'v' => (s.moveSelection (· - s.pageStep)).say "Scroll down (M-v)"
  | 'w' => s.curate Curation.yank
  | 'e' => s.startEdit true
  | 'p' => s.curate Curation.moveUp
  | 'n' => s.curate Curation.moveDown
  | _ => s.say s!"M-{c} is undefined"

/-- `C-x` was pressed: waiting for the rest of the chord. -/
private def onCtrlX (s : Session) : Key → AppState
  | .ctrl 'c' => .halted
  | .char 'u' => s.curate Curation.undo
  | .char 'k' => s.curate (Curation.delete true)
  | .char 'a' | .ctrl 'f' => s.startAdd .appendEnd "New task title (C-x a), Enter to save"
  | .char 'e' => s.startEdit true
  | .char 'h' => s.openHelp "Showing Emacs keybinding reference"
  | .ctrl 'g' | .esc => s.say "Quit (C-g)"
  | _ => s.say "C-x sequence undefined"

/-- `C-c` was pressed: waiting for the rest of the chord. -/
private def onCtrlC (s : Session) : Key → AppState
  | .ctrl 't' | .char 't' => s.curate Curation.toggle
  | .ctrl 'a' | .char 'a' => s.startAdd .appendEnd "New task title (C-c C-a), Enter to save"
  | .ctrl 'e' | .char 'e' => s.startEdit true
  | .ctrl 'k' | .char 'd' => s.curate (Curation.delete true)
  | .char 'm' => s.switchKeymap .helix
  | .char '?' | .char 'h' => s.openHelp "Showing Emacs keybinding help"
  | .ctrl 'g' | .esc => s.say "Quit (C-g)"
  | _ => s.say "C-c sequence undefined"

/-- `ESC` was pressed in the list: the next key is read as a Meta chord. -/
private def onEsc (s : Session) : Key → AppState
  | .char c => onMeta s c
  | .up => s.curate Curation.moveUp
  | .down => s.curate Curation.moveDown
  | .ctrl 'g' | .esc => s.say "Quit"
  | _ => s.say "ESC sequence undefined"

/-- The task list with no prefix key pending. -/
private def onList (s : Session) : Key → AppState
  | .ctrl 'n' | .down => (s.moveSelection (· + 1)).say "Next line (C-n)"
  | .ctrl 'p' | .up => (s.moveSelection (· - 1)).say "Previous line (C-p)"
  | .ctrl 'v' | .pageDown => (s.moveSelection (· + s.pageStep)).say "Scroll up (C-v)"
  | .pageUp => (s.moveSelection (· - s.pageStep)).say "Scroll down (M-v)"
  | .home => (s.selectAt 0).say "Beginning of buffer (M-<)"
  | .endKey => (s.selectAt s.lastIndex).say "End of buffer (M->)"
  | .ctrl 'l' => s.say "Recentered (C-l)"
  | .enter | .char ' ' => s.curate Curation.toggle
  | .ctrl 'o' => s.startAdd (.insertAbove s.board.selected) "Open task (C-o), Enter to save"
  | .ctrl 'k' => s.curate (Curation.delete true)
  | .ctrl 'y' => s.curate (Curation.paste true)
  | .ctrl '/' => s.curate Curation.undo
  | .ctrl 'g' => s.say "Quit (C-g)"
  | .ctrl 'h' => s.openHelp "Showing Emacs keybinding reference"
  | .ctrl 'x' =>
    (s.enter (.emacs (.list .ctrlX))).say
      "C-x-  [C-c:quit  u:undo  k:kill  a:add  e:edit  h:help  C-g:cancel]"
  | .ctrl 'c' =>
    (s.enter (.emacs (.list .ctrlC))).say
      "C-c-  [C-t:toggle  C-a:add  C-e:edit  C-k:kill  m:keymap  C-g:cancel]"
  | .esc =>
    (s.enter (.emacs (.list .esc))).say
      "ESC-  [x:M-x  <:first  >:last  v:pgup  w:copy  e:edit  p/n:move  C-g:cancel]"
  | .alt c => onMeta s c
  | .altUp => s.curate Curation.moveUp
  | .altDown => s.curate Curation.moveDown
  | .tab => s.switchKeymap .helix
  | _ => s

/-- Minibuffer after `ESC`: the next key is a Meta editing command, then the prefix is spent. -/
private def onMinibufferMeta (s : Session) (prompt : Prompt) : Key → AppState
  | .char 'b' => s.compose prompt (·.edit LineBuffer.moveWordBackward)
  | .char 'f' => s.compose prompt (·.edit LineBuffer.moveWordForward)
  | .char 'd' => s.compose prompt (·.kill LineBuffer.killWordForward)
  | .backspace | .ctrl 'h' => s.compose prompt (·.kill LineBuffer.killWordBackward)
  | .esc | .ctrl 'g' => s.cancelPrompt "Quit (ESC)"
  | _ => s.enter (.prompting .emacs prompt)

/-- Minibuffer (task title or `M-x` command) with no prefix pending. -/
private def onMinibuffer (s : Session) (prompt : Prompt) : Key → AppState
  | .ctrl 'g' => s.cancelPrompt "Quit (C-g)"
  | .esc =>
    (s.enter (.emacs (.minibuffer prompt true))).say
      "ESC-  [b:word-back  f:word-fwd  d:kill-word  Bksp:back-kill  ESC:cancel]"
  | .ctrl 'b' => s.compose prompt (·.edit LineBuffer.moveLeft)
  | .ctrl 'f' => s.compose prompt (·.edit LineBuffer.moveRight)
  | .ctrl 'y' => s.compose prompt (·.yank Session.maxInputLen)
  | .ctrl 'h' => s.compose prompt (·.edit LineBuffer.deleteBackward)
  | key => s.promptCommon prompt key

/-- Help overlay: unlike Helix, `C-c` only closes it (quitting is `C-x C-c`). -/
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
