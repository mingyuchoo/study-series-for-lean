import JournalApplication.Machine.Command
import JournalApplication.Machine.Key
import JournalApplication.Machine.Session

/-! Keymap-independent transitions. Both keymaps bind their keys to these. -/

namespace JournalApplication

open JournalDomain

namespace Session

/-- Open the task prompt with an empty draft. -/
def startAdd (s : Session) (target : EditTarget) (msg : String) : Session :=
  (s.enter (.prompting s.keymap { purpose := .task target })).say msg

/-- Open the task prompt on the selected task's title (or start a new task if none). -/
def startEdit (s : Session) (cursorAtEnd : Bool) (clearText : Bool := false) : Session :=
  match Worklist.focused? s.board with
  | some item =>
    let text := if clearText then "" else item.title.text
    let verb := if clearText then "Change" else "Edit"
    (s.enter
          (.prompting s.keymap
            { purpose := .task (.editAt s.board.selected)
              draft := LineBuffer.ofString text cursorAtEnd })).say
      s!"{verb} task title, Enter to save"
  | none => s.startAdd .appendEnd "New task title, Enter to save"

/-- Open the command prompt (`:` in Helix, `M-x` in Emacs). -/
def startCommand (s : Session) : Session :=
  let hint :=
    match s.keymap with
    | .helix => "Command mode (:q, :keymap emacs, :add <title>, :clear-done, :help)"
    | .emacs => "M-x command (helix-mode, emacs-mode, add-task, clear-done, help, quit)"
  (s.enter (.prompting s.keymap { purpose := .command })).say hint

def switchKeymap (s : Session) (keymap : Keymap) : Session :=
  (s.enter (s.dialogue.withKeymap keymap)).say s!"Switched keymap to {keymap.label}"

def openHelp (s : Session) (msg : String) : Session :=
  (s.enter (.helping s.keymap)).say msg

def closeHelp (s : Session) : Session :=
  s.browse.say "Closed help"

/-- Leave the prompt without saving. -/
def cancelPrompt (s : Session) (msg : String) : Session :=
  s.browse.say msg

/-- Save the task prompt: blank drafts are ignored, anything else goes to the checklist. -/
def commitTask (s : Session) (target : EditTarget) (draft : String) : Session :=
  match TaskTitle.parse? draft with
  | some title => s.browse.curate (Curation.place target title)
  | none => s.browse.say "Empty task ignored"

/-- Run a parsed command. The only transition here that can halt the application. -/
def execute (s : Session) (command : Command) : AppState :=
  let base := s.browse
  match command with
  | .cancel => base.say "Command cancelled"
  | .quit => .halted
  | .useKeymap keymap => base.switchKeymap keymap
  | .toggleKeymap => base.switchKeymap s.keymap.toggle
  | .help => base.openHelp "Showing keybinding reference"
  | .clearDone => base.curate Curation.clearDone
  | .undo => base.curate Curation.undo
  | .redo => base.curate Curation.redo
  | .toggle => base.curate Curation.toggle
  | .delete => base.curate (Curation.delete true)
  | .paste => base.curate (Curation.paste true)
  | .edit => base.startEdit true
  | .add none => base.startAdd .appendEnd "New task title, Enter to save"
  | .add (some title) => base.curate (Curation.place .appendEnd title)
  | .unknown raw => base.say s!"Unknown command: {raw}"

/-- Enter pressed in a prompt: save the task or run the command. -/
def commitPrompt (s : Session) (prompt : Prompt) : AppState :=
  match prompt.purpose with
  | .task target => s.commitTask target prompt.draft.toString
  | .command => s.execute (Command.parse prompt.draft.toString)

/-- Prompt editing keys shared by Helix insert mode and the Emacs minibuffer. -/
def promptCommon (s : Session) (prompt : Prompt) : Key → AppState
  | .enter => s.commitPrompt prompt
  | .left => s.compose prompt (·.edit LineBuffer.moveLeft)
  | .right => s.compose prompt (·.edit LineBuffer.moveRight)
  | .home | .ctrl 'a' => s.compose prompt (·.edit LineBuffer.moveHome)
  | .endKey | .ctrl 'e' => s.compose prompt (·.edit LineBuffer.moveEnd)
  | .backspace => s.compose prompt (·.edit LineBuffer.deleteBackward)
  | .delete | .ctrl 'd' => s.compose prompt (·.edit LineBuffer.deleteForward)
  | .ctrl 'w' | .altBackspace => s.compose prompt (·.kill LineBuffer.killWordBackward)
  | .alt 'd' => s.compose prompt (·.kill LineBuffer.killWordForward)
  | .alt 'b' => s.compose prompt (·.edit LineBuffer.moveWordBackward)
  | .alt 'f' => s.compose prompt (·.edit LineBuffer.moveWordForward)
  | .ctrl 'k' => s.compose prompt (·.kill LineBuffer.killToEnd)
  | .ctrl 'u' => s.compose prompt (·.kill LineBuffer.killToStart)
  | .char c =>
    if prompt.draft.length < maxInputLen then s.compose prompt (·.edit (·.insertChar c))
    else s.say s!"Maximum length ({maxInputLen}) reached"
  | _ => s

/-- Keys shared by both keymaps while the help overlay is open. -/
def helpCommon (s : Session) : Key → AppState
  | .tab => s.switchKeymap s.keymap.toggle
  | .esc | .ctrl 'g' | .char 'q' | .char '?' | .enter | .char ' ' => s.closeHelp
  | _ => s

end Session

end JournalApplication
