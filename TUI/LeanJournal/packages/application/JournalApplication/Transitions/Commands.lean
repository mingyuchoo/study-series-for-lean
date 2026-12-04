import JournalApplication.Machine.Command
import JournalApplication.Transitions.Editing
import JournalApplication.Transitions.Lookup
import JournalApplication.Transitions.Saving

/-! Keymap-independent dispatch: parsed commands and the keys both keymaps share are bound
here to the transitions of the individual use cases. -/

namespace JournalApplication

open JournalDomain

namespace Session

/-! ### Commands, help and keymaps -/

/-- Open the command prompt (`:` in Helix, `M-x` in Emacs), optionally pre-filled. -/
def openCommand (s : Session) (prefill : String := "") : Session :=
  (s.enter (.prompting s.keymap { purpose := .command, draft := LineBuffer.ofString prefill })).say
    .commandPrompt

def switchKeymap (s : Session) (keymap : Keymap) : Session :=
  (s.enter (s.dialogue.withKeymap keymap)).say (.keymapSwitched keymap)

/-- Adopt new settings and ask for them to be kept for the next run. -/
private def adopt (s : Session) (preferences : Preferences) (notice : Notice) : Session :=
  if preferences == s.preferences then s.say notice
  else ({ s with preferences } : Session).request (.persist preferences) |>.say notice

def switchLanguage (s : Session) (language : Language) : Session :=
  s.adopt { s.preferences with language } (.languageSwitched language)

def switchTheme (s : Session) (theme : Theme) : Session :=
  s.adopt { s.preferences with theme } (.themeSwitched theme)

/-- `lang` alone switches to the other language; `lang <name>` selects one. -/
def chooseLanguage (s : Session) (raw : String) : Session :=
  if raw.isEmpty then s.switchLanguage s.preferences.language.toggle
  else
    match Language.parse? raw with
    | some language => s.switchLanguage language
    | none => s.say (.unknownLanguage raw)

/-- `theme` alone picks the next theme; `theme <name>` selects one. -/
def chooseTheme (s : Session) (raw : String) : Session :=
  if raw.isEmpty then s.switchTheme s.preferences.theme.next
  else
    match Theme.parse? raw with
    | some theme => s.switchTheme theme
    | none => s.say (.unknownTheme raw)

/-- The settings were stored, or could not be: only a failure is worth a word. -/
def onPersisted (s : Session) (error : Option String) : Session :=
  match error with
  | some msg => s.say (.settingsNotSaved msg)
  | none => s

def openHelp (s : Session) : Session :=
  (s.enter (.helping s.keymap)).say .helpShown

def closeHelp (s : Session) : Session :=
  s.browse.say .helpClosed

/-- Scroll the help overlay: `f` maps the current offset to the wanted one, which is kept
within the reference. Does nothing while help is closed. -/
def scrollHelp (s : Session) (f : Nat → Nat) : Session :=
  match s.helpScroll? with
  | some scroll => s.enter (.helping s.keymap (min s.helpScrollLimit (f scroll)))
  | none => s

/-! ### Running commands -/

/-- Run a parsed command. -/
def execute (s : Session) (command : Command) : AppState :=
  let base := s.browse.closeLens
  match command with
  | .cancel => s.browse.say .commandCancelled
  | .quit => base.requestQuit
  | .forceQuit => .halted
  | .write => base.save
  | .writeAll => base.saveAll
  | .writeQuit => base.saveAndQuit
  | .reload => (base.request .rescan).say .reloading
  | .useKeymap keymap => base.switchKeymap keymap
  | .toggleKeymap => base.switchKeymap s.keymap.toggle
  | .language raw => base.chooseLanguage raw
  | .theme raw => base.chooseTheme raw
  | .help => base.openHelp
  | .undo => base.curate Curation.undo
  | .redo => base.curate Curation.redo
  | .cycle => base.curate Curation.cycle
  | .delete => base.curate (Curation.delete .keep)
  | .paste => base.curate (Curation.paste .after)
  | .edit => base.startEdit .append
  | .indent => base.curate Curation.indent
  | .outdent => base.curate Curation.outdent
  | .fold => base.curate Curation.fold
  | .add none => base.startInsert .after .newBlockBelow
  | .add (some text) => base.curate (Curation.append text)
  | .today => base.goToday
  | .feed => base.toggleFeed
  | .calendar => base.toggleCalendar
  | .journalStep course => base.journalStep course
  | .back => base.goBack
  | .page none => base.showPages
  | .page (some name) => base.openPage (PageId.ofTitle name)
  | .search query => base.search query
  | .backlinks => base.showBacklinks
  | .agenda => base.showAgenda
  | .follow => base.follow
  | .copyRef => base.copyRef
  | .blockRefs => base.showBlockRefs
  | .plan kind raw =>
    if ["none", "clear", "off", "-"].contains raw.trimAscii.toString.toLower then
      base.curate (Curation.plan kind none)
    else
      match Date.resolve? s.today raw with
      | some date => base.curate (Curation.plan kind (some date))
      | none => base.say (.unrecognisedDate raw)
  | .unknown raw => base.say (.unknownCommand raw)

/-- Enter pressed in a prompt: save the block or run the command. -/
def commitPrompt (s : Session) (prompt : Prompt) : AppState :=
  match prompt.purpose with
  | .block origin edit => s.finishBlock origin edit prompt.draft.toString .nextBlock
  | .command => s.execute (Command.parse prompt.draft.toString)

/-- Leave a block edit keeping what was typed (the command prompt is simply cancelled). -/
def leavePrompt (s : Session) (prompt : Prompt) (notice : Notice) : Session :=
  match prompt.purpose with
  | .block origin edit => s.finishBlock origin edit prompt.draft.toString .rest
  | .command => s.cancelPrompt prompt notice

/-- Editing keys shared by Helix insert mode and the Emacs minibuffer. -/
def promptCommon (s : Session) (prompt : Prompt) : Key → AppState
  | .enter => s.commitPrompt prompt
  | .tab => if prompt.isInline then s.nudge .deeper else s
  | .backTab => if prompt.isInline then s.nudge .shallower else s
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
    match s.compose? prompt (·.type (inputLimit prompt) c) with
    | some typed => typed
    | none => s.say (.lengthLimit (inputLimit prompt))
  | _ => s

/-- Keys shared by both keymaps while the help overlay is open. -/
def helpCommon (s : Session) : Key → AppState
  | .tab => s.switchKeymap s.keymap.toggle
  | .down | .char 'j' | .ctrl 'n' => s.scrollHelp (· + 1)
  | .up | .char 'k' | .ctrl 'p' => s.scrollHelp (· - 1)
  | .pageDown | .ctrl 'd' | .ctrl 'f' | .ctrl 'v' => s.scrollHelp (· + s.halfPageStep)
  | .pageUp | .ctrl 'u' | .ctrl 'b' | .alt 'v' => s.scrollHelp (· - s.halfPageStep)
  | .home | .char 'g' | .alt '<' => s.scrollHelp fun _ => 0
  | .endKey | .char 'G' | .alt '>' => s.scrollHelp fun _ => s.helpScrollLimit
  | .esc | .ctrl 'g' | .char 'q' | .char '?' | .enter | .char ' ' => s.closeHelp
  | _ => s

/-- Keys while a result list is shown; the same under both keymaps. -/
def resultsCommon (s : Session) (results : Results) : Key → AppState
  | .up | .char 'k' | .ctrl 'p' => s.withResults (results.move (· - 1))
  | .down | .char 'j' | .ctrl 'n' => s.withResults (results.move (· + 1))
  | .pageDown | .ctrl 'd' | .ctrl 'f' | .ctrl 'v' =>
    s.withResults (results.move (· + s.halfPageStep))
  | .pageUp | .ctrl 'u' | .ctrl 'b' | .alt 'v' => s.withResults (results.move (· - s.halfPageStep))
  | .home | .alt '<' => s.withResults (results.move fun _ => 0)
  | .endKey | .alt '>' => s.withResults (results.move fun _ => results.hits.size)
  | .enter =>
    match results.focused? with
    | some hit => s.openHit hit
    | none => s.closeLens
  | .esc | .char 'q' | .ctrl 'g' => s.closeLens.say .resultsClosed
  | .char ':' | .alt 'x' => s.openCommand
  | .ctrl 'c' =>
    match s.keymap with
    | .helix => s.closeLens.requestQuit
    | .emacs => s.closeLens.say .resultsClosed
  | _ => s.say .resultsHint

end Session

end JournalApplication
