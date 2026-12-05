import JournalApplication.Contexts.Curation
import JournalApplication.Data.Results
import JournalApplication.Machine.Dialogue
import JournalApplication.Machine.Preferences

namespace JournalApplication

open JournalDomain

/-- What the application has to tell the user after a transition. A notice says *what*
happened, in terms of the application; how it is worded (and which keys it mentions under
which keymap) is decided by the presentation layer. -/
inductive Notice where
  | ready
  /-- The application just started on the journal of `today`. -/
  | welcome (today : Date)
  /-- The outcome of a `Curation` interaction. -/
  | report (report : Report)
  /-- A block edit was saved and typing goes on in a new block below. -/
  | continued (report : Report)
  -- Editing a block
  /-- A new block was opened from a keymap's own key. -/
  | newBlock
  /-- A new block was opened by a command, or because the page was empty. -/
  | newBlockBelow
  | editingBlock
  | cannotIndentHere
  | cannotOutdentHere
  /-- A blank new block was thrown away. -/
  | editDiscarded
  | noChanges
  | cancelled
  | noBlockSelected
  /-- The block's `:id:` is not a UUID, so it cannot be referred to. -/
  | idNotUuid (id : String)
  /-- `((id))` is in the kill ring. -/
  | refCopied (id : String)
  | lengthLimit (limit : Nat)
  -- Keymap states
  | helixPending (pending : HelixPending)
  | helixCancelled (pending : HelixPending)
  | helixUnbound (pending : HelixPending)
  | normalMode
  | emacsPending (pending : EmacsPrefix)
  | emacsUnbound (pending : EmacsPrefix)
  | minibufferPending
  | metaUndefined (c : Char)
  /-- `C-g`. -/
  | keyboardQuit
  /-- A pending `ESC` prefix was abandoned. -/
  | prefixQuit
  /-- `ESC ESC` in the command minibuffer. -/
  | escapeQuit
  | recentered
  -- Moving around
  | firstBlock
  | lastBlock
  | alreadyOn (page : PageId)
  | opened (page : PageId)
  | created (page : PageId)
  | noPreviousPage
  | feedOn
  | feedOff
  | calendarOn
  | calendarOff
  -- Looking things up
  | found (listing : Listing) (count : Nat)
  | nothingFound (listing : Listing)
  | searchNeedsQuery
  | noLinks
  | refMissing
  | blockHasNoId
  | resultsClosed
  | resultsHint
  -- Saving and quitting
  | saving (page : PageId)
  | savingAll (count : Nat)
  | nothingToSave
  | unsaved (count : Nat)
  | saveFailed (page : PageId) (error : String)
  | wrote (page : PageId)
  | reloading
  | reloaded (files : Nat)
  /-- The graph was read again and the page on the board had changed on disk. -/
  | reloadedChanged (files : Nat) (page : PageId)
  /-- One or more unreadable files on disk were skipped when loading or reloading. -/
  | loadedWithSkipped (count : Nat)
  /-- Refused to overwrite a page whose existing file on disk could not be read. -/
  | saveBlocked (page : PageId)
  -- Commands, help and keymaps
  | commandPrompt
  | commandCancelled
  | unknownCommand (raw : String)
  | unrecognisedDate (raw : String)
  | keymapSwitched (keymap : Keymap)
  | languageSwitched (language : Language)
  | themeSwitched (theme : Theme)
  /-- What was typed after `lang` names no language. -/
  | unknownLanguage (raw : String)
  /-- What was typed after `theme` names no theme. -/
  | unknownTheme (raw : String)
  /-- The settings apply to this run, but could not be stored for the next one. -/
  | settingsNotSaved (error : String)
  | helpShown
  | helpClosed
  deriving Repr, BEq, DecidableEq

end JournalApplication
