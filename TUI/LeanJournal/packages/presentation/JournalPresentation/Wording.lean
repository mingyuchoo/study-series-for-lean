import JournalApplication.Machine.Notice

/-! The words of the user interface: every `Notice` and `Report` the application can
produce, spelled out. Key names follow the keymap the notice is shown under. -/

namespace JournalPresentation.Wording

open JournalApplication JournalDomain

/-- What stands in for a block that has no text. -/
def emptyBlock : String :=
  "(empty block)"

/-- A short name for the block with heading text `head`. -/
def blockLabel (head : String) : String :=
  if head.isEmpty then emptyBlock
  else if head.length ≤ 40 then head else String.ofList (head.toList.take 39) ++ "…"

/-- What a block reference is shown as, given the text of the block it refers to. -/
def refText (text : String) : String :=
  if (Text.trim text).isEmpty then emptyBlock else text

/-- The outcome of an outline edit, in words. -/
def report : Report → String
  | .marked head (some marker) => s!"{marker.label}: {blockLabel head}"
  | .marked head none => s!"Cleared keyword: {blockLabel head}"
  | .deleted head count .keep => s!"Deleted {count} block(s) (yanked): {blockLabel head}"
  | .deleted head count .discard => s!"Deleted {count} block(s): {blockLabel head}"
  | .yanked head count => s!"Yanked {count} block(s): {blockLabel head}"
  | .pasted count => s!"Pasted {count} block(s)"
  | .movedUp head => s!"Moved up: {blockLabel head}"
  | .movedDown head => s!"Moved down: {blockLabel head}"
  | .indented head => s!"Indented: {blockLabel head}"
  | .outdented head => s!"Outdented: {blockLabel head}"
  | .folded head => s!"Folded: {blockLabel head}"
  | .unfolded head => s!"Unfolded: {blockLabel head}"
  | .planned kind (some date) => s!"{kind.keyword}: {date.stamp}"
  | .planned kind none => s!"Removed {kind.keyword}"
  | .identified head => s!"Assigned an id: {blockLabel head}"
  | .added head => s!"Added: {blockLabel head}"
  | .updated head => s!"Updated: {blockLabel head}"
  | .undone => "Undone"
  | .redone => "Redone"
  | .nothingSelected => "No block selected"
  | .registerEmpty => "Yank register is empty"
  | .alreadyAtTop => "No sibling above"
  | .alreadyAtBottom => "No sibling below"
  | .cannotIndent => "Cannot indent: no previous sibling"
  | .cannotOutdent => "Cannot outdent: already at top level"
  | .nothingToFold => "Nothing to fold: block has no children"
  | .nothingToUndo => "Nothing to undo"
  | .nothingToRedo => "Nothing to redo"

/-- The hint shown while a Helix leader key waits for its second key. -/
private def helixPending : HelixPending → String
  | .idle => "Normal mode"
  | .goto =>
    "g-  [g:first  e:last  t:today  p:page  d:follow  r:backlinks  R:block refs  Esc:cancel]"
  | .space =>
    "SPC-  [w:save W:all f:search b:backlinks a:agenda p:pages j:feed c:calendar s:sched d:deadline k:keymap q:quit]"

/-- The hint shown while an Emacs prefix key waits for the rest of its chord. -/
private def emacsPending : EmacsPrefix → String
  | .idle => "Ready"
  | .ctrlX =>
    "C-x-  [C-s:save  s:save all  C-f:find page  b:pages  u:undo  a:add  e:edit  C-c:quit]"
  | .ctrlC =>
    "C-c-  [C-t:todo C-a:add C-e:edit C-s:sched C-o:follow b:backlinks a:agenda l:copy ref r:refs]"
  | .esc => "ESC-  [x:M-x  <:first  >:last  v:pgup  w:copy  e:edit  p/n:move  f/b:indent  ,:back]"

private def emacsPrefixName : EmacsPrefix → String
  | .idle => "Key"
  | .ctrlX => "C-x"
  | .ctrlC => "C-c"
  | .esc => "ESC"

/-- The title of a result list. -/
def listing : Listing → String
  | .backlinks target => s!"Backlinks to {target.title}"
  | .search query => s!"Search: {query}"
  | .agenda => "Agenda"
  | .pages => "Pages"
  | .blockRefs => "References to block"
  | .links => "Links in block"

/-- One line of a result list. -/
def hit (hit : Hit) : String :=
  match hit.label, hit.page with
  | .page, page => s!"Page: {page.title}"
  | .block head, page => s!"{page.title} › {head}"
  | .task plan overdue head, page =>
    let whenText := (plan.map fun (_, date) => date.iso).getD "          "
    let tag :=
      match plan with
      | some (.deadline, _) => "D"
      | some (.scheduled, _) => "S"
      | none => " "
    let flag := if overdue then "!" else " "
    s!"{whenText} {tag}{flag} {head}  · {page.title}"
  | .entry dirty, page =>
    let flag := if dirty then " [+]" else ""
    match page with
    | .journal date => s!"Journal  {date.iso} {date.weekdayName}{flag}"
    | .named _ => s!"Page     {page.title}{flag}"
  | .link name, _ => name

/-- A notice in words, as shown on the status line under `keymap`. -/
def notice (keymap : Keymap) : Notice → String
  | .ready => "Ready"
  | .welcome today =>
    let hint :=
      match keymap with
      | .helix => "o: new block  :w save  ? help"
      | .emacs => "C-o: new block  C-x C-s save  C-h help"
    s!"Journal {today.iso} {today.weekdayName} — {hint}"
  | .report outcome => report outcome
  | .continued outcome => s!"{report outcome} — Enter on an empty block ends"
  | .newBlock =>
    match keymap with
    | .helix => "New block — Enter: save and continue, Esc: done"
    | .emacs => "New block — Enter: save and continue, C-g: cancel"
  | .newBlockBelow => "New block — Enter: save and continue below"
  | .editingBlock => "Edit block — Enter: save and continue below"
  | .cannotIndentHere => "Cannot indent here"
  | .cannotOutdentHere => "Cannot outdent here"
  | .editDiscarded => "Done"
  | .noChanges => "No changes"
  | .cancelled => "Cancelled"
  | .noBlockSelected => "No block selected"
  | .idNotUuid id => s!"Cannot refer to this block: its id ({id}) is not a UUID"
  | .refCopied id =>
    let paste :=
      match keymap with
      | .helix => "C-r"
      | .emacs => "C-y"
    s!"Copied (({id})) — {paste} pastes it while editing a block"
  | .lengthLimit limit => s!"Maximum length ({limit}) reached"
  | .helixPending pending => helixPending pending
  | .helixCancelled .goto => "Goto cancelled"
  | .helixCancelled .space => "Space mode cancelled"
  | .helixCancelled .idle => "Cancelled"
  | .helixUnbound .goto => "Unknown goto target"
  | .helixUnbound .space => "Unknown Space command"
  | .helixUnbound .idle => "Unknown key"
  | .normalMode =>
    match keymap with
    | .helix => "Returned to Normal mode"
    | .emacs => "Returned to the outline"
  | .emacsPending pending => emacsPending pending
  | .emacsUnbound pending => s!"{emacsPrefixName pending} sequence undefined"
  | .minibufferPending =>
    "ESC-  [b:word-back  f:word-fwd  d:kill-word  Bksp:back-kill  ESC:done  C-g:cancel]"
  | .metaUndefined c => s!"M-{c} is undefined"
  | .keyboardQuit => "Quit (C-g)"
  | .prefixQuit => "Quit"
  | .escapeQuit => "Quit (ESC ESC)"
  | .recentered => "Recentered (C-l)"
  | .firstBlock => "First block"
  | .lastBlock => "Last block"
  | .alreadyOn page => s!"Already on {page.title}"
  | .opened page => s!"Opened {page.title}"
  | .created page => s!"New page: {page.title}"
  | .noPreviousPage => "No previous page"
  | .feedOn => "Journal feed on — moving past the edge of a day enters the next one"
  | .feedOff => "Journal feed off"
  | .calendarOn => "Calendar on — days with a journal are bright (needs a terminal 72 columns wide)"
  | .calendarOff => "Calendar off"
  | .found list count => s!"{listing list}: {count} result(s) — Enter opens, q closes"
  | .nothingFound list => s!"{listing list}: nothing found"
  | .searchNeedsQuery => "Search for what? (search <text>)"
  | .noLinks => "No [[link]], #tag or ((block ref)) in this block"
  | .refMissing => "The referenced block is not in the graph"
  | .blockHasNoId => "References to block: nothing found (the block has no id yet)"
  | .resultsClosed => "Closed results"
  | .resultsHint => "Result list — ↑/↓: move  Enter: open  q: close"
  | .saving page => s!"Saving {page.path}…"
  | .savingAll count => s!"Saving {count} file(s)…"
  | .nothingToSave => "No changes to save"
  | .unsaved count =>
    let advice :=
      match keymap with
      | .helix => ":w saves, :wq saves and quits, :q! discards"
      | .emacs => "C-x C-s saves, M-x wq saves and quits, M-x quit! discards"
    s!"{count} unsaved page(s) — {advice}"
  | .saveFailed page error => s!"Save failed ({page.path}): {error}"
  | .wrote page => s!"Wrote {page.path}"
  | .reloading => "Reloading graph…"
  | .reloaded files => s!"Reloaded {files} file(s)"
  | .reloadedChanged files page => s!"Reloaded {files} file(s); {page.title} changed on disk"
  | .commandPrompt =>
    match keymap with
    | .helix => "Command (:w :q :page <name> :search <text> :agenda :backlinks :help)"
    | .emacs => "M-x command (save, quit, page <name>, search <text>, agenda, backlinks, help)"
  | .commandCancelled => "Command cancelled"
  | .unknownCommand raw => s!"Unknown command: {raw}"
  | .unrecognisedDate raw => s!"Unrecognised date: {raw} (try 2026-12-24, today, +3 or none)"
  | .keymapSwitched target => s!"Switched keymap to {target.label}"
  | .helpShown =>
    match keymap with
    | .helix => "Showing Helix keybinding reference"
    | .emacs => "Showing Emacs keybinding reference"
  | .helpClosed => "Closed help"

end JournalPresentation.Wording
