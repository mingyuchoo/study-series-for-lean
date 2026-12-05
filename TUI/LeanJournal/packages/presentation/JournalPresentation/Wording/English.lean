import JournalPresentation.Wording.Basics

/-! The words of the user interface in English: every `Notice` and `Report` the application
can produce, the key reference and the labels of the screen. Key names follow the keymap
the text is shown under. -/

namespace JournalPresentation.Wording.English

open JournalApplication JournalDomain

/-- What stands in for a block that has no text. -/
def emptyBlock : String :=
  "(empty block)"

/-- A short name for the block with heading text `head`. -/
private def blockLabel (head : String) : String :=
  if head.isEmpty then emptyBlock else shorten head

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
    "SPC-  [w:save W:all f:search b:backlinks a:agenda p:pages j:feed c:calendar s:sched d:deadline k:keymap l:lang t:theme q:quit]"

/-- The hint shown while an Emacs prefix key waits for the rest of its chord. -/
private def emacsPending : EmacsPrefix → String
  | .idle => "Ready"
  | .ctrlX =>
    "C-x-  [C-s:save  s:save all  C-f:find page  b:pages  u:undo  a:add  e:edit  C-c:quit]"
  | .ctrlC =>
    "C-c-  [C-t:todo C-a:add C-e:edit C-s:sched C-o:follow b:backlinks a:agenda l:copy ref r:refs L:lang T:theme]"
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
  | .loadedWithSkipped count => s!"Skipped {count} unreadable file(s) — protected from overwrite"
  | .saveBlocked page => s!"Cannot save {page.title}: existing file on disk could not be read"
  | .commandPrompt =>
    match keymap with
    | .helix => "Command (:w :q :page <name> :search <text> :agenda :backlinks :help)"
    | .emacs => "M-x command (save, quit, page <name>, search <text>, agenda, backlinks, help)"
  | .commandCancelled => "Command cancelled"
  | .unknownCommand raw => s!"Unknown command: {raw}"
  | .unrecognisedDate raw => s!"Unrecognised date: {raw} (try 2026-12-24, today, +3 or none)"
  | .keymapSwitched target => s!"Switched keymap to {target.label}"
  | .languageSwitched language => s!"Language: {language.label}"
  | .themeSwitched theme => s!"Theme: {theme.name}"
  | .unknownLanguage raw => s!"Unknown language: {raw} (try en or ko)"
  | .unknownTheme raw => s!"Unknown theme: {raw} (try system, light or dark)"
  | .settingsNotSaved error => s!"The settings could not be saved: {error}"
  | .helpShown =>
    match keymap with
    | .helix => "Showing Helix keybinding reference"
    | .emacs => "Showing Emacs keybinding reference"
  | .helpClosed => "Closed help"

/-! ### The key reference -/

def helpSections : Keymap → List HelpSection
  | .helix =>
    [{  title := "Move"
        bindings :=
          [("j / ↓", "Next block"), ("k / ↑", "Previous block"), ("gg / Home", "First block"),
            ("ge / End", "Last block"), ("C-d / PgDn", "Half a page down"),
            ("C-u / PgUp", "Half a page up"), ("C-f", "A page down"), ("C-b", "A page up")] },
      { title := "Write"
        bindings :=
          [("o", "New block below"), ("O", "New block above"),
            ("a", "Edit the block (append at the end)"),
            ("i", "Edit the block (insert at the start)"),
            ("c", "Edit the block (change: start from empty)")] },
      { title := "While editing"
        bindings :=
          [("Enter", "Save and start the next block"), ("Esc", "Save and finish"),
            ("C-c", "Cancel"), ("Tab", "Indent the block"), ("S-Tab", "Outdent the block"),
            ("C-w", "Kill the word before the cursor"), ("C-u", "Kill to the start of the line"),
            ("C-k", "Kill to the end of the line"),
            ("C-r", "Paste killed text or a copied ((ref))")] },
      { title := "Structure"
        bindings :=
          [("Tab / >", "Indent the subtree"), ("S-Tab / <", "Outdent the subtree"),
            ("z", "Fold / unfold"), ("Alt+k / Alt+↑", "Move the subtree up"),
            ("Alt+j / Alt+↓", "Move the subtree down"),
            ("x / t", "Cycle TODO → DOING → DONE → none")] },
      { title := "Cut, copy, undo"
        bindings :=
          [("d", "Delete (and yank)"), ("Alt+d", "Delete without yanking"), ("y", "Yank"),
            ("p", "Paste below"), ("P", "Paste above"), ("u", "Undo"), ("U", "Redo")] },
      { title := "Links"
        bindings :=
          [("Enter / gd", "Follow [[link]], #tag or ((block ref))"), ("C-o", "Go back"),
            ("Y", "Copy a ((ref)) to this block"), ("gR", "References to this block"),
            ("gr / SPC b", "Backlinks to this page")] },
      { title := "Pages and journal"
        bindings :=
          [("[", "Previous day"), ("]", "Next day"), ("gt", "Today"), ("gp", "Open a page by name"),
            ("SPC p", "Page index"), ("SPC j", "Journal feed"),
            ("SPC c", "Show / hide the calendar")] },
      { title := "Search and tasks"
        bindings :=
          [("/ or SPC f", "Search the graph"), ("SPC a", "Agenda (open tasks)"),
            ("SPC s", "SCHEDULED (2026-12-24, today, +3, none)"),
            ("SPC d", "DEADLINE (same dates)")] },
      { title := "Files"
        bindings :=
          [(":w / SPC w", "Save the page"), (":wa / SPC W", "Save all pages"),
            (":wq", "Save and quit"), (":q / SPC q / C-c", "Quit"),
            (":q!", "Discard changes and quit"), (":page <name>", "Open or create a page"),
            (":reload", "Re-read the files from disk")] },
      { title := "Help and settings"
        bindings :=
          [("? / SPC h", "This help"), ("SPC k", "Switch to the Emacs keymap (:keymap emacs)"),
            ("SPC l", "Switch the language (:lang en, :lang ko)"),
            ("SPC t", "Next theme (:theme system, light, dark)"), (":", "Command line")] }]
  | .emacs =>
    [{  title := "Move"
        bindings :=
          [("C-n / ↓", "Next block"), ("C-p / ↑", "Previous block"), ("M-< / Home", "First block"),
            ("M-> / End", "Last block"), ("C-v / PgDn", "A page down"),
            ("M-v / PgUp", "A page up")] },
      { title := "Write"
        bindings :=
          [("C-o", "New block above"), ("C-c C-a", "New block below"),
            ("C-c C-e / M-e", "Edit the block")] },
      { title := "While editing"
        bindings :=
          [("Enter", "Save and start the next block"), ("ESC ESC", "Save and finish"),
            ("C-g", "Cancel"), ("Tab", "Indent the block"), ("S-Tab", "Outdent the block"),
            ("C-w", "Kill the word before the cursor"), ("C-u", "Kill to the start of the line"),
            ("C-k", "Kill to the end of the line"),
            ("C-y", "Paste killed text or a copied ((ref))")] },
      { title := "Structure"
        bindings :=
          [("M-→ / M-f", "Indent the subtree"), ("M-← / M-b", "Outdent the subtree"),
            ("Tab", "Fold / unfold (org-cycle)"), ("M-p / M-↑", "Move the subtree up"),
            ("M-n / M-↓", "Move the subtree down"),
            ("C-c C-t / Space", "Cycle TODO → DOING → DONE → none")] },
      { title := "Cut, copy, undo"
        bindings :=
          [("C-k", "Kill the subtree"), ("M-w", "Copy the subtree"), ("C-y", "Yank below"),
            ("C-/ or C-x u", "Undo"), ("M-x redo", "Redo")] },
      { title := "Links"
        bindings :=
          [("Enter / C-c C-o", "Follow [[link]], #tag or ((block ref))"), ("M-,", "Go back"),
            ("C-c l", "Copy a ((ref)) to this block"), ("C-c r", "References to this block"),
            ("C-c b", "Backlinks to this page")] },
      { title := "Pages and journal"
        bindings :=
          [("C-c C-p", "Previous day"), ("C-c C-n", "Next day"), ("C-c j", "Today"),
            ("C-x C-f", "Open a page by name"), ("C-x b", "Page index"), ("C-c f", "Journal feed"),
            ("C-c c", "Show / hide the calendar")] },
      { title := "Search and tasks"
        bindings :=
          [("C-s", "Search the graph"), ("C-c a", "Agenda (open tasks)"),
            ("C-c C-s", "SCHEDULED (2026-12-24, today, +3, none)"),
            ("C-c C-d", "DEADLINE (same dates)")] },
      { title := "Files"
        bindings :=
          [("C-x C-s", "Save the page"), ("C-x s", "Save all pages"), ("C-x C-c", "Quit"),
            ("M-x quit!", "Discard changes and quit"),
            ("M-x reload", "Re-read the files from disk")] },
      { title := "Help and settings"
        bindings :=
          [("C-h / C-c ?", "This help"), ("C-c m", "Switch to the Helix keymap (M-x helix-mode)"),
            ("C-c L", "Switch the language (M-x lang en, lang ko)"),
            ("C-c T", "Next theme (M-x theme system, light, dark)"), ("M-x", "Command line")] }]

/-- The first row of a keymap's reference. -/
def helpTitle (keymap : Keymap) : String :=
  s!"{keymap.label} keymap (Tab: show the {keymap.toggle.label} keymap)"

/-! ### The labels of the screen -/

/-- What an empty page shows in place of its blocks. -/
def emptyHint : Keymap → String
  | .helix => "(Empty page — press 'o' to write the first block)"
  | .emacs => "(Empty page — press 'C-o' to write the first block)"

/-- What a day of the journal feed without blocks shows. -/
def noBlocks : String :=
  "(No blocks)"

/-- The keys listed at the bottom of the screen. -/
def bar : Bar → String
  | .help position => s!"j/k ↑/↓ C-d/C-u g/G: Scroll{position}  Tab: Other keymap  Esc/q/?: Close"
  | .command .helix => ":w  :wq  :q  :page <name>  :search <text>  :agenda  :help  (Enter/Esc)"
  | .command .emacs => "M-x save | quit | page <name> | search <text> | agenda | help (C-g)"
  | .editing .helix => "Enter:Save+Next Esc:Done C-c:Cancel Tab/S-Tab:Indent C-w/C-u/C-k:Kill"
  | .editing .emacs => "Enter:Save+Next ESC ESC:Done C-g:Cancel Tab:Indent C-k/C-y:Kill/Yank"
  | .results => "↑/↓ j/k C-n/C-p: Move   Enter: Open   q/Esc/C-g: Close"
  | .outline .helix => "j/k o:New a:Edit x:TODO Tab:Indent z:Fold /:Search [ ]:Day :w Save ?:Help"
  | .outline .emacs => "C-n/p C-o:New C-c C-e:Edit C-c C-t:TODO C-s:Search C-x C-s:Save C-h:Help"

/-- A day as the journal names it: `Dec 3rd, 2026 (Thu)`. -/
def day (date : Date) : String :=
  s!"{date.title} ({date.weekdayName})"

/-- The month a calendar shows: `Dec 2026`. -/
def month (date : Date) : String :=
  s!"{date.monthName} {date.year}"

/-- The weekdays above the calendar's columns, three cells each, from Sunday. -/
def weekdays : String :=
  " Su Mo Tu We Th Fr Sa"

/-- What is on the board, for the summary bar. -/
def heading (layout : JournalLayout) : PageId → String
  | .journal date =>
    let kind :=
      match layout with
      | .feed => "Journal feed"
      | .single => "Journal"
    s!"{kind}: {day date}"
  | .named name => s!"Page: {name}"

/-- The size of the page on the board and the number of pages with unsaved changes. -/
def counts (blocks openTasks unsaved : Nat) : String :=
  let pending := if unsaved > 0 then s!", {unsaved} unsaved" else ""
  s!"{blocks} blocks, {openTasks} open{pending}"

/-- What the status line begins with. -/
def statusLabel : String :=
  "Status: "

end JournalPresentation.Wording.English
