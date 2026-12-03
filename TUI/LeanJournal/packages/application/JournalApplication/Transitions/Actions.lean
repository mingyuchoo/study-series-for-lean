import JournalApplication.Machine.Command
import JournalApplication.Machine.Key
import JournalApplication.Machine.Session

/-! Keymap-independent transitions. Both keymaps bind their keys to these. -/

namespace JournalApplication

open JournalDomain

namespace Session

/-! ### Moving around the page -/

/-- Move the cursor within the page. (`move`, below, also crosses days in the feed.) -/
private def moveWithin (s : Session) (down : Bool) (count : Nat) : Session :=
  s.moveSelection (·.moveBy down count)

def selectFirst (s : Session) : Session :=
  (s.moveSelection Board.selectFirst).say "First block"

def selectLast (s : Session) : Session :=
  (s.moveSelection Board.selectLast).say "Last block"

/-! ### Editing a block in place -/

/-- Create an empty sibling after (or before) the selected block and start typing in it. -/
def startInsert (s : Session) (after : Bool) (msg : String) : Session :=
  let origin := s.board
  let (page, pos) := origin.page.insertNear after origin.selected #[{}]
  let grown : Session := { s with board := { page := page, selected := pos } }
  (grown.enter (.prompting s.keymap { purpose := .block origin true })).say msg

/-- Start typing in the selected block (or in a new one if the page is empty). -/
def startEdit (s : Session) (cursorAtEnd : Bool) (clearText : Bool := false) : Session :=
  match s.board.focused? with
  | some block =>
    let text := if clearText then "" else block.headText
    (s.enter
          (.prompting s.keymap
            { purpose := .block s.board false
              draft := LineBuffer.ofString text cursorAtEnd })).say
      "Edit block — Enter: save and continue below"
  | none => s.startInsert true "New block — Enter: save and continue below"

/-- Indent or outdent the block being edited, without leaving the edit. -/
def nudge (s : Session) (deeper : Bool) : Session :=
  let moved :=
    if deeper then s.board.page.indent s.board.selected else s.board.page.outdent s.board.selected
  match moved with
  | some page => { s with board := { s.board with page := page } }
  | none => s.say (if deeper then "Cannot indent here" else "Cannot outdent here")

/-- Finish a block edit. A blank new block is thrown away; anything else is saved into the
outline (undoable back to `origin`). With `andContinue`, typing goes on in a new block below. -/
def finishBlock (s : Session) (origin : Board) (fresh : Bool) (draft : String)
    (andContinue : Bool) : Session :=
  let text := Text.trim draft
  if fresh && text.isEmpty then ({ s with board := origin } : Session).browse.say "Done"
  else
    let changed : Board :=
      { s.board with page := s.board.page.modify s.board.selected (·.withHead text) }
    let settled : Session := { s with board := changed }
    if changed.page == origin.page then settled.browse.say "No changes"
    else
      let label := ((changed.focused?).map blockLabel).getD ""
      let report := if fresh then Report.added label else Report.updated label
      let saved := settled.browse.curate (Curation.adopt origin changed report)
      if andContinue then
        saved.startInsert true s!"{report.describe} — Enter on an empty block ends"
      else saved

/-- Leave the prompt without saving; a block edit puts the outline back as it was. -/
def cancelPrompt (s : Session) (prompt : Prompt) (msg : String) : Session :=
  let restored : Session :=
    match prompt.purpose with
    | .block origin _ => { s with board := origin }
    | .command => s
  restored.browse.say msg

/-! ### Commands, help and keymaps -/

/-- Open the command prompt (`:` in Helix, `M-x` in Emacs), optionally pre-filled. -/
def openCommand (s : Session) (prefill : String := "") : Session :=
  let hint :=
    match s.keymap with
    | .helix => "Command (:w :q :page <name> :search <text> :agenda :backlinks :help)"
    | .emacs => "M-x command (save, quit, page <name>, search <text>, agenda, backlinks, help)"
  (s.enter (.prompting s.keymap { purpose := .command, draft := LineBuffer.ofString prefill })).say
    hint

def switchKeymap (s : Session) (keymap : Keymap) : Session :=
  (s.enter (s.dialogue.withKeymap keymap)).say s!"Switched keymap to {keymap.label}"

def openHelp (s : Session) (msg : String) : Session :=
  (s.enter (.helping s.keymap)).say msg

def closeHelp (s : Session) : Session :=
  s.browse.say "Closed help"

/-! ### Navigating the graph -/

/-- Put another page on the board. Unsaved changes stay in the library. -/
def openPage (s : Session) (target : PageId) (remember : Bool := true) : Session :=
  let synced := s.sync
  let doc := synced.library.get target
  if doc.id.same s.current then synced.closeLens.browse.say s!"Already on {doc.id.title}"
  else
    { synced with
      current := doc.id
      board := { page := doc.page }
      history := {}
      lens := .outline
      dialogue := .browsing s.keymap
      trail := if remember then s.current :: s.trail else s.trail
      status := if doc.isPresent then s!"Opened {doc.id.title}" else s!"New page: {doc.id.title}" }

/-- Jump to a place named by a result list. -/
def openHit (s : Session) (hit : Hit) : Session :=
  let opened := if hit.page.same s.current then s.closeLens.browse else s.openPage hit.page
  match hit.block with
  | some idx => (opened.selectAt idx).say s!"Opened {hit.page.title}"
  | none => opened

/-- Move the cursor by `count` visible blocks. In the journal feed, a move that is stuck at
the edge of a day carries on into the neighbouring day. -/
def move (s : Session) (down : Bool) (count : Nat) : Session :=
  let moved := s.moveWithin down count
  if moved.board.selected != s.board.selected then moved
  else
    match s.feedNeighbour? down with
    | some date =>
      let opened := s.openPage (.journal date) false
      if down then opened else opened.moveSelection Board.selectLast
    | none => moved

def goBack (s : Session) : Session :=
  match s.trail with
  | [] => s.say "No previous page"
  | previous :: rest => { s.openPage previous false with trail := rest }

def goToday (s : Session) : Session :=
  s.openPage (.journal s.today)

/-- The journal of the day after (or before) the one on the board. -/
def journalStep (s : Session) (forward : Bool) : Session :=
  match s.current with
  | .journal date => s.openPage (.journal (if forward then date.next else date.prev))
  | .named _ => s.goToday

/-- Turn the journal feed on (going to today's journal from a named page) or off. -/
def toggleFeed (s : Session) : Session :=
  if s.feed then ({ s with feed := false } : Session).say "Journal feed off"
  else
    let fed : Session := { s with feed := true }
    (if s.current.isJournal then fed else fed.goToday).say
      "Journal feed on — moving past the edge of a day enters the next one"

def withResults (s : Session) (results : Results) : Session :=
  { s with lens := .results results }

/-- Show a result list, or say that it came out empty. -/
def showResults (s : Session) (results : Results) : Session :=
  if results.hits.isEmpty then s.closeLens.say s!"{results.title}: nothing found"
  else
    ({ s with lens := .results results } : Session).say
      s!"{results.title}: {results.hits.size} result(s) — Enter opens, q closes"

def showBacklinks (s : Session) : Session :=
  s.showResults (Inquiry.backlinks s.sync.library s.current)

def showAgenda (s : Session) : Session :=
  s.showResults (Inquiry.agenda s.sync.library s.today)

def showPages (s : Session) : Session :=
  s.showResults (Inquiry.pages s.sync.library)

def search (s : Session) (query : String) : Session :=
  if query.isEmpty then s.say "Search for what? (search <text>)"
  else s.showResults (Inquiry.search s.sync.library query)

/-- Follow the link or block reference in the selected block; several are offered as a list. -/
def follow (s : Session) : Session :=
  match s.board.focused? with
  | none => s.say "No block selected"
  | some block =>
    let results := Inquiry.links s.sync.library block
    match results.hits.toList with
    | [] =>
      if (Link.blockRefs block.fullText).isEmpty then
        s.say "No [[link]], #tag or ((block ref)) in this block"
      else s.say "The referenced block is not in the graph"
    | [hit] =>
      match hit.block with
      | some _ => s.openHit hit
      | none => s.openPage hit.page
    | _ => s.showResults results

/-! ### Block references -/

/-- An id no block of the graph carries yet, and the seed for the next one. -/
private def freshId (library : Library) : Nat → Nat → String × Nat
  | 0, seed => Uuid.generate seed
  | fuel + 1, seed =>
    let (id, next) := Uuid.generate seed
    if (library.findBlock? id).isSome then freshId library fuel next else (id, next)

/-- Put `((id))` for the selected block into the kill ring, to be yanked into a block that
is being edited. A block without an `:id:` property is given one first (undoable). -/
def copyRef (s : Session) : Session :=
  match s.board.focused? with
  | none => s.say "No block selected"
  | some block =>
    let (id, tagged) :=
      match block.id? with
      | some id => (id, s)
      | none =>
        let (id, seed) := freshId s.sync.library 8 s.seed
        (id, ({ s with seed := seed } : Session).curate (Curation.identify id))
    if !Uuid.isUuid id.toList then s.say s!"Cannot refer to this block: its id ({id}) is not a UUID"
    else
      let paste :=
        match s.keymap with
        | .helix => "C-r"
        | .emacs => "C-y"
      ({ tagged with killRing := Register.store s!"(({id}))" tagged.killRing } : Session).say
        s!"Copied (({id})) — {paste} pastes it while editing a block"

/-- List the blocks that refer to the selected block. -/
def showBlockRefs (s : Session) : Session :=
  match s.board.focused? with
  | none => s.say "No block selected"
  | some block =>
    match block.id? with
    | some id => s.showResults (Inquiry.blockRefs s.sync.library id)
    | none => s.say "References to block: nothing found (the block has no id yet)"

/-! ### Saving and quitting -/

/-- Ask for the current page to be written, if it has unsaved changes. -/
def save (s : Session) : Session :=
  let doc := s.document
  if doc.dirty then (s.request (.write doc.id doc.page)).say s!"Saving {doc.id.path}…"
  else s.say "No changes to save"

/-- Ask for every page with unsaved changes to be written. -/
def saveAll (s : Session) : Session :=
  let docs := s.dirtyDocs
  if docs.isEmpty then s.say "No changes to save"
  else
    (docs.foldl (fun acc doc => acc.request (.write doc.id doc.page)) s).say
      s!"Saving {docs.size} file(s)…"

/-- Quit, unless that would lose unsaved changes. -/
def requestQuit (s : Session) : AppState :=
  let count := s.dirtyDocs.size
  if count == 0 then .halted
  else
    let advice :=
      match s.keymap with
      | .helix => ":w saves, :wq saves and quits, :q! discards"
      | .emacs => "C-x C-s saves, M-x wq saves and quits, M-x quit! discards"
    s.browse.say s!"{count} unsaved page(s) — {advice}"

/-- Save everything, then quit once the writes have succeeded. -/
def saveAndQuit (s : Session) : AppState :=
  if s.dirtyDocs.isEmpty then .halted else ({ s.saveAll with closing := true } : Session)

/-- A write finished: record what is on disk now, or report the failure. -/
def onWritten (s : Session) (id : PageId) (page : Page) (error : Option String) : AppState :=
  match error with
  | some msg => ({ s with closing := false } : Session).say s!"Save failed ({id.path}): {msg}"
  | none =>
    let saved :=
      ({ s with library := s.library.markSaved id page } : Session).say s!"Wrote {id.path}"
    if saved.closing && saved.outbox.isEmpty then
      if saved.dirtyDocs.isEmpty then .halted else ({ saved with closing := false } : Session)
    else saved

/-- The graph was read again: adopt it, keeping pages with unsaved changes as they are. -/
def onScanned (s : Session) (files : List (String × String)) : Session :=
  let library := s.sync.library.refresh files
  let doc := library.get s.current
  let reloaded : Session := { s with library := library }
  if doc.page == s.board.page then reloaded.say s!"Reloaded {files.length} file(s)"
  else
    ({ reloaded with
            board := { page := doc.page, selected := s.board.selected }
            history := {} } :
          Session).say
      s!"Reloaded {files.length} file(s); {doc.id.title} changed on disk"

/-! ### Running commands -/

/-- Run a parsed command. -/
def execute (s : Session) (command : Command) : AppState :=
  let base := s.browse.closeLens
  match command with
  | .cancel => s.browse.say "Command cancelled"
  | .quit => base.requestQuit
  | .forceQuit => .halted
  | .write => base.save
  | .writeAll => base.saveAll
  | .writeQuit => base.saveAndQuit
  | .reload => (base.request .rescan).say "Reloading graph…"
  | .useKeymap keymap => base.switchKeymap keymap
  | .toggleKeymap => base.switchKeymap s.keymap.toggle
  | .help => base.openHelp "Showing keybinding reference"
  | .undo => base.curate Curation.undo
  | .redo => base.curate Curation.redo
  | .cycle => base.curate Curation.cycle
  | .delete => base.curate (Curation.delete true)
  | .paste => base.curate (Curation.paste true)
  | .edit => base.startEdit true
  | .indent => base.curate Curation.indent
  | .outdent => base.curate Curation.outdent
  | .fold => base.curate Curation.fold
  | .add none => base.startInsert true "New block — Enter: save and continue below"
  | .add (some text) => base.curate (Curation.append text)
  | .today => base.goToday
  | .feed => base.toggleFeed
  | .journalStep forward => base.journalStep forward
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
    if ["none", "clear", "off", "-"].contains (Text.trim raw).toLower then
      base.curate (Curation.plan kind none)
    else
      match Date.resolve? s.today raw with
      | some date => base.curate (Curation.plan kind (some date))
      | none => base.say s!"Unrecognised date: {raw} (try 2026-12-24, today, +3 or none)"
  | .unknown raw => base.say s!"Unknown command: {raw}"

/-- Enter pressed in a prompt: save the block or run the command. -/
def commitPrompt (s : Session) (prompt : Prompt) : AppState :=
  match prompt.purpose with
  | .block origin fresh => s.finishBlock origin fresh prompt.draft.toString true
  | .command => s.execute (Command.parse prompt.draft.toString)

/-- Leave a block edit keeping what was typed (the command prompt is simply cancelled). -/
def leavePrompt (s : Session) (prompt : Prompt) (msg : String) : Session :=
  match prompt.purpose with
  | .block origin fresh => s.finishBlock origin fresh prompt.draft.toString false
  | .command => s.cancelPrompt prompt msg

/-- Editing keys shared by Helix insert mode and the Emacs minibuffer. -/
def promptCommon (s : Session) (prompt : Prompt) : Key → AppState
  | .enter => s.commitPrompt prompt
  | .tab => if prompt.isInline then s.nudge true else s
  | .backTab => if prompt.isInline then s.nudge false else s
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
    match
      Composition.type (inputLimit prompt) c { draft := prompt.draft, killRing := s.killRing } with
    | some _ => s.compose prompt (·.edit (·.insertChar c))
    | none => s.say s!"Maximum length ({inputLimit prompt}) reached"
  | _ => s

/-- Keys shared by both keymaps while the help overlay is open. -/
def helpCommon (s : Session) : Key → AppState
  | .tab => s.switchKeymap s.keymap.toggle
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
  | .esc | .char 'q' | .ctrl 'g' => s.closeLens.say "Closed results"
  | .char ':' | .alt 'x' => s.openCommand
  | .ctrl 'c' =>
    match s.keymap with
    | .helix => s.closeLens.requestQuit
    | .emacs => s.closeLens.say "Closed results"
  | _ => s.say "Result list — ↑/↓: move  Enter: open  q: close"

end Session

end JournalApplication
