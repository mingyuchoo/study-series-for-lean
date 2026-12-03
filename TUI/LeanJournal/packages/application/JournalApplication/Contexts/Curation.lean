import JournalApplication.Roles.Outliner
import JournalApplication.Roles.Register
import JournalApplication.Roles.Timeline

namespace JournalApplication

open JournalDomain

/-- What a curation interaction did (or why it did nothing). -/
inductive Report where
  | marked (label : String) (marker : Option Marker)
  | deleted (label : String) (count : Nat) (yanked : Bool)
  | yanked (label : String) (count : Nat)
  | pasted (count : Nat)
  | movedUp (label : String)
  | movedDown (label : String)
  | indented (label : String)
  | outdented (label : String)
  | folded (label : String)
  | unfolded (label : String)
  | planned (kind : Planning) (date : Option Date)
  | identified (label : String)
  | added (label : String)
  | updated (label : String)
  | undone
  | redone
  | nothingSelected
  | registerEmpty
  | alreadyAtTop
  | alreadyAtBottom
  | cannotIndent
  | cannotOutdent
  | nothingToFold
  | nothingToUndo
  | nothingToRedo
  deriving Repr, BEq, DecidableEq

/-- Human-readable status line for a report. -/
def Report.describe : Report → String
  | .marked label (some marker) => s!"{marker.label}: {label}"
  | .marked label none => s!"Cleared keyword: {label}"
  | .deleted label count true => s!"Deleted {count} block(s) (yanked): {label}"
  | .deleted label count false => s!"Deleted {count} block(s): {label}"
  | .yanked label count => s!"Yanked {count} block(s): {label}"
  | .pasted count => s!"Pasted {count} block(s)"
  | .movedUp label => s!"Moved up: {label}"
  | .movedDown label => s!"Moved down: {label}"
  | .indented label => s!"Indented: {label}"
  | .outdented label => s!"Outdented: {label}"
  | .folded label => s!"Folded: {label}"
  | .unfolded label => s!"Unfolded: {label}"
  | .planned kind (some date) => s!"{kind.keyword}: {date.stamp}"
  | .planned kind none => s!"Removed {kind.keyword}"
  | .identified label => s!"Assigned an id: {label}"
  | .added label => s!"Added: {label}"
  | .updated label => s!"Updated: {label}"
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

/-- Context "curate the outline": binds three objects to the roles they play while the
user edits blocks. The context knows nothing about keys, modes, files or rendering. -/
structure Curation (ω τ ρ : Type) where
  /-- Plays `Outliner`: the page being edited. -/
  outline : ω
  /-- Plays `Timeline`: remembers the outline before each change. -/
  timeline : τ
  /-- Plays `Register`: holds the last yanked or deleted subtree. -/
  register : ρ
  deriving Repr, BEq

/-! Interactions: each is a pure function `Curation → Curation × Report`. -/

namespace Curation

variable {ω τ ρ : Type} [Outliner ω] [Timeline τ ω] [Register ρ (Array Block)]

/-- Adopt a changed outline, checkpointing the previous one for undo. -/
private def commit (c : Curation ω τ ρ) (changed : ω) : Curation ω τ ρ :=
  { c with
    outline := changed, timeline := Timeline.checkpoint c.outline c.timeline }

private def focusLabel (c : Curation ω τ ρ) : String :=
  ((Outliner.focused? c.outline).map blockLabel).getD ""

/-- Advance the workflow keyword of the focused block. -/
def cycle (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Outliner.amend Block.cycleMarker c.outline with
  | some (block, changed) => (c.commit changed, .marked (blockLabel block) block.marker)
  | none => (c, .nothingSelected)

/-- Delete the focused subtree; with `keep` it is also stored in the register. -/
def delete (keep : Bool) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Outliner.removeFocused c.outline with
  | some (blocks, changed) =>
    let next := c.commit changed
    ({ next with register := if keep then Register.store blocks c.register else c.register },
      .deleted c.focusLabel blocks.size keep)
  | none => (c, .nothingSelected)

def yank (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Outliner.copyFocused c.outline with
  | some blocks =>
    ({ c with register := Register.store blocks c.register }, .yanked c.focusLabel blocks.size)
  | none => (c, .nothingSelected)

/-- Insert the registered subtree after (or before) the focused one. -/
def paste (after : Bool) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Register.peek c.register with
  | some blocks => (c.commit (Outliner.insertNear after blocks c.outline), .pasted blocks.size)
  | none => (c, .registerEmpty)

/-- Add a new block with the given heading text after the focused subtree. -/
def append (text : String) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  let block := ({} : Block).withHead text
  (c.commit (Outliner.insertNear true #[block] c.outline), .added (blockLabel block))

/-- Shared shape of the structural moves: apply it, or report why it is impossible. -/
private def reshapeWith (move : ω → Option ω) (done : String → Report) (refused : Report)
    (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match move c.outline with
  | some changed => (c.commit changed, done c.focusLabel)
  | none => (c, if (Outliner.focused? c.outline).isSome then refused else .nothingSelected)

def moveUp (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  c.reshapeWith Outliner.raiseFocused .movedUp .alreadyAtTop

def moveDown (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  c.reshapeWith Outliner.lowerFocused .movedDown .alreadyAtBottom

def indent (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  c.reshapeWith Outliner.indentFocused .indented .cannotIndent

def outdent (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  c.reshapeWith Outliner.outdentFocused .outdented .cannotOutdent

def fold (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Outliner.foldFocused c.outline with
  | some (isFolded, changed) =>
    (c.commit changed, if isFolded then .folded c.focusLabel else .unfolded c.focusLabel)
  | none => (c, if (Outliner.focused? c.outline).isSome then .nothingToFold else .nothingSelected)

/-- Set or remove the focused block's `SCHEDULED:` / `DEADLINE:` timestamp. -/
def plan (kind : Planning) (date : Option Date) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Outliner.amend (·.plan kind date) c.outline with
  | some (_, changed) => (c.commit changed, .planned kind date)
  | none => (c, .nothingSelected)

/-- Give the focused block the `:id:` property `id`, so that it can be referred to. -/
def identify (id : String) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Outliner.amend (·.withId id) c.outline with
  | some (block, changed) => (c.commit changed, .identified (blockLabel block))
  | none => (c, .nothingSelected)

/-- Finish an in-place edit: `changed` becomes the outline and `origin`, the outline as
it was before the edit began, is what undo returns to. -/
def adopt (origin changed : ω) (report : Report) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  ({ c with
      outline := changed, timeline := Timeline.checkpoint origin c.timeline },
    report)

def undo (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Timeline.rewind c.outline c.timeline with
  | some (previous, timeline) =>
    ({ c with
        outline := previous, timeline := timeline },
      .undone)
  | none => (c, .nothingToUndo)

def redo (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Timeline.replay c.outline c.timeline with
  | some (restored, timeline) =>
    ({ c with
        outline := restored, timeline := timeline },
      .redone)
  | none => (c, .nothingToRedo)

end Curation

end JournalApplication
