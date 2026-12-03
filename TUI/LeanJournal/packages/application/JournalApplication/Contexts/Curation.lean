import JournalApplication.Roles.Register
import JournalApplication.Roles.Timeline
import JournalApplication.Roles.Worklist

namespace JournalApplication

open JournalDomain

/-- What a curation interaction did (or why it did nothing). -/
inductive Report where
  | completed (title : TaskTitle)
  | reopened (title : TaskTitle)
  | deleted (title : TaskTitle) (yanked : Bool)
  | yanked (title : TaskTitle)
  | pasted (title : TaskTitle)
  | movedUp (title : TaskTitle)
  | movedDown (title : TaskTitle)
  | cleared (count : Nat)
  | added (title : TaskTitle)
  | updated (title : TaskTitle)
  | undone
  | redone
  | nothingSelected
  | nothingToDelete
  | nothingToYank
  | registerEmpty
  | alreadyAtTop
  | alreadyAtBottom
  | nothingToClear
  | nothingToUndo
  | nothingToRedo
  deriving Repr, BEq, DecidableEq

/-- Human-readable status line for a report. -/
def Report.describe : Report → String
  | .completed title => s!"Completed: {title}"
  | .reopened title => s!"Reopened: {title}"
  | .deleted title true => s!"Deleted (yanked): {title}"
  | .deleted title false => s!"Deleted: {title}"
  | .yanked title => s!"Yanked: {title}"
  | .pasted title => s!"Pasted: {title}"
  | .movedUp title => s!"Moved task up: {title}"
  | .movedDown title => s!"Moved task down: {title}"
  | .cleared count => s!"Cleared {count} completed task(s)"
  | .added title => s!"Added: {title}"
  | .updated title => s!"Updated: {title}"
  | .undone => "Undone"
  | .redone => "Redone"
  | .nothingSelected => "No task selected"
  | .nothingToDelete => "No task to delete"
  | .nothingToYank => "No task to yank"
  | .registerEmpty => "Yank register is empty"
  | .alreadyAtTop => "Already at top"
  | .alreadyAtBottom => "Already at bottom"
  | .nothingToClear => "No completed tasks to clear"
  | .nothingToUndo => "Nothing to undo"
  | .nothingToRedo => "Nothing to redo"

/-- Context "curate the checklist": binds three objects to the roles they play while the
user edits tasks. The context knows nothing about keys, modes or rendering. -/
structure Curation (ω τ ρ : Type) where
  /-- Plays `Worklist`: the tasks being edited. -/
  worklist : ω
  /-- Plays `Timeline`: remembers the worklist before each change. -/
  timeline : τ
  /-- Plays `Register`: holds the last yanked or deleted task. -/
  register : ρ
  deriving Repr, BEq

/-! Interactions: each is a pure function `Curation → Curation × Report`. -/

namespace Curation

variable {ω τ ρ : Type} [Worklist ω] [Timeline τ ω] [Register ρ TaskItem]

/-- Adopt a changed worklist, checkpointing the previous one for undo. -/
private def commit (c : Curation ω τ ρ) (changed : ω) : Curation ω τ ρ :=
  { c with
    worklist := changed, timeline := Timeline.checkpoint c.worklist c.timeline }

def toggle (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Worklist.toggleFocused c.worklist with
  | some (item, changed) =>
    (c.commit changed, if item.isDone then .completed item.title else .reopened item.title)
  | none => (c, .nothingSelected)

/-- Delete the focused task; with `keep` it is also stored in the register. -/
def delete (keep : Bool) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Worklist.removeFocused c.worklist with
  | some (item, changed) =>
    let next := c.commit changed
    ({ next with register := if keep then Register.store item c.register else c.register },
      .deleted item.title keep)
  | none => (c, .nothingToDelete)

def yank (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Worklist.focused? c.worklist with
  | some item => ({ c with register := Register.store item c.register }, .yanked item.title)
  | none => (c, .nothingToYank)

/-- Insert the registered task after (or before) the focused one. -/
def paste (after : Bool) (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Register.peek c.register with
  | some item => (c.commit (Worklist.insertNear after item c.worklist), .pasted item.title)
  | none => (c, .registerEmpty)

def moveUp (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Worklist.raiseFocused c.worklist with
  | some (item, changed) => (c.commit changed, .movedUp item.title)
  | none => (c, .alreadyAtTop)

def moveDown (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Worklist.lowerFocused c.worklist with
  | some (item, changed) => (c.commit changed, .movedDown item.title)
  | none => (c, .alreadyAtBottom)

def clearDone (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Worklist.pruneDone c.worklist with
  | some (count, changed) => (c.commit changed, .cleared count)
  | none => (c, .nothingToClear)

/-- Add a new task, or rename an existing one, as directed by `target`. -/
def place (target : EditTarget) (title : TaskTitle) (c : Curation ω τ ρ) :
    Curation ω τ ρ × Report :=
  match Worklist.place target title c.worklist with
  | (.added, changed) => (c.commit changed, .added title)
  | (.updated, changed) => (c.commit changed, .updated title)

def undo (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Timeline.rewind c.worklist c.timeline with
  | some (previous, timeline) =>
    ({ c with
        worklist := previous, timeline := timeline },
      .undone)
  | none => (c, .nothingToUndo)

def redo (c : Curation ω τ ρ) : Curation ω τ ρ × Report :=
  match Timeline.replay c.worklist c.timeline with
  | some (restored, timeline) =>
    ({ c with
        worklist := restored, timeline := timeline },
      .redone)
  | none => (c, .nothingToRedo)

end Curation

end JournalApplication
