import JournalApplication.Data.Board

namespace JournalApplication

open JournalDomain

/-- Role contract: a checklist with a focus cursor. Played by `Board`. -/
class Worklist (ω : Type) where
  tasks : ω → TaskList
  cursor : ω → Nat
  /-- Replace the tasks and the cursor. -/
  reshape : TaskList → Nat → ω → ω

instance : Worklist Board where
  tasks board := board.tasks
  cursor board := board.selected
  reshape tasks cursor _ := { tasks := tasks, selected := cursor }

/-- Whether placing a title created a new task or renamed an existing one. -/
inductive Placement where
  | added
  | updated
  deriving Repr, BEq, DecidableEq

/-! Role methods: what a `Worklist` can do inside a use case. Each returns `none` when
the focus does not allow the move, leaving the decision of what to report to the context. -/

namespace Worklist

variable {ω : Type} [Worklist ω]

/-- The task under the cursor. -/
def focused? (w : ω) : Option TaskItem :=
  (tasks w).get? (cursor w)

/-- Toggle the focused task; returns it in its new state. -/
def toggleFocused (w : ω) : Option (TaskItem × ω) :=
  ((tasks w).toggleAt (cursor w)).map fun (item, rest) => (item, reshape rest (cursor w) w)

/-- Remove the focused task; returns the removed task. -/
def removeFocused (w : ω) : Option (TaskItem × ω) :=
  ((tasks w).removeAt (cursor w)).map fun (item, rest) => (item, reshape rest (cursor w) w)

/-- Insert `item` just after (or before) the focus and move the focus onto it. -/
def insertNear (after : Bool) (item : TaskItem) (w : ω) : ω :=
  let pos := (tasks w).insertionIndex (if after then cursor w + 1 else cursor w)
  reshape ((tasks w).insertAt pos item) pos w

/-- Swap the focused task with the one above it, following it with the cursor. -/
def raiseFocused (w : ω) : Option (TaskItem × ω) :=
  let c := cursor w
  if c == 0 then none
  else ((tasks w).swapWithNext (c - 1)).map fun (_, moved, rest) => (moved, reshape rest (c - 1) w)

/-- Swap the focused task with the one below it, following it with the cursor. -/
def lowerFocused (w : ω) : Option (TaskItem × ω) :=
  let c := cursor w
  ((tasks w).swapWithNext c).map fun (moved, _, rest) => (moved, reshape rest (c + 1) w)

/-- Drop all completed tasks; returns how many were dropped (`none` if there were none). -/
def pruneDone (w : ω) : Option (Nat × ω) :=
  let (removed, rest) := (tasks w).clearDone
  if removed == 0 then none else some (removed, reshape rest (cursor w) w)

/-- Put `title` where `target` says and move the focus onto that task. -/
def place (target : EditTarget) (title : TaskTitle) (w : ω) : Placement × ω :=
  let list := tasks w
  let appendNew : Placement × ω :=
    let grown := list.append { title := title }
    (.added, reshape grown grown.lastIndex w)
  let insertNew (idx : Nat) : Placement × ω :=
    let pos := list.insertionIndex idx
    (.added, reshape (list.insertAt pos { title := title }) pos w)
  match target with
  | .appendEnd => appendNew
  | .insertBelow idx => insertNew (idx + 1)
  | .insertAbove idx => insertNew idx
  | .editAt idx =>
    match list.retitleAt idx title with
    | some renamed => (.updated, reshape renamed idx w)
    | none => appendNew

end Worklist

end JournalApplication
