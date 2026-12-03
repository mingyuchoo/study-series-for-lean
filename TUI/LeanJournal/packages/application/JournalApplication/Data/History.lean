namespace JournalApplication

/-- Data: bounded undo/redo stacks of snapshots of type `σ`. -/
structure History (σ : Type) where
  undo : List σ := []
  redo : List σ := []
  deriving Repr, BEq

namespace History

/-- Maximum number of snapshots kept per stack. -/
def capacity : Nat :=
  50

/-- Remember `current` before a change; any redo branch is discarded. -/
def record (h : History σ) (current : σ) : History σ :=
  { undo := (current :: h.undo).take capacity, redo := [] }

/-- Step back: returns the snapshot to restore, pushing `current` onto the redo stack. -/
def back (h : History σ) (current : σ) : Option (σ × History σ) :=
  match h.undo with
  | [] => none
  | snap :: rest => some (snap, { undo := rest, redo := (current :: h.redo).take capacity })

/-- Step forward again: the mirror image of `back`. -/
def forward (h : History σ) (current : σ) : Option (σ × History σ) :=
  match h.redo with
  | [] => none
  | snap :: rest => some (snap, { undo := (current :: h.undo).take capacity, redo := rest })

end History

end JournalApplication
