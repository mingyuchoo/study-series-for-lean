import JournalDomain

namespace JournalApplication

open JournalDomain

/-- Where a freshly typed title lands on the checklist. -/
inductive EditTarget where
  | appendEnd
  | insertBelow (idx : Nat)
  | insertAbove (idx : Nat)
  | editAt (idx : Nat)
  deriving Repr, BEq, DecidableEq

/-- Data: the checklist plus the selection cursor; this is the unit of undo/redo. -/
structure Board where
  tasks : TaskList := {}
  selected : Nat := 0
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Clamp a cursor index so it stays within `[0, size - 1]` (or `0` when empty). -/
def clampIndex (idx size : Nat) : Nat :=
  if size == 0 then 0 else min idx (size - 1)

theorem clampIndex_zero (idx : Nat) : clampIndex idx 0 = 0 :=
  rfl

theorem clampIndex_lt {idx size : Nat} (h : 0 < size) : clampIndex idx size < size := by
  unfold clampIndex
  have hne : (size == 0) = false := by simp [Nat.ne_of_gt h]
  simp only [hne, Bool.false_eq_true, ↓reduceIte]
  omega

namespace Board

/-- Invariant: the selection cursor always names a task (or is `0` on an empty list). -/
def Valid (b : Board) : Prop :=
  (b.tasks.size = 0 → b.selected = 0) ∧ (0 < b.tasks.size → b.selected < b.tasks.size)

/-- Clamp the selection so that `Board.Valid` holds. -/
def normalize (b : Board) : Board :=
  { b with selected := clampIndex b.selected b.tasks.size }

theorem normalize_valid (b : Board) : b.normalize.Valid := by
  refine ⟨?_, ?_⟩
  · intro h0
    simp only [normalize] at h0 ⊢
    rw [h0]
    exact clampIndex_zero b.selected
  · intro hpos
    exact clampIndex_lt hpos

/-- Index of the first task shown when `slots` rows are available (keeps the selection visible). -/
def windowStart (b : Board) (slots : Nat) : Nat :=
  if slots == 0 || b.tasks.size ≤ slots then 0
  else if b.selected + 1 > slots then b.selected + 1 - slots else 0

end Board

end JournalApplication
