import JournalDomain

namespace JournalApplication

open JournalDomain

/-- Data: the page being edited plus the selection cursor; this is the unit of undo/redo. -/
structure Board where
  page : Page := {}
  selected : Nat := 0
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Which way the selection cursor moves through the outline. -/
inductive Direction where
  | up
  | down
  deriving Repr, BEq, DecidableEq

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

/-- Invariant: the selection cursor always names a block (or is `0` on an empty page). -/
def Valid (b : Board) : Prop :=
  (b.page.size = 0 → b.selected = 0) ∧ (0 < b.page.size → b.selected < b.page.size)

/-- The selection moved up to the nearest block that is not folded away. Looks at the
ancestors of the selected block only (`Page.foldedInto?`), not at the whole page. -/
def snapped (b : Board) : Nat :=
  if b.page.blocks.isEmpty then b.selected
  else
    let idx := min b.selected (b.page.size - 1)
    (b.page.foldedInto? idx).getD idx

/-- Put the selection on a visible block and clamp it so that `Board.Valid` holds. -/
def normalize (b : Board) : Board :=
  { b with selected := clampIndex b.snapped b.page.size }

theorem normalize_valid (b : Board) : b.normalize.Valid := by
  refine ⟨?_, ?_⟩
  · intro h0
    simp only [normalize] at h0 ⊢
    rw [h0]
    exact clampIndex_zero b.snapped
  · intro hpos
    exact clampIndex_lt hpos

/-- The block under the cursor. -/
def focused? (b : Board) : Option Block :=
  b.page.get? b.selected

/-- Move the cursor by `count` visible blocks. Only the blocks passed over are read, so a
step costs the same wherever on the page it is taken. -/
def moveBy (b : Board) (direction : Direction) (count : Nat) : Board :=
  if b.page.blocks.isEmpty then b
  else
    if b.page.isShown b.selected then
      match direction with
      | .down => { b with selected := (b.page.shownFrom b.selected count).back?.getD b.selected }
      | .up =>
        if count == 0 then b
        else { b with selected := ((b.page.shownBefore b.selected count)[0]?).getD b.selected }
    else
      -- The cursor is not on a shown block (`normalize` has not run yet): count from the top.
      match direction with
      | .down =>
        let rows := b.page.visible
        { b with selected := (rows[min count (rows.size - 1)]?).getD b.selected }
      | .up => { b with selected := 0 }

def selectFirst (b : Board) : Board :=
  { b with selected := 0 }

/-- Select the last block that is not folded away. -/
def selectLast (b : Board) : Board :=
  let last := b.page.size - 1
  { b with selected := (b.page.foldedInto? last).getD last }

end Board

end JournalApplication
