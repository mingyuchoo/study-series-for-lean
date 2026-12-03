import JournalDomain

namespace JournalApplication

open JournalDomain

/-- Data: the page being edited plus the selection cursor; this is the unit of undo/redo. -/
structure Board where
  page : Page := {}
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

/-- A short name for a block, for status messages. -/
def blockLabel (block : Block) : String :=
  let text := block.headText
  if text.isEmpty then "(empty block)"
  else if text.length ≤ 40 then text else String.ofList (text.toList.take 39) ++ "…"

namespace Board

/-- Invariant: the selection cursor always names a block (or is `0` on an empty page). -/
def Valid (b : Board) : Prop :=
  (b.page.size = 0 → b.selected = 0) ∧ (0 < b.page.size → b.selected < b.page.size)

/-- The selection moved up to the nearest block that is not folded away. -/
def snapped (b : Board) : Nat :=
  ((b.page.visible.filter (· ≤ b.selected)).back?).getD b.selected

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

/-- Move the cursor by `count` visible blocks. -/
def moveBy (b : Board) (down : Bool) (count : Nat) : Board :=
  let rows := b.page.visible
  let pos := (rows.findIdx? (· == b.selected)).getD 0
  let target := if down then min (pos + count) (rows.size - 1) else pos - count
  { b with selected := (rows[target]?).getD b.selected }

def selectFirst (b : Board) : Board :=
  { b with selected := 0 }

def selectLast (b : Board) : Board :=
  { b with selected := (b.page.visible.back?).getD 0 }

end Board

end JournalApplication
