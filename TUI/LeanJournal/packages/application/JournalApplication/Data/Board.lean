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

/-- The selection moved up to the nearest block that is not folded away. -/
def snapped (b : Board) : Nat :=
  let blocks := b.page.blocks
  if blocks.isEmpty then b.selected
  else
    let limit := min (b.selected + 1) blocks.size
    Id.run do
      let mut lastVisible := b.selected
      let mut hideBelow : Option Nat := none
      for h : idx in [0:limit] do
        let block :=
          blocks[idx]'(by
              have : idx < limit := h.upper; omega)
        let hidden :=
          match hideBelow with
          | some level => block.level > level
          | none => false
        if !hidden then
          lastVisible := idx
          hideBelow := if block.collapsed then some block.level else none
      return lastVisible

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
def moveBy (b : Board) (direction : Direction) (count : Nat) : Board :=
  let blocks := b.page.blocks
  if blocks.isEmpty then b
  else
    match direction with
    | .down =>
      Id.run do
        let mut hideBelow : Option Nat := none
        let mut passed := false
        let mut steps := 0
        let mut lastVis := b.selected
        let mut firstVis : Option Nat := none
        let mut seenSelected := false
        for h : idx in [0:blocks.size] do
          let block := blocks[idx]
          let hidden :=
            match hideBelow with
            | some level => block.level > level
            | none => false
          if !hidden then
            if firstVis.isNone then
              firstVis := some idx
            if idx == b.selected then
              seenSelected := true
              passed := true
              lastVis := idx
              if count == 0 then
                return { b with selected := idx }
            else if passed then
              lastVis := idx
              steps := steps + 1
              if steps == count then
                return { b with selected := idx }
            else
              lastVis := idx
            hideBelow := if block.collapsed then some block.level else none
        if seenSelected then
          return { b with selected := lastVis }
        else
          -- Mirror original fallback (`pos = 0`) when `b.selected` was not found in `visible`.
          let rows := b.page.visible
          let target := min count (rows.size - 1)
          return { b with selected := (rows[target]?).getD b.selected }
    | .up =>
      Id.run do
        let mut hideBelow : Option Nat := none
        let mut vis : Array Nat := #[]
        let mut foundPos : Option Nat := none
        for h : idx in [0:blocks.size] do
          let block := blocks[idx]
          let hidden :=
            match hideBelow with
            | some level => block.level > level
            | none => false
          if !hidden then
            if idx == b.selected then
              foundPos := some vis.size
              vis := vis.push idx
              break
            vis := vis.push idx
            hideBelow := if block.collapsed then some block.level else none
          if idx > b.selected then
            break
        let pos := foundPos.getD 0
        let target := pos - count
        return { b with selected := (vis[target]?).getD b.selected }

def selectFirst (b : Board) : Board :=
  { b with selected := 0 }

def selectLast (b : Board) : Board :=
  let blocks := b.page.blocks
  Id.run do
    let mut hideBelow : Option Nat := none
    let mut last := 0
    for h : idx in [0:blocks.size] do
      let block := blocks[idx]
      let hidden :=
        match hideBelow with
        | some level => block.level > level
        | none => false
      if !hidden then
        last := idx
        hideBelow := if block.collapsed then some block.level else none
    return { b with selected := last }

end Board

end JournalApplication
