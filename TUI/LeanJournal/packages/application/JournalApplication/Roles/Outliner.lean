import JournalApplication.Data.Board

namespace JournalApplication

open JournalDomain

/-- Role contract: an outline with a focus cursor. Played by `Board`. -/
class Outliner (ω : Type) where
  page : ω → Page
  cursor : ω → Nat
  /-- Replace the page and the cursor. -/
  reshape : Page → Nat → ω → ω

instance : Outliner Board where
  page board := board.page
  cursor board := board.selected
  reshape page cursor _ := { page := page, selected := cursor }

/-! Role methods: what an `Outliner` can do inside a use case. Each returns `none` when
the focus does not allow the move, leaving the decision of what to report to the context. -/

namespace Outliner

variable {ω : Type} [Outliner ω]

/-- The block under the cursor. -/
def focused? (w : ω) : Option Block :=
  (page w).get? (cursor w)

/-- Rewrite the focused block; returns it in its new state. -/
def amend (f : Block → Block) (w : ω) : Option (Block × ω) :=
  (focused? w).map fun block => (f block, reshape ((page w).modify (cursor w) f) (cursor w) w)

/-- The focused block with its descendants. -/
def copyFocused (w : ω) : Option (Array Block) :=
  (focused? w).map fun _ => (page w).subtree (cursor w)

/-- Remove the focused subtree; returns the removed blocks. -/
def removeFocused (w : ω) : Option (Array Block × ω) :=
  ((page w).remove (cursor w)).map fun (blocks, rest) => (blocks, reshape rest (cursor w) w)

/-- Insert `blocks` as a sibling on the given side of the focus and move the focus onto them. -/
def insertNear (side : Side) (blocks : Array Block) (w : ω) : ω :=
  let (grown, pos) := (page w).insertNear side (cursor w) blocks
  reshape grown pos w

/-- Swap the focused subtree with the sibling above it, following it with the cursor. -/
def raiseFocused (w : ω) : Option ω :=
  ((page w).moveUp (cursor w)).map fun (moved, pos) => reshape moved pos w

/-- Swap the focused subtree with the sibling below it, following it with the cursor. -/
def lowerFocused (w : ω) : Option ω :=
  ((page w).moveDown (cursor w)).map fun (moved, pos) => reshape moved pos w

def indentFocused (w : ω) : Option ω :=
  ((page w).indent (cursor w)).map fun shifted => reshape shifted (cursor w) w

def outdentFocused (w : ω) : Option ω :=
  ((page w).outdent (cursor w)).map fun shifted => reshape shifted (cursor w) w

/-- Fold or unfold the focused block; returns whether it is now folded. -/
def foldFocused (w : ω) : Option (Bool × ω) :=
  ((page w).toggleFold (cursor w)).map fun toggled =>
    ((((toggled.get? (cursor w)).map Block.collapsed).getD false), reshape toggled (cursor w) w)

end Outliner

end JournalApplication
