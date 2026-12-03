import JournalApplication.Data.Board

namespace JournalApplication

open JournalDomain

/-- What a result list is a list of. -/
inductive Listing where
  | backlinks (target : PageId)
  | search (query : String)
  | agenda
  | pages
  /-- The blocks that refer to one block. -/
  | blockRefs
  /-- The links found in one block. -/
  | links
  deriving Repr, BEq, DecidableEq

/-- What a line of a result list says about the place it names. How it is worded is
decided by the presentation layer. -/
inductive HitLabel where
  /-- The page itself matched. -/
  | page
  /-- A block, known by its heading. -/
  | block (head : String)
  /-- An open task with its planned date (deadline or schedule), if it has one. -/
  | task (plan : Option (Planning × Date)) (overdue : Bool) (head : String)
  /-- An entry of the page index; `dirty` when the page has unsaved changes. -/
  | entry (dirty : Bool)
  /-- A link, as it is written in the block. -/
  | link (name : String)
  deriving Repr, BEq, DecidableEq

/-- One line of a result list: a page, optionally a block on it, and what to say of it. -/
structure Hit where
  page : PageId
  block : Option Nat := none
  label : HitLabel
  deriving Repr, BEq, DecidableEq

/-- Data: a list of places in the graph with a selection cursor.
Backlinks, search, the agenda and the page index are all shown this way. -/
structure Results where
  listing : Listing
  hits : Array Hit := #[]
  selected : Nat := 0
  deriving Repr, BEq, DecidableEq

namespace Results

def normalize (r : Results) : Results :=
  { r with selected := clampIndex r.selected r.hits.size }

/-- Move the cursor; out-of-range positions are clamped. -/
def move (r : Results) (f : Nat → Nat) : Results :=
  ({ r with selected := f r.selected } : Results).normalize

def focused? (r : Results) : Option Hit :=
  r.hits[r.selected]?

end Results

end JournalApplication
