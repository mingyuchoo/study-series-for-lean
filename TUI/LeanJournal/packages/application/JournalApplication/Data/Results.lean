import JournalApplication.Data.Board

namespace JournalApplication

open JournalDomain

/-- One line of a result list: a page, optionally a block on it, and the text to show. -/
structure Hit where
  page : PageId
  block : Option Nat := none
  text : String
  deriving Repr, BEq, DecidableEq

/-- Data: a titled list of places in the graph with a selection cursor.
Backlinks, search, the agenda and the page index are all shown this way. -/
structure Results where
  title : String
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
