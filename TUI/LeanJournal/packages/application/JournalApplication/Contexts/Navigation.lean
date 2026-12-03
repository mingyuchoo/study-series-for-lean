import JournalApplication.Roles.Archive
import JournalApplication.Roles.Trail

namespace JournalApplication

open JournalDomain

/-- Whether the page being left is put on the trail, to come back to. -/
inductive Departure where
  | remembered
  | unremembered
  deriving Repr, BEq, DecidableEq

/-- How a navigation interaction ended. -/
inductive Arrival where
  /-- The target is the page already shown. -/
  | stayed (doc : Document)
  /-- A page that exists (in memory or on disk) is now shown. -/
  | opened (doc : Document)
  /-- A page that does not exist yet is now shown. -/
  | created (doc : Document)
  deriving Repr, BEq, DecidableEq

/-- Context "move between the pages of the graph": binds the objects that play a part
while the user goes from one page to another. The context knows nothing about cursors,
keys or rendering. -/
structure Navigation (α τ : Type) where
  /-- Plays `Archive`: supplies the page to go to. -/
  archive : α
  /-- Plays `Trail`: remembers the pages left behind. -/
  trail : τ
  /-- The page currently shown. -/
  here : PageId
  deriving Repr, BEq

/-! Interactions: pure functions from a `Navigation` to a `Navigation` and an `Arrival`. -/

namespace Navigation

variable {α τ : Type} [Archive α] [Trail τ]

/-- Go to `target`; a `remembered` departure puts the page being left onto the trail. -/
def visit (target : PageId) (departure : Departure) (c : Navigation α τ) :
    Navigation α τ × Arrival :=
  let doc := Archive.fetch target c.archive
  if doc.id.same c.here then (c, .stayed doc)
  else
    let trail :=
      match departure with
      | .remembered => Trail.push c.here c.trail
      | .unremembered => c.trail
    ({ c with
        here := doc.id, trail := trail },
      if doc.isPresent then .opened doc else .created doc)

/-- Return to the page left most recently; `none` when the trail is empty. -/
def back (c : Navigation α τ) : Option (Navigation α τ × Arrival) :=
  (Trail.pop c.trail).map fun (previous, rest) =>
    visit previous .unremembered { c with trail := rest }

end Navigation

end JournalApplication
