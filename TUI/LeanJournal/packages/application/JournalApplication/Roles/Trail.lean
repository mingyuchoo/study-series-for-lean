import JournalDomain

namespace JournalApplication

open JournalDomain

/-- Role: the way back through the pages visited so far. Played by `List PageId`. -/
class Trail (τ : Type) where
  /-- Remember a page that is being left. -/
  push : PageId → τ → τ
  /-- The page left most recently, and the trail before it. -/
  pop : τ → Option (PageId × τ)

/-- Maximum number of visited pages retained in the navigation trail. -/
def trailCapacity : Nat :=
  200

instance : Trail (List PageId) where
  push id trail := (id :: trail).take trailCapacity
  pop
    | [] => none
    | id :: rest => some (id, rest)

end JournalApplication
