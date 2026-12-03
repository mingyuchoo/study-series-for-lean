import JournalApplication.Data.History

namespace JournalApplication

/-- Role: something that remembers past states `σ` so a change can be undone and redone.
Played by `History σ`. -/
class Timeline (τ : Type) (σ : outParam Type) where
  /-- Record the state as it was just before a change. -/
  checkpoint : σ → τ → τ
  /-- Undo: given the current state, return the previous one. -/
  rewind : σ → τ → Option (σ × τ)
  /-- Redo: given the current state, return the one that was undone. -/
  replay : σ → τ → Option (σ × τ)

instance : Timeline (History σ) σ where
  checkpoint current history := history.record current
  rewind current history := history.back current
  replay current history := history.forward current

end JournalApplication
