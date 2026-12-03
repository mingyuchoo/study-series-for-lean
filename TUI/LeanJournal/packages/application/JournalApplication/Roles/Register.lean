import JournalApplication.Data.KillRing
import JournalDomain

namespace JournalApplication

open JournalDomain

/-- Role: a single-slot register that keeps the last `α` put into it.
Played by the block clipboard (`Option (Array Block)`) and by the prompt `KillRing`. -/
class Register (ρ : Type) (α : outParam Type) where
  /-- Remember a value, replacing the previous one. -/
  store : α → ρ → ρ
  /-- The remembered value, if any. -/
  peek : ρ → Option α

/-- The block clipboard plays `Register` for yanked/deleted subtrees. -/
instance : Register (Option (Array Block)) (Array Block) where
  store blocks _ := some blocks
  peek slot := slot

/-- The kill ring plays `Register` for killed text; killing nothing keeps the previous text. -/
instance : Register KillRing String where
  store text ring := if text.isEmpty then ring else { text := text }
  peek ring := if ring.text.isEmpty then none else some ring.text

end JournalApplication
