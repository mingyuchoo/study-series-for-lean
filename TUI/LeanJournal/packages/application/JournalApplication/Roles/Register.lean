import JournalApplication.Data.KillRing
import JournalDomain

namespace JournalApplication

open JournalDomain

/-- Role: a single-slot register that keeps the last `α` put into it.
Played by the task clipboard (`Option TaskItem`) and by the prompt `KillRing`. -/
class Register (ρ : Type) (α : outParam Type) where
  /-- Remember a value, replacing the previous one. -/
  store : α → ρ → ρ
  /-- The remembered value, if any. -/
  peek : ρ → Option α

/-- The task clipboard plays `Register` for yanked/deleted tasks. -/
instance : Register (Option TaskItem) TaskItem where
  store item _ := some item
  peek slot := slot

/-- The kill ring plays `Register` for killed text; killing nothing keeps the previous text. -/
instance : Register KillRing String where
  store text ring := if text.isEmpty then ring else { text := text }
  peek ring := if ring.text.isEmpty then none else some ring.text

end JournalApplication
