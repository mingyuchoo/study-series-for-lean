namespace JournalDomain

/-- Value object: a task title that is trimmed and never blank.
The constructor is private, so `TaskTitle.parse?` is the only way to obtain one. -/
structure TaskTitle where private mk ::
  /-- The validated title text. -/
  text : String
  deriving Repr, BEq, DecidableEq

namespace TaskTitle

/-- Smart constructor: trims ASCII whitespace and rejects blank input. -/
def parse? (raw : String) : Option TaskTitle :=
  let trimmed := raw.trimAscii.toString
  if trimmed.isEmpty then none else some ⟨trimmed⟩

instance : Inhabited TaskTitle :=
  ⟨⟨"untitled"⟩⟩

instance : ToString TaskTitle :=
  ⟨TaskTitle.text⟩

end TaskTitle

end JournalDomain
