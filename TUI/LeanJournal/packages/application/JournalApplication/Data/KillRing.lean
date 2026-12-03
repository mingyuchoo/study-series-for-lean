namespace JournalApplication

/-- Data: the most recently killed prompt text (empty when nothing was killed yet). -/
structure KillRing where
  text : String := ""
  deriving Repr, BEq, DecidableEq, Inhabited

end JournalApplication
