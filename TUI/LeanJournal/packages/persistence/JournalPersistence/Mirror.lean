/-! What a backup copy of the graph still lacks. -/

namespace JournalPersistence.Mirror

/-- The files of `source` to write to the backup holding `kept`, as `(graph-relative path,
text)`: those the backup lacks or holds with a different text. One-way and additive:
nothing of `kept` is ever asked to be removed. -/
def plan (source kept : List (String × String)) : List (String × String) :=
  source.filter fun (relative, text) => kept.lookup relative != some text

/-- One line telling which file a copy failed for. -/
def failure (relative error : String) : String :=
  s!"{relative}: {error}"

end JournalPersistence.Mirror
