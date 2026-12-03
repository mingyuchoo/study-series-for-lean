import JournalApplication.Roles.Archive

namespace JournalApplication

open JournalDomain

/-- Context "bring the files up to date with the pages": binds the object that knows
which pages differ from disk. The context decides *what* has to be written; it knows
nothing about how writing happens, nor about quitting. -/
structure Publication (α : Type) where
  /-- Plays `Archive`: knows every page and what was last saved of it. -/
  archive : α
  deriving Repr, BEq

/-! Interactions: pure queries and updates over a `Publication`. -/

namespace Publication

variable {α : Type} [Archive α]

/-- The page `id`, if it has changes to write. -/
def draft? (id : PageId) (c : Publication α) : Option Document :=
  let doc := Archive.fetch id c.archive
  if doc.dirty then some doc else none

/-- Every page with changes to write. -/
def drafts (c : Publication α) : Array Document :=
  Archive.unsaved c.archive

/-- A write succeeded: `page` is what the file of `id` holds now. -/
def acknowledge (id : PageId) (page : Page) (c : Publication α) : Publication α :=
  { archive := Archive.settle id page c.archive }

end Publication

end JournalApplication
