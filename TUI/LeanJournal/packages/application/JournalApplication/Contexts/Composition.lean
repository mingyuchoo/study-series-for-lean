import JournalApplication.Data.LineBuffer
import JournalApplication.Roles.Register

namespace JournalApplication

/-- Context "compose a line of text": binds the prompt draft to a kill register. -/
structure Composition (κ : Type) where
  /-- The text being typed. -/
  draft : LineBuffer
  /-- Plays `Register`: receives killed text and supplies it back on yank. -/
  killRing : κ
  deriving Repr, BEq

/-! Interactions: pure functions `Composition → Composition`. -/

namespace Composition

variable {κ : Type} [Register κ String]

/-- Apply a plain cursor movement or deletion to the draft. -/
def edit (f : LineBuffer → LineBuffer) (c : Composition κ) : Composition κ :=
  { c with draft := f c.draft }

/-- Cut text out of the draft and store it in the kill register. -/
def kill (cut : LineBuffer → LineBuffer × String) (c : Composition κ) : Composition κ :=
  let (draft, killed) := cut c.draft
  { draft := draft, killRing := Register.store killed c.killRing }

/-- Insert the kill register's text at the cursor, keeping the draft within `limit`. -/
def yank (limit : Nat) (c : Composition κ) : Composition κ :=
  match Register.peek c.killRing with
  | some text => { c with draft := c.draft.insertText text limit }
  | none => c

/-- Type one character; `none` when the draft is already `limit` characters long. -/
def type (limit : Nat) (ch : Char) (c : Composition κ) : Option (Composition κ) :=
  if c.draft.length < limit then some { c with draft := c.draft.insertChar ch } else none

end Composition

end JournalApplication
