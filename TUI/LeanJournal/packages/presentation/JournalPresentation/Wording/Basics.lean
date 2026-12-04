import JournalApplication.Machine.Arrangement
import JournalApplication.Machine.Notice

/-! What the wordings of all languages share: the shapes of the things they put into words. -/

namespace JournalPresentation.Wording

open JournalApplication

/-- One topic of the key reference: a title and its bindings (keys, what they do), each
shown on a row of its own. -/
structure HelpSection where
  title : String
  bindings : List (String × String)

/-- Which keys the bar at the bottom of the screen has to list. -/
inductive Bar where
  /-- The help overlay; `position` says how far it is scrolled (empty if it fits). -/
  | help (position : String)
  /-- The command prompt. -/
  | command (keymap : Keymap)
  /-- A block being edited in place. -/
  | editing (keymap : Keymap)
  /-- A result list. -/
  | results
  /-- The outline. -/
  | outline (keymap : Keymap)
  deriving Repr, BEq, DecidableEq

/-- A heading shortened to at most 40 characters. -/
def shorten (head : String) : String :=
  if head.length ≤ 40 then head else String.ofList (head.toList.take 39) ++ "…"

end JournalPresentation.Wording
