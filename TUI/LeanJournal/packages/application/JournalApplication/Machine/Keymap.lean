namespace JournalApplication

/-- Editor keybinding profile. -/
inductive Keymap where
  | helix
  | emacs
  deriving Repr, BEq, DecidableEq

namespace Keymap

/-- Display label for a keymap profile. -/
def label : Keymap → String
  | .helix => "HELIX"
  | .emacs => "EMACS"

/-- Switch between Helix and Emacs keymaps. -/
def toggle : Keymap → Keymap
  | .helix => .emacs
  | .emacs => .helix

/-- Parse a keymap name from CLI flags or command input. -/
def parse? (raw : String) : Option Keymap :=
  match raw.trimAscii.toString.toLower with
  | "helix" | "hx" => some .helix
  | "emacs" | "em" => some .emacs
  | _ => none

end Keymap

/-- How many rows each keymap's reference takes in the help overlay. The text, and so its
length, belongs to the presentation layer; the session is told it at the start, as it is
told the viewport, so that scrolling can stop at the last row. -/
structure HelpExtent where
  helix : Nat := 0
  emacs : Nat := 0
  deriving Repr, BEq, DecidableEq

def HelpExtent.rows (extent : HelpExtent) : Keymap → Nat
  | .helix => extent.helix
  | .emacs => extent.emacs

end JournalApplication
