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

/-- Rows of the keymap's reference in the help overlay. The text itself belongs to the
presentation layer; the count is kept here so that scrolling can stop at the last row. -/
def helpRows : Keymap → Nat
  | .helix => 84
  | .emacs => 76

/-- Parse a keymap name from CLI flags or command input. -/
def parse? (raw : String) : Option Keymap :=
  match raw.trimAscii.toString.toLower with
  | "helix" | "hx" => some .helix
  | "emacs" | "em" => some .emacs
  | _ => none

end Keymap

end JournalApplication
