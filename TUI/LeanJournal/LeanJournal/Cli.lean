import JournalApplication

/-! Pure command-line parsing for the `leanjournal` executable. -/

namespace LeanJournal.Cli

open JournalApplication

structure Options where
  keymap : Keymap := .helix
  snapshot : Bool := false
  showHelp : Bool := false
  deriving Repr, BEq

def usageText : String :=
  String.intercalate "\n"
    ["LeanJournal — Pure Lean 4 + POSIX termios TUI", "", "Usage: leanjournal [OPTIONS]", "",
      "Options:", "  --keymap <helix|emacs>  Select initial keybinding profile (default: helix)",
      "  --helix                 Start with Helix Editor keybindings",
      "  --emacs                 Start with Emacs keybindings",
      "  --snapshot              Print a static rendered frame and exit",
      "  -h, --help              Show this help message", "",
      "Tip: Press Tab inside the TUI to switch between Helix and Emacs at any time."]

def parseArgs (args : List String) : Except String Options :=
  go args {}
where go : List String → Options → Except String Options
    | [], opts => .ok opts
    | "--snapshot" :: rest, opts => go rest { opts with snapshot := true }
    | "-h" :: rest, opts => go rest { opts with showHelp := true }
    | "--help" :: rest, opts => go rest { opts with showHelp := true }
    | "--helix" :: rest, opts => go rest { opts with keymap := .helix }
    | "--emacs" :: rest, opts => go rest { opts with keymap := .emacs }
    | "--keymap" :: val :: rest, opts =>
      match Keymap.parse? val with
      | some km => go rest { opts with keymap := km }
      | none => .error s!"Unknown keymap '{val}'. Expected 'helix' or 'emacs'."
    | ["--keymap"], _ => .error "Missing value after '--keymap'. Expected 'helix' or 'emacs'."
    | arg :: rest, opts =>
      if arg.startsWith "--keymap=" then
        let val := String.ofList (arg.toList.drop 9)
        match Keymap.parse? val with
        | some km => go rest { opts with keymap := km }
        | none => .error s!"Unknown keymap '{val}'. Expected 'helix' or 'emacs'."
      else .error s!"Unknown option '{arg}'. Use --help for usage."

end LeanJournal.Cli
