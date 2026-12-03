import JournalApplication

/-! Pure command-line parsing for the `leanjournal` executable. -/

namespace LeanJournal.Cli

open JournalApplication

structure Options where
  keymap : Keymap := .helix
  /-- Graph directory given on the command line. -/
  graph : Option String := none
  snapshot : Bool := false
  showHelp : Bool := false
  deriving Repr, BEq

def usageText : String :=
  String.intercalate "\n"
    ["LeanJournal — Logseq-style Org outliner and journal (pure Lean 4 + POSIX termios TUI)", "",
      "Usage: leanjournal [OPTIONS] [GRAPH_DIR]", "", "Options:",
      "  --graph <dir>           Graph directory holding journals/*.org and pages/*.org",
      "                          (default: $LEANJOURNAL_GRAPH, else the current directory)",
      "  --keymap <helix|emacs>  Select initial keybinding profile (default: helix)",
      "  --helix                 Start with Helix Editor keybindings",
      "  --emacs                 Start with Emacs keybindings",
      "  --snapshot              Print a static rendered frame and exit",
      "  -h, --help              Show this help message", "",
      "Files are written only on explicit save (:w / C-x C-s), as Logseq-compatible .org files."]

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
    | "--graph" :: val :: rest, opts => go rest { opts with graph := some val }
    | ["--graph"], _ => .error "Missing directory after '--graph'."
    | ["--keymap"], _ => .error "Missing value after '--keymap'. Expected 'helix' or 'emacs'."
    | arg :: rest, opts =>
      if arg.startsWith "--keymap=" then
        let val := String.ofList (arg.toList.drop 9)
        match Keymap.parse? val with
        | some km => go rest { opts with keymap := km }
        | none => .error s!"Unknown keymap '{val}'. Expected 'helix' or 'emacs'."
      else
        if arg.startsWith "--graph=" then
          go rest { opts with graph := some (String.ofList (arg.toList.drop 8)) }
        else
          if arg.startsWith "-" then .error s!"Unknown option '{arg}'. Use --help for usage."
          else go rest { opts with graph := some arg }

end LeanJournal.Cli
