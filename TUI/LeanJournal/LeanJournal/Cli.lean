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

/-- The environment variables that matter to the executable, as read at start-up. -/
structure Environment where
  /-- `$LEANJOURNAL_GRAPH` -/
  graph : Option String := none
  /-- `$HOME` -/
  home : Option String := none
  /-- `%USERPROFILE%` (the home directory on Windows) -/
  userProfile : Option String := none
  deriving Repr, BEq

/-- The graph directory: `--graph`, else `$LEANJOURNAL_GRAPH`, else `~/.lean-journal`
(the current directory only when no home directory is known). Empty values count as unset. -/
def graphRoot (opts : Options) (env : Environment) : System.FilePath :=
  let set (value : Option String) : Option String := value.filter (!·.isEmpty)
  match set opts.graph <|> set env.graph, set env.home <|> set env.userProfile with
  | some dir, _ => dir
  | none, some home => (home : System.FilePath) / ".lean-journal"
  | none, none => "."

def usageText : String :=
  String.intercalate "\n"
    ["LeanJournal — Logseq-style Org outliner and journal (pure Lean 4 + POSIX termios TUI)", "",
      "Usage: leanjournal [OPTIONS] [GRAPH_DIR]", "", "Options:",
      "  --graph <dir>           Graph directory holding journals/*.org and pages/*.org",
      "                          (default: $LEANJOURNAL_GRAPH, else ~/.lean-journal)",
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
