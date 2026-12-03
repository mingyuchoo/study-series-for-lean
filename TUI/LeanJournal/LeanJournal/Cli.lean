import JournalApplication

/-! Pure command-line parsing for the `leanjournal` executable. -/

namespace LeanJournal.Cli

open JournalApplication

structure Options where
  keymap : Keymap := .helix
  /-- Graph directory given on the command line. -/
  graph : Option String := none
  /-- Language for this run, instead of the one in the settings file. -/
  language : Option Language := none
  /-- Theme for this run, instead of the one in the settings file. -/
  theme : Option Theme := none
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
  /-- The OneDrive sync folder, when this machine has one. -/
  oneDrive : Option String := none
  /-- Whether `oneDriveGraph` already holds journals or pages. -/
  oneDriveHasGraph : Bool := false
  /-- Whether `homeGraph` already holds journals or pages. -/
  homeHasGraph : Bool := false
  deriving Repr, BEq

private def nonEmpty (value : Option String) : Option String :=
  value.filter (!·.isEmpty)

/-- `~/.lean-journal`, when a home directory is known. -/
def homeGraph (env : Environment) : Option System.FilePath :=
  (nonEmpty env.home <|> nonEmpty env.userProfile).map fun home =>
    (home : System.FilePath) / ".lean-journal"

/-- `<OneDrive>/Documents/.lean-journal`, when a OneDrive folder is known. -/
def oneDriveGraph (env : Environment) : Option System.FilePath :=
  (nonEmpty env.oneDrive).map fun root => (root : System.FilePath) / "Documents" / ".lean-journal"

/-- The home graph is kept although OneDrive is available: it holds data and the OneDrive
graph does not, and data is never moved on the user's behalf. -/
private def keepsHomeGraph (env : Environment) : Bool :=
  env.homeHasGraph && !env.oneDriveHasGraph && (homeGraph env).isSome

/-- The graph directory: `--graph`, else `$LEANJOURNAL_GRAPH`, else the OneDrive graph
(unless only `~/.lean-journal` holds data yet), else `~/.lean-journal` (the current
directory only when no home directory is known). Empty values count as unset. -/
def graphRoot (opts : Options) (env : Environment) : System.FilePath :=
  match nonEmpty opts.graph <|> nonEmpty env.graph with
  | some dir => dir
  | none =>
    let cloud := if keepsHomeGraph env then none else oneDriveGraph env
    (cloud <|> homeGraph env).getD "."

/-- Where saved files are copied as a local backup: `~/.lean-journal`, when the graph is
the OneDrive one chosen by default. An explicitly named graph has no backup. -/
def backupRoot (opts : Options) (env : Environment) : Option System.FilePath :=
  match nonEmpty opts.graph <|> nonEmpty env.graph, oneDriveGraph env with
  | none, some _ => if keepsHomeGraph env then none else homeGraph env
  | _, _ => none

/-- The directories `config.toml` is kept in, the one read first leading: the OneDrive
graph directory (so that the settings follow the user to other devices) and
`~/.lean-journal`. They do not depend on where the graph is: settings belong to the user,
not to a graph. -/
def settingsRoots (env : Environment) : List System.FilePath :=
  (oneDriveGraph env).toList ++ (homeGraph env).toList

/-- The settings of this run: those of the settings file, unless the command line names
a language or a theme. -/
def preferences (opts : Options) (stored : Preferences) : Preferences :=
  { language := opts.language.getD stored.language, theme := opts.theme.getD stored.theme }

/-- What to tell the user when the graph stays in `~/.lean-journal` although OneDrive is
available: where the OneDrive graph would be, so that they can copy the data there. -/
def migrationHint (opts : Options) (env : Environment) : Option String :=
  match nonEmpty opts.graph <|> nonEmpty env.graph, homeGraph env, oneDriveGraph env with
  | none, some home, some cloud =>
    if keepsHomeGraph env then
      some
        (s!"[LeanJournal] OneDrive detected, but the graph stays in {home} because it holds your data.\n" ++
          s!"To keep it in OneDrive, copy that directory to {cloud}; it is used from then on.")
    else none
  | _, _, _ => none

def usageText : String :=
  String.intercalate "\n"
    ["LeanJournal — Logseq-style Org outliner and journal (pure Lean 4 + POSIX termios TUI)", "",
      "Usage: leanjournal [OPTIONS] [GRAPH_DIR]", "", "Options:",
      "  --graph <dir>           Graph directory holding journals/*.org and pages/*.org",
      "                          (default: $LEANJOURNAL_GRAPH, else",
      "                          <OneDrive>/Documents/.lean-journal when OneDrive is set up,",
      "                          else ~/.lean-journal)",
      "  --keymap <helix|emacs>  Select initial keybinding profile (default: helix)",
      "  --helix                 Start with Helix Editor keybindings",
      "  --emacs                 Start with Emacs keybindings",
      "  --lang <en|ko>          Language of the interface for this run",
      "  --theme <system|light|dark>",
      "                          Colours for this run (system: the terminal's own)",
      "  --snapshot              Print a static rendered frame and exit",
      "  -h, --help              Show this help message", "",
      "Files are written only on explicit save (:w / C-x C-s), as Logseq-compatible .org files.",
      "The language and theme chosen inside the application (lang, theme) are kept in",
      "config.toml in <OneDrive>/Documents/.lean-journal and in ~/.lean-journal."]

private def unknownLanguage (val : String) : String :=
  s!"Unknown language '{val}'. Expected 'en' or 'ko'."

private def unknownTheme (val : String) : String :=
  s!"Unknown theme '{val}'. Expected 'system', 'light' or 'dark'."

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
    | "--lang" :: val :: rest, opts =>
      match Language.parse? val with
      | some language => go rest { opts with language := some language }
      | none => .error (unknownLanguage val)
    | "--theme" :: val :: rest, opts =>
      match Theme.parse? val with
      | some theme => go rest { opts with theme := some theme }
      | none => .error (unknownTheme val)
    | "--graph" :: val :: rest, opts => go rest { opts with graph := some val }
    | ["--lang"], _ => .error "Missing value after '--lang'. Expected 'en' or 'ko'."
    | ["--theme"], _ =>
      .error "Missing value after '--theme'. Expected 'system', 'light' or 'dark'."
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
          if arg.startsWith "--lang=" then
            let val := String.ofList (arg.toList.drop 7)
            match Language.parse? val with
            | some language => go rest { opts with language := some language }
            | none => .error (unknownLanguage val)
          else
            if arg.startsWith "--theme=" then
              let val := String.ofList (arg.toList.drop 8)
              match Theme.parse? val with
              | some theme => go rest { opts with theme := some theme }
              | none => .error (unknownTheme val)
            else
              if arg.startsWith "-" then .error s!"Unknown option '{arg}'. Use --help for usage."
              else go rest { opts with graph := some arg }

end LeanJournal.Cli
