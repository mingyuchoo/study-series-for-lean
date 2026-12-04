import JournalApplication

/-! Pure command-line parsing for the `leanjournal` executable. -/

namespace LeanJournal.Cli

open JournalApplication

/-- What the executable was asked to do. -/
inductive Mode where
  /-- Run the application (a static preview when there is no terminal to run it on). -/
  | run
  /-- Print one rendered frame and exit. -/
  | snapshot
  /-- Print the usage text and exit. -/
  | help
  deriving Repr, BEq, DecidableEq

/-- Ask for `wanted`: a request for help, once made, stands whatever else is asked. -/
def Mode.ask (mode wanted : Mode) : Mode :=
  match mode with
  | .help => .help
  | .run | .snapshot => wanted

structure Options where
  keymap : Keymap := .helix
  /-- Graph directory given on the command line. -/
  graph : Option String := none
  /-- Language for this run, instead of the one in the settings file. -/
  language : Option Language := none
  /-- Theme for this run, instead of the one in the settings file. -/
  theme : Option Theme := none
  mode : Mode := .run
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

/-! ### Finding the OneDrive folder

The shell gathers the facts (variables, directory listings, which directories exist);
what they mean is decided here. -/

/-- The variables the Windows OneDrive client sets, the preferred one first. -/
def oneDriveVariables : List String :=
  ["OneDrive", "OneDriveConsumer", "OneDriveCommercial"]

/-- The home directory OneDrive is looked for under: `$HOME`, else `%USERPROFILE%`. -/
def oneDriveHome (home userProfile : Option String) : Option String :=
  nonEmpty (nonEmpty home <|> userProfile)

/-- Where macOS mounts cloud storage accounts. -/
def cloudStorage (home : String) : System.FilePath :=
  (home : System.FilePath) / "Library" / "CloudStorage"

/-- The directories that may be the OneDrive sync folder, the most likely first: those the
Windows client names in its variables (`named`), else the macOS mount among the entries of
`cloudStorage` (`mounts`; the personal account first, else the first by name), else a
plain `~/OneDrive`. The first that exists is the one. -/
def oneDriveCandidates (named : List String) (home : Option String) (mounts : List String) :
    List System.FilePath :=
  let underHome :=
    match home with
    | none => []
    | some home =>
      let accounts := (mounts.filter (·.startsWith "OneDrive")).mergeSort (· ≤ ·)
      let preferred :=
        if accounts.contains "OneDrive-Personal" then some "OneDrive-Personal" else accounts.head?
      (preferred.map (cloudStorage home / ·)).toList ++ [(home : System.FilePath) / "OneDrive"]
  (named.filter (!·.isEmpty)).map System.FilePath.mk ++ underHome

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

/-! ### The launch plan -/

/-- Everything decided before a session starts: which keymap, where the graph and its
backup are, where settings are kept, and what to tell the user afterwards. -/
structure Setup where
  keymap : Keymap
  /-- The graph directory. -/
  root : System.FilePath
  /-- Where saved files are copied as a local backup, if anywhere. -/
  backup : Option System.FilePath
  /-- The directories `config.toml` is kept in, the one read first leading. -/
  settingsRoots : List System.FilePath
  /-- A note for the user, printed once the screen is theirs again. -/
  hint : Option String
  deriving Repr, BEq

def setup (opts : Options) (env : Environment) : Setup :=
  { keymap := opts.keymap
    root := graphRoot opts env
    backup := backupRoot opts env
    settingsRoots := settingsRoots env
    hint := migrationHint opts env }

/-- What standard input and output are attached to. -/
inductive Device where
  | terminal
  | pipe
  deriving Repr, BEq, DecidableEq

/-- What the executable does once its options and environment are known. -/
inductive Launch where
  /-- Print the usage text. -/
  | usage
  /-- Run the application on the terminal. -/
  | interactive (setup : Setup)
  /-- Print one frame of the starting session, then `epilogue`. -/
  | preview (setup : Setup) (epilogue : List String)
  deriving Repr, BEq

/-- What follows the frame when the application cannot run for want of a terminal. -/
def pipeEpilogue (keymap : Keymap) : List String :=
  ["",
    s!"[LeanJournal] Non-interactive terminal detected; showing static preview ({keymap.label} keymap).",
    "Run in an interactive terminal for full keyboard TUI mode (use --emacs or --helix)."]

/-- Decide what to do: the pure transition from what was asked and found to the launch. -/
def launch (opts : Options) (env : Environment) (device : Device) : Launch :=
  match opts.mode, device with
  | .help, _ => .usage
  | .snapshot, _ => .preview (setup opts env) []
  | .run, .terminal => .interactive (setup opts env)
  | .run, .pipe => .preview (setup opts env) (pipeEpilogue opts.keymap)

/-- The lines telling the user that the backup copy is incomplete; none when it is whole. -/
def backupReport (backup : System.FilePath) (errors : List String) : List String :=
  if errors.isEmpty then []
  else
    s!"[LeanJournal] The local backup in {backup} is incomplete:" ::
      errors.map fun error => s!"  {error}"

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

/-- The options that take a value, as `--name value` or `--name=value`. -/
private inductive Valued where
  | keymap
  | graph
  | language
  | theme

namespace Valued

private def all : List Valued :=
  [.keymap, .graph, .language, .theme]

private def flag : Valued → String
  | .keymap => "--keymap"
  | .graph => "--graph"
  | .language => "--lang"
  | .theme => "--theme"

/-- What the option is a choice of, and what may be chosen (a directory is not a choice). -/
private def choice : Valued → Option (String × String)
  | .keymap => some ("keymap", "'helix' or 'emacs'")
  | .language => some ("language", "'en' or 'ko'")
  | .theme => some ("theme", "'system', 'light' or 'dark'")
  | .graph => none

private def missing (option : Valued) : String :=
  match option.choice with
  | some (_, expected) => s!"Missing value after '{option.flag}'. Expected {expected}."
  | none => s!"Missing directory after '{option.flag}'."

/-- Take `value` for the option; a value that is not one of the choices is an error. -/
private def apply (option : Valued) (value : String) (opts : Options) : Except String Options :=
  let chosen : Option Options :=
    match option with
    | .keymap => (Keymap.parse? value).map fun keymap => { opts with keymap }
    | .language => (Language.parse? value).map fun language => { opts with language }
    | .theme => (Theme.parse? value).map fun theme => { opts with theme }
    | .graph => some { opts with graph := some value }
  match chosen, option.choice with
  | some opts, _ => .ok opts
  | none, some (kind, expected) => .error s!"Unknown {kind} '{value}'. Expected {expected}."
  | none, none => .error (option.missing)

/-- Read `arg` as `--name=value`. -/
private def assigned? (arg : String) : Option (Valued × String) :=
  all.findSome? fun option =>
    let lead := option.flag ++ "="
    if arg.startsWith lead then some (option, String.ofList (arg.toList.drop lead.length)) else none

end Valued

def parseArgs (args : List String) : Except String Options :=
  go args {}
where go : List String → Options → Except String Options
    | [], opts => .ok opts
    | "--snapshot" :: rest, opts => go rest { opts with mode := opts.mode.ask .snapshot }
    | "-h" :: rest, opts => go rest { opts with mode := .help }
    | "--help" :: rest, opts => go rest { opts with mode := .help }
    | "--helix" :: rest, opts => go rest { opts with keymap := .helix }
    | "--emacs" :: rest, opts => go rest { opts with keymap := .emacs }
    | arg :: rest, opts =>
      match Valued.all.find? (·.flag == arg) with
      | some option =>
        match rest with
        | value :: rest =>
          match option.apply value opts with
          | .ok opts => go rest opts
          | .error message => .error message
        | [] => .error option.missing
      | none =>
        match Valued.assigned? arg with
        | some (option, value) =>
          match option.apply value opts with
          | .ok opts => go rest opts
          | .error message => .error message
        | none =>
          if arg.startsWith "-" then .error s!"Unknown option '{arg}'. Use --help for usage."
          else go rest { opts with graph := some arg }

end LeanJournal.Cli
