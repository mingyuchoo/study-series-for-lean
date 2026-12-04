import LeanJournal
import Tests.Harness

/-! Composition root (pure parts only): command-line parsing and the choice of graph. -/

namespace Tests.CliSpec

open LeanJournal JournalApplication

private def parsed (args : List String) : Cli.Options :=
  match Cli.parseArgs args with
  | .ok opts => opts
  | .error _ => {}

private def rejected (args : List String) : Bool :=
  match Cli.parseArgs args with
  | .ok _ => false
  | .error _ => true

private def mainSuite : List (IO Bool) :=
  let env : Cli.Environment := { graph := some "/env", home := some "/home/me" }
  let synced : Cli.Environment := { home := some "/home/me", oneDrive := some "/cloud" }
  let cloudGraph := (("/cloud" : System.FilePath)) / "Documents" / ".lean-journal"
  let homeGraph := (("/home/me" : System.FilePath)) / ".lean-journal"
  [assertEq "--lang and --theme select the settings of the run"
      ((parsed ["--lang", "ko", "--theme=dark"]).language,
        (parsed ["--lang=ko", "--theme", "dark"]).theme)
      (some .korean, some .dark),
    assertTrue "an unknown language or theme is rejected"
      (rejected ["--lang", "xx"] && rejected ["--theme=neon"] && rejected ["--lang"] &&
        rejected ["--theme"]),
    assertEq "the command line wins over the settings file, setting by setting"
      (Cli.preferences { theme := some .light } { language := .korean, theme := .dark })
      { language := .korean, theme := .light },
    assertEq "without options the settings file decides"
      (Cli.preferences {} { language := .korean, theme := .dark })
      { language := .korean, theme := .dark },
    assertEq "settings are kept in the OneDrive graph directory and in ~/.lean-journal"
      (Cli.settingsRoots synced) [cloudGraph, homeGraph],
    assertEq "settings stay in both places whichever graph is in use"
      (Cli.settingsRoots
        { synced with
          graph := some "/env", homeHasGraph := true })
      [cloudGraph, homeGraph],
    assertEq "without OneDrive the settings are kept in ~/.lean-journal alone"
      (Cli.settingsRoots { home := some "/home/me" }) [homeGraph],
    assertEq "no arguments mean the Helix keymap" (parsed []).keymap .helix,
    assertEq "--emacs selects the Emacs keymap" (parsed ["--emacs"]).keymap .emacs,
    assertEq "--keymap=emacs selects the Emacs keymap" (parsed ["--keymap=emacs"]).keymap .emacs,
    assertEq "a positional argument names the graph" (parsed ["notes"]).graph (some "notes"),
    assertEq "--snapshot is recognised" (parsed ["--snapshot"]).mode .snapshot,
    assertEq "a request for help stands whatever follows it"
      ((parsed ["-h"]).mode, (parsed ["--help", "--snapshot"]).mode,
        (parsed ["--snapshot", "-h"]).mode)
      (.help, .help, .help),
    assertTrue "an unknown option is rejected" (rejected ["--nope"]),
    assertTrue "--graph needs a directory" (rejected ["--graph"]),
    assertEq "--graph wins over the environment"
      (Cli.graphRoot { graph := some "/cli" } env).toString "/cli",
    assertEq "$LEANJOURNAL_GRAPH wins over the home directory" (Cli.graphRoot {} env).toString
      "/env",
    assertEq "the default graph is ~/.lean-journal" (Cli.graphRoot {} { home := some "/home/me" })
      ((("/home/me" : System.FilePath)) / ".lean-journal"),
    assertEq "an empty variable counts as unset"
      (Cli.graphRoot {} { graph := some "", home := some "", userProfile := some "C:/me" })
      ((("C:/me" : System.FilePath)) / ".lean-journal"),
    assertEq "an empty --graph counts as unset" (Cli.graphRoot { graph := some "" } env).toString
      "/env",
    assertEq "without a home directory the graph is the current directory"
      (Cli.graphRoot {} {}).toString ".",
    assertEq "with OneDrive a new graph goes to its Documents folder" (Cli.graphRoot {} synced)
      cloudGraph,
    assertEq "an existing home graph is kept while OneDrive has none"
      (Cli.graphRoot {} { synced with homeHasGraph := true }) homeGraph,
    assertEq "an existing OneDrive graph wins over the home graph"
      (Cli.graphRoot {}
        { synced with
          homeHasGraph := true, oneDriveHasGraph := true })
      cloudGraph,
    assertEq "an empty OneDrive folder counts as unset"
      (Cli.graphRoot {} { synced with oneDrive := some "" }) homeGraph,
    assertEq "$LEANJOURNAL_GRAPH wins over OneDrive"
      (Cli.graphRoot {} { synced with graph := some "/env" }).toString "/env",
    assertEq "OneDrive without a home directory is still used"
      (Cli.graphRoot {} { oneDrive := some "/cloud", homeHasGraph := true }) cloudGraph,
    assertTrue "keeping the home graph comes with a hint naming the OneDrive graph"
      (((Cli.migrationHint {} { synced with homeHasGraph := true }).getD "").contains
        cloudGraph.toString),
    assertEq "no hint once the OneDrive graph exists"
      (Cli.migrationHint {}
        { synced with
          homeHasGraph := true, oneDriveHasGraph := true })
      none,
    assertEq "no hint for a new graph" (Cli.migrationHint {} synced) none,
    assertEq "no hint without OneDrive"
      (Cli.migrationHint {} { home := some "/home/me", homeHasGraph := true }) none,
    assertEq "no hint when the graph is named explicitly"
      (Cli.migrationHint { graph := some "/cli" } { synced with homeHasGraph := true }) none,
    assertEq "the OneDrive graph is backed up to the home graph"
      (Cli.backupRoot {}
        { synced with
          homeHasGraph := true, oneDriveHasGraph := true })
      (some homeGraph),
    assertEq "a new OneDrive graph is backed up too" (Cli.backupRoot {} synced) (some homeGraph),
    assertEq "the home graph in use has no backup"
      (Cli.backupRoot {} { synced with homeHasGraph := true }) none,
    assertEq "no backup without OneDrive" (Cli.backupRoot {} { home := some "/home/me" }) none,
    assertEq "no backup without a home directory" (Cli.backupRoot {} { oneDrive := some "/cloud" })
      none,
    assertEq "an explicitly named graph has no backup"
      (Cli.backupRoot { graph := some "/cli" } synced) none,
    assertEq "OneDrive is looked for under $HOME, else %USERPROFILE%"
      (Cli.oneDriveHome (some "/home/me") (some "C:\\Users\\me"),
        Cli.oneDriveHome (some "") (some "C:\\Users\\me"), Cli.oneDriveHome none none)
      (some "/home/me", some "C:\\Users\\me", none),
    assertEq "the folder the Windows client names comes first"
      (Cli.oneDriveCandidates ["", "D:\\OneDrive"] none []) [("D:\\OneDrive" : System.FilePath)],
    assertEq "on macOS the personal account is preferred, then a plain ~/OneDrive"
      (Cli.oneDriveCandidates [] (some "/home/me") ["iCloud", "OneDrive-Work", "OneDrive-Personal"])
      [Cli.cloudStorage "/home/me" / "OneDrive-Personal",
        ("/home/me" : System.FilePath) / "OneDrive"],
    assertEq "without a personal account the first by name is taken"
      (Cli.oneDriveCandidates [] (some "/home/me") ["OneDrive-Work", "OneDrive-Acme"])
      [Cli.cloudStorage "/home/me" / "OneDrive-Acme", ("/home/me" : System.FilePath) / "OneDrive"],
    assertEq "without a home directory nothing is looked for under it"
      (Cli.oneDriveCandidates [] none ["OneDrive-Personal"]) [],
    assertEq "on a terminal the application runs" (Cli.launch {} synced .terminal)
      (.interactive (Cli.setup {} synced)),
    assertEq "without a terminal one frame is shown, and why"
      (Cli.launch { keymap := .emacs } synced .pipe)
      (.preview (Cli.setup { keymap := .emacs } synced) (Cli.pipeEpilogue .emacs)),
    assertEq "--snapshot shows one frame wherever it runs"
      (Cli.launch { mode := .snapshot } synced .terminal,
        Cli.launch { mode := .snapshot } synced .pipe)
      (.preview (Cli.setup {} synced) [], .preview (Cli.setup {} synced) []),
    assertEq "--help prints the usage text wherever it runs"
      (Cli.launch { mode := .help } env .pipe) .usage,
    assertEq "the setup gathers the graph, its backup, the settings and the hint"
      (Cli.setup {} synced)
      { keymap := .helix, root := cloudGraph, backup := some homeGraph
        settingsRoots := [cloudGraph, homeGraph], hint := none },
    assertEq "a whole backup is not mentioned" (Cli.backupReport homeGraph []) [],
    assertEq "an incomplete backup names what it lacks"
      ((Cli.backupReport homeGraph ["pages/A.org: denied"]).drop 1) ["  pages/A.org: denied"]]

private def unitSuite : List (IO Bool) :=
  let home : System.FilePath := "/home/me"
  let profile : System.FilePath := "C:/Users/me"
  let cloud : System.FilePath := "/cloud"
  [assertEq "Mode.ask takes the mode asked for"
      (Cli.Mode.run.ask .snapshot, Cli.Mode.snapshot.ask .run, Cli.Mode.run.ask .help)
      (.snapshot, .run, .help),
    assertEq "Mode.ask: a request for help stands"
      (Cli.Mode.help.ask .run, Cli.Mode.help.ask .snapshot) (.help, .help),
    assertEq "Cli.homeGraph is under $HOME" (Cli.homeGraph { home := some "/home/me" })
      (some (home / ".lean-journal")),
    assertEq "Cli.homeGraph falls back on %USERPROFILE%"
      (Cli.homeGraph { home := some "", userProfile := some "C:/Users/me" })
      (some (profile / ".lean-journal")),
    assertEq "Cli.homeGraph prefers $HOME"
      (Cli.homeGraph { home := some "/home/me", userProfile := some "C:/Users/me" })
      (some (home / ".lean-journal")),
    assertEq "Cli.homeGraph without a home directory"
      (Cli.homeGraph {}, Cli.homeGraph { home := some "" }) (none, none),
    assertEq "Cli.oneDriveGraph is under the OneDrive documents"
      (Cli.oneDriveGraph { oneDrive := some "/cloud" })
      (some (cloud / "Documents" / ".lean-journal")),
    assertEq "Cli.oneDriveGraph without a OneDrive folder"
      (Cli.oneDriveGraph {}, Cli.oneDriveGraph { oneDrive := some "" }) (none, none)]

def suite : List (IO Bool) :=
  mainSuite ++ unitSuite

end Tests.CliSpec
