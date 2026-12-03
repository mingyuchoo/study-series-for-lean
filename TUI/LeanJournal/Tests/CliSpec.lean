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

def suite : List (IO Bool) :=
  let env : Cli.Environment := { graph := some "/env", home := some "/home/me" }
  [assertEq "no arguments mean the Helix keymap" (parsed []).keymap .helix,
    assertEq "--emacs selects the Emacs keymap" (parsed ["--emacs"]).keymap .emacs,
    assertEq "--keymap=emacs selects the Emacs keymap" (parsed ["--keymap=emacs"]).keymap .emacs,
    assertEq "a positional argument names the graph" (parsed ["notes"]).graph (some "notes"),
    assertTrue "--snapshot is recognised" (parsed ["--snapshot"]).snapshot,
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
      (Cli.graphRoot {} {}).toString "."]

end Tests.CliSpec
