import Lake

open Lake DSL

/-- Workspace root and composition root: wires the layer packages into the executable. -/
package LeanJournal where
  testDriver := "tests"
  lintDriver := "«lean-fmt»/«lean-fmt»"
  lintDriverArgs := #["check"]
  version := v!"0.1.0"
  builtinLint? := true

require «lean-fmt» from git "https://github.com/jcreinhold/lean-fmt"@"v4.36.0-fmt.2"

require JournalDomain from "packages" / "domain"

require JournalApplication from "packages" / "application"

require JournalPresentation from "packages" / "presentation"

require JournalTerminal from "packages" / "terminal"

require JournalPersistence from "packages" / "persistence"

require JournalInfrastructure from "packages" / "infrastructure"

lean_lib LeanJournal

lean_lib Tests where globs := #[.submodules `Tests]

@[default_target] lean_exe leanjournal where root := `Main

lean_exe tests where root := `Tests
