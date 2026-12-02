import Lake

open Lake DSL

/-- Workspace root and composition root: wires the layer packages into the executable. -/
package LeanTodoList where
  testDriver := "tests"
  lintDriver := "«lean-fmt»/«lean-fmt»"
  lintDriverArgs := #["check"]
  version := v!"0.1.0"
  builtinLint? := true

require «lean-fmt» from git "https://github.com/jcreinhold/lean-fmt"@"v4.36.0-fmt.2"

require TodoDomain from "packages" / "domain"

require TodoApplication from "packages" / "application"

require TodoPresentation from "packages" / "presentation"

require TodoInfrastructure from "packages" / "infrastructure"

lean_lib LeanTodoList

lean_lib Tests where globs := #[.submodules `Tests]

@[default_target] lean_exe leantodolist where root := `Main

lean_exe tests where root := `Tests
