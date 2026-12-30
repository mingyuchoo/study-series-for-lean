import Lake

open Lake DSL

package MyLeanWebProject where
  testDriver := "tests"
  lintDriver := "«lean-fmt»/«lean-fmt»"
  lintDriverArgs := #["check"]
  version := v!"0.1.0"
  builtinLint? := true

require «lean-fmt» from git "https://github.com/jcreinhold/lean-fmt"@"v4.36.0-fmt.2"

lean_lib MyLeanWebProject

@[default_target] lean_exe myleanwebproject where root := `Main

lean_exe tests where root := `Tests
