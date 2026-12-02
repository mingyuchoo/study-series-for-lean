import Lake

open System Lake DSL

package MyLeanTUIProject where
  testDriver := "tests"
  lintDriver := "«lean-fmt»/«lean-fmt»"
  lintDriverArgs := #["check"]
  version := v!"0.1.0"
  builtinLint? := true

require «lean-fmt» from git "https://github.com/jcreinhold/lean-fmt"@"v4.36.0-fmt.2"

target tty.o pkg : FilePath := do
  let oFile := pkg.buildDir / "native" / "tty.o"
  let srcJob ← inputTextFile <| pkg.dir / "native" / "tty.c"
  let weakArgs := #["-I", (← getLeanIncludeDir).toString]
  buildO oFile srcJob weakArgs #["-fPIC", "-O2"]

extern_lib libtty pkg := do
  let ffiO ← tty.o.fetch
  let name := nameToStaticLib "tty"
  buildStaticLib (pkg.staticLibDir / name) #[ffiO]

lean_lib MyLeanTUIProject

@[default_target] lean_exe myleantuiproject where root := `Main

lean_exe tests where root := `Tests
