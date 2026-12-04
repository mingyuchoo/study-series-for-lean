import Lake

open System Lake DSL

/-- Outermost layer: the only package with side effects, and nothing but side effects
(termios FFI, stdout, files, clock). -/
package JournalInfrastructure

require JournalApplication from ".." / "application"

require JournalPresentation from ".." / "presentation"

require JournalTerminal from ".." / "terminal"

require JournalPersistence from ".." / "persistence"

/-- Compile one C file from `native/` against the Lean headers. -/
def nativeObject (pkg : Package) (name : String) : FetchM (Job FilePath) := do
  let oFile := pkg.buildDir / "native" / s!"{name}.o"
  let srcJob ← inputTextFile <| pkg.dir / "native" / s!"{name}.c"
  let weakArgs := #["-I", (← getLeanIncludeDir).toString]
  buildO oFile srcJob weakArgs #["-fPIC", "-O2"]

target tty.o pkg : FilePath :=
  nativeObject pkg "tty"

target clock.o pkg : FilePath :=
  nativeObject pkg "clock"

target fs.o pkg : FilePath :=
  nativeObject pkg "fs"

extern_lib libtty pkg := do
  let name := nameToStaticLib "tty"
  buildStaticLib (pkg.staticLibDir / name) #[← tty.o.fetch, ← clock.o.fetch, ← fs.o.fetch]

@[default_target] lean_lib JournalInfrastructure
