import Lake

open System Lake DSL

/-- Outermost layer: the only package with side effects (termios FFI, stdout). -/
package JournalInfrastructure

require JournalApplication from ".." / "application"

require JournalPresentation from ".." / "presentation"

target tty.o pkg : FilePath := do
  let oFile := pkg.buildDir / "native" / "tty.o"
  let srcJob ← inputTextFile <| pkg.dir / "native" / "tty.c"
  let weakArgs := #["-I", (← getLeanIncludeDir).toString]
  buildO oFile srcJob weakArgs #["-fPIC", "-O2"]

extern_lib libtty pkg := do
  let ffiO ← tty.o.fetch
  let name := nameToStaticLib "tty"
  buildStaticLib (pkg.staticLibDir / name) #[ffiO]

@[default_target] lean_lib JournalInfrastructure
