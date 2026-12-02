import LeanTodoList

open LeanTodoList
open LeanTodoList.App

structure CliOptions where
  keymap : Keymap := .helix
  snapshot : Bool := false
  showHelp : Bool := false
  deriving Repr, BEq

private def usageText : String :=
  String.intercalate "\n"
    ["LeanTodoList — Pure Lean 4 + POSIX termios TUI", "", "Usage: leantodolist [OPTIONS]", "",
      "Options:", "  --keymap <helix|emacs>  Select initial keybinding profile (default: helix)",
      "  --helix                 Start with Helix Editor keybindings",
      "  --emacs                 Start with Emacs keybindings",
      "  --snapshot              Print a static rendered frame and exit",
      "  -h, --help              Show this help message", "",
      "Tip: Press Tab inside the TUI to switch between Helix and Emacs at any time."]

private def parseArgs (args : List String) : Except String CliOptions :=
  go args {}
where go : List String → CliOptions → Except String CliOptions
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
    | ["--keymap"], _ => .error "Missing value after '--keymap'. Expected 'helix' or 'emacs'."
    | arg :: rest, opts =>
      if arg.startsWith "--keymap=" then
        let val := String.ofList (arg.toList.drop 9)
        match Keymap.parse? val with
        | some km => go rest { opts with keymap := km }
        | none => .error s!"Unknown keymap '{val}'. Expected 'helix' or 'emacs'."
      else .error s!"Unknown option '{arg}'. Use --help for usage."

def main (args : List String) : IO UInt32 := do
  match parseArgs args with
  | .error msg =>
    IO.eprintln s!"Error: {msg}"
    IO.eprintln ""
    IO.eprintln usageText
    return 1
  | .ok opts =>
    if opts.showHelp then
      IO.println usageText
      return 0
    if opts.snapshot then
      let (rows, cols) ← Terminal.getSize
      IO.println (App.renderPlain (App.AppState.initial rows cols opts.keymap))
      return 0
    if ← Terminal.isTty then
      App.runInteractive opts.keymap
      return 0
    else
      let (rows, cols) ← Terminal.getSize
      IO.println (App.renderPlain (App.AppState.initial rows cols opts.keymap))
      IO.println ""
      IO.println
          s!"[LeanTodoList] Non-interactive terminal detected; showing static preview ({opts.keymap.label} keymap)."
      IO.println
          "Run in an interactive terminal for full keyboard TUI mode (use --emacs or --helix)."
      return 0
