import JournalInfrastructure
import JournalPresentation
import LeanJournal

/-! Composition root: the only place where the pure layers meet the effectful terminal adapter. -/

open LeanJournal JournalApplication JournalPresentation JournalInfrastructure

/-- Print one static frame of a fresh session (for `--snapshot` and non-TTY output). -/
private def printSnapshot (keymap : Keymap) : IO Unit := do
  let viewport ← Tty.getViewport
  IO.println (Ansi.plain (View.frame (Session.initial viewport keymap)))

def main (args : List String) : IO UInt32 := do
  match Cli.parseArgs args with
  | .error msg =>
    IO.eprintln s!"Error: {msg}"
    IO.eprintln ""
    IO.eprintln Cli.usageText
    return 1
  | .ok opts =>
    if opts.showHelp then
      IO.println Cli.usageText
      return 0
    if opts.snapshot then
      printSnapshot opts.keymap
      return 0
    if ← Tty.isTty then
      Tty.withRawTerminal (Program.run (Terminal.ports View.frame) opts.keymap)
      return 0
    else
      printSnapshot opts.keymap
      IO.println ""
      IO.println
          s!"[LeanJournal] Non-interactive terminal detected; showing static preview ({opts.keymap.label} keymap)."
      IO.println
          "Run in an interactive terminal for full keyboard TUI mode (use --emacs or --helix)."
      return 0
