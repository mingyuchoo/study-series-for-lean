import JournalInfrastructure
import JournalPresentation
import LeanJournal

/-! Composition root: the only place where the pure layers meet the effectful adapters. -/

open LeanJournal JournalApplication JournalPresentation JournalInfrastructure

/-- The graph directory: `--graph`, else `$LEANJOURNAL_GRAPH`, else the current directory. -/
private def graphRoot (opts : Cli.Options) : IO System.FilePath := do
  match opts.graph with
  | some dir =>
    return dir
  | none =>
    return ((← IO.getEnv "LEANJOURNAL_GRAPH").filter (!·.isEmpty)).getD "."

/-- Name shown in the title bar: the directory's own name. -/
private def graphLabel (root : System.FilePath) : IO String := do
  try
    let resolved ← IO.FS.realPath root
    return resolved.fileName.getD resolved.toString
  catch _ =>
    return root.toString

/-- Print one static frame of the starting session (for `--snapshot` and non-TTY output). -/
private def printSnapshot (ports : Ports IO) (keymap : Keymap) (label : String) : IO Unit := do
  IO.println (Ansi.plain (View.frame (← Program.start ports keymap label)))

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
    let root ← graphRoot opts
    let label ← graphLabel root
    let ports := Terminal.ports View.frame root
    if opts.snapshot then
      printSnapshot ports opts.keymap label
      return 0
    if ← Tty.isTty then
      Tty.withRawTerminal (Program.run ports opts.keymap label)
      return 0
    else
      printSnapshot ports opts.keymap label
      IO.println ""
      IO.println
          s!"[LeanJournal] Non-interactive terminal detected; showing static preview ({opts.keymap.label} keymap)."
      IO.println
          "Run in an interactive terminal for full keyboard TUI mode (use --emacs or --helix)."
      return 0
