import JournalInfrastructure
import JournalPresentation
import LeanJournal

/-! Composition root: the only place where the pure layers meet the effectful adapters. -/

open LeanJournal JournalApplication JournalPresentation JournalTerminal JournalInfrastructure

private def isDirectory (path : System.FilePath) : IO Bool := do
  try
    path.isDir
  catch _ =>
    return false

/-- Whether `root` already holds a graph: an `.org` file under `journals/` or `pages/`. -/
private def holdsGraph (root : System.FilePath) : IO Bool := do
  for sub in ["journals", "pages"] do
    let entries ←
      try
        (root / sub).readDir
      catch _ =>
        pure #[]
    if entries.any (·.fileName.endsWith ".org") then
      return true
  return false

/-- The OneDrive sync folder, if this machine has one: the variables the Windows client
sets, else the macOS mount under `~/Library/CloudStorage` (the personal account first),
else a plain `~/OneDrive`. Only an existing directory counts. -/
private def findOneDrive (home : Option String) : IO (Option String) := do
  for name in ["OneDrive", "OneDriveConsumer", "OneDriveCommercial"] do
    if let some dir← IO.getEnv name then
      if !dir.isEmpty && (← isDirectory dir) then
        return some dir
  let some home := home.filter (!·.isEmpty) | return none
  let cloudStorage := (home : System.FilePath) / "Library" / "CloudStorage"
  let entries ←
    try
      cloudStorage.readDir
    catch _ =>
      pure #[]
  let accounts := ((entries.map (·.fileName)).filter (·.startsWith "OneDrive")).qsort (· < ·)
  let preferred :=
    if accounts.contains "OneDrive-Personal" then some "OneDrive-Personal" else accounts[0]?
  let candidates :=
    (preferred.map (cloudStorage / ·)).toList ++ [(home : System.FilePath) / "OneDrive"]
  for dir in candidates do
    if ← isDirectory dir then
      return some dir.toString
  return none

/-- The environment the graph directory is chosen from: variables, the OneDrive folder
and which of the candidate graphs already hold data. -/
private def readEnvironment : IO Cli.Environment := do
  let home ← IO.getEnv "HOME"
  let userProfile ← IO.getEnv "USERPROFILE"
  let env : Cli.Environment :=
    { graph := ← IO.getEnv "LEANJOURNAL_GRAPH"
      home
      userProfile
      oneDrive := ← findOneDrive (home.filter (!·.isEmpty) <|> userProfile) }
  let holds (graph : Option System.FilePath) : IO Bool :=
    match graph with
    | some root => holdsGraph root
    | none => pure false
  return { env with
      oneDriveHasGraph := ← holds (Cli.oneDriveGraph env)
      homeHasGraph := ← holds (Cli.homeGraph env) }

/-- Name shown in the title bar: the directory's own name. -/
private def graphLabel (root : System.FilePath) : IO String := do
  try
    let resolved ← IO.FS.realPath root
    return resolved.fileName.getD resolved.toString
  catch _ =>
    return root.toString

/-- Print one static frame of the starting session (for `--snapshot` and non-TTY output). -/
private def printSnapshot (ports : Ports IO) (keymap : Keymap) (label : String)
    (preferences : Preferences) : IO Unit := do
  IO.println (Ansi.plain (View.frame (← Program.start ports keymap label preferences)))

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
    let env ← readEnvironment
    let root := Cli.graphRoot opts env
    let hint : IO Unit :=
      match Cli.migrationHint opts env with
      | some text => IO.eprintln text
      | none => pure ()
    let label ← graphLabel root
    let settingsRoots := Cli.settingsRoots env
    let preferences := Cli.preferences opts (← Config.load settingsRoots)
    let backup := Cli.backupRoot opts env
    -- Files the backup copy could not take, told to the user once the screen is theirs again.
    let backupErrors ← IO.mkRef (#[] : Array String)
    let vault :=
      match backup with
      | some dir => Storage.mirroredVault root dir fun error => backupErrors.modify (·.push error)
      | none => Storage.vault root
    let ports : Ports IO :=
      { console := ← Terminal.console View.frame
        oracle := Host.oracle
        vault
        settings := Config.settings settingsRoots }
    if opts.snapshot then
      printSnapshot ports opts.keymap label preferences
      hint
      return 0
    if ← Tty.isTty then
      -- Catch the backup up with what other devices synced since the last run.
      if let some dir := backup then
        backupErrors.modify (· ++ (← Storage.mirror root dir).toArray)
      Tty.withRawTerminal (Program.run ports opts.keymap label preferences)
      hint
      if let some dir := backup then
        let errors ← backupErrors.get
        if !errors.isEmpty then
          IO.eprintln s!"[LeanJournal] The local backup in {dir} is incomplete:"
          errors.forM fun error => IO.eprintln s!"  {error}"
      return 0
    else
      printSnapshot ports opts.keymap label preferences
      IO.println ""
      IO.println
          s!"[LeanJournal] Non-interactive terminal detected; showing static preview ({opts.keymap.label} keymap)."
      IO.println
          "Run in an interactive terminal for full keyboard TUI mode (use --emacs or --helix)."
      hint
      return 0
