import JournalInfrastructure
import JournalPresentation
import LeanJournal

/-! Composition root: the only place where the pure layers meet the effectful adapters.
It decides nothing itself: `Cli` (pure) says what to do with the facts `Probe` (effect)
finds, and this file carries the one to the other. -/

open LeanJournal JournalApplication JournalPresentation JournalTerminal JournalInfrastructure

/-- The OneDrive sync folder, if this machine has one: the first candidate that exists. -/
private def findOneDrive (home : Option String) : IO (Option String) := do
  let named ← Cli.oneDriveVariables.filterMapM Probe.environment
  let mounts ←
    match home with
    | some home =>
      Probe.entryNames (Cli.cloudStorage home)
    | none =>
      pure []
  return (← (Cli.oneDriveCandidates named home mounts).findM? Probe.isDirectory).map (·.toString)

/-- The environment the graph directory is chosen from: variables, the OneDrive folder
and which of the candidate graphs already hold data. -/
private def readEnvironment : IO Cli.Environment := do
  let home ← Probe.environment "HOME"
  let userProfile ← Probe.environment "USERPROFILE"
  let env : Cli.Environment :=
    { graph := ← Probe.environment "LEANJOURNAL_GRAPH"
      home
      userProfile
      oneDrive := ← findOneDrive (Cli.oneDriveHome home userProfile) }
  let holds (graph : Option System.FilePath) : IO Bool :=
    match graph with
    | some root => Probe.holdsGraph root
    | none => pure false
  return { env with
      oneDriveHasGraph := ← holds (Cli.oneDriveGraph env)
      homeHasGraph := ← holds (Cli.homeGraph env) }

private def printErrLines (lines : List String) : IO Unit :=
  lines.forM IO.eprintln

/-- Carry out a launch plan. -/
private def execute (opts : Cli.Options) : Cli.Launch → IO Unit
  | .usage => IO.println Cli.usageText
  | .preview setup epilogue => do
    let (ports, preferences, label) ← assemble setup (fun _ => pure ())
    -- One static frame of the starting session.
    IO.println
        (Ansi.plain
          (View.frame (← Program.start ports setup.keymap label preferences View.helpExtent)))
    epilogue.forM IO.println
    printErrLines setup.hint.toList
  | .interactive setup => do
    -- Files the backup copy could not take, told to the user once the screen is theirs again.
    let backupErrors ← IO.mkRef (#[] : Array String)
    let (ports, preferences, label) ← assemble setup fun error => backupErrors.modify (·.push error)
    -- Catch the backup up with what other devices synced since the last run.
    if let some dir := setup.backup then
      backupErrors.modify (· ++ (← Storage.mirror setup.root dir).toArray)
    Tty.withRawTerminal (Program.run ports setup.keymap label preferences View.helpExtent)
    printErrLines setup.hint.toList
    if let some dir := setup.backup then
      printErrLines (Cli.backupReport dir (← backupErrors.get).toList)
where
  /-- Wire the adapters into the application's ports, and read what the session starts
  with: the stored settings and the graph's display name. -/
  assemble (setup : Cli.Setup) (onBackupError : String → IO Unit) :
    IO (Ports IO × Preferences × String) := do
    let vault :=
      match setup.backup with
      | some dir => Storage.mirroredVault setup.root dir onBackupError
      | none => Storage.vault setup.root
    let ports : Ports IO :=
      { console := ← Terminal.console View.frame
        oracle := Host.oracle
        vault
        settings := Config.settings setup.settingsRoots }
    let preferences := Cli.preferences opts (← Config.load setup.settingsRoots)
    return (ports, preferences, ← Probe.directoryName setup.root)

def main (args : List String) : IO UInt32 := do
  match Cli.parseArgs args with
  | .error msg =>
    printErrLines [s!"Error: {msg}", "", Cli.usageText]
    return 1
  | .ok opts =>
    -- Nothing of the machine is looked at just to print the usage text.
    let launch ←
      if opts.mode == .help then
        pure Cli.Launch.usage
      else
        let device : Cli.Device := if ← Tty.isTty then .terminal else .pipe
        pure (Cli.launch opts (← readEnvironment) device)
    execute opts launch
    return 0
