import JournalInfrastructure
import Tests.Harness

/-! Infrastructure: symlink/atomic-write protections, the backup copy and the settings file,
against a real temporary directory. -/

namespace Tests.InfrastructureSpec

open JournalApplication JournalDomain JournalInfrastructure JournalPersistence

/-- Run a filesystem test inside a fresh temporary directory, removing it afterwards. -/
private def withTempGraph (name : String) (check : System.FilePath → IO Bool) : IO Bool := do
  let root ← IO.FS.createTempDir
  try
    assertTrue name (← check root)
  finally
    try
      IO.FS.removeDirAll root
    catch _ =>
      pure ()

/-- Create a symbolic link using POSIX `ln -s`; returns `false` if unavailable (e.g. Windows). -/
private def trySymlink (target link : System.FilePath) : IO Bool := do
  try
    let out ← IO.Process.output { cmd := "ln", args := #["-s", target.toString, link.toString] }
    return out.exitCode == 0
  catch _ =>
    return false

private def storageIoSuite : List (IO Bool) :=
  [withTempGraph "writeFile writes and readGraph reads a valid page" fun root => do
      let err ← Storage.writeFile root "pages/Note.org" "* hello\n"
      let load ← Storage.readGraph root
      return err.isNone && load == { files := [("pages/Note.org", "* hello\n")] },
    withTempGraph "readGraph ignores symlinked .org files and records them as skipped" fun root =>
      do
      let secret := root / "secret.txt"
      IO.FS.writeFile secret "top-secret"
      IO.FS.createDir (root / "pages")
      if !(← trySymlink secret (root / "pages" / "Leak.org")) then
        return true
      let load ← Storage.readGraph root
      return load.files.isEmpty && load.skipped == ["pages/Leak.org"],
    withTempGraph "writeFile refuses to overwrite a symlinked page file" fun root => do
      let secret := root / "secret.txt"
      IO.FS.writeFile secret "original"
      IO.FS.createDir (root / "pages")
      if !(← trySymlink secret (root / "pages" / "Victim.org")) then
        return true
      let err ← Storage.writeFile root "pages/Victim.org" "overwritten"
      let content ← IO.FS.readFile secret
      return err.isSome && content == "original",
    withTempGraph "writeFile refuses to write through a symlinked pages directory" fun root => do
      let outside := root / "outside"
      IO.FS.createDir outside
      if !(← trySymlink outside (root / "pages")) then
        return true
      let err ← Storage.writeFile root "pages/Escape.org" "escaped"
      let escaped ← (outside / "Escape.org").pathExists
      return err.isSome && !escaped,
    withTempGraph "readGraph does not read through a symlinked pages directory" fun root => do
      let outside := root / "outside"
      IO.FS.createDir outside
      IO.FS.writeFile (outside / "Leak.org") "* secret\n"
      if !(← trySymlink outside (root / "pages")) then
        return true
      let load ← Storage.readGraph root
      return load.files.isEmpty && load.skipped.isEmpty,
    withTempGraph "readGraph skips a FIFO without waiting on it" fun root => do
      IO.FS.createDir (root / "pages")
      let made ←
        try
          let out ←
            IO.Process.output { cmd := "mkfifo", args := #[(root / "pages" / "Pipe.org").toString] }
          pure (out.exitCode == 0)
        catch _ =>
          pure false
      if !made then
        return true
      let load ← Storage.readGraph root
      return load.files.isEmpty && load.skipped == ["pages/Pipe.org"],
    withTempGraph "readGraph records an invalid UTF-8 page in skipped and ignores non-date journals"
      fun root => do
      IO.FS.createDir (root / "pages")
      IO.FS.createDir (root / "journals")
      IO.FS.writeBinFile (root / "pages" / "Bad.org") (ByteArray.mk #[0x2A, 0x20, 0xFF, 0xFE])
      IO.FS.writeBinFile (root / "journals" / "notes.org") (ByteArray.mk #[0x2A, 0x20, 0xFF, 0xFE])
      let load ← Storage.readGraph root
      return load.files.isEmpty && load.skipped == ["pages/Bad.org"],
    withTempGraph "readGraph records an oversized .org file in skipped" fun root => do
      IO.FS.createDir (root / "pages")
      let huge := root / "pages" / "Huge.org"
      let made ←
        try
          let out ←
            IO.Process.output
                { cmd := "truncate",
                  args := #["-s", toString (Storage.maxFileBytes + 1), huge.toString] }
          pure (out.exitCode == 0)
        catch _ =>
          pure false
      if !made then
        return true
      let load ← Storage.readGraph root
      return load.files.isEmpty && load.skipped == ["pages/Huge.org"],
    withTempGraph "writeFile saves a page whose file name is at the length limit" fun root => do
      let rel := "pages/" ++ "".pushn 'a' 251 ++ ".org"
      let err ← Storage.writeFile root rel "* long\n"
      return err.isNone && (← Storage.readGraph root) == { files := [(rel, "* long\n")] },
    withTempGraph "writeFile replaces a page and leaves no temporary file" fun root => do
      let first ← Storage.writeFile root "pages/Note.org" "* one\n"
      let second ← Storage.writeFile root "pages/Note.org" "* two\n"
      let names := (← (root / "pages").readDir).map (·.fileName)
      return first.isNone && second.isNone && names == #["Note.org"] &&
          (← Storage.readGraph root) == { files := [("pages/Note.org", "* two\n")] },
    withTempGraph "writeFile keeps new files and directories private to their owner" fun root => do
      let err ← Storage.writeFile root "pages/Note.org" "* hello\n"
      let fileMode ←
        IO.Process.output { cmd := "ls", args := #["-ld", (root / "pages" / "Note.org").toString] }
      let dirMode ← IO.Process.output { cmd := "ls", args := #["-ld", (root / "pages").toString] }
      return err.isNone && fileMode.stdout.startsWith "-rw-------" &&
          dirMode.stdout.startsWith "drwx------",
    withTempGraph "a mirrored vault saves to the graph and to the backup" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      let errors ← IO.mkRef (#[] : Array String)
      let vault := Storage.mirroredVault root backup fun error => errors.modify (·.push error)
      let err ← vault.writeFile "pages/Note.org" "* hello\n"
      return err.isNone && (← errors.get).isEmpty &&
          (← vault.readGraph) == { files := [("pages/Note.org", "* hello\n")] } &&
          (← Storage.readGraph backup) == { files := [("pages/Note.org", "* hello\n")] },
    withTempGraph "a mirrored vault reads the graph alone" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      let _ ← Storage.writeFile backup "pages/Old.org" "* old\n"
      return (← (Storage.mirroredVault root backup fun _ => pure ()).readGraph).files.isEmpty,
    withTempGraph "a failing backup is reported and does not fail the save" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      IO.FS.writeFile backup "not a directory"
      let errors ← IO.mkRef (#[] : Array String)
      let vault := Storage.mirroredVault root backup fun error => errors.modify (·.push error)
      let err ← vault.writeFile "pages/Note.org" "* hello\n"
      return err.isNone && (← errors.get).size == 1 &&
          (← Storage.readGraph root) == { files := [("pages/Note.org", "* hello\n")] },
    withTempGraph "a save the graph refuses is not copied to the backup" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      IO.FS.writeFile root "not a directory"
      let vault := Storage.mirroredVault root backup fun _ => pure ()
      let err ← vault.writeFile "pages/Note.org" "* hello\n"
      return err.isSome && (← Storage.readGraph backup).files.isEmpty,
    withTempGraph "mirror copies new and changed files and deletes nothing" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      let _ ← Storage.writeFile root "pages/New.org" "* new\n"
      let _ ← Storage.writeFile root "journals/2026_12_04.org" "* today\n"
      let _ ← Storage.writeFile backup "journals/2026_12_04.org" "* stale\n"
      let _ ← Storage.writeFile backup "pages/Gone.org" "* kept\n"
      let errors ← Storage.mirror root backup
      let files := (← Storage.readGraph backup).files.mergeSort fun a b => a.1 ≤ b.1
      return errors.isEmpty &&
          files ==
            [("journals/2026_12_04.org", "* today\n"), ("pages/Gone.org", "* kept\n"),
              ("pages/New.org", "* new\n")] &&
          (← Storage.readGraph root).files.length == 2]

private def configSuite : List (IO Bool) :=
  let korean : Preferences := { language := .korean, theme := .dark }
  [withTempGraph "settings are saved to every settings directory, creating them" fun dir => do
      let cloud := dir / "cloud" / "Documents" / ".lean-journal"
      let home := dir / "home" / ".lean-journal"
      let err ← Config.save [cloud, home] korean
      let texts ← [cloud, home].mapM fun root => IO.FS.readFile (root / "config.toml")
      return err.isNone && texts == [SettingsFile.render korean, SettingsFile.render korean] &&
          (← Config.load [cloud, home]) == korean,
    withTempGraph "settings are read from the first directory that has them" fun dir => do
      let cloud := dir / "cloud"
      let home := dir / "home"
      let _ ← Config.save [home] korean
      let fromHome ← Config.load [cloud, home]
      let _ ← Config.save [cloud] { language := .english, theme := .light }
      let fromCloud ← Config.load [cloud, home]
      return fromHome == korean && fromCloud == { language := .english, theme := .light },
    withTempGraph "without a settings file the defaults apply" fun dir => do
      return (← Config.load [dir / "missing", dir]) == {} && (← Config.load []) == {},
    withTempGraph "saving the settings replaces the file and leaves the graph alone" fun dir => do
      let _ ← Storage.writeFile dir "pages/Note.org" "* hello\n"
      let _ ← Config.save [dir] korean
      let err ← Config.save [dir] { theme := .light }
      let names := ((← dir.readDir).map (·.fileName)).qsort (· < ·)
      return err.isNone && (← Config.load [dir]) == { theme := .light } &&
          names == #["config.toml", "pages"] &&
          (← Storage.readGraph dir) == { files := [("pages/Note.org", "* hello\n")] },
    withTempGraph "a directory that cannot be written to is named in the error" fun dir => do
      IO.FS.writeFile (dir / "blocked") "a file, not a directory"
      let err ← Config.save [dir / "blocked" / "sub", dir / "ok"] korean
      return (err.getD "").contains "blocked" && (← Config.load [dir / "ok"]) == korean,
    withTempGraph "a symlinked settings file is neither read nor overwritten" fun dir => do
      let target := dir / "elsewhere.toml"
      IO.FS.writeFile target "language = \"ko\"\n"
      IO.FS.createDir (dir / "cfg")
      if !(← trySymlink target (dir / "cfg" / "config.toml")) then
        return true
      let loaded ← Config.load [dir / "cfg"]
      let err ← Config.save [dir / "cfg"] { theme := .dark }
      return loaded == {} && err.isSome && (← IO.FS.readFile target) == "language = \"ko\"\n",
    do
    assertEq "saving without a settings directory reports it" (← Config.save [] korean)
        (some "no home directory is known")]

def suite : List (IO Bool) :=
  storageIoSuite ++ configSuite

end Tests.InfrastructureSpec
