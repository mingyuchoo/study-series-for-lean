import JournalInfrastructure
import Tests.Harness

/-! Infrastructure: storage path validation and symlink/atomic-write protections. -/

namespace Tests.InfrastructureSpec

open JournalApplication JournalDomain JournalInfrastructure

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
      let files ← Storage.readGraph root
      return err.isNone && files == [("pages/Note.org", "* hello\n")],
    withTempGraph "readGraph ignores symlinked .org files" fun root => do
      let secret := root / "secret.txt"
      IO.FS.writeFile secret "top-secret"
      IO.FS.createDir (root / "pages")
      if !(← trySymlink secret (root / "pages" / "Leak.org")) then
        return true
      let files ← Storage.readGraph root
      return files.isEmpty,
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
      return (← Storage.readGraph root).isEmpty,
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
      return (← Storage.readGraph root).isEmpty,
    withTempGraph "readGraph skips a file that is not UTF-8" fun root => do
      IO.FS.createDir (root / "pages")
      IO.FS.writeBinFile (root / "pages" / "Bad.org") (ByteArray.mk #[0x2A, 0x20, 0xFF, 0xFE])
      return (← Storage.readGraph root).isEmpty,
    withTempGraph "writeFile saves a page whose file name is at the length limit" fun root => do
      let rel := "pages/" ++ "".pushn 'a' 251 ++ ".org"
      let err ← Storage.writeFile root rel "* long\n"
      return err.isNone && (← Storage.readGraph root) == [(rel, "* long\n")],
    withTempGraph "writeFile replaces a page and leaves no temporary file" fun root => do
      let first ← Storage.writeFile root "pages/Note.org" "* one\n"
      let second ← Storage.writeFile root "pages/Note.org" "* two\n"
      let names := (← (root / "pages").readDir).map (·.fileName)
      return first.isNone && second.isNone && names == #["Note.org"] &&
          (← Storage.readGraph root) == [("pages/Note.org", "* two\n")],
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
          (← vault.readGraph) == [("pages/Note.org", "* hello\n")] &&
          (← Storage.readGraph backup) == [("pages/Note.org", "* hello\n")],
    withTempGraph "a mirrored vault reads the graph alone" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      let _ ← Storage.writeFile backup "pages/Old.org" "* old\n"
      return (← (Storage.mirroredVault root backup fun _ => pure ()).readGraph).isEmpty,
    withTempGraph "a failing backup is reported and does not fail the save" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      IO.FS.writeFile backup "not a directory"
      let errors ← IO.mkRef (#[] : Array String)
      let vault := Storage.mirroredVault root backup fun error => errors.modify (·.push error)
      let err ← vault.writeFile "pages/Note.org" "* hello\n"
      return err.isNone && (← errors.get).size == 1 &&
          (← Storage.readGraph root) == [("pages/Note.org", "* hello\n")],
    withTempGraph "a save the graph refuses is not copied to the backup" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      IO.FS.writeFile root "not a directory"
      let vault := Storage.mirroredVault root backup fun _ => pure ()
      let err ← vault.writeFile "pages/Note.org" "* hello\n"
      return err.isSome && (← Storage.readGraph backup).isEmpty,
    withTempGraph "mirror copies new and changed files and deletes nothing" fun dir => do
      let (root, backup) := (dir / "graph", dir / "backup")
      let _ ← Storage.writeFile root "pages/New.org" "* new\n"
      let _ ← Storage.writeFile root "journals/2026_12_04.org" "* today\n"
      let _ ← Storage.writeFile backup "journals/2026_12_04.org" "* stale\n"
      let _ ← Storage.writeFile backup "pages/Gone.org" "* kept\n"
      let errors ← Storage.mirror root backup
      let files := (← Storage.readGraph backup).mergeSort fun a b => a.1 ≤ b.1
      return errors.isEmpty &&
          files ==
            [("journals/2026_12_04.org", "* today\n"), ("pages/Gone.org", "* kept\n"),
              ("pages/New.org", "* new\n")] &&
          (← Storage.readGraph root).length == 2]

private def configSuite : List (IO Bool) :=
  let korean : Preferences := { language := .korean, theme := .dark }
  [withTempGraph "settings are saved to every settings directory, creating them" fun dir => do
      let cloud := dir / "cloud" / "Documents" / ".lean-journal"
      let home := dir / "home" / ".lean-journal"
      let err ← Config.save [cloud, home] korean
      let texts ← [cloud, home].mapM fun root => IO.FS.readFile (root / "config.toml")
      return err.isNone && texts == [korean.toToml, korean.toToml] &&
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
          (← Storage.readGraph dir) == [("pages/Note.org", "* hello\n")],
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
  [assertTrue "a journal file is a graph path" (Storage.isGraphPath "journals/2026_12_03.org"),
      assertTrue "a page file is a graph path" (Storage.isGraphPath "pages/Groceries.org"),
      assertTrue "a namespaced page stays inside pages/"
        (Storage.isGraphPath (PageId.named "../../etc/passwd").path),
      assertTrue "a directory outside the layout is refused"
        (!Storage.isGraphPath "notes/ignored.org"),
      assertTrue "a path that climbs out of the graph is refused"
        (!Storage.isGraphPath "pages/../../escape.org"),
      assertTrue "an absolute path is refused" (!Storage.isGraphPath "/etc/passwd.org"),
      assertTrue "a backslash (the Windows separator) is refused"
        (!Storage.isGraphPath (PageId.named "..\\..\\escape").path),
      assertTrue "a colon (Windows drive / ADS) is refused"
        (!Storage.isGraphPath (PageId.named "C:escape").path),
      assertTrue "a Windows reserved device name is refused"
        (!Storage.isGraphPath (PageId.named "CON").path &&
          !Storage.isGraphPath (PageId.named "nul").path &&
          !Storage.isGraphPath (PageId.named "COM1").path),
      assertTrue "a NUL in the page name is refused"
        (!Storage.isGraphPath (PageId.named "a\x00b").path),
      assertTrue "a C1 control character in the page name is refused"
        (!Storage.isGraphPath (PageId.named s!"a{Char.ofNat 0x9B}b").path),
      assertTrue "an overlong filename is refused"
        (!Storage.isGraphPath ("pages/" ++ "".pushn 'a' 252 ++ ".org")),
      assertTrue "an empty page name is refused" (!Storage.isGraphPath (PageId.named "").path),
      assertTrue "a file that is not .org is refused" (!Storage.isGraphPath "pages/run.sh")] ++
    storageIoSuite ++
    configSuite

end Tests.InfrastructureSpec
