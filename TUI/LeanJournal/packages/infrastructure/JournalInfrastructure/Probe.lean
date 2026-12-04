import JournalPersistence

/-! Effectful look at the machine the application starts on: environment variables and
what is in which directory. Facts only; what follows from them is decided by the pure
`LeanJournal.Cli`. -/

namespace JournalInfrastructure.Probe

open JournalPersistence

/-- The value of an environment variable, if it is set. -/
def environment (name : String) : IO (Option String) :=
  IO.getEnv name

/-- Whether `path` is an existing directory. -/
def isDirectory (path : System.FilePath) : IO Bool := do
  try
    path.isDir
  catch _ =>
    return false

/-- The names of the entries directly in `dir`; none when it cannot be read. -/
def entryNames (dir : System.FilePath) : IO (List String) := do
  try
    return ((← dir.readDir).map (·.fileName)).toList
  catch _ =>
    return []

/-- Whether `root` already holds a graph: a page file under `journals/` or `pages/`. -/
def holdsGraph (root : System.FilePath) : IO Bool :=
  Folder.all.anyM fun folder => return (← entryNames (root / folder.name)).any GraphPath.isPageFile

/-- The directory's own name, with links resolved; the path as given when that fails. -/
def directoryName (root : System.FilePath) : IO String := do
  try
    let resolved ← IO.FS.realPath root
    return resolved.fileName.getD resolved.toString
  catch _ =>
    return root.toString

end JournalInfrastructure.Probe
