import JournalApplication.Ports

/-! Effectful access to the graph directory (Logseq layout: `journals/` and `pages/`). -/

namespace JournalInfrastructure.Storage

open JournalApplication

/-- Every readable `.org` file under `journals/` and `pages/`, as
`(graph-relative path, text)`. Missing directories simply contribute nothing. -/
def readGraph (root : System.FilePath) : IO (List (String × String)) := do
  let mut files : Array (String × String) := #[]
  for dir in ["journals", "pages"] do
    let path := root / dir
    if ← path.isDir then
      for entry in ← path.readDir do
        if entry.path.extension == some "org" then
          try
            let text ← IO.FS.readFile entry.path
            files := files.push (s!"{dir}/{entry.fileName}", text)
          catch _ =>
            pure ()
  return files.toList

/-- Whether `relative` names a file of the graph: `journals/<file>.org` or
`pages/<file>.org` and nothing else. Page names come from links in files that may have
been written elsewhere, so a path is only trusted once it has passed here: it has exactly
one directory level (no `..` step can be spelled with `/`), no backslash (the path
separator on Windows, where `..\..\x` would leave the graph) and no control character
(a NUL would cut the name short on its way to the operating system). -/
def isGraphPath (relative : String) : Bool :=
  match relative.splitOn "/" with
  | [dir, file] =>
    (dir == "journals" || dir == "pages") && file.endsWith ".org" && file.utf8ByteSize > 4 &&
      !file.any fun c => c == '\\' || c.val < 32 || c.val == 127
  | _ => false

/-- Create the graph directory if it is missing, readable by its owner alone: a journal is
private. A directory that already exists keeps the permissions its owner gave it. -/
private def ensureRoot (root : System.FilePath) : IO Unit := do
  if !(← root.pathExists) then
    IO.FS.createDirAll root
    IO.setAccessRights root { user := { read := true, write := true, execution := true } }

/-- Write `text` to a graph-relative path, creating directories as needed. Paths that do
not name a file of the graph (`isGraphPath`) are refused. The text goes to a temporary
file first and is then renamed, so a failed write cannot truncate the original. Returns
an error message on failure. -/
def writeFile (root : System.FilePath) (relative : String) (text : String) : IO (Option String) :=
  do
  if !isGraphPath relative then
    return some "the page name cannot be used as a file name"
  try
    ensureRoot root
    let path := root / relative
    if let some parent := path.parent then
      IO.FS.createDirAll parent
    let temporary : System.FilePath := path.toString ++ ".tmp"
    IO.FS.writeFile temporary text
    IO.FS.rename temporary path
    return none
  catch error =>
    return some (toString error)

/-- The `Vault` port on the graph directory `root`. -/
def vault (root : System.FilePath) : Vault IO where
  readGraph := readGraph root
  writeFile := writeFile root

end JournalInfrastructure.Storage
