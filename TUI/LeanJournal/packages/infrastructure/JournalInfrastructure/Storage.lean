import JournalApplication.Ports
import JournalPersistence

/-! Effectful access to the graph directory (Logseq layout: `journals/` and `pages/`).
Which paths may be touched and what a backup lacks is decided by `JournalPersistence`;
this module only reads and writes. -/

namespace JournalInfrastructure.Storage

open JournalApplication JournalDomain JournalPersistence

/-- Maximum `.org` file size read from disk (16 MiB), preventing memory exhaustion on
oversized or malicious files in a shared graph. -/
def maxFileBytes : UInt64 :=
  16 * 1024 * 1024

/-- Owner-only directory permissions (`0700`). -/
private def privateDirRights : IO.FileRight :=
  { user := { read := true, write := true, execution := true } }

/-- Inspect `path` without following a trailing symbolic link; returns `none` if absent. -/
private def symlinkMetadata? (path : System.FilePath) : IO (Option IO.FS.Metadata) := do
  try
    return some (← path.symlinkMetadata)
  catch _ =>
    return none

/-- Unpredictable 64-bit hexadecimal suffix for temporary files. -/
private def tempNonce : IO String := do
  try
    let bytes ← IO.getRandomBytes 8
    return bytes.foldl (fun acc b => acc ++ Text.hex 2 b.toNat) ""
  catch _ =>
    return toString (← IO.monoNanosNow)

/-- Create a directory readable by its owner alone (`0700`) from the start. -/
@[extern "lean_fs_mkdir_private"]
private opaque mkdirPrivate (path : @& String) : IO Unit

/-- The bytes of the regular file `file` in the directory `dir`, opened without following
a symbolic link in place of either and inspected through the open descriptor, so that the
file checked is the file read. Fails for anything else, or beyond `maxBytes`. -/
@[extern "lean_fs_read_regular"]
private opaque readRegular (dir : @& String) (file : @& String) (maxBytes : UInt64) : IO ByteArray

/-- Replace `file` in the directory `dir` with `data`: written to the exclusively created,
owner-only (`0600`) file `temp` beside it, flushed, and renamed into place, all relative
to the directory opened without following a symbolic link. -/
@[extern "lean_fs_write_private"]
private opaque writePrivate (dir : @& String) (temp : @& String) (file : @& String)
    (data : @& ByteArray) : IO Unit

/-- Every readable regular `.org` file under `journals/` and `pages/`, as
`(graph-relative path, text)`, alongside graph-relative paths of valid page or journal
files that could not be read (symbolic links, special files, files exceeding
`maxFileBytes`, invalid UTF-8, or read errors). Missing directories are ignored. -/
def readGraph (root : System.FilePath) : IO GraphLoad := do
  let mut files : Array (String × String) := #[]
  let mut skipped : Array String := #[]
  for folder in Folder.all do
    let path := root / folder.name
    if let some dirInfo← symlinkMetadata? path then
      if dirInfo.type == .dir then
        let entries ←
          try
            path.readDir
          catch _ =>
            pure #[]
        for entry in entries do
          if GraphPath.isSafeFile entry.fileName then
            let relative := GraphPath.relative { folder, file := entry.fileName }
            let isGraphPage := (PageId.ofPath? relative).isSome
            try
              let bytes ← readRegular path.toString entry.fileName maxFileBytes
              match String.fromUTF8? bytes with
              | some text =>
                files := files.push (relative, text)
              | none =>
                if isGraphPage then
                  skipped := skipped.push relative
            catch _ =>
              if isGraphPage then
                skipped := skipped.push relative
  return { files := files.toList, skipped := skipped.toList }

/-- Create the graph directory if it is missing, readable by its owner alone: a journal is
private. A directory that already exists keeps the permissions its owner gave it. -/
private def ensureRoot (root : System.FilePath) : IO Unit := do
  if !(← root.pathExists) then
    IO.FS.createDirAll root
    IO.setAccessRights root privateDirRights

/-- Ensure `root / dir` exists as a real directory (never a symbolic link), creating it
with owner-only permissions when absent. -/
private def ensureSubdir (dir : System.FilePath) : IO (Option String) := do
  match ← symlinkMetadata? dir with
  | some info =>
    if info.type == .dir then
      return none
    else
      return some "refusing to write through a symbolic link or non-directory"
  | none =>
    mkdirPrivate dir.toString
    return none

/-- The error for a path that does not name a file of the graph. -/
private def refusedName : String :=
  "the page name cannot be used as a file name"

/-- Write `text` to a graph-relative path, creating directories as needed. Paths that do
not name a file of the graph (`GraphPath.parse?`), or traverse/target symbolic links, are
refused. The text is written to an exclusively created, owner-only (`0600`) temporary file
with a random name and then atomically renamed into place, cleaning up on failure; the
directory is opened once, without following a link, and both files are reached through it.
Returns an error message on failure. -/
def writeFile (root : System.FilePath) (relative : String) (text : String) : IO (Option String) :=
  do
  let some path := GraphPath.parse? relative | return some refusedName
  try
    ensureRoot root
    let parent := root / path.folder.name
    if let some err← ensureSubdir parent then
      return some err
    -- The temporary name is short whatever the page is called, so that a page whose
    -- file name is near the limit can still be saved.
    writePrivate parent.toString s!".{← tempNonce}.tmp" path.file text.toUTF8
    return none
  catch error =>
    return some (toString error)

/-- The text of the regular file `file` directly in `dir`, if there is one that can be
read: not a symbolic link, not larger than `maxBytes`, and UTF-8. -/
def readText (dir : System.FilePath) (file : String) (maxBytes : UInt64) : IO (Option String) := do
  try
    return String.fromUTF8? (← readRegular (← IO.FS.realPath dir).toString file maxBytes)
  catch _ =>
    return none

/-- Write `text` to `file` directly in `dir`, with the care `writeFile` takes: the
directory is created owner-only when missing, and the file is replaced atomically, never
through a symbolic link in its place. Returns an error message on failure. -/
def writeText (dir : System.FilePath) (file : String) (text : String) : IO (Option String) := do
  try
    ensureRoot dir
    -- The directory may be reached through a link of the user's own; the file may not.
    let resolved ← IO.FS.realPath dir
    writePrivate resolved.toString s!".{← tempNonce}.tmp" file text.toUTF8
    return none
  catch error =>
    return some (toString error)

/-- The `Vault` port on the graph directory `root`. -/
def vault (root : System.FilePath) : Vault IO where
  readGraph := readGraph root
  writeFile := writeFile root

/-- Bring the backup copy `backup` up to date with the graph `root`: every file of `root`
whose text differs is written to `backup`. One-way and additive: `root` is never written
and nothing is deleted from `backup`. Returns one message per file that could not be
copied. -/
def mirror (root backup : System.FilePath) : IO (List String) := do
  let mut errors : Array String := #[]
  for (relative, text) in Mirror.plan (← readGraph root).files (← readGraph backup).files do
    if let some error← writeFile backup relative text then
      errors := errors.push (Mirror.failure relative error)
  return errors.toList

/-- The `Vault` port on `root` that also keeps a copy in `backup`: the graph is read from
`root` alone, and a file saved to `root` is then saved to `backup` as well. A failure of
the copy does not fail the save; it is handed to `report`. -/
def mirroredVault (root backup : System.FilePath) (report : String → IO Unit) : Vault IO where
  readGraph := readGraph root
  writeFile relative text := do
    let outcome ← writeFile root relative text
    if outcome.isNone then
      if let some error← writeFile backup relative text then
        report (Mirror.failure relative error)
    return outcome

end JournalInfrastructure.Storage
