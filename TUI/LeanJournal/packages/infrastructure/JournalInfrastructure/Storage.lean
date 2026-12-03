import JournalApplication.Ports

/-! Effectful access to the graph directory (Logseq layout: `journals/` and `pages/`). -/

namespace JournalInfrastructure.Storage

open JournalApplication

/-- Maximum `.org` file size read from disk (16 MiB), preventing memory exhaustion on
oversized or malicious files in a shared graph. -/
def maxFileBytes : UInt64 :=
  16 * 1024 * 1024

/-- Owner-only directory permissions (`0700`). -/
private def privateDirRights : IO.FileRight :=
  { user := { read := true, write := true, execution := true } }

/-- Windows device names that cannot safely be used as file stems (case-insensitive). -/
private def isWindowsReserved (file : String) : Bool :=
  let base := ((file.splitOn ".").headD "").toLower
  base == "con" || base == "prn" || base == "aux" || base == "nul" || base == "com1" ||
    base == "com2" ||
    base == "com3" ||
    base == "com4" ||
    base == "com5" ||
    base == "com6" ||
    base == "com7" ||
    base == "com8" ||
    base == "com9" ||
    base == "lpt1" ||
    base == "lpt2" ||
    base == "lpt3" ||
    base == "lpt4" ||
    base == "lpt5" ||
    base == "lpt6" ||
    base == "lpt7" ||
    base == "lpt8" ||
    base == "lpt9"

/-- Whether `relative` names a file of the graph: `journals/<file>.org` or
`pages/<file>.org` and nothing else. Page names come from links in files that may have
been written elsewhere, so a path is only trusted once it has passed here: it has exactly
one directory level (no `..` step can be spelled with `/`), no backslash or colon (path
separators, drive letters and NTFS alternate data streams on Windows), no Windows reserved
device name, no C0/DEL/C1 control character (a NUL would cut the name short on its way to
the operating system), and fits within standard filename limits. -/
def isGraphPath (relative : String) : Bool :=
  match relative.splitOn "/" with
  | [dir, file] =>
    (dir == "journals" || dir == "pages") && file.endsWith ".org" && file.utf8ByteSize > 4 &&
      file.utf8ByteSize ≤ 255 &&
      !isWindowsReserved file &&
      !file.any fun c => c == '\\' || c == ':' || c.val < 32 || (127 ≤ c.val && c.val < 160)
  | _ => false

/-- Inspect `path` without following a trailing symbolic link; returns `none` if absent. -/
private def symlinkMetadata? (path : System.FilePath) : IO (Option IO.FS.Metadata) := do
  try
    return some (← path.symlinkMetadata)
  catch _ =>
    return none

/-- Format one byte as two lowercase hexadecimal digits. -/
private def hexByte (b : UInt8) : String :=
  let digit (n : Nat) : Char := if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)
  String.ofList [digit (b.toNat / 16), digit (b.toNat % 16)]

/-- Unpredictable 64-bit hexadecimal suffix for temporary files. -/
private def tempNonce : IO String := do
  try
    let bytes ← IO.getRandomBytes 8
    return bytes.foldl (fun acc b => acc ++ hexByte b) ""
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
`(graph-relative path, text)`. Symbolic links, special files, files exceeding
`maxFileBytes`, files that are not UTF-8, and missing directories are skipped. -/
def readGraph (root : System.FilePath) : IO (List (String × String)) := do
  let mut files : Array (String × String) := #[]
  for dir in ["journals", "pages"] do
    let path := root / dir
    if let some dirInfo← symlinkMetadata? path then
      if dirInfo.type == .dir then
        let entries ←
          try
            path.readDir
          catch _ =>
            pure #[]
        for entry in entries do
          let rel := s!"{dir}/{entry.fileName}"
          if isGraphPath rel then
            try
              let bytes ← readRegular path.toString entry.fileName maxFileBytes
              if let some text := String.fromUTF8? bytes then
                files := files.push (rel, text)
            catch _ =>
              pure ()
  return files.toList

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

/-- Write `text` to a graph-relative path, creating directories as needed. Paths that do
not name a file of the graph (`isGraphPath`), or traverse/target symbolic links, are
refused. The text is written to an exclusively created, owner-only (`0600`) temporary file
with a random name and then atomically renamed into place, cleaning up on failure; the
directory is opened once, without following a link, and both files are reached through it.
Returns an error message on failure. -/
def writeFile (root : System.FilePath) (relative : String) (text : String) : IO (Option String) :=
  do
  if !isGraphPath relative then
    return some "the page name cannot be used as a file name"
  try
    ensureRoot root
    match relative.splitOn "/" with
    | [dir, file] =>
      let parent := root / dir
      if let some err← ensureSubdir parent then
        return some err
      -- The temporary name is short whatever the page is called, so that a page whose
      -- file name is near the limit can still be saved.
      writePrivate parent.toString s!".{← tempNonce}.tmp" file text.toUTF8
      return none
    | _ =>
      return some "the page name cannot be used as a file name"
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
  let kept ← readGraph backup
  let mut errors : Array String := #[]
  for (relative, text) in ← readGraph root do
    if kept.lookup relative != some text then
      if let some error← writeFile backup relative text then
        errors := errors.push s!"{relative}: {error}"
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
        report s!"{relative}: {error}"
    return outcome

end JournalInfrastructure.Storage
