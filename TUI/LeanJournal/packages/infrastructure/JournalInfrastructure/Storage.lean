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

/-- Owner-only file permissions (`0600`). -/
private def privateFileRights : IO.FileRight :=
  { user := { read := true, write := true } }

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

/-- Every readable regular `.org` file under `journals/` and `pages/`, as
`(graph-relative path, text)`. Symbolic links, special files, files exceeding
`maxFileBytes`, and missing directories are skipped. -/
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
            if let some fileInfo← symlinkMetadata? entry.path then
              if fileInfo.type == .file && fileInfo.byteSize ≤ maxFileBytes then
                try
                  let text ← IO.FS.readFile entry.path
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
    IO.FS.createDir dir
    IO.setAccessRights dir privateDirRights
    return none

/-- Write `text` to a graph-relative path, creating directories as needed. Paths that do
not name a file of the graph (`isGraphPath`), or traverse/target symbolic links, are
refused. The text is written to an exclusively created, owner-only (`0600`) temporary file
with a random suffix and then atomically renamed into place, cleaning up on failure.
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
      let path := parent / file
      if let some existing← symlinkMetadata? path then
        if existing.type != .file then
          return some "refusing to overwrite a symbolic link or non-regular file"
      let nonce ← tempNonce
      let temporary := parent / s!".{file}.{nonce}.tmp"
      try
        IO.FS.withFile temporary .writeNew fun handle => do
            IO.setAccessRights temporary privateFileRights
            handle.putStr text
            handle.flush
        IO.FS.rename temporary path
        return none
      catch error =>
        try
          IO.FS.removeFile temporary
        catch _ =>
          pure ()
        return some (toString error)
    | _ =>
      return some "the page name cannot be used as a file name"
  catch error =>
    return some (toString error)

/-- The `Vault` port on the graph directory `root`. -/
def vault (root : System.FilePath) : Vault IO where
  readGraph := readGraph root
  writeFile := writeFile root

end JournalInfrastructure.Storage
