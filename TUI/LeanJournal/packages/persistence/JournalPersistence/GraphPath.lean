import JournalDomain

/-! Which paths are safe to hand to the file system as a file of the graph. The layout
itself (folder names, the file extension) is the domain's: `JournalDomain.PageFile`. -/

namespace JournalPersistence

open JournalDomain

/-- A graph-relative path that is safe to hand to the file system: only `GraphPath.parse?`
makes one, so a value of this type has passed its checks. -/
structure GraphPath where
  folder : Folder
  file : String
  deriving Repr, BEq, DecidableEq

namespace GraphPath

/-- Windows device names that cannot safely be used as file stems (case-insensitive). -/
private def reservedStems : List String :=
  ["con", "prn", "aux", "nul", "com1", "com2", "com3", "com4", "com5", "com6", "com7", "com8",
    "com9", "lpt1", "lpt2", "lpt3", "lpt4", "lpt5", "lpt6", "lpt7", "lpt8", "lpt9"]

private def isWindowsReserved (file : String) : Bool :=
  reservedStems.contains ((file.splitOn ".").headD "").toLower

/-- A backslash or colon (path separators, drive letters and NTFS alternate data streams
on Windows) or a C0/DEL/C1 control character (a NUL would cut the name short on its way
to the operating system). -/
private def isUnsafeChar (c : Char) : Bool :=
  c == '\\' || c == ':' || c.val < 32 || (127 ≤ c.val && c.val < 160)

/-- Whether `file` can be the name of a graph file: a page file with a stem, within
standard filename limits, not a Windows reserved device name and free of unsafe
characters. -/
def isSafeFile (file : String) : Bool :=
  (PageFile.stem? file).isSome && file.utf8ByteSize ≤ 255 && !isWindowsReserved file &&
    !file.any isUnsafeChar

/-- Read a graph-relative path: `journals/<file>.org` or `pages/<file>.org` and nothing
else. Page names come from links in files that may have been written elsewhere, so a path
is only trusted once it has passed here: it has exactly one directory level (no `..` step
can be spelled without `/`) and a safe file name (`isSafeFile`). -/
def parse? (relative : String) : Option GraphPath :=
  (PageFile.split? relative).bind fun (folder, file) =>
    if isSafeFile file then some { folder, file } else none

/-- The path as it is written relative to the graph directory. -/
def relative (path : GraphPath) : String :=
  PageFile.path path.folder path.file

/-- Whether `relative` names a file of the graph. -/
def accepts (relative : String) : Bool :=
  (parse? relative).isSome

end GraphPath

end JournalPersistence
