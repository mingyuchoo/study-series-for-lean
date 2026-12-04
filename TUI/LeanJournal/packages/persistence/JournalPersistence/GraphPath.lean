/-! Which paths name a file of the graph (Logseq layout: `journals/` and `pages/`). -/

namespace JournalPersistence

/-- The two directories of a graph. -/
inductive Folder where
  | journals
  | pages
  deriving Repr, BEq, DecidableEq

namespace Folder

/-- Every directory of a graph, in the order they are read. -/
def all : List Folder :=
  [.journals, .pages]

/-- The directory's name inside the graph. -/
def name : Folder → String
  | .journals => "journals"
  | .pages => "pages"

def parse? : String → Option Folder
  | "journals" => some .journals
  | "pages" => some .pages
  | _ => none

end Folder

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

/-- Whether `file` can be the name of a graph file: an `.org` file with a stem, within
standard filename limits, not a Windows reserved device name and free of unsafe
characters. -/
def isSafeFile (file : String) : Bool :=
  file.endsWith ".org" && file.utf8ByteSize > 4 && file.utf8ByteSize ≤ 255 &&
    !isWindowsReserved file &&
    !file.any isUnsafeChar

/-- Read a graph-relative path: `journals/<file>.org` or `pages/<file>.org` and nothing
else. Page names come from links in files that may have been written elsewhere, so a path
is only trusted once it has passed here: it has exactly one directory level (no `..` step
can be spelled without `/`) and a safe file name (`isSafeFile`). -/
def parse? (relative : String) : Option GraphPath :=
  match relative.splitOn "/" with
  | [dir, file] =>
    (Folder.parse? dir).bind fun folder => if isSafeFile file then some { folder, file } else none
  | _ => none

/-- The path as it is written relative to the graph directory. -/
def relative (path : GraphPath) : String :=
  s!"{path.folder.name}/{path.file}"

/-- Whether `relative` names a file of the graph. -/
def accepts (relative : String) : Bool :=
  (parse? relative).isSome

/-- Whether a directory entry looks like a page file, for telling whether a directory
already holds a graph. -/
def isPageFile (name : String) : Bool :=
  name.endsWith ".org"

end GraphPath

end JournalPersistence
