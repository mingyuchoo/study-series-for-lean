/-! The layout of a graph directory, as Logseq keeps it: page files in two folders. The one
place that knows the folder names and the file extension. -/

namespace JournalDomain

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

def parse? (raw : String) : Option Folder :=
  all.find? (·.name == raw)

end Folder

/-! ### The files pages are kept in -/

namespace PageFile

/-- What the name of a page file ends with. -/
def extension : String :=
  ".org"

/-- The file name of the page file with the given stem. -/
def ofStem (stem : String) : String :=
  stem ++ extension

/-- Whether a directory entry looks like a page file. -/
def hasExtension (file : String) : Bool :=
  file.endsWith extension

/-- The stem of a page file's name: what precedes the extension, when something does. -/
def stem? (file : String) : Option String :=
  if hasExtension file && file.utf8ByteSize > extension.utf8ByteSize then
    some (String.Pos.Raw.extract file ⟨0⟩ ⟨file.utf8ByteSize - extension.utf8ByteSize⟩)
  else none

/-- The path of `file` in `folder`, relative to the graph directory. -/
def path (folder : Folder) (file : String) : String :=
  s!"{folder.name}/{file}"

/-- Read a graph-relative path into its folder and file name: exactly one directory
level, and a folder of the layout. -/
def split? (relative : String) : Option (Folder × String) :=
  match relative.splitOn "/" with
  | [dir, file] => (Folder.parse? dir).map (·, file)
  | _ => none

end PageFile

end JournalDomain
