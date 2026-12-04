import JournalDomain.Date
import JournalDomain.Layout

namespace JournalDomain

/-- Identity of a page in the graph: a daily journal or a named page. -/
inductive PageId where
  | journal (date : Date)
  | named (name : String)
  deriving Repr, BEq, DecidableEq, Inhabited

namespace PageId

def title : PageId → String
  | .journal date => date.title
  | .named name => name

/-- Case-insensitive identity, as Logseq treats page names. -/
def key (id : PageId) : String :=
  id.title.toLower

/-- Whether two ids name the same page: their `key`s are equal. Decided without building
the keys where it can be, since every lookup in the library compares ids this way. -/
def same (a b : PageId) : Bool :=
  match a, b with
  | .journal x, .journal y => x.sameTitle y
  | .named x, .named y => x.utf8ByteSize == y.utf8ByteSize && x.toSlice.eqIgnoreAsciiCase y.toSlice
  | .journal date, .named name | .named name, .journal date =>
    -- A journal title is a three-letter month, a space and at least six more characters.
    if h : 10 ≤ name.utf8ByteSize then
      Text.byteAt name 3 (by omega) == 32 && name.toSlice.eqIgnoreAsciiCase date.title.toSlice
    else false

def isJournal : PageId → Bool
  | .journal _ => true
  | .named _ => false

/-- The page a reference such as `[[Dec 3rd, 2026]]`, `[[2026-12-03]]` or `[[Lean]]` names. -/
def ofTitle (raw : String) : PageId :=
  match (Date.ofTitle? raw).orElse fun _ => Date.ofIso? raw with
  | some date => .journal date
  | none => .named raw.trimAscii.toString

/-- Namespaced page names (`a/b`) are kept in one file: the `/` is written as this. -/
private def namespaceMark : String :=
  "___"

/-- Path of the page's file inside the graph directory (Logseq layout). -/
def path : PageId → String
  | .journal date => PageFile.path .journals (PageFile.ofStem date.fileStem)
  | .named name => PageFile.path .pages (PageFile.ofStem (name.replace "/" namespaceMark))

/-- The page stored at a graph-relative path, if the path follows the Logseq layout. -/
def ofPath? (path : String) : Option PageId := do
  let (folder, file) ← PageFile.split? path
  let stem ← PageFile.stem? file
  match folder with
  | .journals =>
    (Date.ofFileStem? stem).map .journal
  | .pages =>
    some (.named (stem.replace namespaceMark "/"))

end PageId

end JournalDomain
