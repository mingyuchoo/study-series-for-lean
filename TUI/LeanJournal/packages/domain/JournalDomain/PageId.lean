import JournalDomain.Date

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
  | .named x, .named y => x.utf8ByteSize == y.utf8ByteSize && x.toLower == y.toLower
  | .journal date, .named name | .named name, .journal date =>
    -- A journal title is a three-letter month, a space and at least six more characters.
    name.utf8ByteSize ≥ 10 && name.toUTF8[3]! == 32 && name.toLower == date.title.toLower

def isJournal : PageId → Bool
  | .journal _ => true
  | .named _ => false

/-- The page a reference such as `[[Dec 3rd, 2026]]`, `[[2026-12-03]]` or `[[Lean]]` names. -/
def ofTitle (raw : String) : PageId :=
  match (Date.ofTitle? raw).orElse fun _ => Date.ofIso? raw with
  | some date => .journal date
  | none => .named (Text.trim raw)

/-- Path of the page's file inside the graph directory (Logseq layout). -/
def path : PageId → String
  | .journal date => s!"journals/{date.fileStem}.org"
  | .named name => s!"pages/{name.replace "/" "___"}.org"

private def stem? (file : String) : Option String :=
  let chars := file.toList
  if ".org".toList.isSuffixOf chars && chars.length > 4 then
    some (String.ofList (chars.take (chars.length - 4)))
  else none

/-- The page stored at a graph-relative path, if the path follows the Logseq layout. -/
def ofPath? (path : String) : Option PageId :=
  match path.splitOn "/" with
  | ["journals", file] => (stem? file).bind fun stem => (Date.ofFileStem? stem).map .journal
  | ["pages", file] => (stem? file).map fun stem => .named (stem.replace "___" "/")
  | _ => none

end PageId

end JournalDomain
