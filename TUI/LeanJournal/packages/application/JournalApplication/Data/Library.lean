import JournalApplication.Data.Board

namespace JournalApplication

open JournalDomain

/-- Data: one page held in memory, next to its content as last read from or written to disk. -/
structure Document where
  id : PageId
  page : Page := {}
  disk : Page := {}
  deriving Repr, BEq, DecidableEq

/-- Whether two pages are equal, answered at once when they are the very same object in
memory. A page that was loaded or saved shares its content with its on-disk copy, so the
common case costs nothing instead of a walk over every block of the page. -/
def Page.identical (a b : Page) : Bool :=
  withPtrEq a b (fun _ => decide (a = b)) (by simp)

namespace Document

/-- Whether the page has changes that were not saved yet. -/
def dirty (d : Document) : Bool :=
  !Page.identical d.page d.disk

/-- Whether there is anything to show: content in memory or a file on disk. -/
def isPresent (d : Document) : Bool :=
  !(d.page.isBlank && d.disk.isBlank)

end Document

/-- Data: every page of the graph, loaded up front so that navigation, search and
backlinks are pure functions. -/
structure Library where
  docs : Array Document := #[]
  deriving Repr, BEq, DecidableEq, Inhabited

namespace Library

/-- Build the library from `(graph-relative path, file text)` pairs; files outside the
Logseq layout are ignored. -/
def ofFiles (files : List (String × String)) : Library :=
  {
    docs :=
      (files.filterMap fun (path, text) =>
          (PageId.ofPath? path).map fun id =>
            let page := Org.parse text
            { id := id, page := page, disk := page }).toArray }

private def indexOf? (l : Library) (id : PageId) : Option Nat :=
  l.docs.findIdx? (·.id.same id)

def find? (l : Library) (id : PageId) : Option Document :=
  l.docs.find? (·.id.same id)

/-- The document for `id`, or a blank one when the page does not exist yet. -/
def get (l : Library) (id : PageId) : Document :=
  (l.find? id).getD { id := id }

/-- Store the in-memory content of a page. Blank pages that never existed are not kept. -/
def setPage (l : Library) (id : PageId) (page : Page) : Library :=
  match l.indexOf? id with
  | some idx =>
    if (l.docs[idx]?).any (Page.identical ·.page page) then l
    else { docs := l.docs.modify idx fun doc => { doc with page := page } }
  | none => if page.isBlank then l else { docs := l.docs.push { id := id, page := page } }

/-- Record that `page` is now what the file of `id` contains. -/
def markSaved (l : Library) (id : PageId) (page : Page) : Library :=
  match l.indexOf? id with
  | some idx => { docs := l.docs.modify idx fun doc => { doc with disk := page } }
  | none => l

/-- The block whose `:id:` property is `id`, with its page and its index there. -/
def findBlock? (l : Library) (id : String) : Option (Document × Nat × Block) :=
  l.docs.findSome? fun doc =>
    (doc.page.findId? id).bind fun idx => (doc.page.get? idx).map fun block => (doc, idx, block)

/-- The text a reference to the block `id` stands for: the block's heading without markup. -/
def refText? (l : Library) (id : String) : Option String :=
  (l.findBlock? id).map fun (_, _, block) => Markup.plain block.headText

def dirtyDocs (l : Library) : Array Document :=
  l.docs.filter (·.dirty)

/-- Re-read the graph from disk, keeping the in-memory content of unsaved pages. -/
def refresh (l : Library) (files : List (String × String)) : Library :=
  l.dirtyDocs.foldl
    (fun acc doc =>
      match acc.indexOf? doc.id with
      | some idx => { docs := acc.docs.modify idx fun fresh => { fresh with page := doc.page } }
      | none => { docs := acc.docs.push { doc with disk := {} } })
    (ofFiles files)

end Library

end JournalApplication
