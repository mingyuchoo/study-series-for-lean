import JournalApplication.Data.Library
import JournalApplication.Data.Results

/-! Context "look things up across the graph": pure queries from a `Library` to `Results`. -/

namespace JournalApplication.Inquiry

open JournalDomain

/-- Every block of every page, with the document it lives in and its index there. -/
private def allBlocks (library : Library) : Array (Document × Nat × Block) :=
  library.docs.flatMap fun doc => doc.page.blocks.mapIdx fun idx block => (doc, idx, block)

private def blockHit (doc : Document) (idx : Nat) (label : HitLabel) : Hit :=
  { page := doc.id, block := some idx, label := label }

/-- Blocks on other pages that link to `target` (by `[[name]]` or `#tag`). -/
def backlinks (library : Library) (target : PageId) : Results :=
  { listing := .backlinks target
    hits :=
      (allBlocks library).filterMap fun (doc, idx, block) =>
        if
            !doc.id.same target &&
              (Link.refs block.fullText).any fun name => (PageId.ofTitle name).same target then
          some (blockHit doc idx (.block block.headText))
        else none }

/-- Pages whose title, and blocks whose text, contain `query` (ignoring ASCII case). -/
def search (library : Library) (query : String) : Results :=
  let pageHits :=
    library.docs.filterMap fun doc =>
      if doc.isPresent && Text.isInfixFold doc.id.title query then
        some ({ page := doc.id, label := .page } : Hit)
      else none
  let blockHits :=
    (allBlocks library).filterMap fun (doc, idx, block) =>
      if Text.isInfixFold block.fullText query then some (blockHit doc idx (.block block.headText))
      else none
  { listing := .search query, hits := pageHits ++ blockHits }

/-- Open tasks across the graph, dated ones first in date order; `!` marks overdue ones. -/
def agenda (library : Library) (today : Date) : Results :=
  let entries : List (Nat × Hit) :=
    ((allBlocks library).filterMap fun (doc, idx, block) =>
        if block.isOpen then
          let plan : Option (Planning × Date) :=
            match block.planned? .deadline, block.planned? .scheduled with
            | some date, _ => some (.deadline, date)
            | none, some date => some (.scheduled, date)
            | none, none => none
          let overdue : Bool :=
            (plan.map fun (_, date) => decide (date.toNat < today.toNat)).getD false
          some
            ((plan.map fun (_, date) => date.toNat).getD 99999999,
              blockHit doc idx (.task plan overdue block.headText))
        else none).toList
  { listing := .agenda, hits := ((entries.mergeSort fun a b => a.1 ≤ b.1).map (·.2)).toArray }

/-- Days of the journal feed, newest first: every journal with content, and `extra`. -/
def journalDays (library : Library) (extra : List Date) : List Date :=
  let stored :=
    library.docs.toList.filterMap fun doc =>
      match doc.id with
      | .journal date => if doc.isPresent then some date else none
      | .named _ => none
  dedup ((extra ++ stored).mergeSort fun a b => a.toNat ≥ b.toNat)
where
  /-- Drop repeated days. Equal days sort next to each other, so one pass is enough. -/
  dedup : List Date → List Date
    | first :: second :: rest =>
      if first == second then dedup (second :: rest) else first :: dedup (second :: rest)
    | days => days

/-- The day next to `date` in `days` (newest first), on its earlier or its later side. -/
def neighbourDay? (days : List Date) (date : Date) : Date.Course → Option Date
  | .earlier => days.find? (·.toNat < date.toNat)
  | .later => (days.filter (·.toNat > date.toNat)).getLast?

/-- Index of the graph: journals (newest first), then named pages in alphabetical order. -/
def pages (library : Library) : Results :=
  let docs := library.docs.toList.filter Document.isPresent
  let journals : List (Date × Document) :=
    (docs.filterMap fun doc =>
          match doc.id with
          | .journal date => some (date, doc)
          | .named _ => none).mergeSort
      fun a b => a.1.toNat ≥ b.1.toNat
  let entry (doc : Document) : Hit := { page := doc.id, label := .entry doc.dirty }
  let named : List Document :=
    (docs.filter fun doc => !doc.id.isJournal).mergeSort fun a b => a.id.key ≤ b.id.key
  { listing := .pages, hits := ((journals.map (·.2) ++ named).map entry).toArray }

/-- Blocks that refer to the block `id` with `((id))`. -/
def blockRefs (library : Library) (id : String) : Results :=
  { listing := .blockRefs
    hits :=
      (allBlocks library).filterMap fun (doc, idx, block) =>
        if (Link.blockRefs block.fullText).any (·.toLower == id.toLower) then
          some (blockHit doc idx (.block block.headText))
        else none }

/-- The pages a block links to, then the blocks it refers to (those found in the graph). -/
def links (library : Library) (block : Block) : Results :=
  let text := block.fullText
  let pageHits : List Hit :=
    (Link.refs text).map fun name => { page := PageId.ofTitle name, label := .link name }
  let blockHits : List Hit :=
    (Link.blockRefs text).filterMap fun id =>
      (library.findBlock? id).map fun (doc, idx, target) =>
        blockHit doc idx (.block target.headText)
  { listing := .links, hits := (pageHits ++ blockHits).toArray }

end JournalApplication.Inquiry
