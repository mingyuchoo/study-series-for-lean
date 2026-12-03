import JournalApplication.Data.Library
import JournalApplication.Data.Results

/-! Context "look things up across the graph": pure queries from a `Library` to `Results`. -/

namespace JournalApplication.Inquiry

open JournalDomain

/-- Every block of every page, with the document it lives in and its index there. -/
private def allBlocks (library : Library) : Array (Document × Nat × Block) :=
  library.docs.flatMap fun doc => doc.page.blocks.mapIdx fun idx block => (doc, idx, block)

private def blockHit (doc : Document) (idx : Nat) (text : String) : Hit :=
  { page := doc.id, block := some idx, text := text }

/-- Blocks on other pages that link to `target` (by `[[name]]` or `#tag`). -/
def backlinks (library : Library) (target : PageId) : Results :=
  { title := s!"Backlinks to {target.title}"
    hits :=
      (allBlocks library).filterMap fun (doc, idx, block) =>
        if
            !doc.id.same target &&
              (Link.refs block.fullText).any fun name => (PageId.ofTitle name).same target then
          some (blockHit doc idx s!"{doc.id.title} › {block.headText}")
        else none }

/-- Pages whose title, and blocks whose text, contain `query` (ignoring ASCII case). -/
def search (library : Library) (query : String) : Results :=
  let pageHits :=
    library.docs.filterMap fun doc =>
      if doc.isPresent && Text.isInfixFold doc.id.title query then
        some ({ page := doc.id, text := s!"Page: {doc.id.title}" } : Hit)
      else none
  let blockHits :=
    (allBlocks library).filterMap fun (doc, idx, block) =>
      if Text.isInfixFold block.fullText query then
        some (blockHit doc idx s!"{doc.id.title} › {block.headText}")
      else none
  { title := s!"Search: {query}", hits := pageHits ++ blockHits }

/-- Open tasks across the graph, dated ones first in date order; `!` marks overdue ones. -/
def agenda (library : Library) (today : Date) : Results :=
  let entries : List (Nat × Hit) :=
    ((allBlocks library).filterMap fun (doc, idx, block) =>
        if block.isOpen then
          let (tag, date?) :=
            match block.planned? .deadline, block.planned? .scheduled with
            | some date, _ => ("D", some date)
            | none, some date => ("S", some date)
            | none, none => (" ", none)
          let overdue : Bool := (date?.map fun date => decide (date.toNat < today.toNat)).getD false
          let whenText := (date?.map Date.iso).getD "          "
          let flag := if overdue then "!" else " "
          some
            ((date?.map Date.toNat).getD 99999999,
              blockHit doc idx s!"{whenText} {tag}{flag} {block.headText}  · {doc.id.title}")
        else none).toList
  { title := "Agenda", hits := ((entries.mergeSort fun a b => a.1 ≤ b.1).map (·.2)).toArray }

/-- Index of the graph: journals (newest first), then named pages in alphabetical order. -/
def pages (library : Library) : Results :=
  let docs := library.docs.toList.filter Document.isPresent
  let flag (doc : Document) : String := if doc.dirty then " [+]" else ""
  let journals : List (Date × Document) :=
    (docs.filterMap fun doc =>
          match doc.id with
          | .journal date => some (date, doc)
          | .named _ => none).mergeSort
      fun a b => a.1.toNat ≥ b.1.toNat
  let named : List Document :=
    (docs.filter fun doc => !doc.id.isJournal).mergeSort fun a b => a.id.key ≤ b.id.key
  let journalHits : List Hit :=
    journals.map fun (date, doc) =>
      { page := doc.id, text := s!"Journal  {date.iso} {date.weekdayName}{flag doc}" }
  let namedHits : List Hit :=
    named.map fun doc => { page := doc.id, text := s!"Page     {doc.id.title}{flag doc}" }
  { title := "Pages", hits := (journalHits ++ namedHits).toArray }

/-- The pages a block links to. -/
def links (block : Block) : Results :=
  { title := "Links in block"
    hits :=
      (Link.refs block.fullText).toArray.map fun name =>
        { page := PageId.ofTitle name, text := name } }

end JournalApplication.Inquiry
