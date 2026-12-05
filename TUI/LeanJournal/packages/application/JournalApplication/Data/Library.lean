import JournalApplication.Data.Board
import Std.Data.HashMap
import Std.Data.HashSet

namespace JournalApplication

open JournalDomain

/-- Data: one page held in memory, next to its content as last read from or written to disk. -/
structure Document where
  id : PageId
  page : Page := {}
  disk : Page := {}
  deriving Repr, BEq, DecidableEq

/-- Whether two blocks are equal, answered at once when they are the very same object in
memory. -/
def Block.identical (a b : Block) : Bool :=
  withPtrEq a b (fun _ => decide (a = b)) (by simp)

/-- Whether two pages are equal, answered at once when they are the very same object in
memory. A page that was loaded or saved shares its content with its on-disk copy, so the
common case costs nothing. An edited page still shares every block it did not touch with
the page it was made from, so those are told to be equal by their address and only the
blocks that were touched are compared in full. -/
def Page.identical (a b : Page) : Bool :=
  withPtrEq a b
    (fun _ => decide (a.preamble = b.preamble) && Array.isEqv a.blocks b.blocks Block.identical)
    (by
      intro h
      subst h
      simp [Array.isEqv_eq_decide, Block.identical, withPtrEq])

namespace Document

/-- Whether the page has changes that were not saved yet. -/
def dirty (d : Document) : Bool :=
  !Page.identical d.page d.disk

/-- Whether there is anything to show: content in memory or a file on disk. -/
def isPresent (d : Document) : Bool :=
  !(d.page.isBlank && d.disk.isBlank)

end Document

/-- Result of scanning the graph on disk: readable `(graph-relative path, text)` pairs
alongside graph-relative paths of page or journal files that could not be read. -/
structure GraphLoad where
  files : List (String × String) := []
  skipped : List String := []
  deriving Repr, BEq, DecidableEq

/-- Data: every page of the graph, loaded up front so that navigation, search and
backlinks are pure functions. Maintains hash indices by page key and block `:id:`,
plus a sorted cache of present journal dates and a count of unsaved documents so that
lookups and frame rendering run in `O(1)` instead of scanning the graph. -/
structure Library where
  docs : Array Document := #[]
  /-- First index in `docs` for each `PageId.key`. -/
  byKey : Std.HashMap String Nat := {}
  /-- First `(docIdx, blockIdx)` in `docs` for each lowercased block `:id:`. -/
  byBlockId : Std.HashMap String (Nat × Nat) := {}
  /-- Present journal dates, sorted newest first and deduplicated. -/
  journalDates : Array Date := #[]
  /-- Number of documents with unsaved changes (`Document.dirty`). -/
  dirtyCount : Nat := 0
  /-- Graph-relative paths of files on disk that could not be read. -/
  skipped : List String := []
  /-- Lowercased page keys of `skipped` files, protected from overwrite. -/
  skippedKeys : Std.HashSet String := {}

instance : BEq Library where
  beq a b := a.docs == b.docs && a.skipped == b.skipped

instance : Repr Library where
  reprPrec l p := Repr.addAppParen (Std.Format.group ("Library.mk " ++ reprArg l.docs)) p

instance : Inhabited Library :=
  ⟨{}⟩

namespace Library

/-- Insert `d` into a newest-first deduplicated array of dates. -/
private def insertJournalDate (dates : Array Date) (d : Date) : Array Date :=
  let target := d.toNat
  Id.run do
    let mut out : Array Date := Array.mkEmpty (dates.size + 1)
    let mut inserted := false
    for cur in dates do
      let curNat := cur.toNat
      if !inserted && target ≥ curNat then
        if target == curNat then
          return dates
        out := out.push d
        inserted := true
      out := out.push cur
    if !inserted then
      out := out.push d
    return out

/-- Remove `d` from a newest-first deduplicated array of dates. -/
private def removeJournalDate (dates : Array Date) (d : Date) : Array Date :=
  dates.filter (· != d)

/-- Whether another document besides `skipIdx` is a present journal for `d`. -/
private def hasOtherPresentJournal (docs : Array Document) (skipIdx : Nat) (d : Date) : Bool :=
  Id.run do
    for h : i in [0:docs.size] do
      if i != skipIdx then
        let doc := docs[i]
        if doc.id == .journal d && doc.isPresent then
          return true
    return false

/-- Update `journalDates` when document `idx` changes presence. -/
private def updateJournalDates (docs : Array Document) (dates : Array Date) (idx : Nat)
    (id : PageId) (wasPresent nowPresent : Bool) : Array Date :=
  if wasPresent == nowPresent then dates
  else
    match id with
    | .journal d =>
      if nowPresent then insertJournalDate dates d
      else if hasOtherPresentJournal docs idx d then dates else removeJournalDate dates d
    | .named _ => dates

/-- Scan `docs` for the first block with lowercased id `key` (used only when a previously
indexed block id is removed from a page, to preserve exact first-match semantics). -/
private def rescanBlockId? (docs : Array Document) (key : String) : Option (Nat × Nat) :=
  let keySlice := key.toSlice
  Id.run do
    for h : docIdx in [0:docs.size] do
      let blocks := docs[docIdx].page.blocks
      for hb : blockIdx in [0:blocks.size] do
        if let some bid := blocks[blockIdx].id? then
          if bid.toSlice.eqIgnoreAsciiCase keySlice then
            return some (docIdx, blockIdx)
    return none

/-- `(lowerId, blockIdx)` for the blocks of `page` in `[start, stop)` that carry an `:id:`. -/
private def pageBlockIds (page : Page) (start stop : Nat) : Array (String × Nat) :=
  Id.run do
    let mut out : Array (String × Nat) := #[]
    for blockIdx in [start:min stop page.blocks.size] do
      if let some block := page.blocks[blockIdx]? then
        if let some bid := block.id? then
          out := out.push (bid.toLower, blockIdx)
    return out

/-- How many blocks at the front of `a` and `b` are the same. -/
private def sharedPrefix (a b : Array Block) : Nat :=
  Id.run do
    let limit := min a.size b.size
    for i in [0:limit] do
      match a[i]?, b[i]? with
      | some x, some y =>
        if !Block.identical x y then
          return i
      | _, _ =>
        return i
    return limit

/-- How many blocks at the back of `a` and `b` are the same, leaving the first `skip`
blocks of each out. -/
private def sharedSuffix (a b : Array Block) (skip : Nat) : Nat :=
  Id.run do
    let limit := min a.size b.size - skip
    for k in [0:limit] do
      match a[a.size - 1 - k]?, b[b.size - 1 - k]? with
      | some x, some y =>
        if !Block.identical x y then
          return k
      | _, _ =>
        return k
    return limit

/-- Incrementally update `byBlockId` when document `docIdx` replaces `oldPage` with `newPage`.
Only the part of the page that changed is read: the blocks both pages start with keep
their ids and their positions, and so do the blocks both end with as long as the page
kept its length (otherwise they moved, and their positions are recorded anew). -/
private def updateBlockIds (docs : Array Document) (byBlockId : Std.HashMap String (Nat × Nat))
    (docIdx : Nat) (oldPage newPage : Page) : Std.HashMap String (Nat × Nat) :=
  let start := sharedPrefix oldPage.blocks newPage.blocks
  let kept :=
    if oldPage.blocks.size == newPage.blocks.size then
      sharedSuffix oldPage.blocks newPage.blocks start
    else 0
  let oldIds := pageBlockIds oldPage start (oldPage.blocks.size - kept)
  let newIds := pageBlockIds newPage start (newPage.blocks.size - kept)
  if oldIds == newIds then byBlockId
  else
    Id.run do
      let mut m := byBlockId
      -- Remove old ids owned by the changed part of `docIdx`.
      for (k, _) in oldIds do
        if let some (owner, ownerBlock) := m[k]? then
          if owner == docIdx && ownerBlock ≥ start then
            m := m.erase k
      -- Insert new ids from `docIdx`, respecting earliest `(docIdx, blockIdx)` order.
      for (k, bIdx) in newIds do
        match m[k]? with
        | none =>
          m := m.insert k (docIdx, bIdx)
        | some (owner, ownerBlock) =>
          if docIdx < owner || (docIdx == owner && bIdx < ownerBlock) then
            m := m.insert k (docIdx, bIdx)
      -- For any old id that disappeared from `docIdx` and is no longer mapped, check other docs.
      for (k, _) in oldIds do
        if !m.contains k then
          if let some loc := rescanBlockId? docs k then
            m := m.insert k loc
      return m

/-- Build the library from `(graph-relative path, file text)` pairs; files outside the
Logseq layout are ignored. Paths in `skipped` that correspond to pages are remembered so
their unreadable files on disk are never overwritten. -/
def ofFiles (files : List (String × String)) (skipped : List String := []) : Library :=
  Id.run do
    let mut docs : Array Document := #[]
    let mut byKey : Std.HashMap String Nat := {}
    let mut byBlockId : Std.HashMap String (Nat × Nat) := {}
    let mut journals : Array Date := #[]
    for (path, text) in files do
      if let some id := PageId.ofPath? path then
        let docIdx := docs.size
        let page := Org.parse text
        let doc : Document := { id := id, page := page, disk := page }
        docs := docs.push doc
        let key := id.key
        if !byKey.contains key then
          byKey := byKey.insert key docIdx
        for h : blockIdx in [0:page.blocks.size] do
          if let some bid := page.blocks[blockIdx].id? then
            let bKey := bid.toLower
            if !byBlockId.contains bKey then
              byBlockId := byBlockId.insert bKey (docIdx, blockIdx)
        if let .journal d := id then
          if doc.isPresent then
            journals := journals.push d
    let sorted := (journals.toList.mergeSort fun a b => a.toNat ≥ b.toNat)
    let mut deduped : Array Date := Array.mkEmpty journals.size
    let mut prev : Option Date := none
    for d in sorted do
      if prev != some d then
        deduped := deduped.push d
        prev := some d
    let mut skippedKeys : Std.HashSet String := {}
    for path in skipped do
      if let some id := PageId.ofPath? path then
        skippedKeys := skippedKeys.insert id.key
    return {
        docs := docs
        byKey := byKey
        byBlockId := byBlockId
        journalDates := deduped
        dirtyCount := 0
        skipped := skipped
        skippedKeys := skippedKeys }

/-- Whether the file on disk for `id` could not be read when the graph was loaded. -/
def isSkipped (l : Library) (id : PageId) : Bool :=
  l.skippedKeys.contains id.key

private def indexOf? (l : Library) (id : PageId) : Option Nat :=
  l.byKey[id.key]?

def find? (l : Library) (id : PageId) : Option Document :=
  (l.indexOf? id).bind fun idx => l.docs[idx]?

/-- The document for `id`, or a blank one when the page does not exist yet. -/
def get (l : Library) (id : PageId) : Document :=
  (l.find? id).getD { id := id }

/-- Store the in-memory content of a page. Blank pages that never existed are not kept. -/
def setPage (l : Library) (id : PageId) (page : Page) : Library :=
  match l.indexOf? id with
  | some idx =>
    match l.docs[idx]? with
    | some oldDoc =>
      if Page.identical oldDoc.page page then l
      else
        let newDoc : Document := { oldDoc with page := page }
        let docs := l.docs.set! idx newDoc
        let byBlockId := updateBlockIds docs l.byBlockId idx oldDoc.page page
        let journalDates :=
          updateJournalDates docs l.journalDates idx oldDoc.id oldDoc.isPresent newDoc.isPresent
        let dirtyCount :=
          match oldDoc.dirty, newDoc.dirty with
          | false, true => l.dirtyCount + 1
          | true, false => l.dirtyCount - 1
          | _, _ => l.dirtyCount
        { l with
          docs := docs
          byBlockId := byBlockId
          journalDates := journalDates
          dirtyCount := dirtyCount }
    | none => l
  | none =>
    if page.isBlank then l
    else
      let docIdx := l.docs.size
      let newDoc : Document := { id := id, page := page }
      let docs := l.docs.push newDoc
      let byKey := l.byKey.insert id.key docIdx
      let byBlockId := updateBlockIds docs l.byBlockId docIdx {} page
      let journalDates := updateJournalDates docs l.journalDates docIdx id false newDoc.isPresent
      let dirtyCount := if newDoc.dirty then l.dirtyCount + 1 else l.dirtyCount
      { l with
        docs := docs
        byKey := byKey
        byBlockId := byBlockId
        journalDates := journalDates
        dirtyCount := dirtyCount }

/-- Record that `page` is now what the file of `id` contains. -/
def markSaved (l : Library) (id : PageId) (page : Page) : Library :=
  match l.indexOf? id with
  | some idx =>
    match l.docs[idx]? with
    | some oldDoc =>
      if Page.identical oldDoc.disk page then l
      else
        let newDoc : Document := { oldDoc with disk := page }
        let docs := l.docs.set! idx newDoc
        let journalDates :=
          updateJournalDates docs l.journalDates idx oldDoc.id oldDoc.isPresent newDoc.isPresent
        let dirtyCount :=
          match oldDoc.dirty, newDoc.dirty with
          | false, true => l.dirtyCount + 1
          | true, false => l.dirtyCount - 1
          | _, _ => l.dirtyCount
        { l with
          docs := docs
          journalDates := journalDates
          dirtyCount := dirtyCount }
    | none => l
  | none => l

/-- The block whose `:id:` property is `id`, with its page and its index there. -/
def findBlock? (l : Library) (id : String) : Option (Document × Nat × Block) :=
  (l.byBlockId[id.toLower]?).bind fun (docIdx, blockIdx) =>
    (l.docs[docIdx]?).bind fun doc =>
      (doc.page.get? blockIdx).map fun block => (doc, blockIdx, block)

/-- The text a reference to the block `id` stands for: the block's heading without markup. -/
def refText? (l : Library) (id : String) : Option String :=
  (l.findBlock? id).map fun (_, _, block) => Markup.plain block.headText

def dirtyDocs (l : Library) : Array Document :=
  if l.dirtyCount == 0 then #[] else l.docs.filter (·.dirty)

/-- Re-read the graph from disk, keeping the in-memory content of unsaved pages. -/
def refresh (l : Library) (files : List (String × String)) (skipped : List String := []) :
    Library :=
  l.dirtyDocs.foldl
    (fun acc doc =>
      match acc.indexOf? doc.id with
      | some _ => acc.setPage doc.id doc.page
      | none => acc.setPage doc.id doc.page)
    (ofFiles files skipped)

end Library

end JournalApplication
