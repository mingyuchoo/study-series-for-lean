import JournalApplication.Data.Library
import JournalApplication.Data.Results

/-! Context "look things up across the graph": pure queries from a `Library` to `Results`. -/

namespace JournalApplication.Inquiry

open JournalDomain

private def blockHit (doc : Document) (idx : Nat) (label : HitLabel) : Hit :=
  { page := doc.id, block := some idx, label := label }

/-- Fast matcher for `(PageId.ofTitle name).same target`: for ordinary named pages whose
name is not a journal title, a direct case-insensitive string check skips date parsing. -/
private def makeRefMatcher (target : PageId) : String → Bool :=
  match target with
  | .named tname =>
    if (Date.ofTitle? tname).isNone && (Date.ofIso? tname).isNone then
      let tSlice := tname.toSlice
      let tLen := tname.utf8ByteSize
      fun name =>
        let trimmed := name.trimAscii
        trimmed.utf8ByteSize == tLen && trimmed.eqIgnoreAsciiCase tSlice
    else fun name => (PageId.ofTitle name).same target
  | .journal _ =>
    -- A name that reads as a date has a `-` (`2026-12-03`) or a space (`Dec 3rd, 2026`) in
    -- it; tags and one-word page names are turned away before anything is parsed.
    fun name => Text.containsByte2 name 45 32 && (PageId.ofTitle name).same target

/-- Whether `block` contains a page reference matching `target`, avoiding `block.fullText`
allocation in the common single-line case. -/
private def blockLinksTo (block : Block) (matchRef : String → Bool) : Bool :=
  let head := if block.marker.isNone then block.title else block.headText
  if Link.anyRef head matchRef then true
  else
    if block.body.any fun line => Link.anyRef line matchRef then true
    else
      -- Fall back to `fullText` only if some line contains an unclosed `[[` that might span lines.
      let hasUnclosed (s : String) : Bool :=
        match Text.findSubByte s "[[" with
        | some pos => (Text.findSubByte s "]]" (pos + 2)).isNone
        | none => false
      if hasUnclosed head || block.body.any hasUnclosed then Link.anyRef block.fullText matchRef
      else false

/-- Blocks on other pages that link to `target` (by `[[name]]` or `#tag`). -/
def backlinks (library : Library) (target : PageId) : Results :=
  let matchRef := makeRefMatcher target
  -- For an ordinary named page (not matching any journal date syntax), any block linking to
  -- it must contain the page name (case-insensitively), letting us skip ~99% of blocks fast.
  let fastNeedle? : Option String :=
    match target with
    | .named tname =>
      let trimmed := tname.trimAscii.toString
      if
          !trimmed.isEmpty && !trimmed.contains '\n' && (Date.ofTitle? tname).isNone &&
            (Date.ofIso? tname).isNone then
        some trimmed.toLower
      else none
    | .journal _ => none
  Id.run do
    let mut hits : Array Hit := #[]
    for doc in library.docs do
      if !doc.id.same target then
        let blocks := doc.page.blocks
        for h : idx in [0:blocks.size] do
          let block := blocks[idx]
          let candidate :=
            match fastNeedle? with
            | some needle =>
              Text.containsFoldLower block.title needle ||
                block.body.any fun line => Text.containsFoldLower line needle
            | none => true
          if candidate && blockLinksTo block matchRef then
            hits := hits.push (blockHit doc idx (.block block.headText))
    return { listing := .backlinks target, hits := hits }

/-- Whether `block` contains `lowerQuery` (which contains no newline), without building
`block.fullText`. -/
private def blockMatchesSingleLine (block : Block) (lowerQuery : String) : Bool :=
  let inHead :=
    if block.marker.isNone then Text.containsFoldLower block.title lowerQuery
    else Text.containsFoldLower block.headText lowerQuery
  inHead || block.body.any fun line => Text.containsFoldLower line lowerQuery

/-- Pages whose title, and blocks whose text, contain `query` (ignoring ASCII case). -/
def search (library : Library) (query : String) : Results :=
  let lowerQuery := query.toLower
  let hasNewline := lowerQuery.contains '\n'
  Id.run do
    let mut pageHits : Array Hit := #[]
    let mut blockHits : Array Hit := #[]
    for doc in library.docs do
      if doc.isPresent && Text.containsFoldLower doc.id.title lowerQuery then
        pageHits := pageHits.push ({ page := doc.id, label := .page } : Hit)
      let blocks := doc.page.blocks
      for h : idx in [0:blocks.size] do
        let block := blocks[idx]
        let matched :=
          if hasNewline then Text.containsFoldLower block.fullText lowerQuery
          else blockMatchesSingleLine block lowerQuery
        if matched then
          blockHits := blockHits.push (blockHit doc idx (.block block.headText))
    return { listing := .search query, hits := pageHits ++ blockHits }

/-- Open tasks across the graph, dated ones first in date order; `!` marks overdue ones. -/
def agenda (library : Library) (today : Date) : Results :=
  let todayNat := today.toNat
  let entries : List (Nat × Hit) :=
    Id.run do
      let mut out : Array (Nat × Hit) := #[]
      for doc in library.docs do
        let blocks := doc.page.blocks
        for h : idx in [0:blocks.size] do
          let block := blocks[idx]
          if block.isOpen then
            let plan : Option (Planning × Date) :=
              match block.planned? .deadline, block.planned? .scheduled with
              | some date, _ => some (.deadline, date)
              | none, some date => some (.scheduled, date)
              | none, none => none
            let overdue : Bool :=
              (plan.map fun (_, date) => decide (date.toNat < todayNat)).getD false
            out :=
              out.push
                ((plan.map fun (_, date) => date.toNat).getD 99999999,
                  blockHit doc idx (.task plan overdue block.headText))
      return out.toList
  { listing := .agenda, hits := ((entries.mergeSort fun a b => a.1 ≤ b.1).map (·.2)).toArray }

/-- Days of the journal feed, newest first: every journal with content, and `extra`. -/
def journalDays (library : Library) (extra : List Date) : List Date :=
  if extra.isEmpty then library.journalDates.toList
  else
    let sortedExtra := dedup [] (extra.mergeSort fun a b => a.toNat ≥ b.toNat)
    mergeDesc [] sortedExtra library.journalDates.toList
where
  /-- Drop repeated days. Equal days sort next to each other, so one pass is enough. -/
  dedup (acc : List Date) : List Date → List Date
    | first :: second :: rest =>
      if first == second then dedup acc (second :: rest) else dedup (first :: acc) (second :: rest)
    | days => acc.reverseAux days
  /-- Merge two newest-first deduplicated lists of dates. -/
  mergeDesc (acc : List Date) : List Date → List Date → List Date
    | [], ys => acc.reverseAux ys
    | xs, [] => acc.reverseAux xs
    | x :: xs, y :: ys =>
      let xn := x.toNat
      let yn := y.toNat
      if xn > yn then mergeDesc (x :: acc) xs (y :: ys)
      else if yn > xn then mergeDesc (y :: acc) (x :: xs) ys else mergeDesc (x :: acc) xs ys

/-- The day next to `date` in `days` (newest first), on its earlier or its later side. -/
def neighbourDay? (days : List Date) (date : Date) : Date.Course → Option Date
  | .earlier => days.find? (·.toNat < date.toNat)
  | .later => (days.filter (·.toNat > date.toNat)).getLast?

/-- Index of the graph: journals (newest first), then named pages in alphabetical order. -/
def pages (library : Library) : Results :=
  Id.run do
    let mut journals : Array (Date × Document) := #[]
    let mut named : Array (String × Document) := #[]
    for doc in library.docs do
      if doc.isPresent then
        match doc.id with
        | .journal date =>
          journals := journals.push (date, doc)
        | .named _ =>
          named := named.push (doc.id.key, doc)
    let sortedJournals := journals.toList.mergeSort fun a b => a.1.toNat ≥ b.1.toNat
    let sortedNamed := named.toList.mergeSort fun a b => a.1 ≤ b.1
    let mut hits : Array Hit := Array.mkEmpty (journals.size + named.size)
    for (_, doc) in sortedJournals do
      hits := hits.push { page := doc.id, label := .entry doc.dirty }
    for (_, doc) in sortedNamed do
      hits := hits.push { page := doc.id, label := .entry doc.dirty }
    return { listing := .pages, hits := hits }

/-- Blocks that refer to the block `id` with `((id))`. -/
def blockRefs (library : Library) (id : String) : Results :=
  let lowerId := id.toLower
  if !Uuid.isUuidAt lowerId 0 then { listing := .blockRefs, hits := #[] }
  else
    Id.run do
      let mut hits : Array Hit := #[]
      for doc in library.docs do
        let blocks := doc.page.blocks
        for h : idx in [0:blocks.size] do
          let block := blocks[idx]
          let matched :=
            Link.hasBlockRefLower block.title lowerId ||
              block.body.any fun line => Link.hasBlockRefLower line lowerId
          if matched then
            hits := hits.push (blockHit doc idx (.block block.headText))
      return { listing := .blockRefs, hits := hits }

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
