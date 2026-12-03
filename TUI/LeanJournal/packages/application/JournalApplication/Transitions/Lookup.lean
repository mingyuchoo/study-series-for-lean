import JournalApplication.Transitions.Navigation

/-! Transitions of the use case "look things up": result lists and following links. -/

namespace JournalApplication

open JournalDomain

namespace Session

def withResults (s : Session) (results : Results) : Session :=
  { s with lens := .results results }

/-- Show a result list, or say that it came out empty. -/
def showResults (s : Session) (results : Results) : Session :=
  if results.hits.isEmpty then s.closeLens.say (.nothingFound results.listing)
  else
    ({ s with lens := .results results } : Session).say (.found results.listing results.hits.size)

def showBacklinks (s : Session) : Session :=
  s.showResults (Inquiry.backlinks s.sync.library s.current)

def showAgenda (s : Session) : Session :=
  s.showResults (Inquiry.agenda s.sync.library s.today)

def showPages (s : Session) : Session :=
  s.showResults (Inquiry.pages s.sync.library)

def search (s : Session) (query : String) : Session :=
  if query.isEmpty then s.say .searchNeedsQuery
  else s.showResults (Inquiry.search s.sync.library query)

/-- Follow the link or block reference in the selected block; several are offered as a list. -/
def follow (s : Session) : Session :=
  match s.board.focused? with
  | none => s.say .noBlockSelected
  | some block =>
    let results := Inquiry.links s.sync.library block
    match results.hits.toList with
    | [] => if (Link.blockRefs block.fullText).isEmpty then s.say .noLinks else s.say .refMissing
    | [hit] =>
      match hit.block with
      | some _ => s.openHit hit
      | none => s.openPage hit.page
    | _ => s.showResults results

/-- List the blocks that refer to the selected block. -/
def showBlockRefs (s : Session) : Session :=
  match s.board.focused? with
  | none => s.say .noBlockSelected
  | some block =>
    match block.id? with
    | some id => s.showResults (Inquiry.blockRefs s.sync.library id)
    | none => s.say .blockHasNoId

end Session

end JournalApplication
