import JournalApplication.Machine.Session

/-! Transitions of the use case "save and quit": write requests, their outcomes, reloading. -/

namespace JournalApplication

open JournalDomain

namespace Session

/-- Ask for the current page to be written, if it has unsaved changes. -/
def save (s : Session) : Session :=
  match s.publication.draft? s.current with
  | some doc => (s.request (.write doc.id doc.page)).say (.saving doc.id)
  | none => s.say .nothingToSave

/-- Ask for every page with unsaved changes to be written. -/
def saveAll (s : Session) : Session :=
  let docs := s.dirtyDocs
  if docs.isEmpty then s.say .nothingToSave
  else
    (docs.foldl (fun acc doc => acc.request (.write doc.id doc.page)) s).say (.savingAll docs.size)

/-- Quit, unless that would lose unsaved changes. -/
def requestQuit (s : Session) : AppState :=
  let count := s.dirtyDocs.size
  if count == 0 then .halted else s.browse.say (.unsaved count)

/-- Save everything, then quit once the writes have succeeded. -/
def saveAndQuit (s : Session) : AppState :=
  if s.dirtyDocs.isEmpty then .halted else .closing s.saveAll

/-- A write finished: record what is on disk now, or report the failure. -/
def onWritten (s : Session) (id : PageId) (page : Page) (error : Option String) : Session :=
  match error with
  | some msg => s.say (.saveFailed id msg)
  | none =>
    ({ s with library := (Publication.acknowledge id page { archive := s.library }).archive } :
          Session).say
      (.wrote id)

/-- A write finished while closing down: a failure calls the quit off, the last success
completes it (unless something became dirty meanwhile). -/
def onClosingWrite (s : Session) (id : PageId) (page : Page) (error : Option String) : AppState :=
  let next := s.onWritten id page error
  if error.isSome then .running next
  else
    if !next.outbox.isEmpty then .closing next
    else if next.dirtyDocs.isEmpty then .halted else .running next

/-- The graph was read again: adopt it, keeping pages with unsaved changes as they are. -/
def onScanned (s : Session) (files : List (String × String)) : Session :=
  let library := s.sync.library.refresh files
  let doc := library.get s.current
  let reloaded : Session := { s with library := library }
  if doc.page == s.board.page then reloaded.say (.reloaded files.length)
  else
    ({ reloaded with
            board := { page := doc.page, selected := s.board.selected }
            history := {} } :
          Session).say
      (.reloadedChanged files.length doc.id)

end Session

end JournalApplication
