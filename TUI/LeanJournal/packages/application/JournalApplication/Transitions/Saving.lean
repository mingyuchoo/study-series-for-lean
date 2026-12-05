import JournalApplication.Machine.Session

/-! Transitions of the use case "save and quit": write requests, their outcomes, reloading. -/

namespace JournalApplication

open JournalDomain

namespace Session

/-- Ask for the current page to be written, if it has unsaved changes. Refuses to overwrite
a page whose file on disk could not be read. -/
def save (s : Session) : Session :=
  if s.library.isSkipped s.current then s.say (.saveBlocked s.current)
  else
    match s.publication.draft? s.current with
    | some doc => (s.request (.write doc.id doc.page)).say (.saving doc.id)
    | none => s.say .nothingToSave

/-- Ask for every writable page with unsaved changes to be written. Pages whose existing
file on disk could not be read are never overwritten. -/
def saveAll (s : Session) : Session :=
  let docs := s.dirtyDocs
  let writable := docs.filter fun doc => !s.library.isSkipped doc.id
  let blocked := docs.filter fun doc => s.library.isSkipped doc.id
  if writable.isEmpty then
    match blocked[0]? with
    | some doc => s.say (.saveBlocked doc.id)
    | none => s.say .nothingToSave
  else
    let queued := writable.foldl (fun acc doc => acc.request (.write doc.id doc.page)) s
    match blocked[0]? with
    | some doc => queued.say (.saveBlocked doc.id)
    | none => queued.say (.savingAll writable.size)

/-- Quit, unless that would lose unsaved changes. -/
def requestQuit (s : Session) : AppState :=
  let count := s.dirtyDocs.size
  if count == 0 then .halted else s.browse.say (.unsaved count)

/-- Save everything, then quit once the writes have succeeded. Refuses to quit when any
unsaved page is blocked from overwriting an unreadable file on disk. -/
def saveAndQuit (s : Session) : AppState :=
  let docs := s.dirtyDocs
  if docs.isEmpty then .halted
  else
    match docs.find? fun doc => s.library.isSkipped doc.id with
    | some doc => .running (s.say (.saveBlocked doc.id))
    | none => .closing s.saveAll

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
def onScanned (s : Session) (load : GraphLoad) : Session :=
  let library := s.sync.library.refresh load.files load.skipped
  let doc := library.get s.current
  let reloaded : Session := { s with library := library }
  let updated : Session :=
    if doc.page == s.board.page then reloaded
    else
      { reloaded with
        board := { page := doc.page, selected := s.board.selected }
        history := {} }
  if !load.skipped.isEmpty then updated.say (.loadedWithSkipped load.skipped.length)
  else
    if doc.page == s.board.page then updated.say (.reloaded load.files.length)
    else updated.say (.reloadedChanged load.files.length doc.id)

end Session

end JournalApplication
