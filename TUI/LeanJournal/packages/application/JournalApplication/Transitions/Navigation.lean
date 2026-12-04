import JournalApplication.Machine.Session

/-! Transitions of the use case "move around": within the page, between pages, along the journal. -/

namespace JournalApplication

open JournalDomain

namespace Session

/-! ### Moving around the page -/

/-- Move the cursor within the page. (`move`, below, also crosses days in the feed.) -/
private def moveWithin (s : Session) (direction : Direction) (count : Nat) : Session :=
  s.moveSelection (·.moveBy direction count)

def selectFirst (s : Session) : Session :=
  (s.moveSelection Board.selectFirst).say .firstBlock

def selectLast (s : Session) : Session :=
  (s.moveSelection Board.selectLast).say .lastBlock

/-! ### Navigating the graph -/

/-- Adopt the outcome of a `Navigation` interaction: put the page arrived at on the board. -/
private def arrive (s : Session) (after : PageNavigation) (arrival : Arrival) : Session :=
  let settled := s.sync.closeLens.browse
  let land (doc : Document) (notice : Notice) : Session :=
    { settled with
      current := after.here
      trail := after.trail
      board := { page := doc.page }
      history := {}
      notice := notice }
  match arrival with
  | .stayed doc => settled.say (.alreadyOn doc.id)
  | .opened doc => land doc (.opened doc.id)
  | .created doc => land doc (.created doc.id)

/-- Put another page on the board. Unsaved changes stay in the library. -/
def openPage (s : Session) (target : PageId) (departure : Departure := .remembered) : Session :=
  let (after, arrival) := Navigation.visit target departure s.navigation
  s.arrive after arrival

/-- Jump to a place named by a result list. -/
def openHit (s : Session) (hit : Hit) : Session :=
  let opened := if hit.page.same s.current then s.closeLens.browse else s.openPage hit.page
  match hit.block with
  | some idx => (opened.selectAt idx).say (.opened hit.page)
  | none => opened

/-- Move the cursor by `count` visible blocks. In the journal feed, a move that is stuck at
the edge of a day carries on into the neighbouring day. -/
def move (s : Session) (direction : Direction) (count : Nat) : Session :=
  let moved := s.moveWithin direction count
  if moved.board.selected != s.board.selected then moved
  else
    match s.feedNeighbour? direction with
    | some date =>
      let opened := s.openPage (.journal date) .unremembered
      match direction with
      | .down => opened
      | .up => opened.moveSelection Board.selectLast
    | none => moved

def goBack (s : Session) : Session :=
  match Navigation.back s.navigation with
  | some (after, arrival) => s.arrive after arrival
  | none => s.say .noPreviousPage

def goToday (s : Session) : Session :=
  s.openPage (.journal s.today)

/-- The journal of the day after (or before) the one on the board. -/
def journalStep (s : Session) (course : Date.Course) : Session :=
  match s.current with
  | .journal date => s.openPage (.journal (date.step course))
  | .named _ => s.goToday

/-- Turn the journal feed on (going to today's journal from a named page) or off. -/
def toggleFeed (s : Session) : Session :=
  match s.journals with
  | .feed => ({ s with journals := .single } : Session).say .feedOff
  | .single =>
    let fed : Session := { s with journals := .feed }
    (if s.current.isJournal then fed else fed.goToday).say .feedOn

/-- Show or hide the month calendar. -/
def toggleCalendar (s : Session) : Session :=
  ({ s with calendar := s.calendar.toggle } : Session).say
    (match s.calendar with
    | .shown => .calendarOff
    | .hidden => .calendarOn)

end Session

end JournalApplication
