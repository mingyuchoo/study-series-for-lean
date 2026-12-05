import JournalApplication.Contexts.Composition
import JournalApplication.Contexts.Curation
import JournalApplication.Contexts.Inquiry
import JournalApplication.Contexts.Navigation
import JournalApplication.Contexts.Publication
import JournalApplication.Data.Viewport
import JournalApplication.Machine.Arrangement
import JournalApplication.Machine.Dialogue
import JournalApplication.Machine.Key
import JournalApplication.Machine.Notice

namespace JournalApplication

open JournalDomain

/-- What the main area shows: the current page's outline, or a result list over it. -/
inductive Lens where
  | outline
  | results (list : Results)
  deriving Repr, BEq

def Lens.normalize : Lens → Lens
  | .outline => .outline
  | .results list => .results list.normalize

/-- Everything a running application knows. Purely data: behaviour lives in the
contexts (`Curation`, `Composition`, `Inquiry`, `Navigation`, `Publication`) and in the
transition functions. -/
structure Session where
  /-- The day the application was started on. -/
  today : Date
  /-- Display name of the graph directory. -/
  graph : String := ""
  /-- Every page of the graph, including unsaved in-memory changes. -/
  library : Library := {}
  /-- The page on the board. -/
  current : PageId
  board : Board := {}
  history : History Board := {}
  register : Option (Array Block) := none
  killRing : KillRing := {}
  /-- Pages visited before the current one, most recent first. -/
  trail : List PageId := []
  lens : Lens := .outline
  dialogue : Dialogue
  /-- What to tell the user about the last transition. -/
  notice : Notice := .ready
  viewport : Viewport := {}
  /-- Effects waiting to be performed by the imperative shell. -/
  outbox : List Effect := []
  /-- How journals are laid out; only applies while a journal is on the board. A feed from
  the start, as in Logseq. -/
  journals : JournalLayout := .feed
  /-- The month calendar beside the outline, marking the days that have a journal. -/
  calendar : CalendarPane := .shown
  /-- Entropy for new block ids; replaced each time one is made. -/
  seed : Nat := 0
  /-- The language and theme the user chose. -/
  preferences : Preferences := {}
  /-- How long the help overlay is, as the presentation layer lays it out. -/
  helpExtent : HelpExtent := {}
  deriving Repr, BEq

/-- Top-level state machine: the application runs a session, is closing it down, or has
halted. -/
inductive AppState where
  | running (session : Session)
  /-- Save-and-quit is under way: halts once the pending writes have all succeeded, and
  goes back to `running` if one fails. -/
  | closing (session : Session)
  | halted
  deriving Repr, BEq

instance : Coe Session AppState :=
  ⟨.running⟩

/-- The `Curation` context with the session's concrete role players. -/
abbrev BlockCuration :=
  Curation Board (History Board) (Option (Array Block))

/-- The `Composition` context with the session's concrete role players. -/
abbrev TextComposition :=
  Composition KillRing

/-- The `Navigation` context with the session's concrete role players. -/
abbrev PageNavigation :=
  Navigation Library (List PageId)

/-- The `Publication` context with the session's concrete role player. -/
abbrev GraphPublication :=
  Publication Library

namespace Session

/-- Longest heading a block edit accepts. -/
def blockLimit : Nat :=
  4000

/-- Longest command line the prompt accepts. -/
def commandLimit : Nat :=
  200

def inputLimit (prompt : Prompt) : Nat :=
  if prompt.isInline then blockLimit else commandLimit

def keymap (s : Session) : Keymap :=
  s.dialogue.keymap

/-- Invariant: the selection cursor is in bounds. (The prompt cursor is in bounds by
construction, see `LineBuffer`.) -/
def Valid (s : Session) : Prop :=
  s.board.Valid

/-- Copy the board's page into the library, so that queries and saving see it. -/
def sync (s : Session) : Session :=
  { s with library := s.library.setPage s.current s.board.page }

/-- Re-establish `Session.Valid` after a transition and bring the library up to date. -/
def normalize (s : Session) : Session :=
  { s with
    board := s.board.normalize
    library := s.library.setPage s.current s.board.page
    lens := s.lens.normalize }

theorem normalize_valid (s : Session) : s.normalize.Valid :=
  Board.normalize_valid s.board

/-- Open today's journal from the files of the graph. -/
def initial (viewport : Viewport := {}) (keymap : Keymap := .helix) (today : Date := default)
    (files : List (String × String) := []) (graph : String := "") (preferences : Preferences := {})
    (helpExtent : HelpExtent := {}) (skipped : List String := []) : Session :=
  let library := Library.ofFiles files skipped
  let doc := library.get (.journal today)
  let notice : Notice :=
    if skipped.isEmpty then .welcome today else .loadedWithSkipped skipped.length
  ({    today := today
        graph := graph
        library := library
        current := doc.id
        board := { page := doc.page }
        dialogue := .browsing keymap
        notice := notice
        viewport := viewport
        preferences := preferences
        helpExtent := helpExtent } : Session).normalize

theorem initial_valid (viewport : Viewport) (keymap : Keymap) (today : Date)
    (files : List (String × String)) (graph : String) (preferences : Preferences)
    (helpExtent : HelpExtent) (skipped : List String := []) :
    (initial viewport keymap today files graph preferences helpExtent skipped).Valid :=
  normalize_valid _

/-! ### Small state updates -/

/-- Tell the user something. -/
def say (s : Session) (notice : Notice) : Session :=
  { s with notice := notice }

/-- Move the dialogue state machine to `dialogue`. -/
def enter (s : Session) (dialogue : Dialogue) : Session :=
  { s with dialogue := dialogue }

/-- Return to the resting state of the current keymap (clears any pending chord or prompt). -/
def browse (s : Session) : Session :=
  s.enter (.browsing s.keymap)

/-- Show the outline again (closes a result list). -/
def closeLens (s : Session) : Session :=
  { s with lens := .outline }

/-- Ask the shell to perform `effect`. -/
def request (s : Session) (effect : Effect) : Session :=
  { s with outbox := s.outbox ++ [effect] }

/-- Change the selection cursor; `normalize` keeps the result on a visible block. -/
def moveSelection (s : Session) (f : Board → Board) : Session :=
  { s with board := f s.board }

def selectAt (s : Session) (idx : Nat) : Session :=
  s.moveSelection fun board => { board with selected := idx }

/-- Rows available to the outline while browsing. -/
def browseSlots (s : Session) : Nat :=
  s.viewport.bodySlots .bar

def pageStep (s : Session) : Nat :=
  max 1 s.browseSlots

def halfPageStep (s : Session) : Nat :=
  max 1 (s.browseSlots / 2)

/-- The furthest the help overlay scrolls: its last row then sits on the last body row. -/
def helpScrollLimit (s : Session) : Nat :=
  s.helpExtent.rows s.keymap - s.browseSlots

/-- How far the help overlay is scrolled, if it is open. An offset left beyond the limit
(the terminal grew) reads as the limit. -/
def helpScroll? (s : Session) : Option Nat :=
  s.dialogue.helpScroll?.map (min s.helpScrollLimit)

/-- The current page as the library holds it, including unsaved changes. -/
def document (s : Session) : Document :=
  s.sync.library.get s.current

/-! ### The journal feed -/

/-- The day on the board, while the journal feed is showing. -/
def feedDate? (s : Session) : Option Date :=
  match s.journals, s.current with
  | .feed, .journal date => some date
  | _, _ => none

/-- Days of the feed, newest first: journals with content, today and the day on the board. -/
def feedDays (s : Session) : List Date :=
  Inquiry.journalDays s.sync.library (s.today :: (s.feedDate?.map fun date => [date]).getD [])

/-- The feed's next day in the given direction from the one on the board. The feed runs
newest first, so `down` leads to an earlier day. -/
def feedNeighbour? (s : Session) (direction : Direction) : Option Date :=
  let course : Date.Course :=
    match direction with
    | .down => .earlier
    | .up => .later
  s.feedDate?.bind fun date => Inquiry.neighbourDay? s.feedDays date course

/-! ### The calendar -/

/-- The day whose month the calendar shows: the journal on the board, or today. -/
def calendarDay (s : Session) : Date :=
  match s.current with
  | .journal date => date
  | .named _ => s.today

/-- The days that have a journal, including unsaved ones. -/
def journalDays (s : Session) : List Date :=
  Inquiry.journalDays s.sync.library []

/-! ### Binding session data to DCI contexts -/

/-- Run a `Curation` interaction with the board, history and register playing its roles,
then report the outcome as a notice. -/
def curate (s : Session) (interaction : BlockCuration → BlockCuration × Report) : Session :=
  let (after, report) :=
    interaction { outline := s.board, timeline := s.history, register := s.register }
  { s with
    board := after.outline
    history := after.timeline
    register := after.register
    notice := .report report }

/-- Run a `Composition` interaction on an open prompt, with the session's kill ring. -/
def compose (s : Session) (prompt : Prompt) (interaction : TextComposition → TextComposition) :
    Session :=
  let after := interaction { draft := prompt.draft, killRing := s.killRing }
  { s with
    killRing := after.killRing
    dialogue := .prompting s.keymap { prompt with draft := after.draft } }

/-- Like `compose`, for an interaction that can refuse (leaving the session as it is). -/
def compose? (s : Session) (prompt : Prompt)
    (interaction : TextComposition → Option TextComposition) : Option Session :=
  (interaction { draft := prompt.draft, killRing := s.killRing }).map fun after =>
    s.compose prompt fun _ => after

/-- The `Navigation` context over the session's library (brought up to date) and trail. -/
def navigation (s : Session) : PageNavigation :=
  { archive := s.sync.library, trail := s.trail, here := s.current }

/-- The `Publication` context over the session's library (brought up to date). -/
def publication (s : Session) : GraphPublication :=
  { archive := s.sync.library }

/-- Pages with unsaved changes. -/
def dirtyDocs (s : Session) : Array Document :=
  s.publication.drafts

end Session

namespace AppState

def Valid : AppState → Prop
  | .running session | .closing session => session.Valid
  | .halted => True

def normalize : AppState → AppState
  | .running session => .running session.normalize
  | .closing session => .closing session.normalize
  | .halted => .halted

theorem normalize_valid (a : AppState) : a.normalize.Valid := by
  cases a with
  | running session => exact Session.normalize_valid session
  | closing session => exact Session.normalize_valid session
  | halted => trivial

def isHalted : AppState → Bool
  | .halted => true
  | .running _ | .closing _ => false

/-- The live session, if the application has not halted. -/
def session? : AppState → Option Session
  | .running session | .closing session => some session
  | .halted => none

/-- Apply `f` to the live session, staying in the same state. -/
def mapSession (f : Session → Session) : AppState → AppState
  | .running session => .running (f session)
  | .closing session => .closing (f session)
  | .halted => .halted

/-- Take the next effect out of the outbox, for the shell to perform. -/
def dequeue? (a : AppState) : Option (Effect × AppState) :=
  a.session?.bind fun session =>
    match session.outbox with
    | [] => none
    | effect :: rest => some (effect, a.mapSession fun s => { s with outbox := rest })

end AppState

end JournalApplication
