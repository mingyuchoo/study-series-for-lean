import JournalApplication.Contexts.Composition
import JournalApplication.Contexts.Curation
import JournalApplication.Contexts.Inquiry
import JournalApplication.Data.Viewport
import JournalApplication.Machine.Dialogue
import JournalApplication.Machine.Key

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
contexts (`Curation`, `Composition`, `Inquiry`) and in the transition functions. -/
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
  status : String := "Ready"
  viewport : Viewport := {}
  /-- Effects waiting to be performed by the imperative shell. -/
  outbox : List Effect := []
  /-- Show journals as a feed: the days stacked newest first, the cursor crossing from one
  day into the next. Only applies while a journal is on the board. On from the start, as
  in Logseq. -/
  feed : Bool := true
  /-- Entropy for new block ids; replaced each time one is made. -/
  seed : Nat := 0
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
    (files : List (String × String) := []) (graph : String := "") : Session :=
  let library := Library.ofFiles files
  let doc := library.get (.journal today)
  let hint :=
    match keymap with
    | .helix => "o: new block  :w save  ? help"
    | .emacs => "C-o: new block  C-x C-s save  C-h help"
  ({    today := today
        graph := graph
        library := library
        current := doc.id
        board := { page := doc.page }
        dialogue := .browsing keymap
        status := s!"Journal {today.iso} {today.weekdayName} — {hint}"
        viewport := viewport } : Session).normalize

theorem initial_valid (viewport : Viewport) (keymap : Keymap) (today : Date)
    (files : List (String × String)) (graph : String) :
    (initial viewport keymap today files graph).Valid :=
  normalize_valid _

/-! ### Small state updates -/

/-- Set the status line. -/
def say (s : Session) (msg : String) : Session :=
  { s with status := msg }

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
  s.viewport.bodySlots false

def pageStep (s : Session) : Nat :=
  max 1 s.browseSlots

def halfPageStep (s : Session) : Nat :=
  max 1 (s.browseSlots / 2)

/-- The current page as the library holds it, including unsaved changes. -/
def document (s : Session) : Document :=
  s.sync.library.get s.current

/-- Pages with unsaved changes. -/
def dirtyDocs (s : Session) : Array Document :=
  s.sync.library.dirtyDocs

/-! ### The journal feed -/

/-- The day on the board, while the journal feed is showing. -/
def feedDate? (s : Session) : Option Date :=
  match s.feed, s.current with
  | true, .journal date => some date
  | _, _ => none

/-- Days of the feed, newest first: journals with content, today and the day on the board. -/
def feedDays (s : Session) : List Date :=
  Inquiry.journalDays s.sync.library (s.today :: (s.feedDate?.map fun date => [date]).getD [])

/-- The feed's next day below (`older`) or above the one on the board. -/
def feedNeighbour? (s : Session) (older : Bool) : Option Date :=
  s.feedDate?.bind fun date =>
    if older then s.feedDays.find? (·.toNat < date.toNat)
    else (s.feedDays.filter (·.toNat > date.toNat)).getLast?

/-! ### Binding session data to DCI contexts -/

/-- Run a `Curation` interaction with the board, history and register playing its roles,
then report the outcome on the status line. -/
def curate (s : Session) (interaction : BlockCuration → BlockCuration × Report) : Session :=
  let (after, report) :=
    interaction { outline := s.board, timeline := s.history, register := s.register }
  { s with
    board := after.outline
    history := after.timeline
    register := after.register
    status := report.describe }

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
