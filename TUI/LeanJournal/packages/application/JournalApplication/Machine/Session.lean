import JournalApplication.Contexts.Composition
import JournalApplication.Contexts.Curation
import JournalApplication.Data.Viewport
import JournalApplication.Machine.Dialogue

namespace JournalApplication

open JournalDomain

/-- Everything a running application knows. Purely data: behaviour lives in the
contexts (`Curation`, `Composition`) and in the transition functions. -/
structure Session where
  board : Board
  history : History Board := {}
  register : Option TaskItem := none
  killRing : KillRing := {}
  dialogue : Dialogue
  status : String := "Ready"
  viewport : Viewport := {}
  deriving Repr, BEq

/-- Top-level state machine: the application is either running a session or has halted. -/
inductive AppState where
  | running (session : Session)
  | halted
  deriving Repr, BEq

instance : Coe Session AppState :=
  ⟨.running⟩

/-- The `Curation` context with the session's concrete role players. -/
abbrev TaskCuration :=
  Curation Board (History Board) (Option TaskItem)

/-- The `Composition` context with the session's concrete role players. -/
abbrev TextComposition :=
  Composition KillRing

namespace Session

/-- Longest title or command line the prompt accepts. -/
def maxInputLen : Nat :=
  60

def keymap (s : Session) : Keymap :=
  s.dialogue.keymap

/-- Invariant: the selection cursor is in bounds. (The prompt cursor is in bounds by
construction, see `LineBuffer`.) -/
def Valid (s : Session) : Prop :=
  s.board.Valid

/-- Re-establish `Session.Valid` after a transition. -/
def normalize (s : Session) : Session :=
  { s with board := s.board.normalize }

theorem normalize_valid (s : Session) : s.normalize.Valid :=
  Board.normalize_valid s.board

/-- Default starter tasks tailored to the active keymap. -/
def initial (viewport : Viewport := {}) (keymap : Keymap := .helix) : Session :=
  let starter : List (String × TaskStatus) :=
    match keymap with
    | .helix =>
      [("Explore Pure Lean + C FFI (termios) TUI", .done),
        ("Move with j/k, gg/ge, C-d/C-u; toggle with Enter or x", .todo),
        ("Add with o/O, edit with a/i/c, del/yank/paste with d/y/p", .todo),
        ("Switch keymap via Tab, Space+k, or :keymap emacs (? for help)", .todo)]
    | .emacs =>
      [("Explore Pure Lean + C FFI (termios) TUI", .done),
        ("Move with C-n/C-p, M-</M->, C-v/M-v; toggle with C-c C-t", .todo),
        ("Add with C-o, edit with C-c C-e, kill/yank with C-k/C-y", .todo),
        ("Switch keymap via Tab, C-c m, or M-x helix-mode (C-h help)", .todo)]
  let welcome :=
    match keymap with
    | .helix => "Helix keymap active (Tab or :keymap emacs to switch, ? for help)"
    | .emacs => "Emacs keymap active (Tab or M-x helix-mode to switch, C-h for help)"
  ({    board := { tasks := TaskList.ofTitles starter }
        dialogue := .browsing keymap
        status := welcome
        viewport := viewport } : Session).normalize

theorem initial_valid (viewport : Viewport) (keymap : Keymap) : (initial viewport keymap).Valid :=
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

/-- Move the selection cursor; out-of-range results are clamped by `normalize`. -/
def moveSelection (s : Session) (f : Nat → Nat) : Session :=
  { s with board := { s.board with selected := f s.board.selected } }

def selectAt (s : Session) (idx : Nat) : Session :=
  s.moveSelection fun _ => idx

def lastIndex (s : Session) : Nat :=
  s.board.tasks.lastIndex

/-- Task rows visible while browsing. -/
def browseSlots (s : Session) : Nat :=
  s.viewport.taskSlots false

def pageStep (s : Session) : Nat :=
  max 1 s.browseSlots

def halfPageStep (s : Session) : Nat :=
  max 1 (s.browseSlots / 2)

/-- Index of the first visible task. -/
def windowTop (s : Session) : Nat :=
  s.board.windowStart s.browseSlots

/-- Index of the last visible row. -/
def windowBottom (s : Session) : Nat :=
  let slots := s.browseSlots
  if slots == 0 then s.windowTop else s.windowTop + slots - 1

/-! ### Binding session data to DCI contexts -/

/-- Run a `Curation` interaction with the board, history and register playing its roles,
then report the outcome on the status line. -/
def curate (s : Session) (interaction : TaskCuration → TaskCuration × Report) : Session :=
  let (after, report) :=
    interaction { worklist := s.board, timeline := s.history, register := s.register }
  { s with
    board := after.worklist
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

end Session

namespace AppState

def Valid : AppState → Prop
  | .running session => session.Valid
  | .halted => True

def normalize : AppState → AppState
  | .running session => .running session.normalize
  | .halted => .halted

theorem normalize_valid (a : AppState) : a.normalize.Valid := by
  cases a with
  | running session => exact Session.normalize_valid session
  | halted => trivial

def isHalted : AppState → Bool
  | .halted => true
  | .running _ => false

/-- The live session, if the application has not halted. -/
def session? : AppState → Option Session
  | .running session => some session
  | .halted => none

end AppState

end JournalApplication
