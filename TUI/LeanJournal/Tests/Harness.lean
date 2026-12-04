import JournalApplication
import JournalPresentation

/-! Shared assertions and helpers for driving the pure state machine in tests. -/

namespace Tests

open JournalApplication JournalDomain

def assertEq [BEq α] [Repr α] (name : String) (actual expected : α) : IO Bool := do
  if actual == expected then
    IO.println s!"[PASS] {name}"
    return true
  else
    IO.eprintln s!"[FAIL] {name}: expected {reprStr expected}, got {reprStr actual}"
    return false

def assertTrue (name : String) (cond : Bool) : IO Bool :=
  assertEq name cond true

/-- The day the test sessions run on (a Thursday). -/
def today : Date :=
  ⟨2026, 12, 3⟩

def journalText : String :=
  "* TODO buy milk [[Groceries]]\n* Study Lean #lean\n** DONE first proof\n** notes\nbody line\n* last\n"

/-- A small graph: two journals and two pages, as `(path, text)` pairs. -/
def sampleFiles : List (String × String) :=
  [("journals/2026_12_03.org", journalText),
    ("journals/2026_12_02.org",
      "* WAITING reply about [[Groceries]]\nDEADLINE: <2026-12-01 Tue>\n"),
    ("pages/Groceries.org", "#+TITLE: Groceries\n* list\n** milk\n"),
    ("pages/Lean.org", "* A theorem prover\n"), ("notes/ignored.org", "* not part of the graph\n")]

/-- The id of the block the reference graph refers to. -/
def targetId : String :=
  "11111111-2222-4333-8444-555555555555"

/-- A graph with a block reference: the journal refers to a block of the page `Ideas`. -/
def refFiles : List (String × String) :=
  [("journals/2026_12_03.org",
      s!"* see (({targetId})) today\n* plain\n* lost ((00000000-0000-4000-8000-000000000000))\n"),
    ("pages/Ideas.org", s!"* first\n** TODO target *idea*\n:PROPERTIES:\n:id: {targetId}\n:END:\n")]

/-- A fresh running application on today's journal of the reference graph. -/
def startRefs (keymap : Keymap) : AppState :=
  .running
    (Session.initial { rows := 24, cols := 80 } keymap today refFiles "test" {}
      JournalPresentation.View.helpExtent)

/-- A fresh running application on today's journal of the sample graph. -/
def start (keymap : Keymap) (rows : Nat := 24) (cols : Nat := 80) : AppState :=
  .running
    (Session.initial { rows := rows, cols := cols } keymap today sampleFiles "test" {}
      JournalPresentation.View.helpExtent)

/-- Feed key presses through the pure transition function. -/
def press (state : AppState) (keys : List Key) : AppState :=
  run state (keys.map .key)

/-- Type printable characters one key at a time. -/
def typeText (state : AppState) (text : String) : AppState :=
  press state (text.toList.map Key.char)

/-- Run a Helix `:` command. -/
def cmd (state : AppState) (text : String) : AppState :=
  press (typeText (press state [.char ':']) text) [.enter]

/-- Run an Emacs `M-x` command. -/
def mx (state : AppState) (text : String) : AppState :=
  press (typeText (press state [.alt 'x']) text) [.enter]

/-- Perform the pending writes as if they all succeeded, as the shell would. -/
def settle (state : AppState) (fuel : Nat := 20) : AppState :=
  match fuel, state.dequeue? with
  | fuel + 1, some (.write id page, rest) => settle (step rest (.written id page none)) fuel
  | _, _ => state

/-- The live session (a blank one if the application halted). -/
def sess (state : AppState) : Session :=
  state.session?.getD { today := today, current := .journal today, dialogue := .browsing .helix }

def blockCount (state : AppState) : Nat :=
  (sess state).board.page.size

def selected (state : AppState) : Nat :=
  (sess state).board.selected

/-- Heading text of the block at `idx` (empty string if there is none). -/
def headAt (state : AppState) (idx : Nat) : String :=
  (((sess state).board.page.get? idx).map Block.headText).getD ""

def levels (state : AppState) : List Nat :=
  (sess state).board.page.blocks.toList.map (·.level)

def bodyAt (state : AppState) (idx : Nat) : List String :=
  (((sess state).board.page.get? idx).map (·.body)).getD []

def pageTitle (state : AppState) : String :=
  (sess state).current.title

def isDirty (state : AppState) : Bool :=
  (sess state).document.dirty

/-- Paths the session has asked to be written. -/
def writes (state : AppState) : List String :=
  (sess state).outbox.filterMap fun effect =>
    match effect with
    | .write id _ => some id.path
    | .rescan | .persist _ => none

/-- Settings the session has asked to be kept for the next run. -/
def persists (state : AppState) : List Preferences :=
  (sess state).outbox.filterMap fun effect =>
    match effect with
    | .persist preferences => some preferences
    | .write _ _ | .rescan => none

def preferences (state : AppState) : Preferences :=
  (sess state).preferences

/-- Lines of the result list on screen, as worded by the presentation layer (empty when the
outline is shown). -/
def hitTexts (state : AppState) : List String :=
  match (sess state).lens with
  | .results list => list.hits.toList.map (JournalPresentation.Wording.hit .english)
  | .outline => []

def keymapLabel (state : AppState) : String :=
  (sess state).keymap.label

end Tests
