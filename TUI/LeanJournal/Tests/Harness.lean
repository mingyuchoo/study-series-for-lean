import JournalApplication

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

/-- A fresh running application. -/
def start (keymap : Keymap) (rows : Nat := 24) (cols : Nat := 80) : AppState :=
  .running (Session.initial { rows := rows, cols := cols } keymap)

/-- Feed key presses through the pure transition function. -/
def press (state : AppState) (keys : List Key) : AppState :=
  run state (keys.map .key)

/-- Type printable characters one key at a time. -/
def typeText (state : AppState) (text : String) : AppState :=
  press state (text.toList.map Key.char)

/-- The live session (a blank one if the application halted). -/
def sess (state : AppState) : Session :=
  state.session?.getD { board := {}, dialogue := .browsing .helix }

def taskCount (state : AppState) : Nat :=
  (sess state).board.tasks.size

def doneCount (state : AppState) : Nat :=
  (sess state).board.tasks.doneCount

def selected (state : AppState) : Nat :=
  (sess state).board.selected

/-- Title of the task at `idx` (empty string if there is none). -/
def titleAt (state : AppState) (idx : Nat) : String :=
  (((sess state).board.tasks.get? idx).map fun item => item.title.text).getD ""

def keymapLabel (state : AppState) : String :=
  (sess state).keymap.label

end Tests
