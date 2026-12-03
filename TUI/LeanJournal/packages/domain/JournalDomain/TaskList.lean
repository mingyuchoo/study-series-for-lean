import JournalDomain.TaskItem

namespace JournalDomain

/-- Aggregate root: an ordered checklist of tasks.
Every operation is a total pure function; positional operations return `none`
instead of failing when the index does not name a task. -/
structure TaskList where
  items : Array TaskItem := #[]
  deriving Repr, BEq, DecidableEq, Inhabited

namespace TaskList

/-- The empty checklist. -/
def empty : TaskList :=
  {}

/-- Build a checklist from raw `(title, status)` pairs, dropping blank titles. -/
def ofTitles (entries : List (String × TaskStatus)) : TaskList :=
  {
    items :=
      (entries.filterMap fun (raw, status) =>
          (TaskTitle.parse? raw).map fun title => { title := title, status := status }).toArray }

def size (l : TaskList) : Nat :=
  l.items.size

def isEmpty (l : TaskList) : Bool :=
  l.items.isEmpty

/-- Index of the last task (`0` when empty). -/
def lastIndex (l : TaskList) : Nat :=
  l.size - 1

def get? (l : TaskList) (idx : Nat) : Option TaskItem :=
  l.items[idx]?

/-- Count how many tasks are marked done. -/
def doneCount (l : TaskList) : Nat :=
  l.items.foldl (fun acc item => if item.isDone then acc + 1 else acc) 0

/-- Append a task at the end. -/
def append (l : TaskList) (item : TaskItem) : TaskList :=
  { items := l.items.push item }

/-- Position at which `insertAt idx` actually places a task (clamped to the end). -/
def insertionIndex (l : TaskList) (idx : Nat) : Nat :=
  min idx l.size

/-- Insert a task before position `idx` (appends when `idx` is past the end). -/
def insertAt (l : TaskList) (idx : Nat) (item : TaskItem) : TaskList :=
  let pos := l.insertionIndex idx
  { items := (l.items.extract 0 pos).push item ++ l.items.extract pos l.items.size }

/-- Toggle the task at `idx`; returns the updated task and list. -/
def toggleAt (l : TaskList) (idx : Nat) : Option (TaskItem × TaskList) :=
  if h : idx < l.items.size then
    let updated := l.items[idx].toggle
    some (updated, { items := l.items.set idx updated })
  else none

/-- Remove the task at `idx`; returns the removed task and the remaining list. -/
def removeAt (l : TaskList) (idx : Nat) : Option (TaskItem × TaskList) :=
  if h : idx < l.items.size then some (l.items[idx], { items := l.items.eraseIdx idx }) else none

/-- Retitle the task at `idx`. -/
def retitleAt (l : TaskList) (idx : Nat) (title : TaskTitle) : Option TaskList :=
  if h : idx < l.items.size then some { items := l.items.set idx (l.items[idx].retitle title) }
  else none

/-- Swap the tasks at `idx` and `idx + 1`; returns `(upper, lower)` as they were before the swap. -/
def swapWithNext (l : TaskList) (idx : Nat) : Option (TaskItem × TaskItem × TaskList) :=
  if h : idx + 1 < l.items.size then
    let upper := l.items[idx]'(by omega)
    let lower := l.items[idx + 1]'h
    let swapped :=
      (l.items.set idx lower (by omega)).set (idx + 1) upper
        (by
          simp; omega)
    some (upper, lower, { items := swapped })
  else none

/-- Drop every completed task; returns how many were removed. -/
def clearDone (l : TaskList) : Nat × TaskList :=
  let remaining := l.items.filter fun item => !item.isDone
  (l.items.size - remaining.size, { items := remaining })

end TaskList

end JournalDomain
