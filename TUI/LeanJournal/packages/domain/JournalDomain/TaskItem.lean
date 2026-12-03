import JournalDomain.TaskTitle

namespace JournalDomain

/-- Lifecycle of a task, as a two-state machine. -/
inductive TaskStatus where
  | todo
  | done
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Pure transition of the task lifecycle: `todo ⇄ done`. -/
def TaskStatus.toggle : TaskStatus → TaskStatus
  | .todo => .done
  | .done => .todo

theorem TaskStatus.toggle_toggle (s : TaskStatus) : s.toggle.toggle = s := by cases s <;> rfl

/-- Entity: a single task on the checklist. -/
structure TaskItem where
  title : TaskTitle
  status : TaskStatus := .todo
  deriving Repr, BEq, DecidableEq, Inhabited

namespace TaskItem

/-- Whether the task has been completed. -/
def isDone (item : TaskItem) : Bool :=
  item.status == .done

/-- Flip the task between `todo` and `done`. -/
def toggle (item : TaskItem) : TaskItem :=
  { item with status := item.status.toggle }

/-- Replace the title, keeping the completion status. -/
def retitle (item : TaskItem) (title : TaskTitle) : TaskItem :=
  { item with title := title }

end TaskItem

end JournalDomain
