namespace MyLeanWebProject.App

/-- Maximum number of characters allowed in a task title. -/
def maxTitleLength : Nat :=
  60

/-- A single task displayed in the checklist. -/
structure TaskItem where
  id : Nat
  title : String
  done : Bool := false
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Complete pure state of the Web service (TEA Model). -/
structure AppState where
  items : List TaskItem := []
  nextId : Nat := 1
  deriving Repr, BEq

/-- State transitions that HTTP requests can trigger (TEA Message). -/
inductive Msg where
  | add (title : String)
  | toggle (id : Nat)
  | delete (id : Nat)
  deriving Repr, BEq, DecidableEq

/-- Invariant: task ids are pairwise distinct and always smaller than `nextId`. -/
def AppState.Valid (s : AppState) : Prop :=
  s.items.Pairwise (fun a b => a.id ≠ b.id) ∧ ∀ item ∈ s.items, item.id < s.nextId

/-- Trim a submitted title, rejecting empty or overlong input. -/
def normalizeTitle? (raw : String) : Option String :=
  let title := raw.trimAscii.toString
  if title.isEmpty || title.length > maxTitleLength then none else some title

private def toggleItem (id : Nat) (item : TaskItem) : TaskItem :=
  { item with done := if item.id = id then !item.done else item.done }

/-- Pure state transition function (TEA Update). -/
def update (s : AppState) : Msg → AppState
  | .add title =>
    { items := s.items ++ [{ id := s.nextId, title }]
      nextId := s.nextId + 1 }
  | .toggle id => { s with items := s.items.map (toggleItem id) }
  | .delete id => { s with items := s.items.filter (·.id != id) }

/-- Whether a task with the given id exists. -/
def AppState.contains (s : AppState) (id : Nat) : Bool :=
  s.items.any (·.id == id)

/-- Count how many tasks are marked done. -/
def AppState.doneCount (s : AppState) : Nat :=
  s.items.countP (·.done)

/-- Compile-time guarantee that `update` never produces duplicate or out-of-range ids. -/
theorem update_valid {s : AppState} (h : s.Valid) (msg : Msg) : (update s msg).Valid := by
  obtain ⟨hDistinct, hBound⟩ := h
  cases msg with
  | add title =>
    constructor
    · simp only [update, List.pairwise_append, List.pairwise_singleton, List.mem_singleton,
        true_and]
      refine ⟨hDistinct, ?_⟩
      intro a ha b hb
      subst hb
      exact Nat.ne_of_lt (hBound a ha)
    · intro item hItem
      simp only [update, List.mem_append, List.mem_singleton] at hItem ⊢
      cases hItem with
      | inl hOld => exact Nat.lt_succ_of_lt (hBound item hOld)
      | inr hNew =>
        subst hNew
        exact Nat.lt_succ_self _
  | toggle id =>
    constructor
    · simp only [update, List.pairwise_map]
      exact hDistinct
    · intro item hItem
      simp only [update, List.mem_map] at hItem ⊢
      obtain ⟨old, hOld, rfl⟩ := hItem
      exact hBound old hOld
  | delete id =>
    constructor
    · exact hDistinct.filter _
    · intro item hItem
      exact hBound item (List.mem_filter.mp hItem).1

theorem AppState.empty_valid : ({} : AppState).Valid :=
  ⟨List.Pairwise.nil, by simp⟩

/-- Default starter tasks for the Web demo. -/
def AppState.initial : AppState :=
  [.add "Explore the Lean 4 Std.Http Web service", .add "Toggle a task with its checkbox button",
        .add "Add a new task with the form", .add "Delete a task you no longer need",
        .toggle 1].foldl
    update {}

theorem AppState.initial_valid : AppState.initial.Valid := by
  unfold AppState.initial
  simp only [List.foldl]
  repeat apply update_valid
  exact AppState.empty_valid

end MyLeanWebProject.App
