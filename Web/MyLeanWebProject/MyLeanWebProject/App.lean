namespace MyLeanWebProject.App

/-- Maximum number of characters allowed in a task title. -/
def maxTitleLength : Nat :=
  60

/-- A task title that is proven to be nonempty and within `maxTitleLength`. -/
structure Title where
  val : String
  nonempty : val.isEmpty = false
  length_le : val.length ≤ maxTitleLength
  deriving Repr, DecidableEq

/-- A single task displayed in the checklist. -/
structure TaskItem where
  id : Nat
  title : Title
  done : Bool := false
  deriving Repr, BEq, DecidableEq

/-- Complete pure state of the Web service (TEA Model). -/
structure AppState where
  items : List TaskItem := []
  nextId : Nat := 1
  deriving Repr, BEq

/-- State transitions that HTTP requests can trigger (TEA Message). -/
inductive Msg where
  | add (title : Title)
  | toggle (id : Nat)
  | delete (id : Nat)
  deriving Repr, BEq, DecidableEq

/-- Invariant: task ids are pairwise distinct and always smaller than `nextId`. -/
def AppState.Valid (s : AppState) : Prop :=
  s.items.Pairwise (fun a b => a.id ≠ b.id) ∧ ∀ item ∈ s.items, item.id < s.nextId

/-- Trim a submitted title, rejecting empty or overlong input. -/
def normalizeTitle? (raw : String) : Option Title :=
  let title := raw.trimAscii.toString
  if h : title.isEmpty = false ∧ title.length ≤ maxTitleLength then some ⟨title, h.1, h.2⟩ else none

/-- `normalizeTitle?` accepts exactly the inputs whose trimmed text is a legal title. -/
theorem normalizeTitle?_eq_some_iff {raw : String} {title : Title} :
    normalizeTitle? raw = some title ↔ raw.trimAscii.toString = title.val := by
  obtain ⟨val, hNonempty, hLength⟩ := title
  constructor
  · intro h
    simp only [normalizeTitle?] at h
    split at h
    · simpa using h
    · cases h
  · intro h
    simp only at h
    subst h
    exact dite_eq_left ⟨hNonempty, hLength⟩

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
  [.add ⟨"Explore the Lean 4 Std.Http Web service", by decide, by decide⟩,
        .add ⟨"Toggle a task with its checkbox button", by decide, by decide⟩,
        .add ⟨"Add a new task with the form", by decide, by decide⟩,
        .add ⟨"Delete a task you no longer need", by decide, by decide⟩, .toggle 1].foldl
    update {}

theorem AppState.initial_valid : AppState.initial.Valid := by
  unfold AppState.initial
  simp only [List.foldl]
  repeat apply update_valid
  exact AppState.empty_valid

/-- An `AppState` bundled with its invariant; this is what the running server stores. -/
abbrev ValidState :=
  { s : AppState // s.Valid }

/-- `update` lifted to valid states. -/
def ValidState.update (s : ValidState) (msg : Msg) : ValidState :=
  ⟨App.update s.val msg, update_valid s.property msg⟩

/-- The starter state together with its validity proof. -/
def ValidState.initial : ValidState :=
  ⟨AppState.initial, AppState.initial_valid⟩

/-- Adding appends one open task and leaves the existing tasks untouched. -/
theorem update_add_items (s : AppState) (title : Title) :
    (update s (.add title)).items = s.items ++ [{ id := s.nextId, title }] :=
  rfl

/-- Toggling changes neither the ids nor their order. -/
theorem update_toggle_ids (s : AppState) (id : Nat) :
    (update s (.toggle id)).items.map (·.id) = s.items.map (·.id) := by simp [update, toggleItem]

/-- Toggling changes neither the titles nor their order. -/
theorem update_toggle_titles (s : AppState) (id : Nat) :
    (update s (.toggle id)).items.map (·.title) = s.items.map (·.title) := by
  simp [update, toggleItem]

/-- Toggling flips `done` on exactly the tasks with the given id. -/
theorem update_toggle_done (s : AppState) (id : Nat) :
    (update s (.toggle id)).items.map (·.done) =
      s.items.map (fun item => if item.id = id then !item.done else item.done) := by
  simp [update, toggleItem]

/-- Toggling the same task twice restores the original state. -/
theorem update_toggle_toggle (s : AppState) (id : Nat) :
    update (update s (.toggle id)) (.toggle id) = s := by
  obtain ⟨items, nextId⟩ := s
  simp only [update, List.map_map, AppState.mk.injEq, and_true]
  conv =>
    rhs; rw [← List.map_id items]
  apply List.map_congr_left
  intro item _
  cases item
  simp only [toggleItem, Function.comp, _root_.id]
  split <;> simp_all

/-- Deleting removes exactly the tasks with the given id. -/
theorem mem_update_delete {s : AppState} {id : Nat} {item : TaskItem} :
    item ∈ (update s (.delete id)).items ↔ item ∈ s.items ∧ item.id ≠ id := by simp [update]

/-- `nextId` never decreases, so ids of deleted tasks are never handed out again. -/
theorem nextId_le_update (s : AppState) (msg : Msg) : s.nextId ≤ (update s msg).nextId := by
  cases msg <;> simp [update]

/-- `contains` decides whether a task with the given id exists. -/
theorem AppState.contains_iff {s : AppState} {id : Nat} :
    s.contains id = true ↔ ∃ item ∈ s.items, item.id = id := by simp [AppState.contains]

end MyLeanWebProject.App
