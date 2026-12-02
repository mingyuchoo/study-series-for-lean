import MyLeanTUIProject.Ansi
import MyLeanTUIProject.Terminal

namespace MyLeanTUIProject.App

open MyLeanTUIProject.Ansi
open MyLeanTUIProject.Terminal

/-- Active interaction mode of the TUI. -/
inductive Mode where
  | normal
  | adding
  deriving Repr, BEq, DecidableEq

/-- A single task displayed in the checklist. -/
structure TaskItem where
  title : String
  done : Bool := false
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Complete pure state of the TUI application (TEA Model). -/
structure AppState where
  items : Array TaskItem
  selected : Nat
  mode : Mode := .normal
  input : String := ""
  statusMsg : String := "Ready"
  shouldQuit : Bool := false
  rows : Nat := 24
  cols : Nat := 80
  deriving Repr, BEq

/-- Clamp a cursor index so it stays within `[0, size - 1]` (or `0` when empty). -/
def clampIndex (idx size : Nat) : Nat :=
  if size == 0 then 0 else min idx (size - 1)

/-- Invariant: the selected cursor is always in-bounds for `items`. -/
def AppState.Valid (s : AppState) : Prop :=
  (s.items.size = 0 → s.selected = 0) ∧ (0 < s.items.size → s.selected < s.items.size)

theorem clampIndex_zero (idx : Nat) : clampIndex idx 0 = 0 :=
  rfl

theorem clampIndex_lt {idx size : Nat} (h : 0 < size) : clampIndex idx size < size := by
  unfold clampIndex
  have hne : (size == 0) = false := by simp [Nat.ne_of_gt h]
  simp only [hne, Bool.false_eq_true, ↓reduceIte]
  omega

/-- Normalize `selected` to guarantee `AppState.Valid`. -/
def AppState.normalize (s : AppState) : AppState :=
  { s with selected := clampIndex s.selected s.items.size }

theorem AppState.normalize_valid (s : AppState) : s.normalize.Valid := by
  constructor
  · intro h0
    simp only [AppState.normalize] at h0 ⊢
    rw [h0]
    exact clampIndex_zero s.selected
  · intro hpos
    exact clampIndex_lt hpos

/-- Default starter tasks for the TUI demo. -/
def AppState.initial (rows : Nat := 24) (cols : Nat := 80) : AppState :=
  ({    items :=
          #[{ title := "Explore Pure Lean + C FFI (termios) TUI", done := true },
            { title := "Navigate with Up/Down or j/k", done := false },
            { title := "Toggle tasks with Space or Enter", done := false },
            { title := "Add a new task with 'a' or delete with 'd'", done := false }]
        selected := 0
        mode := .normal
        input := ""
        statusMsg := "Welcome to MyLeanTUIProject!"
        shouldQuit := false
        rows := rows
        cols := cols } : AppState).normalize

theorem AppState.initial_valid (rows cols : Nat) : (AppState.initial rows cols).Valid := by
  unfold AppState.initial
  exact AppState.normalize_valid _

/-- Count how many tasks are marked done. -/
def AppState.doneCount (s : AppState) : Nat :=
  s.items.foldl (fun acc item => if item.done then acc + 1 else acc) 0

/-- Drop the last character from a string. -/
private def dropLastChar (s : String) : String :=
  let chars := s.toList
  match chars with
  | [] => ""
  | _ => String.ofList (chars.take (chars.length - 1))

private def toggleSelected (s : AppState) : AppState :=
  if h : s.selected < s.items.size then
    let item := s.items[s.selected]
    let updated := { item with done := !item.done }
    let msg := if updated.done then s!"Completed: {item.title}" else s!"Reopened: {item.title}"
    { s with
      items := s.items.set s.selected updated, statusMsg := msg }
  else { s with statusMsg := "No task selected" }

private def deleteSelected (s : AppState) : AppState :=
  if h : s.selected < s.items.size then
    let removed := s.items[s.selected]
    let nextItems := s.items.eraseIdx s.selected
    { s with
      items := nextItems, statusMsg := s!"Deleted: {removed.title}" }
  else { s with statusMsg := "No task to delete" }

private def updateNormal (s : AppState) (key : Key) : AppState :=
  match key with
  | .up | .char 'k' =>
    { s with
      selected := s.selected - 1, statusMsg := "Moved up" }
  | .down | .char 'j' =>
    { s with
      selected := s.selected + 1, statusMsg := "Moved down" }
  | .enter | .char ' ' => toggleSelected s
  | .char 'a' =>
    { s with
      mode := .adding, input := "", statusMsg := "Type task title, Enter to save" }
  | .char 'd' | .char 'x' => deleteSelected s
  | .char 'q' | .ctrl 'c' | .esc | .eof =>
    { s with
      shouldQuit := true, statusMsg := "Bye!" }
  | _ => s

private def updateAdding (s : AppState) (key : Key) : AppState :=
  match key with
  | .ctrl 'c' | .eof => { s with shouldQuit := true }
  | .esc =>
    { s with
      mode := .normal, input := "", statusMsg := "Cancelled" }
  | .backspace => { s with input := dropLastChar s.input }
  | .enter =>
    let trimmed := s.input.trimAscii.toString
    if trimmed.isEmpty then
      { s with
        mode := .normal, input := "", statusMsg := "Empty task ignored" }
    else
      let nextItems := s.items.push { title := trimmed, done := false }
      { s with
        items := nextItems
        selected := nextItems.size - 1
        mode := .normal
        input := ""
        statusMsg := s!"Added: {trimmed}" }
  | .char c =>
    if s.input.length < 60 then { s with input := s.input.push c }
    else { s with statusMsg := "Maximum length (60) reached" }
  | _ => s

/-- Pure state transition function (TEA Update). Always preserves `AppState.Valid`. -/
def update (s : AppState) (key : Key) : AppState :=
  let next :=
    match s.mode with
    | .normal => updateNormal s key
    | .adding => updateAdding s key
  next.normalize

/-- Compile-time guarantee that `update` always keeps the selection index in bounds. -/
theorem update_valid (s : AppState) (key : Key) : (update s key).Valid :=
  AppState.normalize_valid _

/-- Update cached terminal dimensions. -/
def resize (s : AppState) (rows cols : Nat) : AppState :=
  { s with
    rows := rows, cols := cols }

private def renderBoxRow (innerWidth : Nat) (content : String) (styleCode : String := "") :
    String :=
  let padded := fitWidth content innerWidth
  let body := if styleCode.isEmpty then padded else styled styleCode padded
  styled (fg .cyan) "│" ++ body ++ styled (fg .cyan) "│"

/-- Render the TUI into an array of styled lines sized to the full terminal `(s.rows, s.cols)` (TEA View). -/
def renderLines (s : AppState) : Array String :=
  Id.run do
    if s.rows == 0 || s.cols == 0 then
      return #[]
    if s.cols == 1 then
      return Array.replicate s.rows (styled (fg .cyan) "│")
    let boxWidth := s.cols
    let innerWidth := boxWidth - 2
    let mut lines : Array String := #[]
    -- Top border with title
    let topLine :=
      if innerWidth == 0 then styled (fg .cyan) "┌┐"
      else
        let title := " MyLeanTUIProject · Lean 4 TUI "
        let titleText := truncate title (innerWidth - 1)
        let rem := (innerWidth - 1) - titleText.length
        styled (fg .cyan) "┌─" ++ styled (bold ++ fg .brightWhite) titleText ++
          styled (fg .cyan) (repeatStr "─" rem ++ "┐")
    lines := lines.push topLine
    -- Summary bar
    let modeLabel :=
      match s.mode with
      | .normal => "NORMAL"
      | .adding => "ADD"
    let summary :=
      s!" Tasks: {s.doneCount}/{s.items.size} done  |  Mode: {modeLabel}  |  {s.cols}x{s.rows}"
    lines := lines.push (renderBoxRow innerWidth summary (fg .brightBlack))
    -- Separator
    lines := lines.push (styled (fg .cyan) ("├" ++ repeatStr "─" innerWidth ++ "┤"))
    -- Compute visible task window to fill the entire terminal height
    let chromeRows := if s.mode == .adding then 9 else 7
    let visibleSlots := s.rows - min s.rows chromeRows
    let startIdx :=
      if visibleSlots == 0 || s.items.size ≤ visibleSlots then 0
      else if s.selected + 1 > visibleSlots then s.selected + 1 - visibleSlots else 0
    if s.items.isEmpty then
      for offset in [0:visibleSlots] do
        if offset == 0 then
          lines :=
            lines.push
              (renderBoxRow innerWidth "  (No tasks yet — press 'a' to add one)" (fg .brightBlack))
        else
          lines := lines.push (renderBoxRow innerWidth "")
    else
      for offset in [0:visibleSlots] do
        let idx := startIdx + offset
        if h : idx < s.items.size then
          let item := s.items[idx]
          let isSel := idx == s.selected
          let pointer := if isSel then "▸ " else "  "
          let check := if item.done then "[x] " else "[ ] "
          let rowText := " " ++ pointer ++ check ++ item.title
          let rowStyle :=
            if isSel then reverse ++ bold ++ fg .cyan
            else if item.done then dim ++ fg .green else fg .white
          lines := lines.push (renderBoxRow innerWidth rowText rowStyle)
        else
          lines := lines.push (renderBoxRow innerWidth "")
    -- Optional input area when adding a task
    if s.mode == .adding then
      lines := lines.push (styled (fg .cyan) ("├" ++ repeatStr "─" innerWidth ++ "┤"))
      let prompt := s!" New task: {s.input}_"
      lines := lines.push (renderBoxRow innerWidth prompt (bold ++ fg .yellow))
    -- Status line
    lines := lines.push (styled (fg .cyan) ("├" ++ repeatStr "─" innerWidth ++ "┤"))
    lines := lines.push (renderBoxRow innerWidth s!" Status: {s.statusMsg}" (fg .green))
    -- Help bar
    let help :=
      match s.mode with
      | .normal => " ↑/↓,j/k: Move  Space: Toggle  a: Add  d: Del  q: Quit"
      | .adding => " Type text  Backspace: Erase  Enter: Save  Esc: Cancel"
    lines := lines.push (renderBoxRow innerWidth help (fg .brightBlack))
    -- Bottom border
    lines := lines.push (styled (fg .cyan) ("└" ++ repeatStr "─" innerWidth ++ "┘"))
    if lines.size > s.rows then
      if s.rows == 1 then
        return #[lines[0]!]
      else
        return (lines.extract 0 (s.rows - 1)).push lines.back!
    return lines

/-- Render a flicker-free full-screen ANSI frame for raw terminal mode. -/
def renderInteractive (s : AppState) : String :=
  Id.run do
    let lines := renderLines s
    let mut out := ""
    for i in [0:lines.size] do
      if h : i < lines.size then
        out := out ++ moveTo (i + 1) 1 ++ lines[i]
    -- Clear any leftover rows below the box if fewer lines were rendered
    for r in [lines.size:s.rows] do
      out := out ++ moveTo (r + 1) 1 ++ clearToEndOfLine
    return out ++ moveTo 1 1

/-- Render a static newline-separated snapshot (for non-TTY / `--snapshot`). -/
def renderPlain (s : AppState) : String :=
  String.intercalate "\n" (renderLines s).toList

/-- Main interactive event loop (runs inside `withRawTerminal`). Re-renders only on state changes. -/
partial def runLoop (state : AppState) (needsRender : Bool := true) : IO Unit := do
  if needsRender then
    writeFlush (renderInteractive state)
  if state.shouldQuit then
    return
  let key ← readKey
  match key with
  | .timeout =>
    let (rows, cols) ← getSize
    if rows != state.rows || cols != state.cols then
      writeFlush clearScreen
      runLoop (resize state rows cols) true
    else
      runLoop state false
  | .resize =>
    let (rows, cols) ← getSize
    writeFlush clearScreen
    runLoop (resize state rows cols) true
  | _ =>
    let next := update state key
    if next.shouldQuit then
      return
    runLoop next true

/-- Launch the full interactive TUI application. -/
def runInteractive : IO Unit :=
  withRawTerminal do
    let (rows, cols) ← getSize
    runLoop (AppState.initial rows cols)

end MyLeanTUIProject.App
