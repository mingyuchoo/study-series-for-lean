import LeanTodoList.Ansi
import LeanTodoList.Terminal

namespace LeanTodoList.App

open LeanTodoList.Ansi
open LeanTodoList.Terminal

/-- Active editor keybinding profile. -/
inductive Keymap where
  | helix
  | emacs
  deriving Repr, BEq, DecidableEq

/-- Display label for a keymap profile. -/
def Keymap.label : Keymap → String
  | .helix => "HELIX"
  | .emacs => "EMACS"

/-- Switch between Helix and Emacs keymaps. -/
def Keymap.toggle : Keymap → Keymap
  | .helix => .emacs
  | .emacs => .helix

/-- Parse a keymap name from CLI flags or command input. -/
def Keymap.parse? (raw : String) : Option Keymap :=
  match raw.trimAscii.toString.toLower with
  | "helix" | "hx" => some .helix
  | "emacs" | "em" => some .emacs
  | _ => none

/-- Pending multi-key chord/leader state. -/
inductive PendingKey where
  | none
  | helixGoto
  | helixSpace
  | emacsCtrlX
  | emacsCtrlC
  | emacsEsc
  deriving Repr, BEq, DecidableEq

/-- Target position when adding or editing a task in input mode. -/
inductive EditTarget where
  | appendEnd
  | insertBelow (idx : Nat)
  | insertAbove (idx : Nat)
  | editAt (idx : Nat)
  deriving Repr, BEq, DecidableEq

/-- Active interaction mode of the TUI. -/
inductive Mode where
  | normal
  | input (target : EditTarget)
  | command
  | help
  deriving Repr, BEq, DecidableEq

/-- A single task displayed in the checklist. -/
structure TaskItem where
  title : String
  done : Bool := false
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Task list snapshot stored in undo/redo stacks. -/
structure HistorySnapshot where
  items : Array TaskItem
  selected : Nat
  deriving Repr, BEq, DecidableEq

/-- Complete pure state of the TUI application (TEA Model). -/
structure AppState where
  items : Array TaskItem
  selected : Nat
  keymap : Keymap := .helix
  mode : Mode := .normal
  pending : PendingKey := .none
  input : String := ""
  inputCursor : Nat := 0
  yankRegister : Option TaskItem := none
  inputKillRing : String := ""
  undoStack : List HistorySnapshot := []
  redoStack : List HistorySnapshot := []
  statusMsg : String := "Ready"
  shouldQuit : Bool := false
  rows : Nat := 24
  cols : Nat := 80
  deriving Repr, BEq

/-- Clamp a cursor index so it stays within `[0, size - 1]` (or `0` when empty). -/
def clampIndex (idx size : Nat) : Nat :=
  if size == 0 then 0 else min idx (size - 1)

/-- Invariant: both the list cursor and text-input cursor are always in-bounds. -/
def AppState.Valid (s : AppState) : Prop :=
  (s.items.size = 0 → s.selected = 0) ∧
    (0 < s.items.size → s.selected < s.items.size) ∧ s.inputCursor ≤ s.input.length

theorem clampIndex_zero (idx : Nat) : clampIndex idx 0 = 0 :=
  rfl

theorem clampIndex_lt {idx size : Nat} (h : 0 < size) : clampIndex idx size < size := by
  unfold clampIndex
  have hne : (size == 0) = false := by simp [Nat.ne_of_gt h]
  simp only [hne, Bool.false_eq_true, ↓reduceIte]
  omega

/-- Normalize `selected` and `inputCursor` to guarantee `AppState.Valid`. -/
def AppState.normalize (s : AppState) : AppState :=
  { s with
    selected := clampIndex s.selected s.items.size
    inputCursor := min s.inputCursor s.input.length }

theorem AppState.normalize_valid (s : AppState) : s.normalize.Valid := by
  refine ⟨?_, ?_, ?_⟩
  · intro h0
    simp only [AppState.normalize] at h0 ⊢
    rw [h0]
    exact clampIndex_zero s.selected
  · intro hpos
    exact clampIndex_lt hpos
  · exact Nat.min_le_right s.inputCursor s.input.length

/-- Default starter tasks tailored to the active keymap. -/
def AppState.initial (rows : Nat := 24) (cols : Nat := 80) (keymap : Keymap := .helix) : AppState :=
  let starterItems : Array TaskItem :=
    match keymap with
    | .helix =>
      #[{ title := "Explore Pure Lean + C FFI (termios) TUI", done := true },
        { title := "Move with j/k, gg/ge, C-d/C-u; toggle with Enter or x", done := false },
        { title := "Add with o/O, edit with a/i/c, del/yank/paste with d/y/p", done := false },
        { title := "Switch keymap via Tab, Space+k, or :keymap emacs (? for help)", done := false }]
    | .emacs =>
      #[{ title := "Explore Pure Lean + C FFI (termios) TUI", done := true },
        { title := "Move with C-n/C-p, M-</M->, C-v/M-v; toggle with C-c C-t", done := false },
        { title := "Add with C-o, edit with C-c C-e, kill/yank with C-k/C-y", done := false },
        { title := "Switch keymap via Tab, C-c m, or M-x helix-mode (C-h help)", done := false }]
  let welcome :=
    match keymap with
    | .helix => "Helix keymap active (Tab or :keymap emacs to switch, ? for help)"
    | .emacs => "Emacs keymap active (Tab or M-x helix-mode to switch, C-h for help)"
  ({    items := starterItems
        selected := 0
        keymap := keymap
        mode := .normal
        pending := .none
        input := ""
        inputCursor := 0
        yankRegister := none
        inputKillRing := ""
        undoStack := []
        redoStack := []
        statusMsg := welcome
        shouldQuit := false
        rows := rows
        cols := cols } : AppState).normalize

theorem AppState.initial_valid (rows cols : Nat) (keymap : Keymap := .helix) :
    (AppState.initial rows cols keymap).Valid := by
  unfold AppState.initial
  exact AppState.normalize_valid _

/-- Count how many tasks are marked done. -/
def AppState.doneCount (s : AppState) : Nat :=
  s.items.foldl (fun acc item => if item.done then acc + 1 else acc) 0

private def maxInputLen : Nat :=
  60

private def maxHistoryDepth : Nat :=
  50

private def modeUsesPrompt : Mode → Bool
  | .input _ | .command => true
  | .normal | .help => false

private def visibleTaskSlots (s : AppState) : Nat :=
  let chromeRows := if modeUsesPrompt s.mode then 9 else 7
  s.rows - min s.rows chromeRows

private def viewportStart (s : AppState) (slots : Nat) : Nat :=
  if slots == 0 || s.items.size ≤ slots then 0
  else if s.selected + 1 > slots then s.selected + 1 - slots else 0

private def pageStep (s : AppState) : Nat :=
  max 1 (visibleTaskSlots s)

private def halfPageStep (s : AppState) : Nat :=
  max 1 (visibleTaskSlots s / 2)

private def insertAt (arr : Array α) (idx : Nat) (val : α) : Array α :=
  let pos := min idx arr.size
  (arr.extract 0 pos).push val ++ arr.extract pos arr.size

private def pushUndo (s : AppState) : AppState :=
  let snap : HistorySnapshot := { items := s.items, selected := s.selected }
  { s with
    undoStack := (snap :: s.undoStack).take maxHistoryDepth
    redoStack := [] }

private def undoAction (s : AppState) : AppState :=
  match s.undoStack with
  | [] =>
    { s with
      pending := .none, statusMsg := "Nothing to undo" }
  | snap :: rest =>
    let cur : HistorySnapshot := { items := s.items, selected := s.selected }
    { s with
      items := snap.items
      selected := snap.selected
      undoStack := rest
      redoStack := (cur :: s.redoStack).take maxHistoryDepth
      pending := .none
      statusMsg := "Undone" }

private def redoAction (s : AppState) : AppState :=
  match s.redoStack with
  | [] =>
    { s with
      pending := .none, statusMsg := "Nothing to redo" }
  | snap :: rest =>
    let cur : HistorySnapshot := { items := s.items, selected := s.selected }
    { s with
      items := snap.items
      selected := snap.selected
      undoStack := (cur :: s.undoStack).take maxHistoryDepth
      redoStack := rest
      pending := .none
      statusMsg := "Redone" }

private def switchKeymap (s : AppState) (km : Keymap) : AppState :=
  { s with
    keymap := km
    pending := .none
    statusMsg := s!"Switched keymap to {km.label}" }

private def toggleSelected (s : AppState) : AppState :=
  if h : s.selected < s.items.size then
    let s' := pushUndo s
    let item := s.items[s.selected]
    let updated := { item with done := !item.done }
    let msg := if updated.done then s!"Completed: {item.title}" else s!"Reopened: {item.title}"
    { s' with
      items := s.items.set s.selected updated
      pending := .none
      statusMsg := msg }
  else
    { s with
      pending := .none, statusMsg := "No task selected" }

private def deleteSelected (s : AppState) (saveYank : Bool := true) : AppState :=
  if h : s.selected < s.items.size then
    let s' := pushUndo s
    let removed := s.items[s.selected]
    let nextItems := s.items.eraseIdx s.selected
    let msg :=
      if saveYank then s!"Deleted (yanked): {removed.title}" else s!"Deleted: {removed.title}"
    { s' with
      items := nextItems
      yankRegister := if saveYank then some removed else s.yankRegister
      pending := .none
      statusMsg := msg }
  else
    { s with
      pending := .none, statusMsg := "No task to delete" }

private def yankSelected (s : AppState) : AppState :=
  if h : s.selected < s.items.size then
    let item := s.items[s.selected]
    { s with
      yankRegister := some item
      pending := .none
      statusMsg := s!"Yanked: {item.title}" }
  else
    { s with
      pending := .none, statusMsg := "No task to yank" }

private def pasteYanked (s : AppState) (after : Bool) : AppState :=
  match s.yankRegister with
  | none =>
    { s with
      pending := .none, statusMsg := "Yank register is empty" }
  | some item =>
    let s' := pushUndo s
    let pos :=
      if s.items.isEmpty then 0
      else if after then min (s.selected + 1) s.items.size else min s.selected s.items.size
    let nextItems := insertAt s.items pos item
    { s' with
      items := nextItems
      selected := pos
      pending := .none
      statusMsg := s!"Pasted: {item.title}" }

private def moveTaskUp (s : AppState) : AppState :=
  if h : s.selected > 0 ∧ s.selected < s.items.size then
    let s' := pushUndo s
    let prev := s.selected - 1
    let a := s.items[prev]'(by omega)
    let b := s.items[s.selected]'h.2
    let swapped := (s.items.set prev b (by omega)).set s.selected a (by simp [h.2])
    { s' with
      items := swapped
      selected := prev
      pending := .none
      statusMsg := s!"Moved task up: {b.title}" }
  else
    { s with
      pending := .none, statusMsg := "Already at top" }

private def moveTaskDown (s : AppState) : AppState :=
  if h : s.selected + 1 < s.items.size then
    let s' := pushUndo s
    let next := s.selected + 1
    let a := s.items[s.selected]'(by omega)
    let b := s.items[next]'h
    let swapped :=
      (s.items.set s.selected b (by omega)).set next a
        (by
          simp; omega)
    { s' with
      items := swapped
      selected := next
      pending := .none
      statusMsg := s!"Moved task down: {a.title}" }
  else
    { s with
      pending := .none, statusMsg := "Already at bottom" }

private def clearDoneTasks (s : AppState) : AppState :=
  let remaining := s.items.filter fun item => !item.done
  if remaining.size == s.items.size then
    { s with
      pending := .none, statusMsg := "No completed tasks to clear" }
  else
    let s' := pushUndo s
    let removedCount := s.items.size - remaining.size
    { s' with
      items := remaining
      pending := .none
      statusMsg := s!"Cleared {removedCount} completed task(s)" }

private def startAdd (s : AppState) (target : EditTarget) (msg : String) : AppState :=
  { s with
    mode := .input target
    pending := .none
    input := ""
    inputCursor := 0
    statusMsg := msg }

private def startEditSelected (s : AppState) (cursorAtEnd : Bool) (clearText : Bool := false) :
    AppState :=
  if h : s.selected < s.items.size then
    let item := s.items[s.selected]
    let text := if clearText then "" else item.title
    let cursor := if cursorAtEnd then text.length else 0
    let verb := if clearText then "Change" else "Edit"
    { s with
      mode := .input (.editAt s.selected)
      pending := .none
      input := text
      inputCursor := cursor
      statusMsg := s!"{verb} task title, Enter to save" }
  else startAdd s .appendEnd "New task title, Enter to save"

private def startCommand (s : AppState) : AppState :=
  let hint :=
    match s.keymap with
    | .helix => "Command mode (:q, :keymap emacs, :add <title>, :clear-done, :help)"
    | .emacs => "M-x command (helix-mode, emacs-mode, add-task, clear-done, help, quit)"
  { s with
    mode := .command
    pending := .none
    input := ""
    inputCursor := 0
    statusMsg := hint }

-- ============================================================================
-- Cursor-aware text input helpers (shared by Insert / Minibuffer / Command)
-- ============================================================================

private def isWordChar (c : Char) : Bool :=
  c.isAlphanum || c == '_'

private def splitAtCursor (text : String) (cursor : Nat) : List Char × List Char :=
  let chars := text.toList
  let pos := min cursor chars.length
  (chars.take pos, chars.drop pos)

private def insertCharAt (text : String) (cursor : Nat) (c : Char) : String × Nat :=
  let (before, after) := splitAtCursor text cursor
  (String.ofList (before ++ [c] ++ after), before.length + 1)

private def insertStrAt (text : String) (cursor : Nat) (ins : String) : String × Nat :=
  let budget := maxInputLen - min maxInputLen text.length
  let clipped := ins.toList.take budget
  let (before, after) := splitAtCursor text cursor
  (String.ofList (before ++ clipped ++ after), before.length + clipped.length)

private def deleteBackwardAt (text : String) (cursor : Nat) : String × Nat :=
  let (before, after) := splitAtCursor text cursor
  if before.isEmpty then (text, 0)
  else (String.ofList (before.take (before.length - 1) ++ after), before.length - 1)

private def deleteForwardAt (text : String) (cursor : Nat) : String × Nat :=
  let (before, after) := splitAtCursor text cursor
  match after with
  | [] => (text, before.length)
  | _ :: rest => (String.ofList (before ++ rest), before.length)

private def dropLeadingWhile (p : Char → Bool) : List Char → List Char
  | [] => []
  | c :: rest => if p c then dropLeadingWhile p rest else c :: rest

private def prevWordCursor (text : String) (cursor : Nat) : Nat :=
  let (before, _) := splitAtCursor text cursor
  let rev := before.reverse
  let rev1 := dropLeadingWhile (fun c => !isWordChar c) rev
  let rev2 := dropLeadingWhile isWordChar rev1
  rev2.length

private def nextWordCursor (text : String) (cursor : Nat) : Nat :=
  let (before, after) := splitAtCursor text cursor
  let rem1 := dropLeadingWhile (fun c => !isWordChar c) after
  let rem2 := dropLeadingWhile isWordChar rem1
  before.length + (after.length - rem2.length)

private def killBackwardWord (text : String) (cursor : Nat) : String × Nat × String :=
  let (before, after) := splitAtCursor text cursor
  let newPos := prevWordCursor text cursor
  let kept := before.take newPos
  let killed := before.drop newPos
  (String.ofList (kept ++ after), newPos, String.ofList killed)

private def killForwardWord (text : String) (cursor : Nat) : String × Nat × String :=
  let (before, after) := splitAtCursor text cursor
  let endPos := nextWordCursor text cursor
  let delCount := endPos - before.length
  let killed := after.take delCount
  let rem := after.drop delCount
  (String.ofList (before ++ rem), before.length, String.ofList killed)

private def killToLineEnd (text : String) (cursor : Nat) : String × Nat × String :=
  let (before, after) := splitAtCursor text cursor
  (String.ofList before, before.length, String.ofList after)

private def killToLineStart (text : String) (cursor : Nat) : String × Nat × String :=
  let (before, after) := splitAtCursor text cursor
  (String.ofList after, 0, String.ofList before)

-- ============================================================================
-- Commit helpers for Input and Command modes
-- ============================================================================

private def commitInput (s : AppState) (target : EditTarget) : AppState :=
  let trimmed := s.input.trimAscii.toString
  if trimmed.isEmpty then
    { s with
      mode := .normal
      pending := .none
      input := ""
      inputCursor := 0
      statusMsg := "Empty task ignored" }
  else
    let s' := pushUndo s
    match target with
    | .appendEnd =>
      let nextItems := s.items.push { title := trimmed, done := false }
      { s' with
        items := nextItems
        selected := nextItems.size - 1
        mode := .normal
        pending := .none
        input := ""
        inputCursor := 0
        statusMsg := s!"Added: {trimmed}" }
    | .insertBelow idx =>
      let pos := if s.items.isEmpty then 0 else min (idx + 1) s.items.size
      let nextItems := insertAt s.items pos { title := trimmed, done := false }
      { s' with
        items := nextItems
        selected := pos
        mode := .normal
        pending := .none
        input := ""
        inputCursor := 0
        statusMsg := s!"Added: {trimmed}" }
    | .insertAbove idx =>
      let pos := if s.items.isEmpty then 0 else min idx s.items.size
      let nextItems := insertAt s.items pos { title := trimmed, done := false }
      { s' with
        items := nextItems
        selected := pos
        mode := .normal
        pending := .none
        input := ""
        inputCursor := 0
        statusMsg := s!"Added: {trimmed}" }
    | .editAt idx =>
      if h : idx < s.items.size then
        let existing := s.items[idx]
        let updated := { existing with title := trimmed }
        { s' with
          items := s.items.set idx updated
          selected := idx
          mode := .normal
          pending := .none
          input := ""
          inputCursor := 0
          statusMsg := s!"Updated: {trimmed}" }
      else
        let nextItems := s.items.push { title := trimmed, done := false }
        { s' with
          items := nextItems
          selected := nextItems.size - 1
          mode := .normal
          pending := .none
          input := ""
          inputCursor := 0
          statusMsg := s!"Added: {trimmed}" }

private def stripPrefix? (s pre : String) : Option String :=
  if s.startsWith pre then some (String.ofList (s.toList.drop pre.length)) else none

private def executeCommand (s : AppState) : AppState :=
  let raw := s.input.trimAscii.toString
  let lower := raw.toLower
  let base :=
    { s with
      mode := .normal
      pending := .none
      input := ""
      inputCursor := 0 }
  if raw.isEmpty then { base with statusMsg := "Command cancelled" }
  else
    if
        lower == "q" || lower == "q!" || lower == "quit" || lower == "wq" || lower == "exit" ||
          lower == "save-buffers-kill-terminal" then
      { base with
        shouldQuit := true, statusMsg := "Bye!" }
    else
      if
          lower == "helix" || lower == "hx" || lower == "helix-mode" || lower == "keymap helix" ||
            lower == "keymap hx" ||
            lower == "keymap-helix" then
        switchKeymap base .helix
      else
        if
            lower == "emacs" || lower == "em" || lower == "emacs-mode" || lower == "keymap emacs" ||
              lower == "keymap em" ||
              lower == "keymap-emacs" then
          switchKeymap base .emacs
        else
          if lower == "toggle-keymap" || lower == "keymap" then switchKeymap base s.keymap.toggle
          else
            if lower == "help" || lower == "?" then
              { base with
                mode := .help, statusMsg := "Showing keybinding reference" }
            else
              if lower == "clear-done" || lower == "prune" then clearDoneTasks base
              else
                if lower == "undo" then undoAction base
                else
                  if lower == "redo" then redoAction base
                  else
                    if lower == "toggle" || lower == "toggle-task" || lower == "org-todo" then
                      toggleSelected base
                    else
                      if
                          lower == "delete" || lower == "del" || lower == "kill-task" ||
                            lower == "kill-line" then
                        deleteSelected base true
                      else
                        if lower == "yank" || lower == "paste" then pasteYanked base true
                        else
                          if lower == "add" || lower == "add-task" || lower == "open-line" then
                            startAdd base .appendEnd "New task title, Enter to save"
                          else
                            if lower == "edit" || lower == "edit-task" then
                              startEditSelected base true false
                            else
                              match stripPrefix? lower "add-task " with
                              | some _ =>
                                let title := (String.ofList (raw.toList.drop 9)).trimAscii.toString
                                if title.isEmpty then
                                  startAdd base .appendEnd "New task title, Enter to save"
                                else commitInput { base with input := title } .appendEnd
                              | none =>
                                match stripPrefix? lower "add " with
                                | some _ =>
                                  let title :=
                                    (String.ofList (raw.toList.drop 4)).trimAscii.toString
                                  if title.isEmpty then
                                    startAdd base .appendEnd "New task title, Enter to save"
                                  else commitInput { base with input := title } .appendEnd
                                | none => { base with statusMsg := s!"Unknown command: {raw}" }

-- ============================================================================
-- Helix Editor Keybinding Handlers
-- ============================================================================

private def updateHelixGoto (s : AppState) (key : Key) : AppState :=
  let base := { s with pending := .none }
  match key with
  | .char 'g' =>
    { base with
      selected := 0, statusMsg := "Goto first task (gg)" }
  | .char 'e' =>
    { base with
      selected := if s.items.isEmpty then 0 else s.items.size - 1
      statusMsg := "Goto last task (ge)" }
  | .char 't' =>
    let topIdx := viewportStart s (visibleTaskSlots s)
    { base with
      selected := topIdx, statusMsg := "Goto top of view (gt)" }
  | .char 'b' =>
    let slots := visibleTaskSlots s
    let startIdx := viewportStart s slots
    let botIdx := if slots == 0 then startIdx else startIdx + slots - 1
    { base with
      selected := botIdx, statusMsg := "Goto bottom of view (gb)" }
  | .esc | .ctrl 'c' => { base with statusMsg := "Goto cancelled" }
  | _ => { base with statusMsg := "Unknown goto target" }

private def updateHelixSpace (s : AppState) (key : Key) : AppState :=
  let base := { s with pending := .none }
  match key with
  | .char ' ' | .char 'c' => toggleSelected base
  | .char 'a' => startAdd base .appendEnd "New task title (append), Enter to save"
  | .char 'k' => switchKeymap base base.keymap.toggle
  | .char '?' | .char 'h' =>
    { base with
      mode := .help, statusMsg := "Showing keybinding help" }
  | .char 'q' =>
    { base with
      shouldQuit := true, statusMsg := "Bye!" }
  | .esc | .ctrl 'c' => { base with statusMsg := "Space mode cancelled" }
  | _ => { base with statusMsg := "Unknown Space command" }

private def updateHelixNormal (s : AppState) (key : Key) : AppState :=
  match s.pending with
  | .helixGoto => updateHelixGoto s key
  | .helixSpace => updateHelixSpace s key
  | _ =>
    match key with
    | .up | .char 'k' =>
      { s with
        selected := s.selected - 1, statusMsg := "Moved up" }
    | .down | .char 'j' =>
      { s with
        selected := s.selected + 1, statusMsg := "Moved down" }
    | .ctrl 'd' | .pageDown =>
      { s with
        selected := s.selected + halfPageStep s
        statusMsg := "Half page down (C-d)" }
    | .ctrl 'u' | .pageUp =>
      { s with
        selected := s.selected - halfPageStep s
        statusMsg := "Half page up (C-u)" }
    | .ctrl 'f' =>
      { s with
        selected := s.selected + pageStep s
        statusMsg := "Page down (C-f)" }
    | .ctrl 'b' =>
      { s with
        selected := s.selected - pageStep s
        statusMsg := "Page up (C-b)" }
    | .home =>
      { s with
        selected := 0, statusMsg := "First task" }
    | .endKey =>
      { s with
        selected := if s.items.isEmpty then 0 else s.items.size - 1
        statusMsg := "Last task" }
    | .char 'g' =>
      { s with
        pending := .helixGoto
        statusMsg := "g-  [g:first  e:last  t:top  b:bottom  Esc:cancel]" }
    | .char ' ' =>
      { s with
        pending := .helixSpace
        statusMsg := "SPC-  [SPC/c:toggle  a:add  k:keymap  ?:help  q:quit  Esc:cancel]" }
    | .enter | .char 'x' | .char 't' => toggleSelected s
    | .char 'o' => startAdd s (.insertBelow s.selected) "Open task below (o), Enter to save"
    | .char 'O' => startAdd s (.insertAbove s.selected) "Open task above (O), Enter to save"
    | .char 'a' => startEditSelected s true false
    | .char 'i' => startEditSelected s false false
    | .char 'c' => startEditSelected s true true
    | .char 'd' => deleteSelected s true
    | .alt 'd' => deleteSelected s false
    | .char 'y' => yankSelected s
    | .char 'p' => pasteYanked s true
    | .char 'P' => pasteYanked s false
    | .char 'u' => undoAction s
    | .char 'U' => redoAction s
    | .alt 'k' | .altUp => moveTaskUp s
    | .alt 'j' | .altDown => moveTaskDown s
    | .char ':' => startCommand s
    | .char '?' =>
      { s with
        mode := .help, statusMsg := "Showing Helix keybinding reference" }
    | .tab => switchKeymap s .emacs
    | .esc =>
      { s with
        pending := .none, statusMsg := "Normal mode" }
    | .ctrl 'c' | .eof =>
      { s with
        shouldQuit := true, statusMsg := "Bye!" }
    | _ => s

-- ============================================================================
-- Emacs Keybinding Handlers
-- ============================================================================

private def updateEmacsMeta (s : AppState) (c : Char) : AppState :=
  let base := { s with pending := .none }
  match c with
  | 'x' => startCommand base
  | '<' =>
    { base with
      selected := 0, statusMsg := "Beginning of buffer (M-<)" }
  | '>' =>
    { base with
      selected := if s.items.isEmpty then 0 else s.items.size - 1
      statusMsg := "End of buffer (M->)" }
  | 'v' =>
    { base with
      selected := s.selected - pageStep s
      statusMsg := "Scroll down (M-v)" }
  | 'w' => yankSelected base
  | 'e' => startEditSelected base true false
  | 'p' => moveTaskUp base
  | 'n' => moveTaskDown base
  | _ => { base with statusMsg := s!"M-{c} is undefined" }

private def updateEmacsCtrlX (s : AppState) (key : Key) : AppState :=
  let base := { s with pending := .none }
  match key with
  | .ctrl 'c' =>
    { base with
      shouldQuit := true, statusMsg := "Bye! (C-x C-c)" }
  | .char 'u' => undoAction base
  | .char 'k' => deleteSelected base true
  | .char 'a' | .ctrl 'f' => startAdd base .appendEnd "New task title (C-x a), Enter to save"
  | .char 'e' => startEditSelected base true false
  | .char 'h' =>
    { base with
      mode := .help, statusMsg := "Showing Emacs keybinding reference" }
  | .ctrl 'g' | .esc => { base with statusMsg := "Quit (C-g)" }
  | _ => { base with statusMsg := "C-x sequence undefined" }

private def updateEmacsCtrlC (s : AppState) (key : Key) : AppState :=
  let base := { s with pending := .none }
  match key with
  | .ctrl 't' | .char 't' => toggleSelected base
  | .ctrl 'a' | .char 'a' => startAdd base .appendEnd "New task title (C-c C-a), Enter to save"
  | .ctrl 'e' | .char 'e' => startEditSelected base true false
  | .ctrl 'k' | .char 'd' => deleteSelected base true
  | .char 'm' => switchKeymap base .helix
  | .char '?' | .char 'h' =>
    { base with
      mode := .help, statusMsg := "Showing Emacs keybinding help" }
  | .ctrl 'g' | .esc => { base with statusMsg := "Quit (C-g)" }
  | _ => { base with statusMsg := "C-c sequence undefined" }

private def updateEmacsEsc (s : AppState) (key : Key) : AppState :=
  let base := { s with pending := .none }
  match key with
  | .char c => updateEmacsMeta base c
  | .up => moveTaskUp base
  | .down => moveTaskDown base
  | .ctrl 'g' | .esc => { base with statusMsg := "Quit" }
  | _ => { base with statusMsg := "ESC sequence undefined" }

private def updateEmacsNormal (s : AppState) (key : Key) : AppState :=
  match s.pending with
  | .emacsCtrlX => updateEmacsCtrlX s key
  | .emacsCtrlC => updateEmacsCtrlC s key
  | .emacsEsc => updateEmacsEsc s key
  | _ =>
    match key with
    | .ctrl 'n' | .down =>
      { s with
        selected := s.selected + 1, statusMsg := "Next line (C-n)" }
    | .ctrl 'p' | .up =>
      { s with
        selected := s.selected - 1, statusMsg := "Previous line (C-p)" }
    | .ctrl 'v' | .pageDown =>
      { s with
        selected := s.selected + pageStep s
        statusMsg := "Scroll up (C-v)" }
    | .pageUp =>
      { s with
        selected := s.selected - pageStep s
        statusMsg := "Scroll down (M-v)" }
    | .home =>
      { s with
        selected := 0, statusMsg := "Beginning of buffer (M-<)" }
    | .endKey =>
      { s with
        selected := if s.items.isEmpty then 0 else s.items.size - 1
        statusMsg := "End of buffer (M->)" }
    | .ctrl 'l' => { s with statusMsg := "Recentered (C-l)" }
    | .enter | .char ' ' => toggleSelected s
    | .ctrl 'o' => startAdd s (.insertAbove s.selected) "Open task (C-o), Enter to save"
    | .ctrl 'k' => deleteSelected s true
    | .ctrl 'y' => pasteYanked s true
    | .ctrl '/' => undoAction s
    | .ctrl 'g' =>
      { s with
        pending := .none, statusMsg := "Quit (C-g)" }
    | .ctrl 'h' =>
      { s with
        mode := .help, statusMsg := "Showing Emacs keybinding reference" }
    | .ctrl 'x' =>
      { s with
        pending := .emacsCtrlX
        statusMsg := "C-x-  [C-c:quit  u:undo  k:kill  a:add  e:edit  h:help  C-g:cancel]" }
    | .ctrl 'c' =>
      { s with
        pending := .emacsCtrlC
        statusMsg := "C-c-  [C-t:toggle  C-a:add  C-e:edit  C-k:kill  m:keymap  C-g:cancel]" }
    | .esc =>
      { s with
        pending := .emacsEsc
        statusMsg :=
          "ESC-  [x:M-x  <:first  >:last  v:pgup  w:copy  e:edit  p/n:move  C-g:cancel]" }
    | .alt c => updateEmacsMeta s c
    | .altUp => moveTaskUp s
    | .altDown => moveTaskDown s
    | .tab => switchKeymap s .helix
    | .eof =>
      { s with
        shouldQuit := true, statusMsg := "Bye!" }
    | _ => s

-- ============================================================================
-- Shared Prompt Editing (Helix Insert / Command & Emacs Minibuffer)
-- ============================================================================

private def cancelPrompt (s : AppState) (msg : String := "Cancelled") : AppState :=
  { s with
    mode := .normal
    pending := .none
    input := ""
    inputCursor := 0
    statusMsg := msg }

private def commitPrompt (s : AppState) : AppState :=
  match s.mode with
  | .input target => commitInput s target
  | .command => executeCommand s
  | _ => s

private def applyMetaEdit (s : AppState) (key : Key) : AppState :=
  let base := { s with pending := .none }
  match key with
  | .char 'b' => { base with inputCursor := prevWordCursor base.input base.inputCursor }
  | .char 'f' => { base with inputCursor := nextWordCursor base.input base.inputCursor }
  | .char 'd' =>
    let (next, cur, killed) := killForwardWord base.input base.inputCursor
    { base with
      input := next
      inputCursor := cur
      inputKillRing := if killed.isEmpty then base.inputKillRing else killed }
  | .backspace | .ctrl 'h' =>
    let (next, cur, killed) := killBackwardWord base.input base.inputCursor
    { base with
      input := next
      inputCursor := cur
      inputKillRing := if killed.isEmpty then base.inputKillRing else killed }
  | .esc | .ctrl 'g' => cancelPrompt base "Quit (ESC)"
  | _ => base

private def updatePromptCommon (s : AppState) (key : Key) : AppState :=
  match key with
  | .eof => { s with shouldQuit := true }
  | .enter => commitPrompt s
  | .left => { s with inputCursor := s.inputCursor - 1 }
  | .right => { s with inputCursor := min (s.inputCursor + 1) s.input.length }
  | .home | .ctrl 'a' => { s with inputCursor := 0 }
  | .endKey | .ctrl 'e' => { s with inputCursor := s.input.length }
  | .backspace =>
    let (next, cur) := deleteBackwardAt s.input s.inputCursor
    { s with
      input := next, inputCursor := cur }
  | .delete | .ctrl 'd' =>
    let (next, cur) := deleteForwardAt s.input s.inputCursor
    { s with
      input := next, inputCursor := cur }
  | .ctrl 'w' | .altBackspace =>
    let (next, cur, killed) := killBackwardWord s.input s.inputCursor
    { s with
      input := next
      inputCursor := cur
      inputKillRing := if killed.isEmpty then s.inputKillRing else killed }
  | .alt 'd' =>
    let (next, cur, killed) := killForwardWord s.input s.inputCursor
    { s with
      input := next
      inputCursor := cur
      inputKillRing := if killed.isEmpty then s.inputKillRing else killed }
  | .alt 'b' => { s with inputCursor := prevWordCursor s.input s.inputCursor }
  | .alt 'f' => { s with inputCursor := nextWordCursor s.input s.inputCursor }
  | .ctrl 'k' =>
    let (next, cur, killed) := killToLineEnd s.input s.inputCursor
    { s with
      input := next
      inputCursor := cur
      inputKillRing := if killed.isEmpty then s.inputKillRing else killed }
  | .ctrl 'u' =>
    let (next, cur, killed) := killToLineStart s.input s.inputCursor
    { s with
      input := next
      inputCursor := cur
      inputKillRing := if killed.isEmpty then s.inputKillRing else killed }
  | .char c =>
    if s.input.length < maxInputLen then
      let (next, cur) := insertCharAt s.input s.inputCursor c
      { s with
        input := next, inputCursor := cur }
    else { s with statusMsg := s!"Maximum length ({maxInputLen}) reached" }
  | _ => s

private def updatePrompt (s : AppState) (key : Key) : AppState :=
  match s.keymap with
  | .helix =>
    match key with
    | .ctrl 'c' =>
      { s with
        shouldQuit := true, statusMsg := "Bye!" }
    | .esc => cancelPrompt s "Returned to Normal mode"
    | .ctrl 'h' =>
      let (next, cur) := deleteBackwardAt s.input s.inputCursor
      { s with
        input := next, inputCursor := cur }
    | .ctrl 'r' =>
      if s.inputKillRing.isEmpty then s
      else
        let (next, cur) := insertStrAt s.input s.inputCursor s.inputKillRing
        { s with
          input := next, inputCursor := cur }
    | _ => updatePromptCommon s key
  | .emacs =>
    match s.pending with
    | .emacsEsc => applyMetaEdit s key
    | _ =>
      match key with
      | .ctrl 'g' => cancelPrompt s "Quit (C-g)"
      | .esc =>
        { s with
          pending := .emacsEsc
          statusMsg := "ESC-  [b:word-back  f:word-fwd  d:kill-word  Bksp:back-kill  ESC:cancel]" }
      | .ctrl 'b' => { s with inputCursor := s.inputCursor - 1 }
      | .ctrl 'f' => { s with inputCursor := min (s.inputCursor + 1) s.input.length }
      | .ctrl 'y' =>
        if s.inputKillRing.isEmpty then s
        else
          let (next, cur) := insertStrAt s.input s.inputCursor s.inputKillRing
          { s with
            input := next, inputCursor := cur }
      | .ctrl 'h' =>
        let (next, cur) := deleteBackwardAt s.input s.inputCursor
        { s with
          input := next, inputCursor := cur }
      | _ => updatePromptCommon s key

private def updateHelp (s : AppState) (key : Key) : AppState :=
  match key with
  | .eof => { s with shouldQuit := true }
  | .tab => switchKeymap s s.keymap.toggle
  | .esc | .ctrl 'g' | .char 'q' | .char '?' | .enter | .char ' ' =>
    { s with
      mode := .normal, pending := .none, statusMsg := "Closed help" }
  | .ctrl 'c' =>
    match s.keymap with
    | .helix =>
      { s with
        shouldQuit := true, statusMsg := "Bye!" }
    | .emacs =>
      { s with
        mode := .normal, pending := .none, statusMsg := "Closed help" }
  | _ => s

/-- Pure state transition function (TEA Update). Always preserves `AppState.Valid`. -/
def update (s : AppState) (key : Key) : AppState :=
  let next :=
    match s.mode with
    | .normal =>
      match s.keymap with
      | .helix => updateHelixNormal s key
      | .emacs => updateEmacsNormal s key
    | .input _ | .command => updatePrompt s key
    | .help => updateHelp s key
  next.normalize

/-- Compile-time guarantee that `update` always keeps list and input cursors in bounds. -/
theorem update_valid (s : AppState) (key : Key) : (update s key).Valid :=
  AppState.normalize_valid _

/-- Update cached terminal dimensions. -/
def resize (s : AppState) (rows cols : Nat) : AppState :=
  { s with
    rows := rows, cols := cols }

-- ============================================================================
-- Rendering (TEA View)
-- ============================================================================

private def renderBoxRow (innerWidth : Nat) (content : String) (styleCode : String := "") :
    String :=
  let padded := fitWidth content innerWidth
  let body := if styleCode.isEmpty then padded else styled styleCode padded
  styled (fg .cyan) "│" ++ body ++ styled (fg .cyan) "│"

private def modeBadge (s : AppState) : String :=
  match s.mode with
  | .help => "HELP"
  | .command =>
    match s.keymap with
    | .helix => "CMD (:)"
    | .emacs => "M-x"
  | .input _ =>
    match s.keymap with
    | .helix => "INS"
    | .emacs => if s.pending == .emacsEsc then "MINIBUF (ESC-)" else "MINIBUF"
  | .normal =>
    match s.pending with
    | .helixGoto => "GOTO (g-)"
    | .helixSpace => "SPACE"
    | .emacsCtrlX => "C-x-"
    | .emacsCtrlC => "C-c-"
    | .emacsEsc => "ESC-"
    | .none =>
      match s.keymap with
      | .helix => "NOR"
      | .emacs => "LIST"

private def renderPromptText (s : AppState) : String :=
  let prefixStr :=
    match s.mode with
    | .command =>
      match s.keymap with
      | .helix => " :"
      | .emacs => " M-x "
    | .input (.editAt _) => " Edit task: "
    | .input _ => " New task: "
    | _ => " "
  let (before, after) := splitAtCursor s.input s.inputCursor
  let cursorGlyph := if after.isEmpty then "_" else "|"
  prefixStr ++ String.ofList before ++ cursorGlyph ++ String.ofList after

private def helpLinesFor : Keymap → Array String
  | .helix =>
    #["  Helix Editor Keybindings (Tab to view/switch to Emacs)",
      "  ──────────────────────────────────────────────────────────────",
      "  j / k / ↑ / ↓         Move selection down / up",
      "  gg / ge / gt / gb     Goto first / last / top / bottom visible",
      "  C-d / C-u / C-f / C-b Half-page / full-page scroll",
      "  Enter / x / t         Toggle task done [x]",
      "  o / O                 Insert new task below / above",
      "  a / i / c             Edit task (append / insert / change)",
      "  d / Alt+d             Delete & yank / delete without yank",
      "  y / p / P             Yank / paste after / paste before",
      "  u / U                 Undo / Redo", "  Alt+k / Alt+j         Move task up / down",
      "  Space                 Space menu (SPC/c:Toggle a:Add k:Keymap q:Quit)",
      "  :                     Command (:q, :keymap emacs, :add <txt>, :clear-done)",
      "  Insert mode           ←/→ C-a/e C-w(word) C-u/k(line) C-r(paste) Esc"]
  | .emacs =>
    #["  Emacs Keybindings (Tab to view/switch to Helix)",
      "  ──────────────────────────────────────────────────────────────",
      "  C-n / C-p / ↓ / ↑     Next / previous task",
      "  M-< / M->             Beginning / end of list (or ESC < / ESC >)",
      "  C-v / M-v             Page down / page up",
      "  C-c C-t / Enter / Spc Toggle task done (org-todo)",
      "  C-o / C-c C-a         Open / add new task", "  C-c C-e / M-e         Edit selected task",
      "  C-k / M-w / C-y       Kill task / copy to kill-ring / yank",
      "  C-/ / C-x u           Undo", "  M-p / M-n / Alt+↑/↓   Move task up / down",
      "  M-x (or ESC x)        Minibuffer (helix-mode, add-task, clear-done, quit)",
      "  C-x C-c               Quit (save-buffers-kill-terminal)",
      "  C-c m / Tab           Switch keymap (Emacs ↔ Helix)",
      "  Minibuffer            C-a/e C-b/f M-b/f C-d C-k/u/w M-d C-y C-g(cancel)"]

private def emptyHintFor : Keymap → String
  | .helix => "  (No tasks yet — press 'o' or 'a' to add one)"
  | .emacs => "  (No tasks yet — press 'C-o' or 'C-c C-a' to add one)"

private def helpBarFor (s : AppState) : String :=
  match s.mode with
  | .help => " Esc/C-g/q/?: Close Help  |  Tab: Switch Keymap (Helix ↔ Emacs)"
  | .command =>
    match s.keymap with
    | .helix => " :q  :keymap emacs|helix  :add <title>  :clear-done  :help  (Enter/Esc)"
    | .emacs => " M-x helix-mode | emacs-mode | add-task | clear-done | help | quit (C-g)"
  | .input _ =>
    match s.keymap with
    | .helix => " Enter:Save Esc:Cancel ←/→:Move C-w:DelWord C-u/k:Kill C-r:Paste"
    | .emacs => " Enter:Save C-g:Cancel C-a/e/b/f:Move M-b/f:Word C-k/u/w:Kill C-y:Yank"
  | .normal =>
    match s.keymap with
    | .helix => " j/k:Move gg/ge x:Done o/O:Add a/i/c:Edit d/y/p u/U :Cmd ?:Help Tab:Emacs"
    | .emacs => " C-n/p:Move M-</> C-c C-t:Done C-o:Add C-k/y C-/:Undo M-x C-h C-x C-c Tab"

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
        let title := " LeanTodoList · Lean 4 TUI "
        let titleText := truncate title (innerWidth - 1)
        let rem := (innerWidth - 1) - titleText.length
        styled (fg .cyan) "┌─" ++ styled (bold ++ fg .brightWhite) titleText ++
          styled (fg .cyan) (repeatStr "─" rem ++ "┐")
    lines := lines.push topLine
    -- Summary bar
    let summary :=
      s!" Tasks: {s.doneCount}/{s.items.size} done  |  Keymap: {s.keymap.label}  |  Mode: {modeBadge s}  |  {s.cols}x{s.rows}"
    lines := lines.push (renderBoxRow innerWidth summary (fg .brightBlack))
    -- Separator
    lines := lines.push (styled (fg .cyan) ("├" ++ repeatStr "─" innerWidth ++ "┤"))
    -- Main body: either Help overlay or visible task window
    let visibleSlots := visibleTaskSlots s
    if s.mode == .help then
      let helpContent := helpLinesFor s.keymap
      for offset in [0:visibleSlots] do
        if h : offset < helpContent.size then
          let style :=
            if offset == 0 then bold ++ fg .yellow else if offset == 1 then fg .cyan else fg .white
          lines := lines.push (renderBoxRow innerWidth helpContent[offset] style)
        else
          lines := lines.push (renderBoxRow innerWidth "")
    else if s.items.isEmpty then
      for offset in [0:visibleSlots] do
        if offset == 0 then
          lines := lines.push (renderBoxRow innerWidth (emptyHintFor s.keymap) (fg .brightBlack))
        else
          lines := lines.push (renderBoxRow innerWidth "")
    else
      let startIdx := viewportStart s visibleSlots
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
    -- Optional prompt area when adding/editing a task or running a command
    if modeUsesPrompt s.mode then
      lines := lines.push (styled (fg .cyan) ("├" ++ repeatStr "─" innerWidth ++ "┤"))
      let promptStyle := if s.mode == .command then bold ++ fg .magenta else bold ++ fg .yellow
      lines := lines.push (renderBoxRow innerWidth (renderPromptText s) promptStyle)
    -- Status line
    lines := lines.push (styled (fg .cyan) ("├" ++ repeatStr "─" innerWidth ++ "┤"))
    lines := lines.push (renderBoxRow innerWidth s!" Status: {s.statusMsg}" (fg .green))
    -- Help bar
    lines := lines.push (renderBoxRow innerWidth (helpBarFor s) (fg .brightBlack))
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

/-- Launch the full interactive TUI application with the selected keymap. -/
def runInteractive (keymap : Keymap := .helix) : IO Unit :=
  withRawTerminal do
    let (rows, cols) ← getSize
    runLoop (AppState.initial rows cols keymap)

end LeanTodoList.App
