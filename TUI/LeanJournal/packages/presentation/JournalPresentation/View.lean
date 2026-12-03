import JournalApplication
import JournalPresentation.Frame
import JournalPresentation.Layout

/-! The view: a pure function from application state to a `Frame`. -/

namespace JournalPresentation.View

open JournalApplication JournalDomain

private def borderStyle : Style :=
  { fg := some .cyan }

private def mutedStyle : Style :=
  { fg := some .brightBlack }

private def border (text : String) : Span :=
  { text := text, style := borderStyle }

private def boxRow (innerWidth : Nat) (content : String) (style : Style := {}) : Line :=
  [border "│", { text := fitWidth content innerWidth, style := style }, border "│"]

private def separator (innerWidth : Nat) : Line :=
  [border ("├" ++ repeatStr "─" innerWidth ++ "┤")]

private def modeBadge : Dialogue → String
  | .helix (.normal .idle) => "NOR"
  | .helix (.normal .goto) => "GOTO (g-)"
  | .helix (.normal .space) => "SPACE"
  | .helix (.prompt { purpose := .command, .. }) => "CMD (:)"
  | .helix (.prompt { purpose := .task _, .. }) => "INS"
  | .emacs (.list .idle) => "LIST"
  | .emacs (.list .ctrlX) => "C-x-"
  | .emacs (.list .ctrlC) => "C-c-"
  | .emacs (.list .esc) => "ESC-"
  | .emacs (.minibuffer { purpose := .command, .. } _) => "M-x"
  | .emacs (.minibuffer { purpose := .task _, .. } true) => "MINIBUF (ESC-)"
  | .emacs (.minibuffer { purpose := .task _, .. } false) => "MINIBUF"
  | .helix .help | .emacs .help => "HELP"

private def promptText (keymap : Keymap) (prompt : Prompt) : String :=
  let label :=
    match prompt.purpose, keymap with
    | .command, .helix => " :"
    | .command, .emacs => " M-x "
    | .task (.editAt _), _ => " Edit task: "
    | .task _, _ => " New task: "
  let cursorGlyph := if prompt.draft.after.isEmpty then "_" else "|"
  label ++ String.ofList prompt.draft.before ++ cursorGlyph ++ String.ofList prompt.draft.after

private def promptStyle : PromptPurpose → Style
  | .command => { fg := some .magenta, bold := true }
  | .task _ => { fg := some .yellow, bold := true }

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

private def helpBarFor (dialogue : Dialogue) : String :=
  if dialogue.isHelp then " Esc/C-g/q/?: Close Help  |  Tab: Switch Keymap (Helix ↔ Emacs)"
  else
    match dialogue.prompt?.map Prompt.purpose, dialogue.keymap with
    | some .command, .helix =>
      " :q  :keymap emacs|helix  :add <title>  :clear-done  :help  (Enter/Esc)"
    | some .command, .emacs =>
      " M-x helix-mode | emacs-mode | add-task | clear-done | help | quit (C-g)"
    | some (.task _), .helix => " Enter:Save Esc:Cancel ←/→:Move C-w:DelWord C-u/k:Kill C-r:Paste"
    | some (.task _), .emacs =>
      " Enter:Save C-g:Cancel C-a/e/b/f:Move M-b/f:Word C-k/u/w:Kill C-y:Yank"
    | none, .helix => " j/k:Move gg/ge x:Done o/O:Add a/i/c:Edit d/y/p u/U :Cmd ?:Help Tab:Emacs"
    | none, .emacs => " C-n/p:Move M-</> C-c C-t:Done C-o:Add C-k/y C-/:Undo M-x C-h C-x C-c Tab"

private def taskRow (innerWidth : Nat) (item : TaskItem) (selected : Bool) : Line :=
  let pointer := if selected then "▸ " else "  "
  let check := if item.isDone then "[x] " else "[ ] "
  let style : Style :=
    if selected then { fg := some .cyan, bold := true, reverse := true }
    else if item.isDone then { fg := some .green, dim := true } else { fg := some .white }
  boxRow innerWidth (" " ++ pointer ++ check ++ item.title.text) style

/-- The rows between the summary bar and the prompt/status area. -/
private def bodyLines (s : Session) (innerWidth slots : Nat) : Array Line :=
  Id.run do
    let mut lines : Array Line := #[]
    if s.dialogue.isHelp then
      let helpContent := helpLinesFor s.keymap
      for offset in [0:slots] do
        if h : offset < helpContent.size then
          let style : Style :=
            if offset == 0 then { fg := some .yellow, bold := true }
            else if offset == 1 then borderStyle else { fg := some .white }
          lines := lines.push (boxRow innerWidth helpContent[offset] style)
        else
          lines := lines.push (boxRow innerWidth "")
    else if s.board.tasks.isEmpty then
      for offset in [0:slots] do
        if offset == 0 then
          lines := lines.push (boxRow innerWidth (emptyHintFor s.keymap) mutedStyle)
        else
          lines := lines.push (boxRow innerWidth "")
    else
      let startIdx := s.board.windowStart slots
      for offset in [0:slots] do
        let idx := startIdx + offset
        match s.board.tasks.get? idx with
        | some item =>
          lines := lines.push (taskRow innerWidth item (idx == s.board.selected))
        | none =>
          lines := lines.push (boxRow innerWidth "")
    return lines

/-- Lay the session out as styled lines sized to the full terminal `(rows, cols)`. -/
def lines (s : Session) : Array Line :=
  Id.run do
    let rows := s.viewport.rows
    let cols := s.viewport.cols
    if rows == 0 || cols == 0 then
      return #[]
    if cols == 1 then
      return Array.replicate rows [border "│"]
    let innerWidth := cols - 2
    let prompt? := s.dialogue.prompt?
    let mut out : Array Line := #[]
    -- Top border with title
    let topLine : Line :=
      if innerWidth == 0 then [border "┌┐"]
      else
        let titleText := truncate " LeanJournal · Lean 4 TUI " (innerWidth - 1)
        let rem := (innerWidth - 1) - titleText.length
        [border "┌─", { text := titleText, style := { fg := some .brightWhite, bold := true } },
          border (repeatStr "─" rem ++ "┐")]
    out := out.push topLine
    -- Summary bar
    let summary :=
      s!" Tasks: {s.board.tasks.doneCount}/{s.board.tasks.size} done  |  Keymap: {s.keymap.label}  |  Mode: {modeBadge s.dialogue}  |  {cols}x{rows}"
    out := out.push (boxRow innerWidth summary mutedStyle)
    out := out.push (separator innerWidth)
    -- Main body: either the help overlay or the visible task window
    out := out ++ bodyLines s innerWidth (s.viewport.taskSlots prompt?.isSome)
    -- Prompt area while adding/editing a task or typing a command
    if let some prompt := prompt? then
      out := out.push (separator innerWidth)
      out := out.push (boxRow innerWidth (promptText s.keymap prompt) (promptStyle prompt.purpose))
    -- Status line, help bar, bottom border
    out := out.push (separator innerWidth)
    out := out.push (boxRow innerWidth s!" Status: {s.status}" { fg := some .green })
    out := out.push (boxRow innerWidth (helpBarFor s.dialogue) mutedStyle)
    out := out.push [border ("└" ++ repeatStr "─" innerWidth ++ "┘")]
    if out.size > rows then
      if rows == 1 then
        return #[out[0]!]
      else
        return (out.extract 0 (rows - 1)).push out.back!
    return out

/-- The whole screen for a session. -/
def frame (s : Session) : Frame :=
  { lines := lines s, rows := s.viewport.rows }

end JournalPresentation.View
