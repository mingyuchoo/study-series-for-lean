import JournalApplication.Machine.Session
import JournalPresentation.Frame
import JournalPresentation.Layout
import JournalPresentation.Wording

/-! The view: a pure function from application state to a `Frame`. -/

namespace JournalPresentation.View

open JournalApplication JournalDomain

private def borderStyle : Style :=
  { fg := some .cyan }

private def mutedStyle : Style :=
  { fg := some .brightBlack }

private def editStyle : Style :=
  { fg := some .yellow, bold := true }

private def border (text : String) : Span :=
  { text := text, style := borderStyle }

/-- One row inside the box: styled spans clipped and padded to the inner width. -/
private def boxLine (innerWidth : Nat) (spans : List Span) (pad : Style := {}) : Line :=
  [border "│"] ++ fitSpans spans innerWidth pad ++ [border "│"]

private def boxRow (innerWidth : Nat) (content : String) (style : Style := {}) : Line :=
  boxLine innerWidth [{ text := content, style := style }] style

private def separator (innerWidth : Nat) : Line :=
  [border ("├" ++ repeatStr "─" innerWidth ++ "┤")]

private def modeBadge (s : Session) : String :=
  match s.lens, s.dialogue with
  | _, .helix .help | _, .emacs .help => "HELP"
  | _, .helix (.prompt { purpose := .command, .. }) => "CMD (:)"
  | _, .helix (.prompt { purpose := .block _ _, .. }) => "INS"
  | _, .emacs (.minibuffer { purpose := .command, .. } _) => "M-x"
  | _, .emacs (.minibuffer { purpose := .block _ _, .. } .esc) => "EDIT (ESC-)"
  | _, .emacs (.minibuffer { purpose := .block _ _, .. } .idle) => "EDIT"
  | _, .helix (.normal .goto) => "GOTO (g-)"
  | _, .helix (.normal .space) => "SPACE"
  | _, .emacs (.list .ctrlX) => "C-x-"
  | _, .emacs (.list .ctrlC) => "C-c-"
  | _, .emacs (.list .esc) => "ESC-"
  | .results _, _ => "RESULTS"
  | .outline, .helix (.normal .idle) => "NOR"
  | .outline, .emacs (.list .idle) => "OUTLINE"

/-- The draft with its cursor shown in reverse video. When the text before the cursor
does not fit into `avail` cells, its beginning is cut so that the cursor stays in view. -/
private def draftSpans (draft : LineBuffer) (avail : Nat) (style : Style) : List Span :=
  let before :=
    if displayWidth (String.ofList draft.before) + 2 ≤ avail then draft.before
    else '…' :: takeWidthEnd draft.before (avail - 3)
  let (cursor, after) :=
    match draft.after with
    | [] => (" ", [])
    | c :: rest => (String.singleton c, rest)
  [{ text := sanitize (String.ofList before), style := style },
    { text := sanitize cursor, style := { style with reverse := true } },
    { text := sanitize (String.ofList after), style := style }]

private def helpLinesFor : Keymap → Array String
  | .helix =>
    #["  Helix keymap (Tab: show the Emacs keymap)",
      "  ──────────────────────────────────────────────────────────────────────",
      "  j/k ↑/↓  gg/ge  C-d/C-u   Move / first / last block / half page",
      "  o / O    a / i / c        New block below / above; edit (append/insert/change)",
      "  while editing             Enter: save & next  Esc: done  C-c: cancel  Tab: indent",
      "  Tab or >   S-Tab or <     Indent / outdent the subtree        z: fold",
      "  x or t                    Cycle TODO → DOING → DONE → none",
      "  d / Alt+d   y   p / P     Delete (yank) / delete; yank; paste below / above",
      "  Alt+k / Alt+j   u / U     Move subtree up / down; undo / redo",
      "  Enter or gd     C-o       Follow [[link]], #tag or ((block ref)); go back",
      "  [ / ]  gt  gp  SPC j      Previous / next day; today; open page; journal feed",
      "  /   gr   SPC a   SPC p    Search; backlinks; agenda (open tasks); page index",
      "  Y / gR                    Copy ((ref)) (paste: C-r); refs to this block",
      "  SPC s / SPC d             SCHEDULED / DEADLINE (2026-12-24, today, +3, none)",
      "  :w :wa :wq :q :q!         Save page / all; save & quit; quit; discard & quit",
      "  :page <name>  :reload     Open or create a page; re-read files from disk",
      "  SPC k  :keymap emacs      Switch keymap"]
  | .emacs =>
    #["  Emacs keymap (Tab: show the Helix keymap)",
      "  ──────────────────────────────────────────────────────────────────────",
      "  C-n/C-p ↑/↓  M-</M->  C-v/M-v  Move / first / last block / page",
      "  C-o / C-c C-a   C-c C-e   New block above / below; edit block",
      "  while editing             Enter: save & next  ESC ESC: done  C-g: cancel  Tab: indent",
      "  M-→ / M-←   Tab           Indent / outdent the subtree; fold (org-cycle)",
      "  C-c C-t or Space          Cycle TODO → DOING → DONE → none (org-todo)",
      "  C-k   M-w   C-y           Kill subtree; copy; yank below",
      "  M-p / M-n   C-/ or C-x u  Move subtree up / down; undo  (M-x redo)",
      "  Enter or C-c C-o   M-,    Follow [[link]], #tag or ((block ref)); go back",
      "  C-c C-p/C-n  C-c j  C-c f Previous / next day; today; journal feed",
      "  C-s   C-c b   C-c a       Search the graph; backlinks; agenda",
      "  C-x C-f   C-x b           Open page by name; page index",
      "  C-c C-s / C-c C-d         SCHEDULED / DEADLINE (2026-12-24, today, +3, none)",
      "  C-c l / C-c r             Copy ((ref)) (paste: C-y); refs to this block",
      "  C-x C-s / C-x s  C-x C-c  Save page / all; quit (M-x quit!, M-x reload)",
      "  C-c m  M-x helix-mode     Switch keymap"]

private def emptyHintFor : Keymap → String
  | .helix => "  (Empty page — press 'o' to write the first block)"
  | .emacs => "  (Empty page — press 'C-o' to write the first block)"

private def helpBarFor (s : Session) : String :=
  if s.dialogue.isHelp then " Esc/C-g/q/?: Close Help  |  Tab: Show the other keymap"
  else
    match s.dialogue.prompt?.map Prompt.isInline, s.dialogue.keymap, s.lens with
    | some false, .helix, _ =>
      " :w  :wq  :q  :page <name>  :search <text>  :agenda  :help  (Enter/Esc)"
    | some false, .emacs, _ =>
      " M-x save | quit | page <name> | search <text> | agenda | help (C-g)"
    | some true, .helix, _ =>
      " Enter:Save+Next Esc:Done C-c:Cancel Tab/S-Tab:Indent C-w/C-u/C-k:Kill"
    | some true, .emacs, _ =>
      " Enter:Save+Next ESC ESC:Done C-g:Cancel Tab:Indent C-k/C-y:Kill/Yank"
    | none, _, .results _ => " ↑/↓ j/k C-n/C-p: Move   Enter: Open   q/Esc/C-g: Close"
    | none, .helix, .outline =>
      " j/k o:New a:Edit x:TODO Tab:Indent z:Fold /:Search [ ]:Day :w Save ?:Help"
    | none, .emacs, .outline =>
      " C-n/p C-o:New C-c C-e:Edit C-c C-t:TODO C-s:Search C-x C-s:Save C-h:Help"

private def markerStyle : Marker → Style
  | .todo | .later => { fg := some .yellow, bold := true }
  | .doing | .now => { fg := some .magenta, bold := true }
  | .waiting => { fg := some .blue, bold := true }
  | .done => { fg := some .green, dim := true }
  | .canceled => { fg := some .brightBlack }

/-- Bullet glyphs by heading level, cycling as `org-bullets` does. -/
private def levelBullet (level : Nat) : String :=
  match (level - 1) % 4 with
  | 0 => "◉"
  | 1 => "○"
  | 2 => "✸"
  | _ => "✿"

private def levelColor (level : Nat) : Color :=
  match (level - 1) % 4 with
  | 0 => .brightBlue
  | 1 => .magenta
  | 2 => .cyan
  | _ => .green

private def toneStyle : Tone → Style
  | .plain => {}
  | .code => { fg := some .green }
  | .verbatim => { fg := some .yellow }
  | .pageRef => { fg := some .cyan, underline := true }
  | .blockRef => { fg := some .cyan, italic := true, underline := true }
  | .link => { fg := some .brightBlue, underline := true }
  | .timestamp => { fg := some .magenta }
  | .priority => { fg := some .red, bold := true }
  | .tag => { fg := some .brightBlack, italic := true }
  | .keyword => { fg := some .brightBlack, bold := true }
  | .bullet => { fg := some .cyan }
  | .checkOpen => { fg := some .yellow, bold := true }
  | .checkDone => { fg := some .green }
  | .rule | .aux => { fg := some .brightBlack }

/-- Table borders drawn with box characters: `|---+---|` becomes `├───┼───┤`. -/
private def ruleText (text : String) : String :=
  let chars := text.toList
  let last := chars.length - 1
  String.ofList
    (chars.mapIdx fun idx c =>
      match c with
      | '|' =>
        if chars.length == 1 then '│'
        else if idx == 0 then '├' else if idx == last then '┤' else '┼'
      | '+' => '┼'
      | '-' => '─'
      | other => other)

/-- The glyphs a run is shown with. -/
private def toneText (run : Inline) : String :=
  match run.tone with
  | .bullet => if ["-", "+", "*"].contains run.text then "•" else run.text
  | .rule => ruleText run.text
  | _ => sanitize run.text

/-- Looks up what a block reference is shown as, by the id it names. -/
private abbrev Resolver :=
  String → Option String

/-- A block reference shows the text of the block it names; one that names no block of
the graph is shown as written, muted. Other runs are left alone. -/
private def resolveRun (resolve : Resolver) (run : Inline) : Inline :=
  if run.tone == .blockRef then
    match resolve run.text with
    | some text => { run with text := text }
    | none =>
      { run with
        text := s!"(({run.text}))", tone := .aux }
  else run

/-- An inline run drawn on top of `base`. -/
private def inlineSpan (base : Style) (run : Inline) : Span :=
  let tone := toneStyle run.tone
  { text := toneText run,
    style :=
      { base with
        fg := tone.fg <|> base.fg
        bold := base.bold || tone.bold || run.bold
        italic := base.italic || tone.italic || run.italic
        underline := base.underline || tone.underline || run.underline
        strike := base.strike || run.strike } }

/-- Heading text with Org markup applied. A finished heading stays muted throughout. -/
private def titleSpans (resolve : Resolver) (text : String) (base : Style) (muted : Bool) :
    List Span :=
  (Markup.title text).map fun run =>
    let span := inlineSpan base (resolveRun resolve run)
    if muted then { span with style := { span.style with fg := base.fg } } else span

/-- One body line with Org markup applied; quoted lines get a bar in the margin. -/
private def bodySpans (resolve : Resolver) (line : BodyLine) : List Span :=
  let margin : List Span :=
    if line.role == .quote then [{ text := "┃ ", style := mutedStyle }] else []
  margin ++ line.spans.map fun run => inlineSpan {} (resolveRun resolve run)

/-- A row of the main area before it is boxed: its spans and the style of its padding. -/
private abbrev Row :=
  List Span × Style

private def highlight (row : Row) : Row :=
  (row.1.map fun span => { span with style := { span.style with reverse := true } },
    { reverse := true })

/-- Rows for one block: the heading (or the draft, while it is being edited) followed by
its visible body lines. -/
private def blockRows (resolve : Resolver) (page : Page) (idx : Nat) (block : Block)
    (selected : Bool) (editing : Option Prompt) (innerWidth : Nat) : List Row :=
  let indent := repeatStr "  " (block.level - 1)
  let tint := levelColor block.level
  let bullet :=
    if page.hasChildren idx && block.collapsed then "▸ " else levelBullet block.level ++ " "
  let lead : Span := { text := " " ++ indent ++ bullet, style := { fg := some tint } }
  let done := block.marker == some .done || block.marker == some .canceled
  let titleStyle : Style := if done then mutedStyle else { fg := some tint }
  let head : Row :=
    match selected, editing with
    | true, some prompt =>
      (lead :: draftSpans prompt.draft (innerWidth - displayWidth lead.text) editStyle, {})
    | _, _ =>
      let marker : List Span :=
        match block.marker with
        | some m => [{ text := m.label ++ " ", style := markerStyle m }]
        | none => []
      let row : Row := (lead :: marker ++ titleSpans resolve block.title titleStyle done, {})
      if selected then highlight row else row
  let body : List Row :=
    (Markup.body block.displayBody).map fun line =>
      ({ text := " " ++ indent ++ "  " } :: bodySpans resolve line, {})
  head :: body

/-- Pick the `slots` rows to show so that the rows in `[focusStart, focusEnd)` are in view. -/
private def window (rows : Array Row) (focusStart focusEnd slots : Nat) : Array Row :=
  let start := min focusStart (if focusEnd > slots then focusEnd - slots else 0)
  rows.extract start (start + slots)

private def outlineRows (s : Session) (innerWidth slots : Nat) : Array Row :=
  Id.run do
    let page := s.board.page
    let editing := s.dialogue.prompt?.filter Prompt.isInline
    let library := s.sync.library
    let resolve : Resolver := fun id => (library.refText? id).map Wording.refText
    let mut rows : Array Row := #[]
    let mut focusStart := 0
    let mut focusEnd := 0
    for idx in page.visible do
      if let some block := page.get? idx then
        let selected := idx == s.board.selected
        if selected then
          focusStart := rows.size
        rows := rows ++ (blockRows resolve page idx block selected editing innerWidth).toArray
        if selected then
          focusEnd := rows.size
    return window rows focusStart focusEnd slots

/-- The line that opens a day of the journal feed. -/
private def dayHeader (date : Date) (dirty : Bool) : Row :=
  let modified := if dirty then " [+]" else ""
  ([{ text := s!" {date.title} ({date.weekdayName}){modified}",
      style := { fg := some .brightWhite, bold := true } }],
    {})

/-- The journal feed from `date`, the day on the board, downwards: each day under its
header, older days following. Only as many days as it takes to fill the screen are laid out. -/
private def feedRows (s : Session) (date : Date) (innerWidth slots : Nat) : Array Row :=
  Id.run do
    let editing := s.dialogue.prompt?.filter Prompt.isInline
    let library := s.sync.library
    let resolve : Resolver := fun id => (library.refText? id).map Wording.refText
    let mut rows : Array Row := #[]
    let mut focusStart := 0
    let mut focusEnd := 0
    for day in s.feedDays.filter (·.toNat ≤ date.toNat) do
      let onBoard := day.toNat == date.toNat
      if !onBoard && rows.size ≥ focusEnd + slots then
        break
      let doc := library.get (.journal day)
      let page := if onBoard then s.board.page else doc.page
      if !onBoard then
        rows := rows.push ([], {})
      rows := rows.push (dayHeader day doc.dirty)
      if page.blocks.isEmpty then
        let hint := if onBoard then emptyHintFor s.keymap else "  (No blocks)"
        rows := rows.push ([{ text := hint, style := mutedStyle }], {})
        if onBoard then
          focusEnd := rows.size
      for idx in page.visible do
        if let some block := page.get? idx then
          let selected := onBoard && idx == s.board.selected
          if selected then
            focusStart := rows.size
          rows :=
            rows ++
              (blockRows resolve page idx block selected (if onBoard then editing else none)
                  innerWidth).toArray
          if selected then
            focusEnd := rows.size
    return window rows focusStart focusEnd slots

private def resultRows (results : Results) (slots : Nat) : Array Row :=
  let header : Row :=
    ([{ text := s!"  {Wording.listing results.listing} ({results.hits.size})",
        style := editStyle }],
      {})
  let hits : Array Row :=
    results.hits.mapIdx fun idx hit =>
      let row : Row := ([{ text := "  " ++ sanitize (Wording.hit hit) }], {})
      if idx == results.selected then highlight row else row
  window (#[header] ++ hits) (results.selected + 1) (results.selected + 2) slots

/-- The rows between the summary bar and the prompt/status area. -/
private def bodyLines (s : Session) (innerWidth slots : Nat) : Array Line :=
  let rows : Array Row :=
    if s.dialogue.isHelp then
      (helpLinesFor s.keymap).mapIdx fun idx text =>
        let style : Style :=
          if idx == 0 then editStyle else if idx == 1 then borderStyle else { fg := some .white }
        ([{ text := text, style := style }], {})
    else
      match s.lens with
      | .results results => resultRows results slots
      | .outline =>
        if let some date := s.feedDate? then feedRows s date innerWidth slots
        else
          if s.board.page.blocks.isEmpty then
            #[([{ text := emptyHintFor s.keymap, style := mutedStyle }], {})]
          else outlineRows s innerWidth slots
  (Array.range slots).map fun offset =>
    match rows[offset]? with
    | some (spans, pad) => boxLine innerWidth spans pad
    | none => boxRow innerWidth ""

private def summary (s : Session) : String :=
  let doc := s.document
  let name :=
    match s.current with
    | .journal date =>
      let label := if s.feed then "Journal feed" else "Journal"
      s!"{label}: {date.title} ({date.weekdayName})"
    | .named name => s!"Page: {name}"
  let modified := if doc.dirty then " [+]" else ""
  let unsaved := s.dirtyDocs.size
  let pending := if unsaved > 0 then s!", {unsaved} unsaved" else ""
  s!" {name}{modified}  |  {doc.page.size} blocks, {doc.page.openCount} open{pending}  |  {s.keymap.label} · {modeBadge s}"

private def commandLine (s : Session) (prompt : Prompt) (innerWidth : Nat) : Line :=
  let style : Style := { fg := some .magenta, bold := true }
  let label :=
    match s.keymap with
    | .helix => " :"
    | .emacs => " M-x "
  boxLine innerWidth
    ({ text := label, style := style } :: draftSpans prompt.draft (innerWidth - label.length) style)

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
    let command? := s.dialogue.prompt?.filter fun prompt => !prompt.isInline
    let mut out : Array Line := #[]
    -- Top border with title
    let topLine : Line :=
      if innerWidth == 0 then [border "┌┐"]
      else
        let graph := if s.graph.isEmpty then "" else s!"· {sanitize s.graph} "
        let titleText := truncate s!" LeanJournal {graph}" (innerWidth - 1)
        let rem := (innerWidth - 1) - displayWidth titleText
        [border "┌─", { text := titleText, style := { fg := some .brightWhite, bold := true } },
          border (repeatStr "─" rem ++ "┐")]
    out := out.push topLine
    out := out.push (boxRow innerWidth (summary s) mutedStyle)
    out := out.push (separator innerWidth)
    -- Main body: the help overlay, a result list, or the visible part of the outline
    out := out ++ bodyLines s innerWidth (s.viewport.bodySlots command?.isSome)
    -- Command line while typing a `:` / `M-x` command
    if let some prompt := command? then
      out := out.push (separator innerWidth)
      out := out.push (commandLine s prompt innerWidth)
    -- Status line, help bar, bottom border
    out := out.push (separator innerWidth)
    out :=
      out.push
        (boxRow innerWidth s!" Status: {sanitize (Wording.notice s.keymap s.notice)}"
          { fg := some .green })
    out := out.push (boxRow innerWidth (helpBarFor s) mutedStyle)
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
