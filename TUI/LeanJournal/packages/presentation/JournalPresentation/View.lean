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

/-- A separator of the box split into a `left` and a `right` column: `joint` is drawn where
the column divider meets it. Without a right column it is a plain separator. -/
private def splitSeparator (left right : Nat) (joint : String) : Line :=
  if right == 0 then separator left
  else [border ("├" ++ repeatStr "─" left ++ joint ++ repeatStr "─" right ++ "┤")]

private def modeBadge (s : Session) : String :=
  match s.lens, s.dialogue with
  | _, .helix (.help _) | _, .emacs (.help _) => "HELP"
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
does not fit into `avail` cells, its beginning is cut so that the cursor stays in view.
Reads directly from `draft.beforeRev` so only the visible suffix is scanned. -/
private def draftSpans (draft : LineBuffer) (avail : Nat) (style : Style) : List Span :=
  let limit := avail - 2
  let before : List Char :=
    let rec fitCheck (chars : List Char) (used : Nat) (acc : List Char) : Option (List Char) :=
      match chars with
      | [] => some acc
      | c :: rest =>
        let next := used + charWidth c
        if next ≤ limit then fitCheck rest next (c :: acc) else none
    match fitCheck draft.beforeRev 0 [] with
    | some full => full
    | none => '…' :: (takeWidth draft.beforeRev (avail - 3)).reverse
  let (cursor, after) :=
    match draft.after with
    | [] => (" ", [])
    | c :: rest => (String.singleton c, rest)
  [{ text := sanitize (String.ofList before), style := style },
    { text := sanitize cursor, style := { style with reverse := true } },
    { text := sanitize (String.ofList after), style := style }]

/-- One topic of the key reference: a title and its bindings (keys, what they do), each
shown on a row of its own. -/
private structure HelpSection where
  title : String
  bindings : List (String × String)

private def helpSectionsFor : Keymap → List HelpSection
  | .helix =>
    [{  title := "Move"
        bindings :=
          [("j / ↓", "Next block"), ("k / ↑", "Previous block"), ("gg / Home", "First block"),
            ("ge / End", "Last block"), ("C-d / PgDn", "Half a page down"),
            ("C-u / PgUp", "Half a page up"), ("C-f", "A page down"), ("C-b", "A page up")] },
      { title := "Write"
        bindings :=
          [("o", "New block below"), ("O", "New block above"),
            ("a", "Edit the block (append at the end)"),
            ("i", "Edit the block (insert at the start)"),
            ("c", "Edit the block (change: start from empty)")] },
      { title := "While editing"
        bindings :=
          [("Enter", "Save and start the next block"), ("Esc", "Save and finish"),
            ("C-c", "Cancel"), ("Tab", "Indent the block"), ("S-Tab", "Outdent the block"),
            ("C-w", "Kill the word before the cursor"), ("C-u", "Kill to the start of the line"),
            ("C-k", "Kill to the end of the line"),
            ("C-r", "Paste killed text or a copied ((ref))")] },
      { title := "Structure"
        bindings :=
          [("Tab / >", "Indent the subtree"), ("S-Tab / <", "Outdent the subtree"),
            ("z", "Fold / unfold"), ("Alt+k / Alt+↑", "Move the subtree up"),
            ("Alt+j / Alt+↓", "Move the subtree down"),
            ("x / t", "Cycle TODO → DOING → DONE → none")] },
      { title := "Cut, copy, undo"
        bindings :=
          [("d", "Delete (and yank)"), ("Alt+d", "Delete without yanking"), ("y", "Yank"),
            ("p", "Paste below"), ("P", "Paste above"), ("u", "Undo"), ("U", "Redo")] },
      { title := "Links"
        bindings :=
          [("Enter / gd", "Follow [[link]], #tag or ((block ref))"), ("C-o", "Go back"),
            ("Y", "Copy a ((ref)) to this block"), ("gR", "References to this block"),
            ("gr / SPC b", "Backlinks to this page")] },
      { title := "Pages and journal"
        bindings :=
          [("[", "Previous day"), ("]", "Next day"), ("gt", "Today"), ("gp", "Open a page by name"),
            ("SPC p", "Page index"), ("SPC j", "Journal feed"),
            ("SPC c", "Show / hide the calendar")] },
      { title := "Search and tasks"
        bindings :=
          [("/ or SPC f", "Search the graph"), ("SPC a", "Agenda (open tasks)"),
            ("SPC s", "SCHEDULED (2026-12-24, today, +3, none)"),
            ("SPC d", "DEADLINE (same dates)")] },
      { title := "Files"
        bindings :=
          [(":w / SPC w", "Save the page"), (":wa / SPC W", "Save all pages"),
            (":wq", "Save and quit"), (":q / SPC q / C-c", "Quit"),
            (":q!", "Discard changes and quit"), (":page <name>", "Open or create a page"),
            (":reload", "Re-read the files from disk")] },
      { title := "Help and keymap"
        bindings :=
          [("? / SPC h", "This help"), ("SPC k", "Switch to the Emacs keymap (:keymap emacs)"),
            (":", "Command line")] }]
  | .emacs =>
    [{  title := "Move"
        bindings :=
          [("C-n / ↓", "Next block"), ("C-p / ↑", "Previous block"), ("M-< / Home", "First block"),
            ("M-> / End", "Last block"), ("C-v / PgDn", "A page down"),
            ("M-v / PgUp", "A page up")] },
      { title := "Write"
        bindings :=
          [("C-o", "New block above"), ("C-c C-a", "New block below"),
            ("C-c C-e / M-e", "Edit the block")] },
      { title := "While editing"
        bindings :=
          [("Enter", "Save and start the next block"), ("ESC ESC", "Save and finish"),
            ("C-g", "Cancel"), ("Tab", "Indent the block"), ("S-Tab", "Outdent the block"),
            ("C-w", "Kill the word before the cursor"), ("C-u", "Kill to the start of the line"),
            ("C-k", "Kill to the end of the line"),
            ("C-y", "Paste killed text or a copied ((ref))")] },
      { title := "Structure"
        bindings :=
          [("M-→ / M-f", "Indent the subtree"), ("M-← / M-b", "Outdent the subtree"),
            ("Tab", "Fold / unfold (org-cycle)"), ("M-p / M-↑", "Move the subtree up"),
            ("M-n / M-↓", "Move the subtree down"),
            ("C-c C-t / Space", "Cycle TODO → DOING → DONE → none")] },
      { title := "Cut, copy, undo"
        bindings :=
          [("C-k", "Kill the subtree"), ("M-w", "Copy the subtree"), ("C-y", "Yank below"),
            ("C-/ or C-x u", "Undo"), ("M-x redo", "Redo")] },
      { title := "Links"
        bindings :=
          [("Enter / C-c C-o", "Follow [[link]], #tag or ((block ref))"), ("M-,", "Go back"),
            ("C-c l", "Copy a ((ref)) to this block"), ("C-c r", "References to this block"),
            ("C-c b", "Backlinks to this page")] },
      { title := "Pages and journal"
        bindings :=
          [("C-c C-p", "Previous day"), ("C-c C-n", "Next day"), ("C-c j", "Today"),
            ("C-x C-f", "Open a page by name"), ("C-x b", "Page index"), ("C-c f", "Journal feed"),
            ("C-c c", "Show / hide the calendar")] },
      { title := "Search and tasks"
        bindings :=
          [("C-s", "Search the graph"), ("C-c a", "Agenda (open tasks)"),
            ("C-c C-s", "SCHEDULED (2026-12-24, today, +3, none)"),
            ("C-c C-d", "DEADLINE (same dates)")] },
      { title := "Files"
        bindings :=
          [("C-x C-s", "Save the page"), ("C-x s", "Save all pages"), ("C-x C-c", "Quit"),
            ("M-x quit!", "Discard changes and quit"),
            ("M-x reload", "Re-read the files from disk")] },
      { title := "Help and keymap"
        bindings :=
          [("C-h / C-c ?", "This help"), ("C-c m", "Switch to the Helix keymap (M-x helix-mode)"),
            ("M-x", "Command line")] }]

/-- Cells of the key column of the reference. -/
private def helpKeyWidth : Nat :=
  18

/-- Build the key reference rows of a keymap once. -/
private def buildHelpRows (keymap : Keymap) : Array (List Span) :=
  let title : List Span :=
    [{ text := s!"  {keymap.label} keymap (Tab: show the {keymap.toggle.label} keymap)",
       style := editStyle }]
  let sectionRows (sec : HelpSection) : List (List Span) :=
    [] ::
      [{ text := s!"  {sec.title}", style := { fg := some .cyan, bold := true } }] ::
      sec.bindings.map fun (keys, action) =>
        [{ text := "    " ++ fitWidth keys helpKeyWidth, style := { fg := some .brightWhite } },
          { text := " " ++ action, style := { fg := some .white } }]
  (title :: (helpSectionsFor keymap).flatMap sectionRows).toArray

private def helixHelpRows : Array (List Span) :=
  buildHelpRows .helix

private def emacsHelpRows : Array (List Span) :=
  buildHelpRows .emacs

/-- The key reference of a keymap: precomputed once per keymap. -/
private def helpRowsFor : Keymap → Array (List Span)
  | .helix => helixHelpRows
  | .emacs => emacsHelpRows

/-- Rows of a keymap's reference; `Keymap.helpRows` has to agree with it. -/
def helpRowCount (keymap : Keymap) : Nat :=
  (helpRowsFor keymap).size

private def emptyHintFor : Keymap → String
  | .helix => "  (Empty page — press 'o' to write the first block)"
  | .emacs => "  (Empty page — press 'C-o' to write the first block)"

private def helpBarFor (s : Session) : String :=
  if let some scroll := s.helpScroll? then
    let total := s.keymap.helpRows
    let last := min total (scroll + s.browseSlots)
    let position := if s.helpScrollLimit == 0 then "" else s!" ({scroll + 1}-{last}/{total})"
    s!" j/k ↑/↓ C-d/C-u g/G: Scroll{position}  Tab: Other keymap  Esc/q/?: Close"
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
  let indent := repeatStr "  " (min (block.level - 1) (innerWidth / 2))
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

/-- The visible blocks of `page` that can reach a screen of `slots` rows showing the block
`selected`. Stops scanning once `slots` visible blocks past `selected` have been collected,
avoiding a full-page visibility walk on large pages. -/
private def nearby (page : Page) (selected slots : Nat) : Array Nat :=
  let blocks := page.blocks
  -- The usual case reads only the blocks around the selection, wherever it is on the page.
  if page.isShown selected then page.shownBefore selected slots ++ page.shownFrom selected slots
  else
    Id.run do
      let mut visible : Array Nat := #[]
      let mut hideBelow : Option Nat := none
      let mut selectedPos : Option Nat := none
      let mut afterCount := 0
      for h : idx in [0:blocks.size] do
        let block := blocks[idx]
        let hidden :=
          match hideBelow with
          | some level => block.level > level
          | none => false
        if !hidden then
          if idx == selected then
            selectedPos := some visible.size
          else if selectedPos.isSome then
            afterCount := afterCount + 1
          visible := visible.push idx
          hideBelow := if block.collapsed then some block.level else none
          if afterCount ≥ slots then
            break
      let pos := selectedPos.getD 0
      return visible.extract (pos - slots) visible.size

/-- Up to `limit` leading visible block indices of `page`, stopping early. -/
private def visibleTake (page : Page) (limit : Nat) : Array Nat :=
  let blocks := page.blocks
  Id.run do
    let mut out : Array Nat := #[]
    let mut hideBelow : Option Nat := none
    for h : idx in [0:blocks.size] do
      if out.size ≥ limit then
        break
      let block := blocks[idx]
      let hidden :=
        match hideBelow with
        | some level => block.level > level
        | none => false
      if !hidden then
        out := out.push idx
        hideBelow := if block.collapsed then some block.level else none
    return out

private def outlineRows (s : Session) (innerWidth slots : Nat) : Array Row :=
  Id.run do
    let page := s.board.page
    let editing := s.dialogue.prompt?.filter Prompt.isInline
    let library := s.library
    let resolve : Resolver := fun id => (library.refText? id).map Wording.refText
    let mut rows : Array Row := #[]
    let mut focusStart := 0
    let mut focusEnd := 0
    let mut focused := false
    for idx in nearby page s.board.selected slots do
      -- Past the selected block, rows beyond a full screen below it are never shown.
      if focused && rows.size ≥ focusEnd + slots then
        break
      if let some block := page.get? idx then
        let selected := idx == s.board.selected
        if selected then
          focusStart := rows.size
        for row in blockRows resolve page idx block selected editing innerWidth do
          rows := rows.push row
        if selected then
          focusEnd := rows.size
          focused := true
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
    let library := s.library
    let resolve : Resolver := fun id => (library.refText? id).map Wording.refText
    let mut rows : Array Row := #[]
    let mut focusStart := 0
    let mut focusEnd := 0
    let mut focused := false
    let days := Inquiry.journalDays library (s.today :: [date])
    for day in days do
      if day.toNat > date.toNat then
        continue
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
      let shown :=
        if onBoard then nearby page s.board.selected slots
        else visibleTake page (focusEnd + slots - rows.size)
      for idx in shown do
        -- Rows beyond a full screen below the selected block are never shown.
        if (focused || !onBoard) && rows.size ≥ focusEnd + slots then
          break
        if let some block := page.get? idx then
          let selected := onBoard && idx == s.board.selected
          if selected then
            focusStart := rows.size
          for row in
            blockRows resolve page idx block selected (if onBoard then editing else none)
              innerWidth do
            rows := rows.push row
          if selected then
            focusEnd := rows.size
            focused := true
    return window rows focusStart focusEnd slots

private def resultRows (results : Results) (slots : Nat) : Array Row :=
  let totalRows := results.hits.size + 1
  let focusStart := results.selected + 1
  let focusEnd := results.selected + 2
  let start := min focusStart (if focusEnd > slots then focusEnd - slots else 0)
  let stop := min totalRows (start + slots)
  Id.run do
    let mut rows : Array Row := Array.mkEmpty (stop - start)
    for rowIdx in [start:stop] do
      if rowIdx == 0 then
        rows :=
          rows.push
            ([{ text := s!"  {Wording.listing results.listing} ({results.hits.size})",
                style := editStyle }],
              {})
      else
        let hitIdx := rowIdx - 1
        if let some hit := results.hits[hitIdx]? then
          let row : Row := ([{ text := "  " ++ sanitize (Wording.hit hit) }], {})
          rows := rows.push (if hitIdx == results.selected then highlight row else row)
    return rows

/-- The rows between the summary bar and the prompt/status area, each fitted to
`innerWidth` cells (without the box borders). -/
private def bodyRows (s : Session) (innerWidth slots : Nat) : Array (List Span) :=
  let rows : Array Row :=
    if let some scroll := s.helpScroll? then
      ((helpRowsFor s.keymap).extract scroll (scroll + slots)).map fun spans => (spans, {})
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
    | some (spans, pad) => fitSpans spans innerWidth pad
    | none => fitSpans [] innerWidth

/-! ### The calendar -/

/-- Cells of the calendar column: seven two-digit days, a space between them and one on
each side. -/
private def calendarWidth : Nat :=
  22

/-- Rows the calendar needs: month, weekdays and up to six weeks. -/
private def calendarHeight : Nat :=
  8

/-- Whether the calendar is drawn: it is switched on, the help overlay is closed, and the
terminal leaves room for it beside a usable outline. The height is judged without the
command prompt, so that opening the prompt does not make the calendar come and go. -/
private def showsCalendar (s : Session) (innerWidth : Nat) : Bool :=
  s.calendar && !s.dialogue.isHelp && innerWidth ≥ 70 && s.viewport.bodySlots false ≥ calendarHeight

/-- The month of the day on the board (today's, on a named page). Days with a journal are
bright and bold (yellow while unsaved), days without one are dim; today is underlined and
the day on the board is drawn in reverse. -/
private def calendarRows (s : Session) : Array (List Span) :=
  let shown := s.calendarDay
  let library := s.library
  let gap : Span := { text := " " }
  let cell : Option Date → Span
    | none => { text := "  " }
    | some day =>
      let base : Style :=
        match library.find? (.journal day) with
        | some doc =>
          if doc.dirty then { fg := some .yellow, bold := true }
          else if doc.isPresent then { fg := some .brightWhite, bold := true } else mutedStyle
        | none => mutedStyle
      { text := if day.day < 10 then s!" {day.day}" else toString day.day
        style :=
          { base with
            underline := day == s.today
            reverse := s.current.isJournal && day == shown } }
  let title := s!"{shown.monthName} {shown.year}"
  let lead := (calendarWidth - min calendarWidth title.length) / 2
  let header : List (List Span) :=
    [[{ text := repeatStr " " lead },
        { text := title, style := { fg := some .brightWhite, bold := true } }],
      [{ text := " Su Mo Tu We Th Fr Sa", style := borderStyle }]]
  let weeks : List (List Span) :=
    (Date.monthWeeks shown.year shown.month).map fun week =>
      week.foldr (fun day acc => gap :: cell day :: acc) []
  ((header ++ weeks).map fun spans => fitSpans spans calendarWidth).toArray

private def summary (s : Session) : String :=
  let doc := s.library.get s.current
  let name :=
    match s.current with
    | .journal date =>
      let label := if s.feed then "Journal feed" else "Journal"
      s!"{label}: {date.title} ({date.weekdayName})"
    | .named name => s!"Page: {name}"
  let modified := if doc.dirty then " [+]" else ""
  let unsaved := s.library.dirtyCount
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
  let s := s.sync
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
    -- Main body: the help overlay, a result list, or the visible part of the outline,
    -- with the calendar in a column of its own on the right when there is room
    let slots := s.viewport.bodySlots command?.isSome
    let sideWidth := if showsCalendar s innerWidth then calendarWidth else 0
    let mainWidth := if sideWidth == 0 then innerWidth else innerWidth - sideWidth - 1
    out := out.push (splitSeparator mainWidth sideWidth "┬")
    let calendar := if sideWidth == 0 then #[] else calendarRows s
    out :=
      out ++
        (bodyRows s mainWidth slots).mapIdx fun offset spans =>
          let side : List Span :=
            if sideWidth == 0 then []
            else border "│" :: (calendar[offset]?).getD (fitSpans [] sideWidth)
          [border "│"] ++ spans ++ side ++ [border "│"]
    -- Command line while typing a `:` / `M-x` command
    if let some prompt := command? then
      out := out.push (splitSeparator mainWidth sideWidth "┴")
      out := out.push (commandLine s prompt innerWidth)
      out := out.push (separator innerWidth)
    else
      out := out.push (splitSeparator mainWidth sideWidth "┴")
    -- Status line, help bar, bottom border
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
