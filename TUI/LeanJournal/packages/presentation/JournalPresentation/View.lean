import JournalApplication.Machine.Session
import JournalPresentation.Frame
import JournalPresentation.Layout
import JournalPresentation.Theme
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

/-- Cells of the key column of the reference. -/
private def helpKeyWidth : Nat :=
  18

/-- Build the key reference rows of a keymap in a language. -/
private def buildHelpRows (language : Language) (keymap : Keymap) : Array (List Span) :=
  let title : List Span :=
    [{ text := s!"  {Wording.helpTitle language keymap}", style := editStyle }]
  let sectionRows (sec : Wording.HelpSection) : List (List Span) :=
    [] ::
      [{ text := s!"  {sec.title}", style := { fg := some .cyan, bold := true } }] ::
      sec.bindings.map fun (keys, action) =>
        [{ text := "    " ++ fitWidth keys helpKeyWidth, style := { fg := some .brightWhite } },
          { text := " " ++ action, style := { fg := some .white } }]
  (title :: (Wording.helpSections language keymap).flatMap sectionRows).toArray

private def englishHelixHelpRows : Array (List Span) :=
  buildHelpRows .english .helix

private def englishEmacsHelpRows : Array (List Span) :=
  buildHelpRows .english .emacs

private def koreanHelixHelpRows : Array (List Span) :=
  buildHelpRows .korean .helix

private def koreanEmacsHelpRows : Array (List Span) :=
  buildHelpRows .korean .emacs

/-- The key reference of a keymap in a language: each is computed once. -/
private def helpRowsFor : Language → Keymap → Array (List Span)
  | .english, .helix => englishHelixHelpRows
  | .english, .emacs => englishEmacsHelpRows
  | .korean, .helix => koreanHelixHelpRows
  | .korean, .emacs => koreanEmacsHelpRows

/-- Rows of a keymap's reference; the same in every language. -/
def helpRowCount (language : Language) (keymap : Keymap) : Nat :=
  (helpRowsFor language keymap).size

/-- How long each keymap's reference is, for the session to scroll it by. -/
def helpExtent : HelpExtent :=
  { helix := helpRowCount .english .helix, emacs := helpRowCount .english .emacs }

private def language (s : Session) : Language :=
  s.preferences.language

private def emptyHintFor (s : Session) : String :=
  s!"  {Wording.emptyHint (language s) s.keymap}"

private def helpBarFor (s : Session) : String :=
  let bar : Wording.Bar :=
    if let some scroll := s.helpScroll? then
      let total := s.helpExtent.rows s.keymap
      let last := min total (scroll + s.browseSlots)
      .help (if s.helpScrollLimit == 0 then "" else s!" ({scroll + 1}-{last}/{total})")
    else
      match s.dialogue.prompt?.map Prompt.isInline, s.lens with
      | some false, _ => .command s.keymap
      | some true, _ => .editing s.keymap
      | none, .results _ => .results
      | none, .outline => .outline s.keymap
  s!" {Wording.bar (language s) bar}"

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
    let resolve : Resolver := fun id => (library.refText? id).map (Wording.refText (language s))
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
private def dayHeader (language : Language) (date : Date) (dirty : Bool) : Row :=
  let modified := if dirty then " [+]" else ""
  ([{ text := s!" {Wording.day language date}{modified}",
      style := { fg := some .brightWhite, bold := true } }],
    {})

/-- The journal feed from `date`, the day on the board, downwards: each day under its
header, older days following. Only as many days as it takes to fill the screen are laid out. -/
private def feedRows (s : Session) (date : Date) (innerWidth slots : Nat) : Array Row :=
  Id.run do
    let editing := s.dialogue.prompt?.filter Prompt.isInline
    let library := s.library
    let resolve : Resolver := fun id => (library.refText? id).map (Wording.refText (language s))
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
      rows := rows.push (dayHeader (language s) day doc.dirty)
      if page.blocks.isEmpty then
        let hint := if onBoard then emptyHintFor s else s!"  {Wording.noBlocks (language s)}"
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

private def resultRows (language : Language) (results : Results) (slots : Nat) : Array Row :=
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
            ([{ text := s!"  {Wording.listing language results.listing} ({results.hits.size})",
                style := editStyle }],
              {})
      else
        let hitIdx := rowIdx - 1
        if let some hit := results.hits[hitIdx]? then
          let row : Row := ([{ text := "  " ++ sanitize (Wording.hit language hit) }], {})
          rows := rows.push (if hitIdx == results.selected then highlight row else row)
    return rows

/-- The rows between the summary bar and the prompt/status area, each fitted to
`innerWidth` cells (without the box borders). -/
private def bodyRows (s : Session) (innerWidth slots : Nat) : Array (List Span) :=
  let rows : Array Row :=
    if let some scroll := s.helpScroll? then
      ((helpRowsFor (language s) s.keymap).extract scroll (scroll + slots)).map fun spans =>
        (spans, {})
    else
      match s.lens with
      | .results results => resultRows (language s) results slots
      | .outline =>
        if let some date := s.feedDate? then feedRows s date innerWidth slots
        else
          if s.board.page.blocks.isEmpty then
            #[([{ text := emptyHintFor s, style := mutedStyle }], {})]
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
  s.calendar == .shown && !s.dialogue.isHelp && innerWidth ≥ 70 &&
    s.viewport.bodySlots .bar ≥ calendarHeight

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
  let title := Wording.month (language s) shown
  let lead := (calendarWidth - min calendarWidth (displayWidth title)) / 2
  let header : List (List Span) :=
    [[{ text := repeatStr " " lead },
        { text := title, style := { fg := some .brightWhite, bold := true } }],
      [{ text := Wording.weekdays (language s), style := borderStyle }]]
  let weeks : List (List Span) :=
    (Date.monthWeeks shown.year shown.month).map fun week =>
      week.foldr (fun day acc => gap :: cell day :: acc) []
  ((header ++ weeks).map fun spans => fitSpans spans calendarWidth).toArray

private def summary (s : Session) : String :=
  let doc := s.library.get s.current
  let name := Wording.heading (language s) s.journals s.current
  let modified := if doc.dirty then " [+]" else ""
  let counts := Wording.counts (language s) doc.page.size doc.page.openCount s.library.dirtyCount
  s!" {name}{modified}  |  {counts}  |  {s.keymap.label} · {modeBadge s}"

private def commandLine (s : Session) (prompt : Prompt) (innerWidth : Nat) : Line :=
  let style : Style := { fg := some .magenta, bold := true }
  let label :=
    match s.keymap with
    | .helix => " :"
    | .emacs => " M-x "
  boxLine innerWidth
    ({ text := label, style := style } :: draftSpans prompt.draft (innerWidth - label.length) style)

/-- Lay the session out as styled lines sized to the full terminal `(rows, cols)`, in the
colours the view is designed in. -/
private def layout (s : Session) : Array Line :=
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
    let slots := s.viewport.bodySlots (if command?.isSome then .prompt else .bar)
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
        (boxRow innerWidth
          s!" {Wording.statusLabel (language s)}{sanitize (Wording.notice (language s) s.keymap s.notice)}"
          { fg := some .green })
    out := out.push (boxRow innerWidth (helpBarFor s) mutedStyle)
    out := out.push [border ("└" ++ repeatStr "─" innerWidth ++ "┘")]
    if out.size > rows then
      if rows == 1 then
        return #[out[0]!]
      else
        return (out.extract 0 (rows - 1)).push out.back!
    return out

/-- The session as styled lines sized to the full terminal `(rows, cols)`, in the language
and the theme the user chose. -/
def lines (s : Session) : Array Line :=
  Theming.paint s.preferences.theme (layout s)

/-- The whole screen for a session. -/
def frame (s : Session) : Frame :=
  { lines := lines s, rows := s.viewport.rows }

end JournalPresentation.View
