import JournalApplication.Machine.Session

/-! Transitions of the use case "edit a block in place": the block prompt and block ids. -/

namespace JournalApplication

open JournalDomain

namespace Session

/-! ### Editing a block in place -/

/-- Create an empty sibling after (or before) the selected block and start typing in it. -/
def startInsert (s : Session) (after : Bool) (notice : Notice) : Session :=
  let origin := s.board
  let grown : Session := { s with board := Outliner.insertNear after #[{}] origin }
  (grown.enter (.prompting s.keymap { purpose := .block origin .fresh })).say notice

/-- Start typing in the selected block (or in a new one if the page is empty). -/
def startEdit (s : Session) (cursorAtEnd : Bool) (clearText : Bool := false) : Session :=
  match s.board.focused? with
  | some block =>
    let text := if clearText then "" else block.headText
    (s.enter
          (.prompting s.keymap
            { purpose := .block s.board .existing
              draft := LineBuffer.ofString text cursorAtEnd })).say
      .editingBlock
  | none => s.startInsert true .newBlockBelow

/-- Indent or outdent the block being edited, without leaving the edit. -/
def nudge (s : Session) (deeper : Bool) : Session :=
  match if deeper then Outliner.indentFocused s.board else Outliner.outdentFocused s.board with
  | some board => { s with board := board }
  | none => s.say (if deeper then .cannotIndentHere else .cannotOutdentHere)

/-- Finish a block edit. A blank new block is thrown away; anything else is saved into the
outline (undoable back to `origin`). With `andContinue`, typing goes on in a new block below. -/
def finishBlock (s : Session) (origin : Board) (edit : BlockEdit) (draft : String)
    (andContinue : Bool) : Session :=
  let text := Text.trim draft
  if edit == .fresh && text.isEmpty then
    ({ s with board := origin } : Session).browse.say .editDiscarded
  else
    let changed : Board := ((Outliner.amend (·.withHead text) s.board).map (·.2)).getD s.board
    let settled : Session := { s with board := changed }
    if changed.page == origin.page then settled.browse.say .noChanges
    else
      let head := ((changed.focused?).map Block.headText).getD ""
      let report :=
        match edit with
        | .fresh => Report.added head
        | .existing => Report.updated head
      let saved := settled.browse.curate (Curation.adopt origin changed report)
      if andContinue then saved.startInsert true (.continued report) else saved

/-- Leave the prompt without saving; a block edit puts the outline back as it was. -/
def cancelPrompt (s : Session) (prompt : Prompt) (notice : Notice) : Session :=
  let restored : Session :=
    match prompt.purpose with
    | .block origin _ => { s with board := origin }
    | .command => s
  restored.browse.say notice

/-! ### Block references -/

/-- An id no block of the graph carries yet, and the seed for the next one. -/
private def freshId (library : Library) : Nat → Nat → String × Nat
  | 0, seed => Uuid.generate seed
  | fuel + 1, seed =>
    let (id, next) := Uuid.generate seed
    if (library.findBlock? id).isSome then freshId library fuel next else (id, next)

/-- Put `((id))` for the selected block into the kill ring, to be yanked into a block that
is being edited. A block without an `:id:` property is given one first (undoable). -/
def copyRef (s : Session) : Session :=
  match s.board.focused? with
  | none => s.say .noBlockSelected
  | some block =>
    let (id, tagged) :=
      match block.id? with
      | some id => (id, s)
      | none =>
        let (id, seed) := freshId s.sync.library 8 s.seed
        (id, ({ s with seed := seed } : Session).curate (Curation.identify id))
    if !Uuid.isUuid id.toList then s.say (.idNotUuid id)
    else
      ({ tagged with killRing := Register.store s!"(({id}))" tagged.killRing } : Session).say
        (.refCopied id)

end Session

end JournalApplication
