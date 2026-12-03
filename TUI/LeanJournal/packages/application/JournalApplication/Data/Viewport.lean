namespace JournalApplication

/-- Data: terminal dimensions in character cells. -/
structure Viewport where
  rows : Nat := 24
  cols : Nat := 80
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Rows left for the outline once borders, summary, status and help bar (and the command
prompt, when one is open at the bottom) are drawn. -/
def Viewport.bodySlots (v : Viewport) (bottomPrompt : Bool) : Nat :=
  let chromeRows := if bottomPrompt then 9 else 7
  v.rows - min v.rows chromeRows

end JournalApplication
