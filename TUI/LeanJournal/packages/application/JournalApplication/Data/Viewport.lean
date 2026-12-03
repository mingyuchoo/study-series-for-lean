namespace JournalApplication

/-- Data: terminal dimensions in character cells. -/
structure Viewport where
  rows : Nat := 24
  cols : Nat := 80
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Rows left for tasks once borders, summary, status and help bar (and the prompt) are drawn. -/
def Viewport.taskSlots (v : Viewport) (promptOpen : Bool) : Nat :=
  let chromeRows := if promptOpen then 9 else 7
  v.rows - min v.rows chromeRows

end JournalApplication
