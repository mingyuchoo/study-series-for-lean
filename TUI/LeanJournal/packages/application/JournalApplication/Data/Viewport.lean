namespace JournalApplication

/-- Data: terminal dimensions in character cells. -/
structure Viewport where
  rows : Nat := 24
  cols : Nat := 80
  deriving Repr, BEq, DecidableEq, Inhabited

/-- What is drawn below the outline. -/
inductive Footer where
  /-- The status line and the help bar. -/
  | bar
  /-- Those, and the command prompt open above them. -/
  | prompt
  deriving Repr, BEq, DecidableEq

/-- Rows taken by borders, summary, status and help bar, and by the footer's prompt. -/
def Footer.chromeRows : Footer → Nat
  | .bar => 7
  | .prompt => 9

/-- Rows left for the outline once everything around it is drawn. -/
def Viewport.bodySlots (v : Viewport) (footer : Footer) : Nat :=
  v.rows - min v.rows footer.chromeRows

end JournalApplication
