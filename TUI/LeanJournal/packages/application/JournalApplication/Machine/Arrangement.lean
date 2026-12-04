/-! How the screen is arranged: choices the user toggles, as states rather than flags. -/

namespace JournalApplication

/-- How journals are laid out on the board. -/
inductive JournalLayout where
  /-- The days stacked newest first, the cursor crossing from one day into the next. -/
  | feed
  /-- One day at a time. -/
  | single
  deriving Repr, BEq, DecidableEq

/-- Whether the month calendar is beside the outline. -/
inductive CalendarPane where
  | shown
  | hidden
  deriving Repr, BEq, DecidableEq

def CalendarPane.toggle : CalendarPane → CalendarPane
  | .shown => .hidden
  | .hidden => .shown

end JournalApplication
