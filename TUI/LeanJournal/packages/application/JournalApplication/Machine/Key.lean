import JournalApplication.Data.Viewport

namespace JournalApplication

/-- A decoded key press, independent of how the terminal encodes it. -/
inductive Key where
  | up
  | down
  | left
  | right
  | altUp
  | altDown
  | home
  | endKey
  | pageUp
  | pageDown
  | delete
  | enter
  | esc
  | backspace
  | altBackspace
  | tab
  | char (c : Char)
  | ctrl (c : Char)
  | alt (c : Char)
  | unknown
  deriving Repr, BEq, DecidableEq

/-- Input alphabet of the application state machine. -/
inductive Event where
  | key (key : Key)
  | resized (viewport : Viewport)
  | inputClosed
  deriving Repr, BEq, DecidableEq

end JournalApplication
