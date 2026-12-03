import JournalApplication.Machine.Key
import JournalApplication.Machine.Session

namespace JournalApplication

open JournalDomain

/-- What the input device reports each time it is polled. -/
inductive Signal where
  | key (key : Key)
  /-- Nothing happened within the poll interval. -/
  | idle
  /-- The terminal window changed size. -/
  | resized
  /-- The input stream ended. -/
  | closed
  deriving Repr, BEq, DecidableEq

/-- Ports: every effect the application needs from the outside world, abstracted over
the monad `m`. Infrastructure supplies an `IO` implementation; tests can supply a pure one. -/
structure Ports (m : Type → Type) where
  /-- Wait briefly for the next input signal. -/
  nextSignal : m Signal
  /-- Current terminal size. -/
  viewport : m Viewport
  /-- Show a session to the user. -/
  present : Session → m Unit
  /-- Blank the display (before redrawing at a new size). -/
  clear : m Unit
  /-- Today's date in the local time zone. -/
  today : m Date
  /-- Random bits (128 of them) to derive new block ids from. -/
  entropy : m Nat
  /-- Every `.org` file of the graph as `(graph-relative path, text)`. -/
  readGraph : m (List (String × String))
  /-- Write `text` to a graph-relative path; returns an error message on failure. -/
  writeFile : String → String → m (Option String)

end JournalApplication
