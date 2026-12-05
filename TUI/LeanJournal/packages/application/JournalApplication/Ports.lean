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

/-- Port to the user's console: where input comes from and sessions are shown. -/
structure Console (m : Type → Type) where
  /-- Wait briefly for the next input signal. -/
  nextSignal : m Signal
  /-- Current terminal size. -/
  viewport : m Viewport
  /-- Show a session to the user. -/
  present : Session → m Unit
  /-- Blank the display (before redrawing at a new size). -/
  clear : m Unit

/-- Port to the facts a pure function cannot compute: the date and randomness. -/
structure Oracle (m : Type → Type) where
  /-- Today's date in the local time zone. -/
  today : m Date
  /-- Random bits (128 of them) to derive new block ids from. -/
  entropy : m Nat

/-- Port to where the graph is kept, in terms of graph-relative paths and file text. -/
structure Vault (m : Type → Type) where
  /-- Every readable `.org` file of the graph, plus any unreadable page or journal paths. -/
  readGraph : m GraphLoad
  /-- Write `text` to a graph-relative path; returns an error message on failure. -/
  writeFile : String → String → m (Option String)

/-- Port to where the user's settings are kept between runs. -/
structure Settings (m : Type → Type) where
  /-- Store the settings; returns an error message on failure. -/
  save : Preferences → m (Option String)

/-- Ports: every effect the application needs from the outside world, abstracted over
the monad `m` and grouped by the device behind it, so that each adapter implements only
the port it serves. Infrastructure supplies `IO` implementations; tests supply pure ones. -/
structure Ports (m : Type → Type) where
  console : Console m
  oracle : Oracle m
  vault : Vault m
  settings : Settings m

end JournalApplication
