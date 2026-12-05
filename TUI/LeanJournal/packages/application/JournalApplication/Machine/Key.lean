import JournalApplication.Data.Library
import JournalApplication.Data.Viewport
import JournalApplication.Machine.Preferences

namespace JournalApplication

open JournalDomain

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
  | backTab
  | char (c : Char)
  | ctrl (c : Char)
  | alt (c : Char)
  | unknown
  deriving Repr, BEq, DecidableEq

/-- Input alphabet of the application state machine: user input and the outcomes of the
effects the machine asked for. -/
inductive Event where
  | key (key : Key)
  | resized (viewport : Viewport)
  | inputClosed
  /-- A `write` effect finished; `error` is `none` on success. -/
  | written (id : PageId) (page : Page) (error : Option String)
  /-- A `rescan` effect finished with the graph's loaded files and any unreadable paths. -/
  | scanned (load : GraphLoad)
  /-- A `persist` effect finished; `error` is `none` on success. -/
  | persisted (error : Option String)
  deriving Repr, BEq, DecidableEq

/-- Output alphabet: what the pure machine asks the outside world to do. -/
inductive Effect where
  /-- Write `page` to the file of `id`. -/
  | write (id : PageId) (page : Page)
  /-- Read every file of the graph again. -/
  | rescan
  /-- Keep the user's settings for the next run. -/
  | persist (preferences : Preferences)
  deriving Repr, BEq, DecidableEq

end JournalApplication
