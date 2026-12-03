import JournalApplication.Machine.Key
import JournalApplication.Transitions.Emacs
import JournalApplication.Transitions.Helix

namespace JournalApplication

/-- Route a key press: a result list takes the keys while it is shown and nothing is
being typed; otherwise the active keymap's state machine does. -/
private def onKey (session : Session) (key : Key) : AppState :=
  match session.lens with
  | .results list =>
    if session.dialogue.isBrowsing && !session.dialogue.isChordPending then
      session.resultsCommon list key
    else
      match session.dialogue with
      | .helix mode => Helix.step session mode key
      | .emacs mode => Emacs.step session mode key
  | .outline =>
    match session.dialogue with
    | .helix mode => Helix.step session mode key
    | .emacs mode => Emacs.step session mode key

/-- The pure transition function of the application state machine:
`step : AppState → Event → AppState`. No IO happens here: files are written by putting
`Effect`s into the session's outbox, and their outcomes come back as events. -/
def step (state : AppState) (event : Event) : AppState :=
  match state, event with
  | .halted, _ => .halted
  | _, .inputClosed => .halted
  | state, .resized viewport => (state.mapSession ({ · with viewport })).normalize
  | state, .scanned files => (state.mapSession (·.onScanned files)).normalize
  | state, .persisted error => (state.mapSession (·.onPersisted error)).normalize
  | .running session, .written id page error =>
    (AppState.running (session.onWritten id page error)).normalize
  | .closing session, .written id page error => (session.onClosingWrite id page error).normalize
  | .running session, .key key => (onKey session key).normalize
  -- Nothing is typed into a session that is closing down.
  | .closing session, .key _ => (AppState.closing session).normalize

/-- Every transition keeps the selection cursor in bounds. -/
theorem step_valid (state : AppState) (event : Event) : (step state event).Valid := by
  unfold step
  split <;>
    first
    | trivial
    | exact AppState.normalize_valid _

/-- `halted` is absorbing: no event restarts the application. -/
theorem step_halted (event : Event) : step .halted event = .halted :=
  rfl

/-- Feed a sequence of events through the machine. -/
def run (state : AppState) (events : List Event) : AppState :=
  events.foldl step state

end JournalApplication
