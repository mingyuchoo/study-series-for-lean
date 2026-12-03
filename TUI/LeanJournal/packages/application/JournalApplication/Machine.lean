import JournalApplication.Machine.Key
import JournalApplication.Transitions.Emacs
import JournalApplication.Transitions.Helix

namespace JournalApplication

/-- The pure transition function of the application state machine:
`step : AppState → Event → AppState`. No IO happens here. -/
def step (state : AppState) (event : Event) : AppState :=
  match state, event with
  | .halted, _ => .halted
  | .running _, .inputClosed => .halted
  | .running session, .resized viewport => (AppState.running { session with viewport }).normalize
  | .running session, .key key =>
    let next :=
      match session.dialogue with
      | .helix mode => Helix.step session mode key
      | .emacs mode => Emacs.step session mode key
    next.normalize

/-- Every transition keeps the selection cursor in bounds. -/
theorem step_valid (state : AppState) (event : Event) : (step state event).Valid := by
  unfold step
  split
  · trivial
  · trivial
  · exact AppState.normalize_valid _
  · exact AppState.normalize_valid _

/-- `halted` is absorbing: no event restarts the application. -/
theorem step_halted (event : Event) : step .halted event = .halted :=
  rfl

/-- Feed a sequence of events through the machine. -/
def run (state : AppState) (events : List Event) : AppState :=
  events.foldl step state

end JournalApplication
