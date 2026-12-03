import JournalApplication.Machine
import JournalApplication.Ports

namespace JournalApplication.Program

variable {m : Type → Type} [Monad m]

/-- The imperative shell: read a signal, run the pure `step`, present the result.
Re-renders only when the state changed. All effects go through `ports`. -/
partial def loop (ports : Ports m) (session : Session) (needsRender : Bool := true) : m Unit := do
  if needsRender then
    ports.present session
  let advance (event : Event) : m Unit :=
    match step (.running session) event with
    | .running next => loop ports next true
    | .halted => pure ()
  match ← ports.nextSignal with
  | .key key =>
    advance (.key key)
  | .closed =>
    advance .inputClosed
  | .resized =>
    let viewport ← ports.viewport
    ports.clear
    advance (.resized viewport)
  | .idle =>
    let viewport ← ports.viewport
    if viewport != session.viewport then
      ports.clear
      advance (.resized viewport)
    else
      loop ports session false

/-- Start a session sized to the current viewport and run it until it halts. -/
def run (ports : Ports m) (keymap : Keymap := .helix) : m Unit := do
  let viewport ← ports.viewport
  loop ports (Session.initial viewport keymap)

end JournalApplication.Program
