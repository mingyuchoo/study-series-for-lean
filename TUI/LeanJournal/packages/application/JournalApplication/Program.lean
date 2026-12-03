import JournalApplication.Machine
import JournalApplication.Ports

namespace JournalApplication.Program

open JournalDomain
variable {m : Type → Type} [Monad m]

/-- Carry out one effect requested by the pure machine and report its outcome as an event. -/
def perform (ports : Ports m) : Effect → m Event
  | .write id page => do
    let error ← ports.vault.writeFile id.path (Org.render page)
    return .written id page error
  | .rescan => do
    return .scanned (← ports.vault.readGraph)
  | .persist preferences => do
    return .persisted (← ports.settings.save preferences)

/-- The imperative shell: perform pending effects, read a signal, run the pure `step`,
present the result. Re-renders only when the state changed. All effects go through `ports`. -/
partial def loop (ports : Ports m) (state : AppState) (needsRender : Bool := true) : m Unit := do
  let advance (event : Event) : m Unit := loop ports (step state event) true
  match state.session?, state.dequeue? with
  | none, _ =>
    pure ()
  | some _, some (effect, rest) =>
    loop ports (step rest (← perform ports effect)) true
  | some session, none =>
    if needsRender then
      ports.console.present session
    match ← ports.console.nextSignal with
    | .key key =>
      advance (.key key)
    | .closed =>
      advance .inputClosed
    | .resized =>
      let viewport ← ports.console.viewport
      ports.console.clear
      advance (.resized viewport)
    | .idle =>
      let viewport ← ports.console.viewport
      if viewport != session.viewport then
        ports.console.clear
        advance (.resized viewport)
      else
        loop ports state false

/-- The session the application starts with: today's journal of the graph on disk. -/
def start (ports : Ports m) (keymap : Keymap := .helix) (graph : String := "")
    (preferences : Preferences := {}) : m Session := do
  let viewport ← ports.console.viewport
  let today ← ports.oracle.today
  let files ← ports.vault.readGraph
  let seed ← ports.oracle.entropy
  return { Session.initial viewport keymap today files graph preferences with seed := seed }

/-- Load the graph and run a session until it halts. -/
def run (ports : Ports m) (keymap : Keymap := .helix) (graph : String := "")
    (preferences : Preferences := {}) : m Unit := do
  loop ports (.running (← start ports keymap graph preferences))

end JournalApplication.Program
