import JournalApplication.Machine
import JournalApplication.Ports

namespace JournalApplication.Program

open JournalDomain
variable {m : Type → Type} [Monad m]

/-- Carry out one effect requested by the pure machine and report its outcome as an event. -/
def perform (ports : Ports m) : Effect → m Event
  | .write id page => do
    let error ← ports.writeFile id.path (Org.render page)
    return .written id page error
  | .rescan => do
    return .scanned (← ports.readGraph)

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
      ports.present session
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
        loop ports state false

/-- The session the application starts with: today's journal of the graph on disk. -/
def start (ports : Ports m) (keymap : Keymap := .helix) (graph : String := "") : m Session := do
  let viewport ← ports.viewport
  let today ← ports.today
  let files ← ports.readGraph
  let seed ← ports.entropy
  return { Session.initial viewport keymap today files graph with seed := seed }

/-- Load the graph and run a session until it halts. -/
def run (ports : Ports m) (keymap : Keymap := .helix) (graph : String := "") : m Unit := do
  loop ports (.running (← start ports keymap graph))

end JournalApplication.Program
