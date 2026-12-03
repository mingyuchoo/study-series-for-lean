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
partial def loop (ports : Ports m) (session : Session) (needsRender : Bool := true) : m Unit := do
  let advance (current : Session) (event : Event) : m Unit :=
    match step (.running current) event with
    | .running next => loop ports next true
    | .halted => pure ()
  match session.outbox with
  | effect :: rest =>
    let event ← perform ports effect
    advance { session with outbox := rest } event
  | [] =>
    if needsRender then
      ports.present session
    match ← ports.nextSignal with
    | .key key =>
      advance session (.key key)
    | .closed =>
      advance session .inputClosed
    | .resized =>
      let viewport ← ports.viewport
      ports.clear
      advance session (.resized viewport)
    | .idle =>
      let viewport ← ports.viewport
      if viewport != session.viewport then
        ports.clear
        advance session (.resized viewport)
      else
        loop ports session false

/-- The session the application starts with: today's journal of the graph on disk. -/
def start (ports : Ports m) (keymap : Keymap := .helix) (graph : String := "") : m Session := do
  let viewport ← ports.viewport
  let today ← ports.today
  let files ← ports.readGraph
  let seed ← ports.entropy
  return { Session.initial viewport keymap today files graph with seed := seed }

/-- Load the graph and run a session until it halts. -/
def run (ports : Ports m) (keymap : Keymap := .helix) (graph : String := "") : m Unit := do
  loop ports (← start ports keymap graph)

end JournalApplication.Program
