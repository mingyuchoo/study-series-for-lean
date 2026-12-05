import JournalApplication.Ports
import JournalInfrastructure.Tty

/-! Terminal adapter: the `IO` implementation of the application's `Console` port. -/

namespace JournalInfrastructure.Terminal

open JournalApplication JournalPresentation JournalTerminal

/-- How long to wait for a key, in milliseconds, before reporting that nothing happened
(and looking for a change of the window size). -/
def idleWaitMs : UInt32 :=
  100

/-- How long to wait, in milliseconds, for the rest of a key that has begun. A terminal
sends the bytes of one key together, so this only has to cover a slow connection — and
it is how long a lone `Esc` takes to be told apart from the start of an arrow key. -/
def sequenceWaitMs : UInt32 :=
  30

/-- Feed the decoder one input at a time until it reports a signal. `fuel` bounds the
bytes one key may span; a timeout always ends the key (`KeyDecoder.step_timeout_emits`). -/
private def readKey (state : KeyDecoder.State) : Nat → IO Signal
  | 0 => return .idle
  | fuel + 1 => do
    let wait := if state == .ground then idleWaitMs else sequenceWaitMs
    match KeyDecoder.step state (← Tty.readInput wait) with
    | (_, some signal) =>
      return signal
    | (next, none) =>
      readKey next fuel

/-- Read the next input signal (checking for a window resize before and after waiting). -/
def readSignal : IO Signal := do
  if ← Tty.pollResized then
    return .resized
  match ← readKey .ground (KeyDecoder.csiDiscardLimit + 4) with
  | .idle =>
    return if ← Tty.pollResized then .resized else .idle
  | signal =>
    return signal

/-- What the adapter remembers between frames. -/
private structure Screen where
  /-- The rows on the terminal, as they were last drawn (empty after a clear). -/
  shown : Array String := #[]
  /-- A session whose frame was held back because more input was already waiting. -/
  held : Option Session := none

/-- Draw the session: only the rows that differ from what the terminal shows are sent. -/
private def draw (view : Session → Frame) (screen : IO.Ref Screen) (session : Session) : IO Unit :=
  do
  let frame := view session
  let lines := Ansi.encodeLines frame
  let output := Ansi.refresh (← screen.get).shown lines
  screen.set { shown := lines }
  if !output.isEmpty then
    Tty.writeFlush output

/-- The `Console` port on the real terminal. `view` is the presenter that turns a session
into a frame; this adapter only encodes and writes it. Two things keep the terminal from
being the bottleneck: a frame is sent as the rows that changed since the last one, and no
frame is drawn while more input is waiting (pasted text, a held key the terminal is ahead
with) — the keys are worked off first and the screen is drawn once, in its final state. -/
def console (view : Session → Frame) : IO (Console IO) := do
  let screen ← IO.mkRef ({} : Screen)
  return {
      nextSignal := do
        let signal ← readSignal
        -- A held frame is always followed by the key that held it, which draws the session
        -- anew; should the input fall silent instead, the held frame is drawn after all.
        if signal == .idle then
          if let some session := (← screen.get).held then
            draw view screen session
        return signal
      viewport := Tty.getViewport
      present := fun session => do
        if ← Tty.inputPending then
          screen.modify fun state => { state with held := some session }
        else
          draw view screen session
      clear := do
        screen.set {}
        Tty.writeFlush Ansi.clearScreen }

end JournalInfrastructure.Terminal
