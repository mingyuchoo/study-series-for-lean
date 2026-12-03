import JournalApplication.Ports
import JournalInfrastructure.Tty

/-! Terminal adapter: the `IO` implementation of the application's `Console` port. -/

namespace JournalInfrastructure.Terminal

open JournalApplication JournalPresentation JournalTerminal

/-- Feed the decoder one input at a time until it reports a signal. `fuel` bounds the
bytes one key may span; a timeout always ends the key (`KeyDecoder.step_timeout_emits`). -/
private def readKey (state : KeyDecoder.State) : Nat → IO Signal
  | 0 => return .idle
  | fuel + 1 => do
    match KeyDecoder.step state (← Tty.readInput) with
    | (_, some signal) =>
      return signal
    | (next, none) =>
      readKey next fuel

/-- Read the next input signal (checking for a window resize before and after waiting). -/
def readSignal : IO Signal := do
  if ← Tty.pollResized then
    return .resized
  match ← readKey .ground (KeyDecoder.csiLimit + 4) with
  | .idle =>
    return if ← Tty.pollResized then .resized else .idle
  | signal =>
    return signal

/-- The `Console` port on the real terminal. `view` is the presenter that turns a session
into a frame; this adapter only encodes and writes it. -/
def console (view : Session → Frame) : Console IO where
  nextSignal := readSignal
  viewport := Tty.getViewport
  present session := Tty.writeFlush (Ansi.interactive (view session))
  clear := Tty.writeFlush Ansi.clearScreen

end JournalInfrastructure.Terminal
