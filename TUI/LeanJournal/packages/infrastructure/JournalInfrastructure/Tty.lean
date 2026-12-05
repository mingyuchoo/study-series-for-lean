import JournalApplication.Data.Viewport
import JournalTerminal

/-! Effectful bindings to the POSIX terminal (`native/tty.c`) and stdout. -/

namespace JournalInfrastructure.Tty

open JournalApplication JournalTerminal

/-- Returns `true` if both stdin and stdout are attached to a TTY. -/
@[extern "lean_tty_is_tty"]
opaque isTty : IO Bool

/-- Enables POSIX raw mode on stdin. Returns `0` on success. -/
@[extern "lean_tty_enable_raw"]
opaque enableRawCode : IO UInt32

/-- Restores original terminal attributes if raw mode was enabled. -/
@[extern "lean_tty_disable_raw"]
opaque disableRaw : IO Unit

/-- Returns `(rows << 32) | cols` from `TIOCGWINSZ`, defaulting to `24x80`. -/
@[extern "lean_tty_get_size"]
opaque getSizePacked : IO UInt64

/-- Returns `true` if `SIGWINCH` was observed since the last check. -/
@[extern "lean_tty_poll_resized"]
opaque pollResized : IO Bool

/-- Waits up to `timeoutMs` milliseconds for a single byte: the byte (`0..255`), `256` on
timeout/EINTR, or `257` on read error. -/
@[extern "lean_tty_read_byte"]
opaque readByteRaw (timeoutMs : UInt32) : IO UInt32

/-- Returns `true` if input is waiting to be read. -/
@[extern "lean_tty_input_pending"]
opaque inputPending : IO Bool

/-- Read one input for the key decoder, waiting up to `timeoutMs` milliseconds: a byte, a
timeout or the end of input. -/
def readInput (timeoutMs : UInt32) : IO KeyDecoder.Input :=
  KeyDecoder.Input.ofCode <$> readByteRaw timeoutMs

/-- Current terminal size. -/
def getViewport : IO Viewport := do
  let packed ← getSizePacked
  return { rows := (packed >>> 32).toNat, cols := (packed &&& 0xFFFFFFFF).toNat }

/-- Write a string to stdout and flush immediately. -/
def writeFlush (s : String) : IO Unit := do
  let stdout ← IO.getStdout
  stdout.putStr s
  stdout.flush

/-- Enter raw mode + alternate screen, execute `action`, and always restore terminal state. -/
def withRawTerminal (action : IO α) : IO α := do
  let code ← enableRawCode
  if code != 0 then
    throw <| IO.userError s!"Failed to enable raw terminal mode (code {code})."
  try
    writeFlush (Ansi.enterAltScreen ++ Ansi.hideCursor ++ Ansi.clearScreen)
    action
  finally
    try
      writeFlush (Ansi.reset ++ Ansi.showCursor ++ Ansi.leaveAltScreen)
    catch _ =>
      pure ()
    disableRaw

end JournalInfrastructure.Tty
