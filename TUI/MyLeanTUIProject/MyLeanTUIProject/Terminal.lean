import MyLeanTUIProject.Ansi

namespace MyLeanTUIProject.Terminal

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

/-- Reads a single byte (`0..255`), `256` on timeout/EINTR, or `257` on read error. -/
@[extern "lean_tty_read_byte"]
opaque readByteRaw : IO UInt32

/-- Terminal size as `(rows, cols)`. -/
def getSize : IO (Nat × Nat) := do
  let packed ← getSizePacked
  let rows := (packed >>> 32).toNat
  let cols := (packed &&& 0xFFFFFFFF).toNat
  return (rows, cols)

/-- High-level terminal input events. -/
inductive Key where
  | up
  | down
  | left
  | right
  | enter
  | esc
  | backspace
  | tab
  | char (c : Char)
  | ctrl (c : Char)
  | resize
  | timeout
  | eof
  | unknown
  deriving Repr, BEq, DecidableEq

/-- Decode the final byte of an ANSI CSI sequence (`ESC [ <byte>`). -/
def decodeCsiByte (b : UInt32) : Key :=
  match b.toNat with
  | 65 => .up -- 'A'
  | 66 => .down -- 'B'
  | 67 => .right -- 'C'
  | 68 => .left -- 'D'
  | _ => .unknown

/-- Decode a single non-escape byte read in raw mode. -/
def decodeSingleByte (b : UInt32) : Key :=
  let n := b.toNat
  if n == 256 then .timeout
  else
    if n == 257 then .eof
    else
      if n == 13 || n == 10 then .enter
      else
        if n == 9 then .tab
        else
          if n == 127 || n == 8 then .backspace
          else
            if n == 27 then .esc
            else
              if n >= 1 && n <= 26 then .ctrl (Char.ofNat (n + 96))
              else if n >= 32 && n <= 126 then .char (Char.ofNat n) else .unknown

/-- Decode a raw byte sequence into a `Key` (pure helper for testing). -/
def decodeBytes : List UInt32 → Key
  | [] => .timeout
  | [27, 91, code] => decodeCsiByte code
  | [b] => decodeSingleByte b
  | 27 :: 91 :: code :: _ => decodeCsiByte code
  | b :: _ => decodeSingleByte b

/-- Read the next terminal event (checking for window resize first). -/
def readKey : IO Key := do
  if ← pollResized then
    return .resize
  let b ← readByteRaw
  if b.toNat == 256 then
    if ← pollResized then
      return .resize
    return .timeout
  if b.toNat == 27 then
    let b2 ← readByteRaw
    if b2.toNat == 256 then
      return .esc
    if b2.toNat == 91 then -- '['
      let b3 ← readByteRaw
      if b3.toNat == 256 then
        return .esc
      return decodeCsiByte b3
    return .esc
  return decodeSingleByte b

/-- Write an entire rendered frame to stdout and flush immediately. -/
def writeFlush (s : String) : IO Unit := do
  let stdout ← IO.getStdout
  stdout.putStr s
  stdout.flush

/-- Enter raw mode + alternate screen, execute `action`, and always restore terminal state. -/
def withRawTerminal (action : IO α) : IO α := do
  let code ← enableRawCode
  if code != 0 then
    throw <| IO.userError s!"Failed to enable raw terminal mode (code {code})."
  writeFlush (Ansi.enterAltScreen ++ Ansi.hideCursor ++ Ansi.clearScreen)
  try
    action
  finally
    writeFlush (Ansi.reset ++ Ansi.showCursor ++ Ansi.leaveAltScreen)
    disableRaw

end MyLeanTUIProject.Terminal
