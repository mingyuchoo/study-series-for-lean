import LeanTodoList.Ansi

namespace LeanTodoList.Terminal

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
  | altUp
  | altDown
  | home
  | endKey
  | pageUp
  | pageDown
  | delete
  | enter
  | esc
  | backspace
  | altBackspace
  | tab
  | char (c : Char)
  | ctrl (c : Char)
  | alt (c : Char)
  | resize
  | timeout
  | eof
  | unknown
  deriving Repr, BEq, DecidableEq

/-- Decode the final byte of a simple ANSI CSI sequence (`ESC [ <byte>`). -/
def decodeCsiByte (b : UInt32) : Key :=
  match b.toNat with
  | 65 => .up -- 'A'
  | 66 => .down -- 'B'
  | 67 => .right -- 'C'
  | 68 => .left -- 'D'
  | 70 => .endKey -- 'F'
  | 72 => .home -- 'H'
  | _ => .unknown

/-- Decode a tilde-terminated ANSI CSI sequence (`ESC [ <digit> ~`). -/
def decodeCsiTilde (b : UInt32) : Key :=
  match b.toNat with
  | 49 | 55 => .home -- '1' / '7'
  | 51 => .delete -- '3'
  | 52 | 56 => .endKey -- '4' / '8'
  | 53 => .pageUp -- '5'
  | 54 => .pageDown -- '6'
  | _ => .unknown

/-- Decode the payload bytes after `ESC [` up to and including the CSI final byte. -/
def decodeCsiSeq (seq : List UInt32) : Key :=
  match seq with
  | [b] => decodeCsiByte b
  | [b, 126] => decodeCsiTilde b -- '<digit>~'
  | [49, 59, 51, 65] => .altUp -- '1;3A' (Alt+Up)
  | [49, 59, 51, 66] => .altDown -- '1;3B' (Alt+Down)
  | [49, 59, 51, 67] => .alt 'f' -- '1;3C' (Alt+Right -> word forward)
  | [49, 59, 51, 68] => .alt 'b' -- '1;3D' (Alt+Left -> word backward)
  | [49, 59, 53, 67] => .alt 'f' -- '1;5C' (Ctrl+Right -> word forward)
  | [49, 59, 53, 68] => .alt 'b' -- '1;5D' (Ctrl+Left -> word backward)
  | _ => .unknown

/-- Decode an ANSI SS3 sequence (`ESC O <byte>`). -/
def decodeSs3Byte (b : UInt32) : Key :=
  decodeCsiByte b

/-- Decode the second byte of a Meta/Alt sequence (`ESC <byte>`). -/
def decodeAltByte (b : UInt32) : Key :=
  let n := b.toNat
  if n == 127 || n == 8 then .altBackspace
  else if n >= 32 && n <= 126 then .alt (Char.ofNat n) else if n == 27 then .esc else .unknown

/-- Decode a single non-escape byte read in raw mode. -/
def decodeSingleByte (b : UInt32) : Key :=
  let n := b.toNat
  if n == 256 then .timeout
  else
    if n == 257 then .eof
    else
      if n == 0 then .ctrl ' '
      else
        if n == 13 || n == 10 then .enter
        else
          if n == 9 then .tab
          else
            if n == 127 then .backspace
            else
              if n == 27 then .esc
              else
                if n == 31 then .ctrl '/'
                else
                  if n >= 1 && n <= 26 then .ctrl (Char.ofNat (n + 96))
                  else if n >= 32 && n <= 126 then .char (Char.ofNat n) else .unknown

private def takeCsiSeq : List UInt32 → List UInt32
  | [] => []
  | b :: rest =>
    let n := b.toNat
    if n >= 0x40 && n <= 0x7E then [b] else b :: takeCsiSeq rest

/-- Decode a raw byte sequence into a `Key` (pure helper for testing). -/
def decodeBytes : List UInt32 → Key
  | [] => .timeout
  | [27] => .esc
  | [27, 91] => .alt '['
  | [27, 79] => .alt 'O'
  | 27 :: 91 :: rest => decodeCsiSeq (takeCsiSeq rest)
  | 27 :: 79 :: code :: _ => decodeSs3Byte code
  | 27 :: b2 :: _ => decodeAltByte b2
  | b :: _ => decodeSingleByte b

private def readCsiSeq (acc : List UInt32) (fuel : Nat) : IO (List UInt32) := do
  match fuel with
  | 0 =>
    return acc.reverse
  | fuel' + 1 =>
    let b ← readByteRaw
    if b.toNat == 256 || b.toNat == 257 then
      return acc.reverse
    let nextAcc := b :: acc
    let n := b.toNat
    if n >= 0x40 && n <= 0x7E then
      return nextAcc.reverse
    readCsiSeq nextAcc fuel'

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
    if b2.toNat == 91 then -- '[' (CSI)
      let seq ← readCsiSeq [] 8
      if seq.isEmpty then
        return .alt '['
      return decodeCsiSeq seq
    if b2.toNat == 79 then -- 'O' (SS3)
      let b3 ← readByteRaw
      if b3.toNat == 256 then
        return .alt 'O'
      return decodeSs3Byte b3
    return decodeAltByte b2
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

end LeanTodoList.Terminal
