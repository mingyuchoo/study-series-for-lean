import JournalApplication.Ports

/-! Pure decoder from raw terminal bytes to application `Key`s / `Signal`s, written as a
state machine: the effectful shell only reads one `Input` at a time and feeds it to `step`. -/

namespace JournalTerminal.KeyDecoder

open JournalApplication

/-- Input alphabet of the decoder: what one read of the input device yields. -/
inductive Input where
  | byte (b : UInt8)
  /-- No byte arrived within the poll interval. -/
  | timeout
  /-- The input stream ended (or failed). -/
  | eof
  deriving Repr, BEq, DecidableEq

/-- Translate the FFI's read result: `0..255` is a byte, `256` a timeout, anything else
the end of input. -/
def Input.ofCode (code : UInt32) : Input :=
  if code < 256 then .byte code.toUInt8 else if code == 256 then .timeout else .eof

/-- States of the decoder: how much of a multi-byte key has been read so far. -/
inductive State where
  /-- Between keys. -/
  | ground
  /-- `ESC` was read. -/
  | escape
  /-- `ESC [` was read, followed by `seq`. -/
  | csi (seq : List UInt8)
  /-- `ESC [` exceeded `csiLimit`; draining remaining CSI payload bytes. -/
  | csiDiscard (seen : Nat)
  /-- `ESC O` was read. -/
  | ss3
  /-- A UTF-8 sequence has begun with `seq` and lacks `missing` more bytes. -/
  | utf8 (seq : List UInt8) (missing : Nat)
  deriving Repr, BEq, DecidableEq

/-- Decode the final byte of a simple ANSI CSI sequence (`ESC [ <byte>`). -/
def decodeCsiByte (b : UInt8) : Key :=
  match b.toNat with
  | 65 => .up -- 'A'
  | 66 => .down -- 'B'
  | 67 => .right -- 'C'
  | 68 => .left -- 'D'
  | 70 => .endKey -- 'F'
  | 72 => .home -- 'H'
  | 90 => .backTab -- 'Z' (Shift+Tab)
  | _ => .unknown

/-- Decode a tilde-terminated ANSI CSI sequence (`ESC [ <digit> ~`). -/
def decodeCsiTilde (b : UInt8) : Key :=
  match b.toNat with
  | 49 | 55 => .home -- '1' / '7'
  | 51 => .delete -- '3'
  | 52 | 56 => .endKey -- '4' / '8'
  | 53 => .pageUp -- '5'
  | 54 => .pageDown -- '6'
  | _ => .unknown

/-- Decode the payload bytes after `ESC [` up to and including the CSI final byte. -/
def decodeCsiSeq (seq : List UInt8) : Key :=
  match seq.map UInt8.toNat with
  | [b] => decodeCsiByte b.toUInt8
  | [b, 126] => decodeCsiTilde b.toUInt8 -- '<digit>~'
  | [49, 59, 51, 65] => .altUp -- '1;3A' (Alt+Up)
  | [49, 59, 51, 66] => .altDown -- '1;3B' (Alt+Down)
  | [49, 59, 51, 67] => .alt 'f' -- '1;3C' (Alt+Right -> word forward)
  | [49, 59, 51, 68] => .alt 'b' -- '1;3D' (Alt+Left -> word backward)
  | [49, 59, 53, 67] => .alt 'f' -- '1;5C' (Ctrl+Right -> word forward)
  | [49, 59, 53, 68] => .alt 'b' -- '1;5D' (Ctrl+Left -> word backward)
  | _ => .unknown

/-- Decode an ANSI SS3 sequence (`ESC O <byte>`). -/
def decodeSs3Byte (b : UInt8) : Key :=
  decodeCsiByte b

/-- Decode the second byte of a Meta/Alt sequence (`ESC <byte>`). -/
def decodeAltByte (b : UInt8) : Key :=
  let n := b.toNat
  if n == 127 || n == 8 then .altBackspace
  else if n >= 32 && n <= 126 then .alt (Char.ofNat n) else if n == 27 then .esc else .unknown

/-- Decode a byte that is a key on its own (control characters and printable ASCII). -/
def decodeSingleByte (b : UInt8) : Key :=
  let n := b.toNat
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

/-- Number of bytes in the UTF-8 sequence that `lead` starts (`0` if it starts none). -/
def utf8Length (lead : UInt8) : Nat :=
  let n := lead.toNat
  if n < 0x80 then 1
  else
    if n >= 0xC2 && n <= 0xDF then 2
    else if n >= 0xE0 && n <= 0xEF then 3 else if n >= 0xF0 && n <= 0xF4 then 4 else 0

/-- Decode one complete UTF-8 sequence (as typed for Hangul and other non-ASCII text).
Rejects truncated, malformed, surrogate, out-of-range, and overlong sequences (RFC 3629). -/
def decodeUtf8 (bytes : List UInt8) : Option Char :=
  let continuation (b : UInt8) : Bool := b.toNat >= 0x80 && b.toNat <= 0xBF
  match bytes with
  | [] => none
  | lead :: rest =>
    if utf8Length lead != bytes.length || utf8Length lead < 2 || !rest.all continuation then none
    else
      let leadBits :=
        lead.toNat % (if rest.length == 1 then 0x20 else if rest.length == 2 then 0x10 else 0x08)
      let code := rest.foldl (fun acc b => acc * 64 + b.toNat % 64) leadBits
      let minCode := if rest.length == 1 then 0x80 else if rest.length == 2 then 0x800 else 0x10000
      if code >= minCode && Nat.isValidChar code then some (Char.ofNat code) else none

/-- Whether a decoded character is a control code (C0, DEL, or C1) that must never enter
text input as a printable character. -/
private def isControlChar (c : Char) : Bool :=
  c.val < 32 || (127 ≤ c.val && c.val < 160)

/-- Whether `b` terminates a CSI sequence. -/
def isCsiFinal (b : UInt8) : Bool :=
  b.toNat >= 0x40 && b.toNat <= 0x7E

/-- Whether `b` is a CSI parameter (`0x30..0x3F`) or intermediate (`0x20..0x2F`) byte. -/
def isCsiPayload (b : UInt8) : Bool :=
  b.toNat >= 0x20 && b.toNat <= 0x3F

/-- Longest CSI payload the decoder buffers for recognition before switching to drain mode. -/
def csiLimit : Nat :=
  8

/-- Maximum CSI payload bytes drained before abandoning an unterminated sequence. -/
def csiDiscardLimit : Nat :=
  64

/-- A key is complete: report it and return to the ground state. -/
private def emit (key : Key) : State × Option Signal :=
  (.ground, some (.key key))

/-- The pure transition function of the decoder: consume one input, and report a signal
once a whole key (or a timeout, or the end of input) has been recognised. -/
def step : State → Input → State × Option Signal
  | _, .eof => (.ground, some .closed)
  | .ground, .timeout => (.ground, some .idle)
  | .ground, .byte b =>
    if b == 27 then (.escape, none)
    else
      if utf8Length b ≥ 2 then (.utf8 [b] (utf8Length b - 1), none) else emit (decodeSingleByte b)
  | .escape, .timeout => emit .esc
  | .escape, .byte b =>
    if b == 91 then (.csi [], none) -- '['
    else
      if b == 79 then (.ss3, none) -- 'O'
      else emit (decodeAltByte b)
  | .csi [], .timeout => emit (.alt '[')
  | .csi seq, .timeout => emit (decodeCsiSeq seq)
  | .csi seq, .byte b =>
    if isCsiFinal b then emit (decodeCsiSeq (seq ++ [b]))
    else
      if isCsiPayload b then
        let read := seq ++ [b]
        if read.length ≥ csiLimit then (.csiDiscard read.length, none) else (.csi read, none)
      else if b == 27 then (.escape, none) else emit .unknown
  | .csiDiscard _, .timeout => emit .unknown
  | .csiDiscard seen, .byte b =>
    if isCsiFinal b then emit .unknown
    else
      if isCsiPayload b && seen < csiDiscardLimit then (.csiDiscard (seen + 1), none)
      else if b == 27 then (.escape, none) else emit .unknown
  | .ss3, .timeout => emit (.alt 'O')
  | .ss3, .byte b => emit (decodeSs3Byte b)
  | .utf8 _ _, .timeout => emit .unknown
  | .utf8 seq missing, .byte b =>
    if (b &&& 0xC0) != 0x80 then emit .unknown
    else
      let read := seq ++ [b]
      if missing ≤ 1 then
        let key :=
          match decodeUtf8 read with
          | some c => if isControlChar c then .unknown else .char c
          | none => .unknown
        emit key
      else (.utf8 read (missing - 1), none)

/-- A timeout always ends the key in progress, so the shell never waits on a half-read
sequence for longer than one poll interval. -/
theorem step_timeout_emits (state : State) : (step state .timeout).2.isSome := by
  match state with
  | .ground | .escape | .ss3 | .utf8 _ _ | .csi [] | .csi (_ :: _) | .csiDiscard _ => rfl

/-- Run the decoder over `inputs` and return the first signal it reports (`idle` if the
inputs run out in the middle of a key). -/
def decodeFrom : State → List Input → Signal
  | _, [] => .idle
  | state, input :: rest =>
    match step state input with
    | (_, some signal) => signal
    | (next, none) => decodeFrom next rest

/-- Decode a burst of bytes followed by silence into a `Signal`. -/
def decodeBytes (bytes : List UInt8) : Signal :=
  decodeFrom .ground (bytes.map .byte ++ [.timeout])

end JournalTerminal.KeyDecoder
