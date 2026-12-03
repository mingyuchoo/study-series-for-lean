import JournalApplication.Ports

/-! Pure decoder from raw terminal bytes to application `Key`s / `Signal`s.
Bytes are `0..255`; the FFI reports `256` for a read timeout and `257` for end of input. -/

namespace JournalInfrastructure.KeyDecoder

open JournalApplication

/-- Sentinel returned by the FFI when no byte arrived in time. -/
def timeoutByte : UInt32 :=
  256

/-- Sentinel returned by the FFI on read error / end of input. -/
def eofByte : UInt32 :=
  257

/-- Decode the final byte of a simple ANSI CSI sequence (`ESC [ <byte>`). -/
def decodeCsiByte (b : UInt32) : Key :=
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

/-- Decode a single non-escape byte read in raw mode (including the FFI sentinels). -/
def decodeSingleByte (b : UInt32) : Signal :=
  let n := b.toNat
  if n == 256 then .idle
  else
    if n == 257 then .closed
    else
      if n == 0 then .key (.ctrl ' ')
      else
        if n == 13 || n == 10 then .key .enter
        else
          if n == 9 then .key .tab
          else
            if n == 127 then .key .backspace
            else
              if n == 27 then .key .esc
              else
                if n == 31 then .key (.ctrl '/')
                else
                  if n >= 1 && n <= 26 then .key (.ctrl (Char.ofNat (n + 96)))
                  else if n >= 32 && n <= 126 then .key (.char (Char.ofNat n)) else .key .unknown

/-- Number of bytes in the UTF-8 sequence that `lead` starts (`0` if it starts none). -/
def utf8Length (lead : UInt32) : Nat :=
  let n := lead.toNat
  if n < 0x80 then 1
  else
    if n >= 0xC2 && n <= 0xDF then 2
    else if n >= 0xE0 && n <= 0xEF then 3 else if n >= 0xF0 && n <= 0xF4 then 4 else 0

/-- Decode one complete UTF-8 sequence (as typed for Hangul and other non-ASCII text). -/
def decodeUtf8 (bytes : List UInt32) : Option Char :=
  let continuation (b : UInt32) : Bool := b.toNat >= 0x80 && b.toNat <= 0xBF
  match bytes with
  | [] => none
  | lead :: rest =>
    if utf8Length lead != bytes.length || utf8Length lead < 2 || !rest.all continuation then none
    else
      let leadBits :=
        lead.toNat % (if rest.length == 1 then 0x20 else if rest.length == 2 then 0x10 else 0x08)
      let code := rest.foldl (fun acc b => acc * 64 + b.toNat % 64) leadBits
      if Nat.isValidChar code then some (Char.ofNat code) else none

/-- Whether `b` terminates a CSI sequence. -/
def isCsiFinal (b : UInt32) : Bool :=
  b.toNat >= 0x40 && b.toNat <= 0x7E

private def takeCsiSeq : List UInt32 → List UInt32
  | [] => []
  | b :: rest => if isCsiFinal b then [b] else b :: takeCsiSeq rest

/-- Decode a complete raw byte sequence into a `Signal`. -/
def decodeBytes : List UInt32 → Signal
  | [] => .idle
  | [27] => .key .esc
  | [27, 91] => .key (.alt '[')
  | [27, 79] => .key (.alt 'O')
  | 27 :: 91 :: rest => .key (decodeCsiSeq (takeCsiSeq rest))
  | 27 :: 79 :: code :: _ => .key (decodeSs3Byte code)
  | 27 :: b2 :: _ => .key (decodeAltByte b2)
  | b :: _ => decodeSingleByte b

end JournalInfrastructure.KeyDecoder
