import JournalApplication.Ports
import JournalInfrastructure.KeyDecoder
import JournalInfrastructure.Tty

/-! Terminal adapter: the `IO` implementation of the application's `Ports`. -/

namespace JournalInfrastructure.Terminal

open JournalApplication JournalPresentation KeyDecoder

private def readCsiSeq (acc : List UInt32) (fuel : Nat) : IO (List UInt32) := do
  match fuel with
  | 0 =>
    return acc.reverse
  | fuel' + 1 =>
    let b ← Tty.readByteRaw
    if b == timeoutByte || b == eofByte then
      return acc.reverse
    if isCsiFinal b then
      return (b :: acc).reverse
    readCsiSeq (b :: acc) fuel'

/-- Read the next input signal (checking for a window resize first). -/
def readSignal : IO Signal := do
  if ← Tty.pollResized then
    return .resized
  let b ← Tty.readByteRaw
  if b == timeoutByte then
    if ← Tty.pollResized then
      return .resized
    return .idle
  if b.toNat == 27 then
    let b2 ← Tty.readByteRaw
    if b2 == timeoutByte then
      return .key .esc
    if b2.toNat == 91 then -- '[' (CSI)
      let seq ← readCsiSeq [] 8
      if seq.isEmpty then
        return .key (.alt '[')
      return .key (decodeCsiSeq seq)
    if b2.toNat == 79 then -- 'O' (SS3)
      let b3 ← Tty.readByteRaw
      if b3 == timeoutByte then
        return .key (.alt 'O')
      return .key (decodeSs3Byte b3)
    return .key (decodeAltByte b2)
  return decodeSingleByte b

/-- Wire the application's ports to the real terminal. `view` is the presenter that turns
a session into a frame; this adapter only encodes and writes it. -/
def ports (view : Session → Frame) : Ports IO where
  nextSignal := readSignal
  viewport := Tty.getViewport
  present session := Tty.writeFlush (Ansi.interactive (view session))
  clear := Tty.writeFlush Ansi.clearScreen

end JournalInfrastructure.Terminal
