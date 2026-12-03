import JournalApplication.Ports
import JournalInfrastructure.KeyDecoder
import JournalInfrastructure.Storage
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

/-- Read the `count` bytes that continue a UTF-8 sequence (fewer if input stalls). -/
private def readContinuation (count : Nat) : IO (List UInt32) := do
  let mut bytes : Array UInt32 := #[]
  for _ in [0:count] do
    let b ← Tty.readByteRaw
    if b == timeoutByte || b == eofByte then
      break
    bytes := bytes.push b
  return bytes.toList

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
  if utf8Length b ≥ 2 then
    let rest ← readContinuation (utf8Length b - 1)
    return .key (((decodeUtf8 (b :: rest)).map Key.char).getD .unknown)
  return decodeSingleByte b

/-- Wire the application's ports to the real terminal. `view` is the presenter that turns
a session into a frame; this adapter only encodes and writes it. `root` is the graph
directory. -/
def ports (view : Session → Frame) (root : System.FilePath) : Ports IO where
  nextSignal := readSignal
  viewport := Tty.getViewport
  present session := Tty.writeFlush (Ansi.interactive (view session))
  clear := Tty.writeFlush Ansi.clearScreen
  today := Storage.today
  entropy := Storage.entropy
  readGraph := Storage.readGraph root
  writeFile := Storage.writeFile root

end JournalInfrastructure.Terminal
