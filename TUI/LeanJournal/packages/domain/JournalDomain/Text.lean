/-! Small pure text helpers shared by the domain model. -/

namespace JournalDomain.Text

/-- Read UTF-8 byte at index `i` without copying the string. -/
@[inline]
def byteAt (s : String) (i : Nat) (h : i < s.utf8ByteSize) : UInt8 :=
  s.getUTF8Byte ⟨i⟩ (by simpa [String.Pos.Raw.lt_iff] using h)

/-- Fold an ASCII uppercase byte to lowercase; all other bytes pass through unchanged. -/
@[inline]
def asciiLowerByte (b : UInt8) : UInt8 :=
  if 65 ≤ b && b ≤ 90 then b + 32 else b

/-- Byte offset of the first occurrence of `needle` in `hay` starting at `start`, the
bytes of each compared after `foldHay` / `foldNeedle` (the identity for an exact search,
`asciiLowerByte` to ignore case). Because UTF-8 is self-synchronizing, any byte match of
a valid UTF-8 needle lies on a character boundary. Allocates nothing while searching. -/
@[specialize]
def findSubWith (foldHay foldNeedle : UInt8 → UInt8) (hay needle : String) (start : Nat := 0) :
    Option Nat :=
  let nLen := needle.utf8ByteSize
  let hLen := hay.utf8ByteSize
  if hn : nLen = 0 then if start ≤ hLen then some start else none
  else
    if hLen < start + nLen then none
    else
      Id.run do
        let first := foldNeedle (byteAt needle 0 (by omega))
        let limit := hLen - nLen + 1
        for i in [start:limit] do
          if h1 : i < hLen then
            if foldHay (byteAt hay i h1) == first then
              let mut matched := true
              for j in [1:nLen] do
                if h2 : i + j < hLen then
                  if h3 : j < nLen then
                    if foldHay (byteAt hay (i + j) h2) != foldNeedle (byteAt needle j h3) then
                      matched := false
                      break
              if matched then
                return some i
        return none

/-- Byte offset of the first occurrence of `needle` in `hay` starting at `start`. -/
def findSubByte (hay needle : String) (start : Nat := 0) : Option Nat :=
  findSubWith id id hay needle start

/-- Whether `lowerNeedle` (already ASCII-lowercased) occurs in `hay`, ignoring ASCII case. -/
def containsFoldLower (hay lowerNeedle : String) : Bool :=
  (findSubWith asciiLowerByte id hay lowerNeedle).isSome

/-- Whether `text` begins with `lowerPre` (already ASCII-lowercased), ignoring ASCII case. -/
def hasPrefixFoldLower (text lowerPre : String) : Bool :=
  let pLen := lowerPre.utf8ByteSize
  let tLen := text.utf8ByteSize
  if tLen < pLen then false
  else
    Id.run do
      for j in [0:pLen] do
        if h1 : j < tLen then
          if h2 : j < pLen then
            if asciiLowerByte (byteAt text j h1) != byteAt lowerPre j h2 then
              return false
      return true

/-- Whether `text` contains either byte `b1` or byte `b2`. -/
def containsByte2 (text : String) (b1 b2 : UInt8) : Bool :=
  let len := text.utf8ByteSize
  Id.run do
    for i in [0:len] do
      if h : i < len then
        let c := byteAt text i h
        if c == b1 || c == b2 then
          return true
    return false

/-- Offset of the first occurrence of `needle` in `hay`. -/
def findSub (hay needle : List Char) : Option Nat :=
  go hay 0
where go : List Char → Nat → Option Nat
    | [], n => if needle.isEmpty then some n else none
    | c :: rest, n => if needle.isPrefixOf (c :: rest) then some n else go rest (n + 1)

/-- Left-pad `digits` with zeros to `width` characters. -/
def zeroPad (width : Nat) (digits : String) : String :=
  "".pushn '0' (width - digits.length) ++ digits

/-- A number in decimal, left-padded with zeros to `width` digits. -/
def padNat (width n : Nat) : String :=
  zeroPad width (toString n)

/-- A number in lowercase hexadecimal, left-padded with zeros to `width` digits. -/
def hex (width n : Nat) : String :=
  zeroPad width (String.ofList (Nat.toDigits 16 n))

end JournalDomain.Text
